/*!
 * Convert JS SDK
 * Version 1.0.0
 * Copyright(c) 2020 Convert Insights, Inc
 * License Apache-2.0
 */
import {ApiManagerInterface} from './interfaces/api-manager';

import {
  Config,
  ConfigResponseData,
  VisitorSegments,
  Visitor,
  VisitorsQueue,
  Path,
  TrackingEvent,
  VisitorTrackingEvents
} from '@convertcom/js-sdk-types';
import {MESSAGES, SystemEvents} from '@convertcom/js-sdk-enums';
import {LogManagerInterface} from '@convertcom/js-sdk-logger';
import {EventManagerInterface} from '@convertcom/js-sdk-event';
import {
  HttpClient,
  HttpMethod,
  HttpResponse,
  HttpResponseType,
  HttpRequest,
  objectDeepValue
} from '@convertcom/js-sdk-utils';

const DEFAULT_HEADERS = {
  'Content-Type': 'application/json'
};
const DEFAULT_BATCH_SIZE = 10;
const DEFAULT_RELEASE_INTERVAL = 10000;
const DEFAULT_CONFIG_ENDPOINT = process.env.CONFIG_ENDPOINT;
const DEFAULT_TRACK_ENDPOINT = process.env.TRACK_ENDPOINT;
const CONFIG_BY_EXPERIENCE_TTL = 60000;
// Waits before the 2nd and 3rd attempt of getConfig.
const CONFIG_RETRY_WAITS_MS = [100, 300];

/**
 * A rejection is transient when the fetch call itself failed (network marker),
 * the status is a string (a Node error code), or the status is 500 to 599.
 */
const isRetryableRejection = (error: any): boolean => {
  if (error?.isNetworkError === true) return true;
  const status = error?.status;
  if (typeof status === 'string') return true;
  return typeof status === 'number' && status >= 500 && status <= 599;
};

/**
 * Process-wide memoization cache for `getConfigByExperience()`, shared by
 * every `ApiManager` instance in the process. Keyed by `${sdkKey}:${experienceId}`
 * so identical lookups across instances (e.g. multiple `Context`s sharing an
 * sdkKey) collapse into a single in-flight/settled fetch, while different
 * sdkKeys never collide. Never persisted outside process memory.
 */
const configByExperienceCache = new Map<
  string,
  {promise: Promise<ConfigResponseData>; expiresAt: number}
>();

/**
 * Provides logic for network requests. Reads remote configuration and sends tracking events to Convert server.
 * @category Modules
 * @constructor
 * @implements {ApiManagerInterface}
 */
export class ApiManager implements ApiManagerInterface {
  private _requestsQueue: VisitorsQueue;
  private _requestsQueueTimerID: number;

  private readonly _configEndpoint: string = DEFAULT_CONFIG_ENDPOINT;
  private readonly _trackEndpoint: string = DEFAULT_TRACK_ENDPOINT;

  private _defaultHeaders: Record<string, string> = DEFAULT_HEADERS;
  private _data: ConfigResponseData;
  private _enrichData: boolean;
  private _environment: string;
  private _loggerManager: LogManagerInterface | null;
  private _eventManager: EventManagerInterface | null;
  private _sdkKey: string;
  private _accountId: string;
  private _projectId: string;
  private _trackingEvent: TrackingEvent;
  private _trackingEnabled: boolean;
  private _trackingSource: string;
  private _cacheLevel: string;
  private _debugToken?: string;
  private _mapper: (...args: any) => any;

  readonly batchSize: number = DEFAULT_BATCH_SIZE;
  readonly releaseInterval: number = DEFAULT_RELEASE_INTERVAL;

  /**
   * @param {Config=} config
   * @param {Object=} dependencies
   * @param {EventManagerInterface=} dependencies.eventManager
   * @param {LogManagerInterface=} dependencies.loggerManager
   */
  constructor(
    config?: Config,
    {
      eventManager,
      loggerManager
    }: {
      eventManager?: EventManagerInterface;
      loggerManager?: LogManagerInterface;
    } = {}
  ) {
    this._loggerManager = loggerManager;
    this._eventManager = eventManager;

    this._configEndpoint =
      config?.api?.endpoint?.config || DEFAULT_CONFIG_ENDPOINT;
    this._trackEndpoint =
      config?.api?.endpoint?.track || DEFAULT_TRACK_ENDPOINT;
    this._data = objectDeepValue(config, 'data');
    this._enrichData = !objectDeepValue(config, 'dataStore');
    this._environment = config?.environment;
    this._mapper = config?.mapper || ((value: any) => value);

    this.batchSize = Number(config?.events?.batch_size) || DEFAULT_BATCH_SIZE;

    this.releaseInterval =
      Number(config?.events?.release_interval) || DEFAULT_RELEASE_INTERVAL;

    this._accountId = this._data?.account_id;
    this._projectId = this._data?.project?.id;
    this._sdkKey = config?.sdkKey || `${this._accountId}/${this._projectId}`;
    if (config?.sdkKeySecret)
      this._defaultHeaders['Authorization'] = `Bearer ${config?.sdkKeySecret}`;
    this._trackingEvent = {
      enrichData: this._enrichData,
      accountId: this._accountId,
      projectId: this._projectId,
      visitors: []
    } as TrackingEvent;
    this._trackingEnabled = config?.network?.tracking;
    this._trackingSource = config?.network?.source || 'js-sdk';
    this._cacheLevel = config?.network?.cacheLevel;
    this._debugToken = config?.debugToken;
    this._requestsQueue = {
      length: 0,
      items: [],
      push(
        visitorId: string,
        eventRequest: VisitorTrackingEvents,
        segments?: VisitorSegments
      ): void {
        const visitorIndex = this.items.findIndex(
          (event) => event.visitorId === visitorId
        );
        if (visitorIndex !== -1) {
          this.items[visitorIndex].events.push(eventRequest);
        } else {
          const visitor: Visitor = {
            visitorId,
            events: [eventRequest]
          };
          if (segments) visitor.segments = segments;
          this.items.push(visitor);
        }
        this.length++;
      },
      reset(): void {
        this.items = [];
        this.length = 0;
      }
    };
  }

  /**
   * Send request to api server
   * @param method
   * @param path
   * @param data
   * @param headers
   * @return {Promise<HttpResponse>}
   */
  async request(
    method: string,
    path: Path,
    data: Record<string, any> = {},
    headers: Record<string, any> = {}
  ): Promise<HttpResponse> {
    const requestHeaders = {
      ...this._defaultHeaders,
      ...headers
    };
    const requestConfig: HttpRequest = {
      method: <HttpMethod>method,
      path: path.route,
      baseURL: path.base,
      headers: requestHeaders,
      data: data,
      responseType: <HttpResponseType>'json'
    };
    return HttpClient.request(requestConfig);
  }

  /**
   * Add request to queue for sending to server
   * @param {string} visitorId
   * @param {VisitorTrackingEvents} eventRequest
   * @param {VisitorSegments} segments
   */
  enqueue(
    visitorId: string,
    eventRequest: VisitorTrackingEvents,
    segments?: VisitorSegments
  ): void {
    this._loggerManager?.trace?.(
      'ApiManager.enqueue()',
      this._mapper({
        eventRequest: eventRequest
      })
    );
    this._requestsQueue.push(visitorId, eventRequest, segments);
    if (this._trackingEnabled) {
      if (this._requestsQueue.length === 1) {
        this.startQueue();
      } else if (this._requestsQueue.length === this.batchSize) {
        this.releaseQueue('size').then();
      }
    }
  }

  /**
   * Send queue to server
   * @param {string=} reason
   * @return {Promise<any>}
   */
  releaseQueue(reason?: string): Promise<any> {
    if (!this._requestsQueue.length) return;
    this._loggerManager?.info?.(
      'ApiManager.releaseQueue()',
      MESSAGES.RELEASING_QUEUE
    );
    this._loggerManager?.trace?.('ApiManager.releaseQueue()', {
      reason: reason || ''
    });
    this.stopQueue();
    // Take the items so events enqueued while the request is in flight
    // land in a fresh queue instead of being sent or dropped with this copy.
    const items = this._requestsQueue.items;
    const length = this._requestsQueue.length;
    const payload: TrackingEvent = {
      enrichData: this._trackingEvent.enrichData,
      accountId: this._trackingEvent.accountId,
      projectId: this._trackingEvent.projectId,
      visitors: items,
      source: this._trackingSource
    } as TrackingEvent;
    const body = this._mapper(payload);
    this._requestsQueue.reset();
    return this.request(
      'post',
      {
        base: this._trackEndpoint.replace(
          '[project_id]',
          this._projectId.toString()
        ),
        route: `/track/${this._sdkKey}`
      },
      body
    ).then(
      (result) => {
        this._eventManager?.fire?.(SystemEvents.API_QUEUE_RELEASED, {
          reason: reason,
          result: result,
          visitors: items
        });
      },
      (error) => {
        // TODO: set an exponential backoff
        this._restoreItems(items, length);
        this.stopQueue();
        this.startQueue();
        this._loggerManager?.error?.('ApiManager.releaseQueue()', {
          error: error.message
        });
        this._eventManager?.fire?.(
          SystemEvents.API_QUEUE_RELEASED,
          {reason: reason},
          error
        );
      }
    );
  }

  /**
   * Put the items of a failed release back ahead of events enqueued since.
   * A visitor in both keeps its earlier events first and its earlier segments.
   * @param {Visitor[]} items
   * @param {number} length
   */
  private _restoreItems(items: Visitor[], length: number): void {
    const queue = this._requestsQueue;
    for (const late of queue.items) {
      const earlier = items.find((item) => item.visitorId === late.visitorId);
      if (earlier) {
        earlier.events.push(...late.events);
        if (!earlier.segments && late.segments)
          earlier.segments = late.segments;
      } else {
        items.push(late);
      }
    }
    queue.items = items;
    queue.length += length;
  }

  /**
   * Stop queue timer
   */
  stopQueue(): void {
    clearTimeout(this._requestsQueueTimerID);
  }

  /**
   * Start queue timer
   */
  startQueue(): void {
    this._requestsQueueTimerID = setTimeout(() => {
      this.releaseQueue('timeout');
    }, this.releaseInterval) as any;
  }

  /**
   * Enable tracking
   */
  enableTracking(): void {
    this._trackingEnabled = true;
    this.releaseQueue('trackingEnabled');
  }

  /**
   * Disable tracking
   */
  disableTracking(): void {
    this._trackingEnabled = false;
  }

  /**
   * Set data
   */
  setData(data: ConfigResponseData) {
    this._data = data;
    this._accountId = data?.account_id;
    this._projectId = data?.project?.id;
    this._trackingEvent.accountId = this._accountId;
    this._trackingEvent.projectId = this._projectId;
  }

  /**
   * Get config data
   * @return {Promise<ConfigResponseData>}
   */
  getConfig(): Promise<ConfigResponseData> {
    this._loggerManager?.trace?.('ApiManager.getConfig()');
    const params: string[] = [];
    if (this._environment)
      params.push(`environment=${encodeURIComponent(this._environment)}`);
    if (this._cacheLevel === 'low' || this._debugToken)
      params.push('_conv_low_cache=1');
    if (this._debugToken)
      params.push(`debug_token=${encodeURIComponent(this._debugToken)}`);
    const query = params.length ? `?${params.join('&')}` : '';
    return this._fetchConfigWithRetry(`/config/${this._sdkKey}${query}`);
  }

  /**
   * Fetch the config, retrying a transient failure. Makes at most
   * `CONFIG_RETRY_WAITS_MS.length + 1` attempts and rejects with the last
   * rejection. The warn call carries no URL, so the debug token never leaks.
   * @param {string} route
   * @return {Promise<ConfigResponseData>}
   */
  private async _fetchConfigWithRetry(
    route: string
  ): Promise<ConfigResponseData> {
    const maxAttempts = CONFIG_RETRY_WAITS_MS.length + 1;
    for (let attempt = 1; ; attempt++) {
      try {
        const {data} = await this.request('get', {
          base: this._configEndpoint,
          route
        });
        return data;
      } catch (error) {
        if (attempt >= maxAttempts || !isRetryableRejection(error)) {
          throw error;
        }
        const waitMs = CONFIG_RETRY_WAITS_MS[attempt - 1];
        this._loggerManager?.warn?.('ApiManager.getConfig()', {
          attempt,
          maxAttempts,
          retryInMs: waitMs
        });
        await new Promise((resolve) => setTimeout(resolve, waitMs));
      }
    }
  }

  /**
   * Get config data scoped to a single experience, for preview/low-cache
   * lookups. Always requests `_conv_low_cache=1` (bypassing the CDN cache)
   * and scopes the response with `exp=<experienceId>`. Includes
   * `debug_token` when configured. Results are memoized process-wide for
   * `CONFIG_BY_EXPERIENCE_TTL` ms, keyed by sdkKey + experienceId, so
   * repeated lookups within the window (including from other `ApiManager`
   * instances sharing the same sdkKey) reuse the same fetch.
   * @param {string} experienceId
   * @return {Promise<ConfigResponseData>}
   */
  getConfigByExperience(experienceId: string): Promise<ConfigResponseData> {
    this._loggerManager?.trace?.('ApiManager.getConfigByExperience()', {
      experienceId
    });
    const cacheKey = `${this._sdkKey}:${experienceId}`;
    const cached = configByExperienceCache.get(cacheKey);
    if (cached && Date.now() < cached.expiresAt) {
      return cached.promise;
    }
    const params: string[] = [];
    if (this._environment)
      params.push(`environment=${encodeURIComponent(this._environment)}`);
    params.push(`exp=${encodeURIComponent(experienceId)}`);
    params.push('_conv_low_cache=1');
    if (this._debugToken)
      params.push(`debug_token=${encodeURIComponent(this._debugToken)}`);
    const query = `?${params.join('&')}`;
    const promise = new Promise<ConfigResponseData>((resolve, reject) => {
      this.request('get', {
        base: this._configEndpoint,
        route: `/config/${this._sdkKey}${query}`
      })
        .then(({data}) => resolve(data))
        .catch(reject);
    });
    const now = Date.now();
    for (const [key, entry] of configByExperienceCache) {
      if (now >= entry.expiresAt) configByExperienceCache.delete(key);
    }
    configByExperienceCache.set(cacheKey, {
      promise,
      expiresAt: now + CONFIG_BY_EXPERIENCE_TTL
    });
    promise.catch(() => {
      if (configByExperienceCache.get(cacheKey)?.promise === promise) {
        configByExperienceCache.delete(cacheKey);
      }
    });
    return promise;
  }
}
