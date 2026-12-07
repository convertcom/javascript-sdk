import 'mocha';
import {expect} from 'chai';
import {mock} from 'node:test';

import {BucketingManager as bm} from '@convertcom/js-sdk-bucketing';
import {RuleManager as rm} from '@convertcom/js-sdk-rules';
import {EventManager as em} from '@convertcom/js-sdk-event';
import {ApiManager as am} from '@convertcom/js-sdk-api';
import {DataManager as dm} from '@convertcom/js-sdk-data';
import {ExperienceManager as exm} from '@convertcom/js-sdk-experience';
import {SegmentsManager as sm} from '@convertcom/js-sdk-segments';
import {FeatureManager as fm} from '../src/feature-manager';
import {Core as c} from '../src/core';
import {Context} from '../src/context';
import testConfig from './test-config.json';
import {defaultConfig} from '../src/config/default';
import {
  Config as ConfigType,
  ConfigResponseData
} from '@convertcom/js-sdk-types';
import {SystemEvents} from '@convertcom/js-sdk-enums';

/**
 * Core config refresh after a failed fetch.
 *
 * Time is fake (`mock.timers` over setTimeout and Date) and the injected
 * ApiManager's `request` is a scripted stub, so the real `getConfig()` retry
 * (3 attempts, waits of 100 ms then 300 ms) runs on fake time. Nothing here
 * opens a socket.
 */

const REFRESH_INTERVAL = 1000;
const RETRY_WAITS = [100, 300];
const START_TIME = 1_700_000_000_000;

const BASE = testConfig.data as unknown as ConfigResponseData;
const CHANGED = {
  ...BASE,
  project: {...BASE.project, name: 'Changed Project'}
} as unknown as ConfigResponseData;

type Step = 'fail' | ConfigResponseData;
// One fetch that fails: the 3 attempts of getConfig().
const FAIL_FETCH: Step[] = ['fail', 'fail', 'fail'];

type PendingTimer = {delay: number; due: number};

/**
 * Test-local wrapper over setTimeout and clearTimeout. It must be installed
 * after `mock.timers.enable()` so it wraps the fake functions.
 */
class TimerTracker {
  readonly pending = new Map<unknown, PendingTimer>();
  private _setTimeout: typeof setTimeout;
  private _clearTimeout: typeof clearTimeout;

  install(): void {
    this._setTimeout = globalThis.setTimeout;
    this._clearTimeout = globalThis.clearTimeout;
    const realSet = this._setTimeout;
    const realClear = this._clearTimeout;
    globalThis.setTimeout = ((fn: (...a: any[]) => void, delay = 0, ...a) => {
      const handle = realSet(
        () => {
          this.pending.delete(handle);
          fn(...a);
        },
        delay,
        ...a
      );
      this.pending.set(handle, {delay, due: Date.now() + delay});
      return handle;
    }) as unknown as typeof setTimeout;
    globalThis.clearTimeout = ((handle: any) => {
      this.pending.delete(handle);
      realClear(handle);
    }) as typeof clearTimeout;
  }

  restore(): void {
    globalThis.setTimeout = this._setTimeout;
    globalThis.clearTimeout = this._clearTimeout;
  }

  get delays(): number[] {
    return [...this.pending.values()].map((timer) => timer.delay);
  }
}

type LogCall = {level: string; args: any[]};

const makeLogger = () => {
  const calls: LogCall[] = [];
  const record =
    (level: string) =>
    (...args: any[]) => {
      calls.push({level, args});
    };
  return {
    calls,
    log: record('log'),
    trace: record('trace'),
    debug: record('debug'),
    info: record('info'),
    warn: record('warn'),
    error: record('error')
  };
};

// Lets queued microtasks run. setImmediate is not faked here.
const flush = (): Promise<void> =>
  new Promise((resolve) => setImmediate(resolve));

const rejection = (message: string) =>
  Object.assign(new Error(message), {status: 503});

type Setup = ReturnType<typeof setup>;

const setup = (steps: Step[], dataRefreshInterval = REFRESH_INTERVAL) => {
  // eslint-disable-next-line @typescript-eslint/no-unused-vars
  const {data: _data, ...rest} = defaultConfig;
  const configuration = {
    ...rest,
    sdkKey: '10022898/10025986',
    dataRefreshInterval
  } as unknown as ConfigType;
  const tracker = new TimerTracker();
  tracker.install();

  const logger = makeLogger();
  const bucketingManager = new bm(configuration);
  const ruleManager = new rm(configuration);
  const eventManager = new em(configuration);
  const apiManager = new am(configuration, {eventManager});
  const dataManager = new dm(configuration, {
    bucketingManager,
    ruleManager,
    eventManager,
    apiManager
  });
  const experienceManager = new exm(configuration, {dataManager});
  const featureManager = new fm(configuration, {dataManager});
  const segmentsManager = new sm(configuration, {dataManager, ruleManager});

  const counts = {ready: 0, updated: 0};
  eventManager.on(SystemEvents.READY, () => {
    counts.ready++;
  });
  eventManager.on(SystemEvents.CONFIG_UPDATED, () => {
    counts.updated++;
  });

  const queue = [...steps];
  const requests: {at: number; retryWaitsPending: number}[] = [];
  (apiManager as any).request = async () => {
    requests.push({
      at: Date.now(),
      retryWaitsPending: tracker.delays.filter((d) => RETRY_WAITS.includes(d))
        .length
    });
    const next = queue.shift() ?? 'fail';
    if (next === 'fail') throw rejection('Service Unavailable');
    return {data: next};
  };

  const core = new c(configuration, {
    eventManager,
    experienceManager,
    featureManager,
    segmentsManager,
    dataManager,
    apiManager,
    loggerManager: logger as any
  });
  return {core, dataManager, counts, requests, logger, tracker};
};

// Advances fake time to the earliest pending timer and lets the result settle.
const stepToNextTimer = async (t: Setup): Promise<void> => {
  const dues = [...t.tracker.pending.values()].map((timer) => timer.due);
  expect(dues, 'a timer must be pending to advance to').to.not.be.empty;
  mock.timers.tick(Math.min(...dues) - Date.now());
  await flush();
};

// Runs the 2 retry waits of a fetch that fails on every attempt.
const finishFailedFetch = async (t: Setup): Promise<void> => {
  await flush();
  for (let wait = 0; wait < RETRY_WAITS.length; wait++) {
    expect(t.tracker.delays, `retry wait ${wait + 1}`).to.deep.equal([
      RETRY_WAITS[wait]
    ]);
    await stepToNextTimer(t);
  }
};

const settle = async (promise: Promise<unknown>) => {
  try {
    await promise;
    return {resolved: true as const};
  } catch (error) {
    return {resolved: false as const, error};
  }
};

const fetchConfigErrors = (t: Setup): LogCall[] =>
  t.logger.calls.filter(
    (call) => call.level === 'error' && call.args[0] === 'Core.fetchConfig()'
  );

describe('Core config refresh after a failed fetch', function () {
  // eslint-disable-next-line mocha/no-hooks-for-single-case
  beforeEach(function () {
    mock.timers.enable({apis: ['setTimeout', 'Date'], now: START_TIME});
  });
  // eslint-disable-next-line mocha/no-hooks-for-single-case
  afterEach(function () {
    mock.timers.reset();
  });

  it('refresh-after-failed-fetch: the next fetch starts one interval after the failed one ended', async function () {
    const t = setup([BASE, ...FAIL_FETCH, CHANGED]);
    try {
      await flush();
      expect(t.dataManager.data).to.deep.equal(BASE);
      expect(t.counts).to.deep.equal({ready: 1, updated: 0});

      await stepToNextTimer(t); // refresh: second fetch, attempt 1
      await finishFailedFetch(t); // attempts 2 and 3 fail, the fetch ends
      expect(t.requests).to.have.length(4);
      expect(t.counts, 'a failed fetch fires nothing').to.deep.equal({
        ready: 1,
        updated: 0
      });
      expect(t.tracker.delays, 'next refresh is scheduled').to.deep.equal([
        REFRESH_INTERVAL
      ]);

      await stepToNextTimer(t); // third fetch
      expect(t.requests).to.have.length(5);
      expect(t.requests[4].at - t.requests[3].at).to.equal(REFRESH_INTERVAL);
      expect(t.counts).to.deep.equal({ready: 1, updated: 1});
      expect(t.dataManager.data).to.deep.equal(CHANGED);
      expect(t.dataManager.data).to.not.deep.equal(BASE);
    } finally {
      t.tracker.restore();
    }
  });

  it('ready-after-failed-first-fetch: READY fires after the second fetch and a context is created', async function () {
    const t = setup([...FAIL_FETCH, BASE]);
    try {
      await finishFailedFetch(t);
      expect(t.requests).to.have.length(3);
      expect(t.counts.ready).to.equal(0);
      expect(t.core.createContext('visitor-1')).to.equal(null);
      expect(t.tracker.delays, 'next fetch is scheduled').to.deep.equal([
        REFRESH_INTERVAL
      ]);

      await stepToNextTimer(t);
      expect(t.requests).to.have.length(4);
      expect(t.requests[3].at - t.requests[2].at).to.equal(REFRESH_INTERVAL);
      expect(t.counts).to.deep.equal({ready: 1, updated: 0});
      expect(t.dataManager.data).to.deep.equal(BASE);
      expect(t.core.createContext('visitor-1')).to.be.an.instanceof(Context);
      expect((await settle(t.core.onReady())).resolved).to.equal(true);
    } finally {
      t.tracker.restore();
    }
  });

  it('failed-refresh-keeps-config: the held config stays and neither event fires', async function () {
    const t = setup([BASE, ...FAIL_FETCH]);
    try {
      await flush();
      expect(t.counts).to.deep.equal({ready: 1, updated: 0});

      await stepToNextTimer(t);
      await finishFailedFetch(t);
      expect(t.requests, 'the refresh made all 3 attempts').to.have.length(4);

      expect(t.dataManager.data).to.deep.equal(BASE);
      expect(t.core.createContext('visitor-1')).to.be.an.instanceof(Context);
      expect(t.counts).to.deep.equal({ready: 1, updated: 0});
    } finally {
      t.tracker.restore();
    }
  });

  it('onready-rejects-then-resolves: one error line, onReady rejects until the next refresh succeeds', async function () {
    const t = setup([BASE, ...FAIL_FETCH, CHANGED]);
    try {
      await flush();
      expect((await settle(t.core.onReady())).resolved).to.equal(true);
      expect(t.logger.calls.filter((c) => c.level === 'error')).to.have.length(
        0
      );

      await stepToNextTimer(t);
      await finishFailedFetch(t);
      expect(t.requests).to.have.length(4);

      const errors = t.logger.calls.filter((call) => call.level === 'error');
      expect(errors, 'one error call for the failed fetch').to.have.length(1);
      expect(fetchConfigErrors(t)).to.have.length(1);
      expect(errors[0].args[1]).to.deep.equal({error: 'Service Unavailable'});

      const failed = await settle(t.core.onReady());
      expect(
        failed.resolved,
        'onReady rejects, a config is still held'
      ).to.equal(false);
      expect(t.dataManager.data).to.deep.equal(BASE);

      await stepToNextTimer(t);
      expect(t.dataManager.data).to.deep.equal(CHANGED);
      expect((await settle(t.core.onReady())).resolved).to.equal(true);
      expect(fetchConfigErrors(t), 'no new error').to.have.length(1);
    } finally {
      t.tracker.restore();
    }
  });

  it('every-fetch-fails: onReady rejects and no context is created', async function () {
    const t = setup([]);
    try {
      await finishFailedFetch(t);
      expect(t.requests).to.have.length(3);
      expect((await settle(t.core.onReady())).resolved).to.equal(false);

      await stepToNextTimer(t); // the scheduled second fetch also fails
      await finishFailedFetch(t);
      expect(t.requests, 'a second fetch ran').to.have.length(6);

      expect((await settle(t.core.onReady())).resolved).to.equal(false);
      expect(t.core.createContext('visitor-1')).to.equal(null);
      expect(t.counts).to.deep.equal({ready: 0, updated: 0});
      expect(fetchConfigErrors(t)).to.have.length(2);
    } finally {
      t.tracker.restore();
    }
  });

  it('one-pending-timer: at most one pending timer and no fetch starts during a retry wait', async function () {
    const t = setup([...FAIL_FETCH, BASE, ...FAIL_FETCH]);
    try {
      const sizes: number[] = [];
      const sample = () => sizes.push(t.tracker.pending.size);

      await flush();
      sample();
      // Fully failed fetch, successful refresh, second fully failed fetch.
      for (let tick = 0; tick < 6; tick++) {
        await stepToNextTimer(t);
        sample();
      }

      expect(t.requests, '3 + 1 + 3 attempts').to.have.length(7);
      expect(Math.max(...sizes)).to.be.at.most(1);
      expect(Math.min(...sizes)).to.be.at.least(0);
      expect(
        t.requests.map((request) => request.retryWaitsPending),
        'no request starts while a retry wait is pending'
      ).to.deep.equal([0, 0, 0, 0, 0, 0, 0]);
      expect(t.counts).to.deep.equal({ready: 1, updated: 0});
      expect(t.tracker.delays, 'a refresh is waiting at the end').to.deep.equal(
        [REFRESH_INTERVAL]
      );
    } finally {
      t.tracker.restore();
    }
  });

  it('one-pending-timer: a fetch run while a refresh is pending replaces that refresh', async function () {
    const t = setup([BASE, ...FAIL_FETCH]);
    try {
      await flush();
      expect(t.tracker.delays).to.deep.equal([REFRESH_INTERVAL]);

      // Re-enter fetchConfig (private) while the refresh timer is pending.
      (t.core as any).fetchConfig();
      await flush();
      // The earliest timers are the retry waits, ahead of the refresh at 1000.
      await stepToNextTimer(t);
      await stepToNextTimer(t);

      const dues = [...t.tracker.pending.values()].map((timer) => timer.due);
      expect(t.requests).to.have.length(4);
      expect(dues, 'exactly one refresh timer is left').to.have.length(1);
      expect(dues[0], 'it is due one interval after the fetch ended').to.equal(
        Date.now() + REFRESH_INTERVAL
      );
    } finally {
      t.tracker.restore();
    }
  });

  it('one-pending-timer: a refresh coming due during a retry wait does not start a second fetch', async function () {
    // The refresh interval (150) is shorter than the second retry wait, so a
    // refresh left pending would come due while the fetch is still retrying.
    const refreshInterval = 150;
    const t = setup([BASE, ...FAIL_FETCH], refreshInterval);
    try {
      const sizes: number[] = [];
      const sample = () => sizes.push(t.tracker.pending.size);

      await flush();
      expect(t.tracker.delays).to.deep.equal([refreshInterval]);

      // Re-enter fetchConfig (private) while the refresh timer is pending.
      (t.core as any).fetchConfig();
      await flush();
      sample();
      expect(t.tracker.delays, 'only the first retry wait').to.deep.equal([
        RETRY_WAITS[0]
      ]);

      await stepToNextTimer(t); // attempt 2, now waiting 300
      sample();
      await stepToNextTimer(t); // attempt 3 fails, the fetch ends
      sample();

      expect(Math.max(...sizes)).to.be.at.most(1);
      expect(
        t.requests.map((request) => request.retryWaitsPending),
        'no request starts while a retry wait is pending'
      ).to.deep.equal([0, 0, 0, 0]);
      expect(t.requests, '1 + 3 attempts, no second fetch').to.have.length(4);
      expect(t.tracker.delays, 'a refresh is waiting at the end').to.deep.equal(
        [refreshInterval]
      );
    } finally {
      t.tracker.restore();
    }
  });

  it('one-pending-timer: two overlapping fetches leave one refresh timer', async function () {
    const t = setup([BASE, BASE]);
    try {
      // The constructor's fetch is still in flight, so this run overlaps it.
      (t.core as any).fetchConfig();
      await flush();

      expect(t.requests, 'both fetches ran').to.have.length(2);
      expect(
        t.requests.map((request) => request.retryWaitsPending),
        'no request starts while a retry wait is pending'
      ).to.deep.equal([0, 0]);
      expect(t.tracker.pending.size, 'one timer is pending').to.equal(1);
      expect(t.tracker.delays, 'it is the refresh').to.deep.equal([
        REFRESH_INTERVAL
      ]);
    } finally {
      t.tracker.restore();
    }
  });

  it('short-blip-no-rejection: two failed attempts then a success in one fetch do not reject onReady', async function () {
    const t = setup(['fail', 'fail', BASE]);
    try {
      await finishFailedFetch(t);
      expect(t.requests).to.have.length(3);
      expect(t.counts).to.deep.equal({ready: 1, updated: 0});
      expect(fetchConfigErrors(t)).to.have.length(0);
      expect((await settle(t.core.onReady())).resolved).to.equal(true);
      expect(t.core.createContext('visitor-1')).to.be.an.instanceof(Context);
    } finally {
      t.tracker.restore();
    }
  });
});
