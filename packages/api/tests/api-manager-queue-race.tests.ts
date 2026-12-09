import 'mocha';
import {expect} from 'chai';
import http from 'http';
import {ApiManager} from '../src/api-manager';
import {EventManager} from '@convertcom/js-sdk-event';
import {SystemEvents} from '@convertcom/js-sdk-enums';
import testConfig from './test-config.json';
import {
  Config as ConfigType,
  VisitorTrackingEvents
} from '@convertcom/js-sdk-types';
import {objectDeepMerge} from '@convertcom/js-sdk-utils';
import {defaultConfig} from '../../js-sdk/src/config/default';

// Ports 8090, 8092 and 8093 are used by other suites.
const host = 'http://localhost';
const port = 8094;

type Plan = {status?: number; delayMs?: number};
type Seen = {
  index: number;
  at: number;
  rows: string[];
  visitors: Array<any>;
};
type Released = {args: Record<string, any>; err: any; at: number};

const sleep = (ms: number) => new Promise((resolve) => setTimeout(resolve, ms));

// Polls until the condition holds or the budget runs out. Never throws.
const waitFor = async (
  condition: () => boolean,
  budgetMs: number,
  stepMs = 10
): Promise<boolean> => {
  const end = Date.now() + budgetMs;
  while (Date.now() < end) {
    if (condition()) return true;
    await sleep(stepMs);
  }
  return condition();
};

// An event is named by the visitor it belongs to and its goal label.
const ev = (label: string): VisitorTrackingEvents => ({
  eventType: 'conversion',
  data: {goalId: label}
});

const rowsOf = (visitors: Array<any>): string[] =>
  (visitors || []).flatMap((visitor) =>
    visitor.events.map(
      (event: VisitorTrackingEvents) =>
        `${visitor.visitorId}:${(event.data as {goalId: string}).goalId}`
    )
  );

describe('ApiManager queue race', function () {
  let server: http.Server;
  let apiManager: ApiManager;
  let eventManager: EventManager;
  let requests: Seen[];
  let released: Released[];
  let inflight: number;
  let planFor: (index: number) => Plan;
  let onArrive: ((seen: Seen) => void) | undefined;
  let beaconStubbed: boolean;

  const build = (batchSize: number, releaseInterval: number) => {
    const configuration = objectDeepMerge(testConfig, defaultConfig, {
      api: {endpoint: {config: host + ':' + port, track: host + ':' + port}},
      events: {batch_size: batchSize, release_interval: releaseInterval},
      network: {tracking: true}
    }) as unknown as ConfigType;
    eventManager = new EventManager(configuration);
    eventManager.on(SystemEvents.API_QUEUE_RELEASED, (args, err) => {
      released.push({args, err, at: Date.now()});
    });
    apiManager = new ApiManager(configuration, {eventManager});
  };

  beforeEach(async function () {
    requests = [];
    released = [];
    inflight = 0;
    planFor = () => ({});
    onArrive = undefined;
    beaconStubbed = false;
    server = http.createServer();
    server.on('request', (req, res) => {
      const chunks: Buffer[] = [];
      req
        .on('data', (chunk) => chunks.push(chunk))
        .on('end', () => {
          if (!req.url.startsWith('/track')) {
            res.writeHead(404);
            res.end();
            return;
          }
          const index = requests.length;
          const {status = 200, delayMs = 0} = planFor(index);
          const body = JSON.parse(Buffer.concat(chunks).toString());
          const seen: Seen = {
            index,
            at: Date.now(),
            rows: rowsOf(body.visitors),
            visitors: body.visitors
          };
          requests.push(seen);
          inflight++;
          onArrive?.(seen);
          setTimeout(() => {
            res.writeHead(status, {'Content-Type': 'application/json'});
            res.end('{}');
            inflight--;
          }, delayMs);
        });
    });
    await new Promise<void>((resolve) => server.listen(port, resolve));
  });

  afterEach(async function () {
    // Let every held response finish first, so no late failure can
    // restart a timer on an instance this test has already abandoned.
    await waitFor(() => inflight === 0, 1500);
    await sleep(50);
    apiManager?.stopQueue();
    server.closeAllConnections();
    await new Promise<void>((resolve) => server.close(() => resolve()));
    if (beaconStubbed) {
      delete (globalThis.navigator as any).sendBeacon;
    }
  });

  it('CAP-1 [fetch] event enqueued between releaseQueue and its settle reaches the track endpoint', async function () {
    this.timeout(5000);
    const interval = 300;
    build(10, interval);
    planFor = (index) => (index === 0 ? {delayMs: 100} : {});

    apiManager.enqueue('v1', ev('A'));
    const release = apiManager.releaseQueue();
    apiManager.enqueue('v2', ev('B'));
    apiManager.enqueue('v1', ev('C'));
    await release;

    const all = () => requests.flatMap((r) => r.rows);
    await waitFor(() => all().length >= 3, 2 * interval);
    await sleep(100);
    expect(all().sort((a, b) => a.localeCompare(b))).to.deep.equal(['v1:A', 'v1:C', 'v2:B']);
  });

  it('CAP-1 [sendBeacon] event enqueued between releaseQueue and its settle reaches the track endpoint', async function () {
    this.timeout(5000);
    const interval = 300;
    build(10, interval);
    const beacons: Array<{url: string; body: string}> = [];
    (globalThis.navigator as any).sendBeacon = (url: string, body: string) => {
      beacons.push({url, body});
      return true;
    };
    beaconStubbed = true;

    apiManager.enqueue('v1', ev('A'));
    const release = apiManager.releaseQueue();
    apiManager.enqueue('v2', ev('B'));
    apiManager.enqueue('v1', ev('C'));
    await release;

    const all = () =>
      beacons
        .filter((beacon) => beacon.url.includes('/track/'))
        .flatMap((beacon) => rowsOf(JSON.parse(beacon.body).visitors));
    await waitFor(() => all().length >= 3, 2 * interval);
    await sleep(100);
    expect(all().sort((a, b) => a.localeCompare(b))).to.deep.equal(['v1:A', 'v1:C', 'v2:B']);
    expect(requests).to.have.length(0);
  });

  it('CAP-2 [overlap-size-release] a size release during a delayed release sends each event exactly once', async function () {
    this.timeout(6000);
    build(3, 5000);
    planFor = (index) => (index === 0 ? {delayMs: 300} : {});

    apiManager.enqueue('v1', ev('A'));
    const release = apiManager.releaseQueue('timeout');
    apiManager.enqueue('v2', ev('B'));
    apiManager.enqueue('v3', ev('C'));
    apiManager.enqueue('v1', ev('D'));
    await release;

    await waitFor(() => released.length >= 2, 2000);
    await sleep(200);
    expect(requests).to.have.length(2);
    expect(requests.flatMap((r) => r.rows).sort((a, b) => a.localeCompare(b))).to.deep.equal([
      'v1:A',
      'v1:D',
      'v2:B',
      'v3:C'
    ]);
  });

  it('CAP-3 [remaining-events-sent-within-one-interval] a late event is sent by the next timer release', async function () {
    this.timeout(6000);
    const interval = 500;
    build(10, interval);
    planFor = (index) => (index === 0 ? {delayMs: 100} : {});

    apiManager.enqueue('v1', ev('A'));
    const release = apiManager.releaseQueue();
    apiManager.enqueue('v2', ev('B'));
    await release;
    const settledAt = Date.now();

    expect(requests.flatMap((r) => r.rows)).to.deep.equal(['v1:A']);
    await waitFor(() => requests.length >= 2, interval + 100);
    expect(requests, 'second request').to.have.length(2);
    expect(requests[1].rows).to.deep.equal(['v2:B']);
    expect(requests[1].at - settledAt).to.be.at.most(interval + 100);
  });

  it('CAP-4 [events-resent-after-failure] events are re-sent after a 500 and events enqueued during the retry survive', async function () {
    this.timeout(8000);
    const interval = 300;
    build(10, interval);
    planFor = (index) =>
      index === 0 ? {status: 500} : {status: 200, delayMs: 100};
    onArrive = (seen) => {
      // The retry is the second request. Enqueue while it is held.
      if (seen.index === 1) apiManager.enqueue('v3', ev('C'));
    };

    apiManager.enqueue('v1', ev('A'));
    const release = apiManager.releaseQueue();
    apiManager.enqueue('v2', ev('B'));
    await release;

    expect(released, 'failure event').to.have.length(1);
    expect(released[0].err).to.have.property('status', 500);

    await waitFor(() => requests.length >= 2, interval + 500);
    expect(requests, 'retry request').to.have.length.at.least(2);
    expect(requests[0].rows).to.deep.equal(['v1:A']);
    expect([...requests[1].rows].sort((a, b) => a.localeCompare(b))).to.deep.equal(['v1:A', 'v2:B']);

    await waitFor(() => released.some((r) => !r.err), 2000);
    const accepted = () =>
      requests.filter((r) => r.index > 0).flatMap((r) => r.rows);
    await waitFor(() => accepted().includes('v3:C'), 2 * interval + 200);
    await sleep(150);
    expect(accepted().sort((a, b) => a.localeCompare(b))).to.deep.equal(['v1:A', 'v2:B', 'v3:C']);
  });

  it('CAP-5 [reason] [result] [visitors-excludes-late-event] the release event reports the taken items only', async function () {
    this.timeout(6000);
    build(3, 5000);
    planFor = (index) => (index === 0 ? {delayMs: 200} : {});

    apiManager.enqueue('v1', ev('A'));
    const release = apiManager.releaseQueue('test-reason');
    apiManager.enqueue('v1', ev('C'));
    apiManager.enqueue('v2', ev('B'));
    apiManager.enqueue('v3', ev('E'));
    await release;

    await waitFor(() => released.length >= 2, 2000);
    const first = released.find((r) => r.args.reason === 'test-reason');
    const size = released.find((r) => r.args.reason === 'size');
    expect(first, 'test-reason event').to.not.equal(undefined);
    expect(size, 'size event').to.not.equal(undefined);

    expect(Object.keys(first.args).sort((a, b) => a.localeCompare(b))).to.deep.equal([
      'reason',
      'result',
      'visitors'
    ]);
    expect(first.args.reason).to.equal('test-reason');
    expect(first.args.result).to.have.property('status', 200);
    expect(first.args.visitors).to.deep.equal([
      {visitorId: 'v1', events: [ev('A')]}
    ]);
    expect(size.args.visitors).to.deep.equal([
      {visitorId: 'v1', events: [ev('C')]},
      {visitorId: 'v2', events: [ev('B')]},
      {visitorId: 'v3', events: [ev('E')]}
    ]);
  });

  it('CAP-4 [merge-back-order-and-segments] a failed release is restored ahead of late events, keeping the taken segments', async function () {
    this.timeout(6000);
    const interval = 300;
    build(10, interval);
    planFor = (index) => (index === 0 ? {status: 500, delayMs: 100} : {});
    const first = {browser: 'CH'} as const;
    const second = {browser: 'FF'} as const;

    apiManager.enqueue('v1', ev('A'), first);
    const release = apiManager.releaseQueue();
    apiManager.enqueue('v2', ev('B'));
    apiManager.enqueue('v1', ev('C'), second);
    await release;

    expect(released, 'failure event').to.have.length(1);
    await waitFor(() => requests.length >= 2, interval + 500);
    expect(requests, 'retry request').to.have.length.at.least(2);
    // Raw and unsorted: the order of visitors and events is the contract.
    expect(requests[1].visitors).to.deep.equal([
      {visitorId: 'v1', events: [ev('A'), ev('C')], segments: first},
      {visitorId: 'v2', events: [ev('B')]}
    ]);
  });

  it('CAP-4 [merge-back-length-reaches-batch-size] the restored count includes late events, so the next enqueue hits the batch size', async function () {
    this.timeout(6000);
    build(3, 5000);
    planFor = (index) => (index === 0 ? {status: 500, delayMs: 100} : {});

    apiManager.enqueue('v1', ev('A'));
    const release = apiManager.releaseQueue();
    apiManager.enqueue('v2', ev('B'));
    await release;
    expect(released, 'failure event').to.have.length(1);
    expect(requests, 'no retry yet').to.have.length(1);

    const failedAt = Date.now();
    apiManager.enqueue('v3', ev('C'));
    await waitFor(() => released.length >= 2, 1000);

    expect(released, 'size release event').to.have.length(2);
    expect(released[1].args.reason).to.equal('size');
    expect(released[1].at - failedAt).to.be.below(1000);
    expect(rowsOf(released[1].args.visitors).sort((a, b) => a.localeCompare(b))).to.deep.equal([
      'v1:A',
      'v2:B',
      'v3:C'
    ]);
  });

  it('CAP-4 [stop-after-failure-clears-every-timer] stopQueue from the failure listener leaves no timer armed by a late enqueue', async function () {
    this.timeout(6000);
    const interval = 300;
    build(10, interval);
    planFor = (index) => (index === 0 ? {status: 500, delayMs: 100} : {});
    let stopped = 0;
    eventManager.on(SystemEvents.API_QUEUE_RELEASED, (args, err) => {
      if (err) {
        stopped++;
        apiManager.stopQueue();
      }
    });

    apiManager.enqueue('v1', ev('A'));
    const release = apiManager.releaseQueue();
    // The queue was reset, so this enqueue arms a timer of its own.
    apiManager.enqueue('v2', ev('B'));
    await release;

    expect(stopped, 'failure listener ran').to.equal(1);
    await sleep(3 * interval);
    expect(requests, 'no request after stopQueue').to.have.length(1);
  });
});
