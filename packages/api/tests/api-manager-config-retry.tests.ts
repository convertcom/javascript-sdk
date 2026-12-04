/* eslint-disable mocha/consistent-spacing-between-blocks */
import 'mocha';
import {expect} from 'chai';
import http from 'http';
import {ApiManager as am} from '../src/api-manager';
import {Config as ConfigType} from '@convertcom/js-sdk-types';
import {LogManagerInterface} from '@convertcom/js-sdk-logger';

// Dedicated port for this file so it never races with the other
// api-manager test files' own server lifecycles (8090, 8092, 8093 are used).
const host = 'http://localhost';
const port = 8097;

const SDK_KEY = 'config-retry-sdk-key';
// Characters that differ between the raw and the URL-encoded form, so a leak
// of either form is detectable.
const DEBUG_TOKEN = 'retry-token+/=&secret-42';

const RETRY_WAIT_1_MS = 100;
const RETRY_WAIT_2_MS = 300;
// Upper tolerance on top of each wait, for a slow CI machine.
const GAP_TOLERANCE_MS = 400;
// Timers may fire a millisecond early, so the lower bound allows 1 ms.
const TIMER_SLACK_MS = 1;

const CONFIG_BODY = {
  account_id: 'acct-1',
  project: {id: 'proj-1'},
  experiences: []
};

/**
 * Builds a minimal ApiManager config pointed at the local test server.
 */
function makeConfig(overrides: Record<string, any> = {}): ConfigType {
  return {
    sdkKey: SDK_KEY,
    data: {
      account_id: 'acct-1',
      project: {id: 'proj-1'}
    },
    api: {
      endpoint: {
        config: `${host}:${port}`,
        track: `${host}:${port}`
      }
    },
    ...overrides
  } as unknown as ConfigType;
}

type LoggedCall = {method: string; args: any[]};

/**
 * A fake LogManager recording every call made to it.
 */
function makeSpyLogger(): LogManagerInterface & {calls: LoggedCall[]} {
  const calls: LoggedCall[] = [];
  const record = (method: string) => {
    return (...args: any[]) => {
      calls.push({method, args});
    };
  };
  return {
    log: record('log'),
    trace: record('trace'),
    debug: record('debug'),
    info: record('info'),
    warn: record('warn'),
    error: record('error'),
    addClient: record('addClient'),
    setClientLevel: record('setClientLevel'),
    calls
  } as LogManagerInterface & {calls: LoggedCall[]};
}

type Responder = (
  attempt: number,
  req: http.IncomingMessage,
  res: http.ServerResponse
) => void;

const respondJson = (res: http.ServerResponse, body: unknown) => {
  res.writeHead(200, {'Content-Type': 'application/json'});
  res.end(JSON.stringify(body));
};

// Ends the request with no HTTP response at all.
const dropConnection = (req: http.IncomingMessage) => {
  req.socket.destroy();
};

// The reason phrase carries the attempt number, so a test can tell which
// request produced a rejection.
const respondStatus = (
  res: http.ServerResponse,
  status: number,
  attempt: number
) => {
  res.writeHead(status, `Attempt ${attempt}`, {'Content-Type': 'text/plain'});
  res.end('failure');
};

const hrNowMs = () => Number(process.hrtime.bigint()) / 1e6;

describe('ApiManager getConfig retry tests', function () {
  this.timeout(10000);

  let server: http.Server;
  let requestUrls: string[];
  let requestTimes: number[];

  /**
   * Starts the local config endpoint. `responder` receives the 1-based
   * attempt number of each request.
   */
  const startServer = (responder: Responder): Promise<void> => {
    requestUrls = [];
    requestTimes = [];
    return new Promise((resolve, reject) => {
      server = http.createServer((req, res) => {
        requestTimes.push(hrNowMs());
        requestUrls.push(req.url);
        responder(requestUrls.length, req, res);
      });
      server.once('error', reject);
      server.listen(port, () => resolve());
    });
  };

  afterEach(function (done) {
    if (!server) return done();
    server.closeAllConnections();
    server.close(() => done());
  });

  it('retries a request that got no response, waiting 100 ms then 300 ms', async function () {
    await startServer((attempt, req, res) => {
      if (attempt < 3) return dropConnection(req);
      respondJson(res, CONFIG_BODY);
    });
    const logger = makeSpyLogger();
    const apiManager = new am(makeConfig(), {loggerManager: logger});

    const result = await apiManager.getConfig();

    expect(result).to.deep.equal(CONFIG_BODY);
    expect(requestUrls).to.have.lengthOf(3);
    const gap1 = requestTimes[1] - requestTimes[0];
    const gap2 = requestTimes[2] - requestTimes[1];
    expect(gap1).to.be.at.least(RETRY_WAIT_1_MS - TIMER_SLACK_MS);
    expect(gap1).to.be.below(RETRY_WAIT_1_MS + GAP_TOLERANCE_MS);
    expect(gap2).to.be.at.least(RETRY_WAIT_2_MS - TIMER_SLACK_MS);
    expect(gap2).to.be.below(RETRY_WAIT_2_MS + GAP_TOLERANCE_MS);

    const warnCalls = logger.calls.filter((call) => call.method === 'warn');
    expect(warnCalls).to.have.lengthOf(2);
    expect(logger.calls.filter((call) => call.method === 'error')).to.have.lengthOf(0);
    // A warn call never carries the request URL.
    const warnText = JSON.stringify(warnCalls);
    expect(warnText).to.not.include(`${host}:${port}`);
    expect(warnText).to.not.include(`/config/${SDK_KEY}`);
  });

  it('rejects with the last rejection after 3 attempts when every request answers 503', async function () {
    await startServer((attempt, req, res) => respondStatus(res, 503, attempt));
    const apiManager = new am(makeConfig(), {loggerManager: makeSpyLogger()});

    let rejection: any;
    try {
      await apiManager.getConfig();
    } catch (err) {
      rejection = err;
    }

    expect(rejection, 'getConfig should reject').to.not.equal(undefined);
    expect(requestUrls).to.have.lengthOf(3);
    expect(rejection.status).to.equal(503);
    // The rejection of the third request, not the first.
    expect(rejection.message).to.equal('Attempt 3');
  });

  it('does not retry a 404', async function () {
    await startServer((attempt, req, res) => respondStatus(res, 404, attempt));
    const apiManager = new am(makeConfig(), {loggerManager: makeSpyLogger()});

    let rejection: any;
    try {
      await apiManager.getConfig();
    } catch (err) {
      rejection = err;
    }

    expect(rejection, 'getConfig should reject').to.not.equal(undefined);
    expect(rejection.status).to.equal(404);
    expect(requestUrls).to.have.lengthOf(1);
  });

  it('does not retry a 200 whose body is not valid JSON', async function () {
    await startServer((attempt, req, res) => {
      res.writeHead(200, {'Content-Type': 'application/json'});
      res.end('not json');
    });
    const apiManager = new am(makeConfig(), {loggerManager: makeSpyLogger()});

    let rejection: any;
    try {
      await apiManager.getConfig();
    } catch (err) {
      rejection = err;
    }

    expect(rejection, 'getConfig should reject').to.not.equal(undefined);
    expect(requestUrls).to.have.lengthOf(1);
  });

  it('does not retry getConfigByExperience on a 503', async function () {
    await startServer((attempt, req, res) => respondStatus(res, 503, attempt));
    const apiManager = new am(makeConfig(), {loggerManager: makeSpyLogger()});
    // The experience cache is process-wide, so use an id no other test uses.
    const experienceId = `retry-exp-${Date.now()}`;

    let rejection: any;
    try {
      await apiManager.getConfigByExperience(experienceId);
    } catch (err) {
      rejection = err;
    }

    expect(rejection, 'getConfigByExperience should reject').to.not.equal(
      undefined
    );
    expect(rejection.status).to.equal(503);
    expect(requestUrls).to.have.lengthOf(1);
    expect(requestUrls[0]).to.include(`exp=${experienceId}`);
  });

  it('never logs the debug token while retrying', async function () {
    await startServer((attempt, req, res) => {
      if (attempt < 3) return dropConnection(req);
      respondJson(res, CONFIG_BODY);
    });
    const logger = makeSpyLogger();
    const apiManager = new am(makeConfig({debugToken: DEBUG_TOKEN}), {
      loggerManager: logger
    });

    const result = await apiManager.getConfig();

    expect(result).to.deep.equal(CONFIG_BODY);
    expect(requestUrls).to.have.lengthOf(3);
    // Control: every request really carried the token, so the absence below
    // is not because the token was never in play.
    for (const url of requestUrls) {
      expect(url).to.include(
        `debug_token=${encodeURIComponent(DEBUG_TOKEN)}`
      );
    }
    // Control: the retries happened and were logged.
    expect(
      logger.calls.filter((call) => call.method === 'warn')
    ).to.have.lengthOf(2);

    for (const call of logger.calls) {
      for (const arg of call.args) {
        const text =
          typeof arg === 'string' ? arg : JSON.stringify(arg, errorReplacer);
        expect(text).to.not.include(DEBUG_TOKEN);
        expect(text).to.not.include(encodeURIComponent(DEBUG_TOKEN));
      }
    }
  });

  it('retries a rejection with a string status and no network marker', async function () {
    // Stubbed: real fetch only sets a string status together with the marker.
    const logger = makeSpyLogger();
    const apiManager = new am(makeConfig(), {loggerManager: logger});
    let attempts = 0;
    apiManager.request = async () => {
      attempts++;
      if (attempts < 2) {
        throw Object.assign(new Error('read ECONNRESET'), {
          status: 'ECONNRESET'
        });
      }
      return {data: CONFIG_BODY} as any;
    };

    const result = await apiManager.getConfig();

    expect(result).to.deep.equal(CONFIG_BODY);
    expect(attempts).to.equal(2);
    expect(
      logger.calls.filter((call) => call.method === 'warn')
    ).to.have.lengthOf(1);
  });
});

/**
 * JSON.stringify drops the own non-enumerable fields of an Error, so spell
 * them out to keep a leaked message or stack visible to the assertion.
 */
function errorReplacer(_key: string, value: unknown): unknown {
  if (value instanceof Error) {
    return {name: value.name, message: value.message, stack: value.stack};
  }
  return value;
}
