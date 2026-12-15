import {LogManagerInterface} from '@convertcom/js-sdk-logger';

export type LoggedCall = {method: string; args: any[]};

/**
 * A fake LogManager recording every call made to it, so tests can assert
 * on what was (or wasn't) logged without depending on sinon.
 */
export function makeSpyLogger(): LogManagerInterface & {calls: LoggedCall[]} {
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
