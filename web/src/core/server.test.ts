import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { ActivityLog } from './activity';
import { FakeApi } from './fakeApi';
import { ServerControl } from './server';

let api: FakeApi;
let control: ServerControl;
beforeEach(async () => {
  vi.useFakeTimers();
  api = new FakeApi();
  control = new ServerControl(api, new ActivityLog());
  await control.check();
});
afterEach(() => vi.useRealTimers());

const log = () => control.activity.state.get().map(({ text }) => text);

it('waits for the new server, not the one that is leaving', async () => {
  const restarted = control.restart();
  api.startedAt = 1; // still the old one
  await vi.advanceTimersByTimeAsync(1000);
  expect(control.state.get().status).toBe('restarting');
  api.startedAt = 2;
  await vi.advanceTimersByTimeAsync(1000);
  expect(await restarted).toBe(true);
  expect(control.state.get()).toMatchObject({ status: 'running', startedAt: 2 });
  expect(log()[0]).toBe('Server restarted');
});

it('says so if the server does not come back', async () => {
  const restarted = control.restart();
  vi.spyOn(api, 'status').mockRejectedValue(new TypeError('fetch failed'));
  await vi.advanceTimersByTimeAsync(40_000);
  expect(await restarted).toBe(false);
  expect(control.state.get().status).toBe('stopped');
});

it('collects the pages with problems', async () => {
  api.rendered = async function* () {
    await Promise.resolve();
    yield { seq: 1, type: 'total', pages: 2 };
    yield { seq: 2, type: 'rendered', path: 'a.html.pm', error: null };
    yield { seq: 3, type: 'rendered', path: 'b.html.pm', error: 'boom' };
    yield { seq: 4, type: 'done' };
  };
  await control.render();
  expect(control.state.get().rendering).toEqual({
    status: 'done', done: 2, total: 2, problems: [{ path: 'b.html.pm', message: 'boom' }],
  });
  expect(log()[0]).toBe('Rendered 2 pages, 1 with problems');
});
