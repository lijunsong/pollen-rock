import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { ActivityLog } from './activity';
import { FakeApi } from './fakeApi';
import { ServerControl } from './server';
import { ProjectSync } from './sync';

let api: FakeApi;
let control: ServerControl;
let project: ProjectSync;
let page: AbortController;
beforeEach(async () => {
  vi.useFakeTimers();
  api = new FakeApi();
  control = new ServerControl(api, new ActivityLog());
  project = new ProjectSync(api);
  page = new AbortController();
  const follow = () => { control.follow(project.state.get(), project.isConnected.get()); };
  project.state.subscribe(follow);
  project.isConnected.subscribe(follow);
  void project.run(page.signal);
  await vi.advanceTimersByTimeAsync(0);
});
afterEach(() => {
  page.abort();
  vi.useRealTimers();
});

const log = () => control.activity.state.get().map(({ text }) => text);

it('waits for the new server, not the one that is leaving', async () => {
  vi.spyOn(api, 'restart').mockResolvedValue();
  const restarted = control.restart();
  api.changed(); // still the old one
  await vi.advanceTimersByTimeAsync(1000);
  expect(control.state.get().status).toBe('restarting');
  api.startedAt = 2;
  api.changed();
  await vi.advanceTimersByTimeAsync(1000);
  expect(await restarted).toBe(true);
  expect(control.state.get()).toMatchObject({ status: 'running', startedAt: 2 });
  expect(log()[0]).toBe('Server restarted');
});

it('says so if the server does not come back', async () => {
  vi.spyOn(api, 'restart').mockResolvedValue();
  const restarted = control.restart();
  await vi.advanceTimersByTimeAsync(40_000);
  expect(await restarted).toBe(false);
  expect(control.state.get().status).toBe('stopped');
});

it('tells how rendering went, and what is wrong with pages', async () => {
  await control.render();
  await vi.advanceTimersByTimeAsync(0);
  expect(control.state.get().rendering).toEqual({ status: 'running', done: 0, total: 2 });
  api.rendering = { status: 'done', done: 2, total: 2 };
  api.problems = { 'b.html.pm': 'boom' };
  api.changed();
  await vi.advanceTimersByTimeAsync(0);
  expect(control.state.get().problems).toEqual(new Map([['b.html.pm', 'boom']]));
  expect(log()[0]).toBe('Rendered 2 pages, 1 with problems');
});

it('says when the server is gone, and runs again when it is back', async () => {
  api.failure = { at: 'request', error: new Error('gone') };
  api.changed();
  await vi.advanceTimersByTimeAsync(1000);
  expect(control.state.get().status).toBe('stopped');
  expect(log()[0]).toBe('Lost the connection to the server');
  api.failure = null;
  await vi.advanceTimersByTimeAsync(5000);
  expect(control.state.get().status).toBe('running');
});
