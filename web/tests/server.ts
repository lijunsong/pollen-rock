import { spawn, type ChildProcess } from 'node:child_process';
import { cp, mkdtemp, realpath, rm } from 'node:fs/promises';
import { createServer } from 'node:net';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

const main = fileURLToPath(new URL('../../pollen-rock/main.rkt', import.meta.url));
const site = fileURLToPath(new URL('../fixtures/site', import.meta.url));

export interface TestServer {
  readonly url: string;
  readonly port: number;
  /** A copy of fixtures/site that the test may change. */
  readonly root: string;
  readonly process: ChildProcess;
  stop(): Promise<void>;
}

/** Runs the real server on a fresh copy of the fixture project. */
export async function startServer(): Promise<TestServer> {
  const root = await realpath(await mkdtemp(join(tmpdir(), 'pollen-rock-test-')));
  await cp(site, root, { recursive: true });
  const port = await freePort();
  const child = spawn(
    'racket',
    [main, '--start-dir', root, '-p', String(port), '--build-seconds', '4', '--build-megabytes', '300'],
    { stdio: ['ignore', 'ignore', 'pipe'] },
  );
  let log = '';
  child.stderr.on('data', (data: Buffer) => (log += data.toString()));
  const exited = new Promise<void>((resolve) => child.once('exit', () => { resolve(); }));

  const url = `http://127.0.0.1:${String(port)}`;
  for (let attempt = 0; ; attempt++) {
    const response = await fetch(`${url}/editor/`).catch(() => null);
    if (response) break;
    if (child.exitCode !== null || attempt > 100) {
      child.kill('SIGKILL');
      throw new Error(`The server did not start:\n${log}`);
    }
    await new Promise((resolve) => setTimeout(resolve, 100));
  }
  return {
    url,
    port,
    root,
    process: child,
    async stop() {
      child.kill();
      await exited;
      await rm(root, { recursive: true, force: true });
    },
  };
}

function freePort(): Promise<number> {
  return new Promise((resolve, reject) => {
    const probe = createServer();
    probe.once('error', reject);
    probe.listen(0, '127.0.0.1', () => {
      const address = probe.address();
      const port = typeof address === 'object' && address ? address.port : 0;
      probe.close(() => { resolve(port); });
    });
  });
}
