import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

/**
 * Runs once before the tests that start the server. Without this, Racket would
 * compile changed files in memory again for every process, which is slow enough
 * to reach the tests' time limits.
 */
export default function compileServer(): void {
  execFileSync('raco', ['make', 'main.rkt'], {
    cwd: fileURLToPath(new URL('../../pollen-rock', import.meta.url)),
    stdio: 'inherit',
  });
}
