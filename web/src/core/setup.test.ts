import { expect, it } from 'vitest';
import { DEFAULT_SETUP, setupIn } from './setup';

const setup = (body: string) => setupIn(`#lang racket/base\n(require pollen/setup)\n(module setup racket/base\n  (provide (all-defined-out))\n${body})`);

it('reads the settings of a project without running it', () => {
  expect(setup("(define command-char #\\@)\n(define poly-targets '(html ltx pdf))")).toEqual({ commandChar: '@', polyTargets: ['html', 'ltx', 'pdf'] });
  expect(setup("(define poly-targets (list 'html 'txt))").polyTargets).toEqual(['html', 'txt']);
  expect(setup('(define poly-targets (quote (txt)))').polyTargets).toEqual(['txt']);
});

it('uses what Pollen does for everything else', () => {
  expect(setup('')).toEqual(DEFAULT_SETUP);
  expect(setup("; (define command-char #\\@)\n#;(define poly-targets '(pdf))")).toEqual(DEFAULT_SETUP);
  expect(setup('(define poly-targets (targets-for "x"))')).toEqual(DEFAULT_SETUP); // only running it would tell
  expect(setupIn("(define poly-targets '(pdf))")).toEqual(DEFAULT_SETUP); // not in the submodule
  expect(setupIn('(module setup')).toEqual(DEFAULT_SETUP);
});
