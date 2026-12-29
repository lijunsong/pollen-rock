import { readFileSync } from 'node:fs';
import { describe, expect, test } from 'vitest';

/** What web/CLAUDE.md says of space, edges and surfaces, for what is easily broken by one more number. */

const css = readFileSync(new URL('styles.css', import.meta.url), 'utf8').replace(/\/\*[^]*?\*\//g, '');
const declarations = [...css.matchAll(/([\w-]+):\s*([^;{}]+)[;}]/g)].map(([, property = '', value = '']) => ({ property, value }));

/** Those of a property that are not allowed, as in the file. */
function wrong(property: RegExp, isAllowed: (value: string) => boolean): string[] {
  return declarations
    .filter((one) => property.test(one.property) && !isAllowed(one.value.replace('!important', '').trim()))
    .map((one) => `${one.property}: ${one.value}`);
}

const SPACES = [4, 8, 12, 16, 24, 40, 64];

describe('the style sheet', () => {
  test('is read', () => {
    expect(declarations).toContainEqual({ property: 'min-height', value: 'var(--grouped)' });
  });

  test('has few distances', () => {
    // Besides those: a share of the window, so that the last line can be in its middle, and what a check box takes
    const areSpaces = (value: string) =>
      [...value.matchAll(/([\d.]+)([a-z%]+)/g)].every(([, size, unit]) => (unit === 'px' ? SPACES.includes(Number(size)) : /^(40vh|1rem)$/.test(`${String(size)}${String(unit)}`)));
    expect(wrong(/^(padding|margin|(row-|column-)?gap)/, areSpaces)).toEqual([]);
  });

  test('has one height for each kind of control, and one tint for what the mouse is on', () => {
    expect(wrong(/^(min-)?height$/, (value) => !/^(28|32|40|44)px$/.test(value))).toEqual([]);
    expect(wrong(/^background$/, (value) => !value.includes('var(--ink) ') || !value.includes('transparent'))).toEqual([]);
  });

  test('has three sizes of corners, besides what is round', () => {
    const isCorner = (value: string) => value.split(' ').every((one) => /^(0|50%|99px|inherit|var\(--round(-small|-large)?\))$/.test(one));
    expect(wrong(/^border-radius$/, isCorner)).toEqual([]);
  });

  test('has a line between things, and an edge around what one can type in or choose from', () => {
    expect(wrong(/^border(-(top|right|bottom|left))?$/, (value) => /^(0|1px solid (transparent|var\(--(line|edge|ink)\)))$/.test(value))).toEqual([]);
  });

  test('has a shadow for each height', () => {
    expect(wrong(/^box-shadow$/, (value) => /^var\(--(lying|floating|window)\)$/.test(value))).toEqual([]);
  });

  test('has few sizes of text, which follow that of the browser', () => {
    const isSize = (value: string) => /^(inherit|-apple-system-body|var\(--(title|heading|writing|regular|small)\).*)$/.test(value);
    expect(wrong(/^font(-size)?$/, isSize)).toEqual([]);
    expect(wrong(/^--(title|heading|writing|regular|small)$/, (value) => /^[\d.]+rem$/.test(value))).toEqual([]);
  });

  test('has the same space between all lines', () => {
    expect(wrong(/^line-height$/, (value) => /var\(--leading\)|^inherit$/.test(value))).toEqual([]);
    expect(wrong(/^font$/, (value) => !value.includes('/') || value.includes('/var(--leading)'))).toEqual([]);
  });

  test('has two weights', () => {
    expect(wrong(/^font-weight$/, (value) => /^(400|600|inherit)$/.test(value))).toEqual([]);
  });
});
