import type { Value } from '../protocol/messages';

const LINE_WIDTH = 60;

/** Formats a value the way Racket code would write it, on several lines if long. */
export function formatValue(value: Value, indent = 0): string {
  const flat = formatFlat(value);
  if (value.kind !== 'list' || flat.length + indent <= LINE_WIDTH) return flat;
  const inner = indent + 1;
  const items = value.items.map((item) => formatValue(item, inner));
  if (value.truncated) items.push('…');
  return `(${items.join('\n' + ' '.repeat(inner))})`;
}

function formatFlat(value: Value): string {
  switch (value.kind) {
    case 'string':
      return JSON.stringify(value.text) + (value.truncated ? '…' : '');
    case 'number':
      return String(value.value);
    case 'boolean':
      return value.value ? '#t' : '#f';
    case 'symbol':
      return value.text;
    case 'void':
      return '#<void>';
    case 'list':
      return `(${[...value.items.map(formatFlat), ...(value.truncated ? ['…'] : [])].join(' ')})`;
    case 'opaque':
      return value.printed;
    default:
      return value satisfies never;
  }
}

/** The HTML an X-expression stands for, or null if the value is not one. */
export function toHtml(value: Value): string | null {
  switch (value.kind) {
    case 'string':
      return escapeText(value.text) + (value.truncated ? '…' : '');
    case 'symbol':
      return `&${value.text};`;
    case 'number':
      return Number.isInteger(value.value) && value.value > 0 ? `&#${String(value.value)};` : null;
    case 'list':
      return elementToHtml(value.items, value.truncated);
    default:
      return null;
  }
}

const VOID_ELEMENTS = new Set([
  'area', 'base', 'br', 'col', 'embed', 'hr', 'img', 'input', 'link', 'meta', 'source', 'track', 'wbr',
]);

function elementToHtml(items: readonly Value[], truncated: boolean): string | null {
  const [tag, second, ...rest] = items;
  if (tag?.kind !== 'symbol') return null;
  const attributes = second && attributesToHtml(second);
  const children = attributes == null ? items.slice(1) : rest;
  const parts = children.map(toHtml);
  if (parts.includes(null)) return null;
  const start = `<${tag.text}${attributes ?? ''}>`;
  if (VOID_ELEMENTS.has(tag.text) && children.length === 0) return start;
  return `${start}${parts.join('')}${truncated ? '…' : ''}</${tag.text}>`;
}

/** '((href "x") (class "y")), or null if the value is something else. */
function attributesToHtml(value: Value): string | null {
  if (value.kind !== 'list') return null;
  let html = '';
  for (const item of value.items) {
    if (item.kind !== 'list') return null;
    const [name, text, ...rest] = item.items;
    if (name?.kind !== 'symbol' || text?.kind !== 'string' || rest.length > 0) return null;
    html += ` ${name.text}="${escapeText(text.text).replaceAll('"', '&quot;')}"`;
  }
  return html;
}

function escapeText(text: string): string {
  return text.replaceAll('&', '&amp;').replaceAll('<', '&lt;').replaceAll('>', '&gt;');
}
