import { fileUrl } from './api';
import { parentOf } from './paths';

/** The element that the server puts an example in. */
export const EXAMPLE = '[data-pollen-rock-example]';

/** A page that was not loaded from its own address, so that its links still work. */
export function withBase(html: string, path: string): string {
  const directory = fileUrl(parentOf(path));
  return addToHead(html, `<base href="${directory === '/' ? '/' : `${directory}/`}">`);
}

/**
 * The page with only the example visible. Everything else stays in the document,
 * so that the page's own styles apply to the example just as they would in place.
 */
export function onlyExample(html: string): string {
  const style = `
    ${EXAMPLE}{display:block;padding:12px 16px}
    body :not(:has(${EXAMPLE}), ${EXAMPLE}, ${EXAMPLE} *){display:none!important}
    html,:has(${EXAMPLE}){margin:0!important;padding:0!important;border:0!important;box-shadow:none!important;
      width:auto!important;max-width:none!important;min-height:0!important;height:auto!important;
      float:none!important;position:static!important;overflow:visible!important}`;
  return addToHead(html, `<style>${style}</style>`, 'end');
}

function addToHead(html: string, addition: string, place: 'start' | 'end' = 'start'): string {
  const end = place === 'end' ? /<\/head\s*>/i.exec(html) : null;
  if (end) return html.slice(0, end.index) + addition + html.slice(end.index);
  // Without a head, still after the doctype, which must come first
  const start = /<head(?:\s[^>]*)?>/i.exec(html) ?? /<html(?:\s[^>]*)?>/i.exec(html) ?? /<!doctype[^>]*>/i.exec(html);
  const at = start ? start.index + start[0].length : 0;
  return html.slice(0, at) + addition + html.slice(at);
}
