import { useEffect, useLayoutEffect, useRef, type RefObject } from 'react';

/** As --settle and --glide in the style sheet. */
const SETTLE = { duration: 220, easing: 'cubic-bezier(.2, .8, .2, 1)' };
const GLIDE = { duration: 320, easing: 'cubic-bezier(.3, .7, .2, 1)' };

/** Some people get sick of movement, and say so in the settings of their system. */
const stillness = matchMedia('(prefers-reduced-motion: reduce)');

/** Every movement that is not in the style sheet is made by this or `bringInSight`, which respect the wish for none. */
export function move(element: Element, frames: Keyframe[], options: KeyframeAnimationOptions = SETTLE): void {
  if (!stillness.matches) element.animate(frames, options);
}

/** Scrolls to an element, so that one sees the way there. */
export function bringInSight(element: Element, block: ScrollLogicalPosition, isSmooth = true): void {
  element.scrollIntoView({ block, behavior: isSmooth && !stillness.matches ? 'smooth' : 'instant' });
}

interface Place {
  readonly x: number;
  readonly y: number;
  readonly width: number;
}

/**
 * When something is added to a list, removed or opened, the other parts glide to
 * their new places. They are laid out there at once; only the drawing lags behind.
 * It watches the elements, and not the state, because parts of a tree are drawn
 * by themselves.
 */
export function useGlide(list: RefObject<HTMLElement | null>, parts: string): void {
  useEffect(() => {
    const element = list.current;
    if (!element) return;
    // Without scrolling, and without what is still moving
    const measure = () => new Map([...element.querySelectorAll<HTMLElement>(parts)].map((part): [HTMLElement, Place] =>
      [part, { x: part.offsetLeft, y: part.offsetTop, width: part.offsetWidth }]));
    let places = measure();
    const settle = () => {
      const before = places;
      places = measure();
      if (before.size === 0) return; // a list that was filled is not news
      const origin = element.getBoundingClientRect().top - element.offsetTop - element.scrollTop;
      const isInSight = ({ y }: Place) => origin + y > -MARGIN && origin + y < innerHeight;
      // All is read before anything is changed, or each part would be laid out again
      const moves = [...places].flatMap(([part, now]): { part: HTMLElement; frames: Keyframe[] }[] => {
        const old = before.get(part);
        if (!old) return isInSight(now) ? [{ part, frames: [{ opacity: 0 }, { opacity: 1 }] }] : [];
        if (old.x === now.x && old.y === now.y) return [];
        if (old.width !== now.width || !(isInSight(old) || isInSight(now))) return []; // it grew where it was
        const lag = lagOf(part);
        const x = old.x - now.x + lag.x;
        // After a long folder is closed, what was far below it would come too late to be seen
        const y = Math.min(innerHeight, old.y - now.y + lag.y);
        return [{ part, frames: [{ translate: `${String(x)}px ${String(y)}px` }, { translate: '0px 0px' }] }];
      });
      for (const { part, frames } of moves) move(part, frames);
    };
    const observer = new MutationObserver(settle);
    observer.observe(element, { childList: true, subtree: true });
    // Another width moves things too, but that is no change to the list
    const resized = new ResizeObserver(() => { places = measure(); });
    resized.observe(element);
    return () => {
      observer.disconnect();
      resized.disconnect();
    };
  }, [list, parts]);
}

/** More than the height of a part, which is in sight if its end is. */
const MARGIN = 50;

/** How far something that still moves is from its place, so that a second change does not make it jump. */
function lagOf(element: HTMLElement): { x: number; y: number } {
  const [x = 0, y = 0] = getComputedStyle(element).translate.split(' ').map((length) => Number.parseFloat(length) || 0);
  return { x, y };
}

/** The style sheet has the same, for those in an element with the class "marked". */
const CHOSEN = ':scope > :is([aria-pressed="true"], [aria-selected="true"], [data-current="true"])';

/** Of the choices in a "marked" element, the marker behind the chosen one slides there from the last. */
export function useMarker(choices: RefObject<HTMLElement | null>): void {
  useEffect(() => {
    const element = choices.current;
    if (!element) return;
    const find = () => element.querySelector<HTMLElement>(CHOSEN);
    const extentOf = ({ offsetLeft: left, offsetWidth: width }: HTMLElement) => ({ left, right: left + width });
    let last = find();
    let place = last && extentOf(last);
    const observer = new MutationObserver(() => {
      const next = find();
      const from = place;
      const to = next && extentOf(next);
      const isOther = next !== last;
      last = next;
      place = to;
      if (!isOther || !next || !from || !to) return;
      const inset = `0px ${String(to.right - from.right)}px 0px ${String(from.left - to.left)}px`;
      move(next, [{ inset }, { inset: '0px' }], { ...SETTLE, pseudoElement: '::before' });
    });
    observer.observe(element, {
      childList: true, subtree: true, attributes: true, attributeFilter: ['aria-pressed', 'aria-selected', 'data-current'],
    });
    return () => { observer.disconnect(); };
  }, [choices]);
}

/**
 * Lets an element glide to its new place when `key` changes, so that the eye can
 * follow the text. It is laid out once, at the end place: animating its width would
 * lay out the whole document again for each frame.
 */
export function useSlide(ref: RefObject<HTMLElement | null>, key: string): void {
  const last = useRef<number | null>(null);
  useEffect(() => {
    const remember = () => { last.current = ref.current && middleOf(ref.current); };
    window.addEventListener('resize', remember);
    return () => { window.removeEventListener('resize', remember); };
  }, [ref]);
  useLayoutEffect(() => {
    const element = ref.current;
    const now = element && middleOf(element);
    if (element && now !== null && last.current !== null) {
      move(element, [{ transform: `translateX(${String(last.current - now)}px)` }, { transform: 'none' }], GLIDE);
    }
    last.current = now;
  }, [ref, key]);
}

function middleOf(element: HTMLElement): number {
  return element.offsetLeft + element.offsetWidth / 2;
}
