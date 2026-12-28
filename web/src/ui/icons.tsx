import type { ReactNode } from 'react';

/**
 * Drawn alike: 1.5 wide lines, 22 high. A browser window always means the page, and
 * lines of text the source, so that "Side by side" is a picture of what it does.
 */
const ICONS = {
  folder: [22, 'M2.5 6c0-1.100.9-2 2-2h4l2 2.500h7c1.100 0 2 .9 2 2V16c0 1.100-.9 2-2 2h-13c-1.100 0-2-.9-2-2Z'],
  folderOpen: [22, 'M2.500 16.500V6c0-1.100.9-2 2-2h4l2 2.500h6c1.100 0 2 .9 2 2V10M2.500 16.500 5 10.700c.2-.4.6-.7 1.100-.7h13.400c.7 0 1.200.7.9 1.400l-2.500 5.800c-.2.5-.6.8-1.200.8H4c-.8 0-1.500-.7-1.500-1.500Z'],
  newDocument: [22, 'M12 19H6a1.500 1.500 0 0 1-1.500-1.500v-13A1.500 1.500 0 0 1 6 3h6.500L17 7.500V11M12.500 3v4.500H17M17 14v6M14 17h6'],
  find: [22, 'M9.500 4a5.500 5.500 0 1 0 0 11 5.500 5.500 0 0 0 0-11ZM13.500 13.500 18 18'],
  tags: [18, 'M9 3 14.500 11 9 19 3.500 11Z'],
  settings: [22, 'M11 8.200a2.800 2.800 0 1 0 0 5.600 2.800 2.800 0 0 0 0-5.600ZM9.600 2.800h2.800l.5 2.300 1.700.7 2-1.300 2 2-1.300 2 .7 1.700 2.200.4v2.800l-2.200.5-.7 1.700 1.300 2-2 2-2-1.300-1.700.7-.5 2.200H9.600l-.5-2.200-1.700-.7-2 1.300-2-2 1.300-2-.7-1.700-2.200-.5v-2.800l2.200-.4.7-1.700-1.300-2 2-2 2 1.300 1.700-.7Z'],
  focus: [22, 'M3.500 5.500h.01M7.300 5.500h.01M11 5.500h.01M14.700 5.500h.01M18.500 5.500h.01M3.500 11h15M3.500 16.500h.01M7.300 16.500h.01M11 16.500h.01M14.700 16.500h.01M18.500 16.500h.01'],
  maximize: [22, 'M3.500 8V5A1.500 1.500 0 0 1 5 3.500h3M14 3.500h3A1.500 1.500 0 0 1 18.500 5v3M18.500 14v3a1.500 1.500 0 0 1-1.500 1.500h-3M8 18.500H5A1.500 1.500 0 0 1 3.500 17v-3'],
  both: [28, 'M1.500 5H9M1.500 9H9M1.500 13H9M1.500 17H6M15 3h9.500a2 2 0 0 1 2 2v12a2 2 0 0 1-2 2H15a2 2 0 0 1-2-2V5a2 2 0 0 1 2-2ZM13 7.500h13.500'],
  page: [24, 'M4 3h16a2 2 0 0 1 2 2v12a2 2 0 0 1-2 2H4a2 2 0 0 1-2-2V5a2 2 0 0 1 2-2ZM2 7.500h20M5 5.250h.01M7.500 5.250h.01'],
  close: [14, 'M3.500 7.500l7 7M10.500 7.500l-7 7'],
  actions: [18, 'M4.500 11h.01M9 11h.01M13.500 11h.01'],
  more: [12, 'M3 9.500l3 3 3-3'],
  fit: [22, 'M7 7 3 11l4 4M15 7l4 4-4 4M3.500 11h15'],
  phone: [22, 'M8 3h6a1.500 1.500 0 0 1 1.500 1.500v13A1.500 1.500 0 0 1 14 19H8a1.500 1.500 0 0 1-1.500-1.500v-13A1.500 1.500 0 0 1 8 3ZM10.300 16.300h1.400'],
  tablet: [22, 'M5.500 3h11A1.500 1.500 0 0 1 18 4.500v13a1.500 1.500 0 0 1-1.500 1.500h-11A1.500 1.500 0 0 1 4 17.500v-13A1.500 1.500 0 0 1 5.500 3ZM10 16.300h2'],
  desktop: [22, 'M4 4h14a1.500 1.500 0 0 1 1.500 1.500v7A1.500 1.500 0 0 1 18 14H4a1.500 1.500 0 0 1-1.500-1.500v-7A1.500 1.500 0 0 1 4 4ZM7.500 18h7M11 14v4'],
  again: [22, 'M17.500 11a6.500 6.500 0 1 1-2-4.700M17.800 3.500v3.300h-3.300'],
  check: [18, 'M3.500 11.500l4 4 7-9'],
  open: [22, 'M12.500 4.500h5v5M17.500 4.500l-7.500 7.500M8.500 5.500H6A1.500 1.500 0 0 0 4.500 7v9A1.500 1.500 0 0 0 6 17.500h9a1.500 1.500 0 0 0 1.500-1.500v-2.500'],
} as const satisfies Record<string, readonly [width: number, path: string]>;

export type IconName = keyof typeof ICONS;

export function Icon({ name }: { name: IconName }): ReactNode {
  const [width, path] = ICONS[name];
  return (
    <svg className={`icon icon-${name}`} viewBox={`0 0 ${String(width)} 22`} width={width} height="22" aria-hidden="true">
      <path d={path} pathLength="1" />
    </svg>
  );
}

/** Its hole is Pollen's lozenge. */
const NIB = 'M64 3C62 23 50 44 40 60C35 68 35.5 74 39 80C44 91 46 96 46 112H82C82 96 84 91 89 80C92.5 74 93 68 88 60C78 44 66 23 64 3ZM63.25 20L62.5 60.8L56 71L64 83.5L72 71L65.5 60.8L64.75 20Z';

/** As the picture of a project, in the size of an icon. */
export function Nib() {
  return (
    <svg className="nib" viewBox="35 3 58 109" width="18" height="22" aria-hidden="true">
      <path fillRule="evenodd" d={NIB} />
    </svg>
  );
}

/** The nib of a pen, as in the old editor. It closes the circle it draws. */
export function Logo() {
  return (
    <svg className="logo" viewBox="0 0 128 128" width="112" height="112" aria-hidden="true">
      <path className="ring" pathLength="1" d="M74.4 4.9A60 60 0 1 1 53.6 4.9" />
      <path className="pen" fillRule="evenodd" d={NIB} />
    </svg>
  );
}
