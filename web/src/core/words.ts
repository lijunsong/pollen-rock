/** "1 use", "2 uses", "1,200 uses" */
export function count(n: number, one: string): string {
  return n === 1 ? `1 ${one}` : `${n.toLocaleString()} ${one}s`;
}
