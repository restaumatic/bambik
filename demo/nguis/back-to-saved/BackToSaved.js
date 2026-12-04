let saved = 2;
export function savedSize() { return saved; }
export const saveSize = n => () => { saved = n; };
