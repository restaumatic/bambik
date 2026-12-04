let arrived = 1200;
export const arrive = n => () => { arrived += n; return arrived; };
