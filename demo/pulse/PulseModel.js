// the stand-in server of the pulse experiment: it keeps its own cursor
let visits = 0;
export function nextVisit() { visits += 1; return visits; }
