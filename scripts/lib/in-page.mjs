// How a script that drives a browser hands the page something to run.

/** `fn(...args)` as an expression for the page. A function among `args` is sent as its source. */
export const inPage = (fn, ...args) =>
  `(${fn})(${args.map((a) => (typeof a === 'function' ? String(a) : JSON.stringify(a))).join(', ')})`;
