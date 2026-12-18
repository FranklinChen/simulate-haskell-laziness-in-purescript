// Foreign implementation for Observe.purs.

// writeStdout :: String -> Effect Unit
//
// PureScript represents an `Effect` as a function of no arguments that does the
// work when called. That is why this returns a function instead of writing
// immediately.
export const writeStdout = (text) => () => {
  process.stdout.write(text);
};
