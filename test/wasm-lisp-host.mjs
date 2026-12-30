// Host side of the `nlw-import' functions of test/wasm-lisp-host.el.
export default ({ string }) => ({
  'host-add': (a, b) => a + b,
  'host-width': (s) => BigInt([...string(s)].length),
  'host-note': () => {},
});
