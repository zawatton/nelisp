// SPDX-License-Identifier: GPL-3.0-or-later
// Run the runtime in a worker.  Reading standard input blocks on a shared
// buffer that the page fills, so the program keeps its state between lines.
import { createHost, run } from './nelisp-host.mjs';

onmessage = async ({ data: { shared } }) => {
  const control = new Int32Array(shared, 0, 2); // [bytes ready, -]
  const data = new Uint8Array(shared, 8);
  let taken = 0;
  const read = (max) => {
    while (Atomics.load(control, 0) === 0) Atomics.wait(control, 0, 0);
    const length = Atomics.load(control, 0);
    const some = data.slice(taken, Math.min(length, taken + max));
    taken += some.length;
    if (taken >= length) {
      taken = 0;
      Atomics.store(control, 0, 0);
      Atomics.notify(control, 0);
    }
    return some;
  };
  const decoder = new TextDecoder();
  const bytes = async (name) => {
    const r = await fetch(name);
    if (!r.ok) throw new Error(`${name}: ${r.status} (build it first: make wasm-runtime wasm-runtime-dump)`);
    return new Uint8Array(await r.arrayBuffer());
  };
  try {
    const [module, image, program] = await Promise.all(
      [bytes('nelisp.wasm'), bytes('nemacs-runtime.dump'), bytes('repl.el')]);
    const options = {
      args: ['nelisp', '--cold-load-from', '/demo/nemacs-runtime.dump', '--eval',
        '(progn (nemacs-runtime-dump-reinit) (load "/demo/repl.el" nil t t))'],
      // Without HOME the runtime would look for a password database.
      env: { NELISP_HOME: '/nelisp', HOME: '/demo', LANG: 'C.UTF-8' },
      files: { '/demo/nemacs-runtime.dump': image, '/demo/repl.el': program,
        '/nelisp/lisp/.keep': '', '/nelisp/packages/.keep': '' },
      write: (fd, out) => postMessage({ fd, text: decoder.decode(out, { stream: true }) }),
      read,
    };
    const code = await run(await WebAssembly.compile(module), options);
    postMessage({ done: `the runtime exited with status ${code}` });
  } catch (error) {
    postMessage({ done: String(error.stack || error) });
  }
};
