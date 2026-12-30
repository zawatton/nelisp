// SPDX-License-Identifier: GPL-3.0-or-later
// Run the wasm runtime in Node like the native binary:
//   node --disable-wasm-trap-handler nelisp-node.mjs MODULE.wasm [ARG...]
// (the flag is needed where virtual memory is limited).
// The program sees this machine's files read-only; what it writes stays in
// memory, except the files that NELISP_WASM_SAVE names (colon separated)
// and those below the directory NELISP_WASM_SAVE_UNDER, which are copied to
// the disk at exit.  Its own name is MODULE without .wasm, so that MODULE.cold and the
// other companions of a native binary are found beside it.
import fs from 'node:fs';
import path from 'node:path';
import { Worker, isMainThread, workerData } from 'node:worker_threads';
import { fileURLToPath } from 'node:url';
import { createHost, run } from './nelisp-host.mjs';

// The machine stack must hold as deep a recursion as Lisp allows.
const STACK_MB = Number(process.env.NELISP_WASM_STACK_MB || 256);

export const disk = {
  stat(p) {
    let st;
    try { st = fs.lstatSync(p, { bigint: true }); } catch { return null; }
    return { mode: Number(st.mode), size: Number(st.size), mtime: st.mtimeNs, uid: Number(st.uid), gid: Number(st.gid) };
  },
  list(p) { try { return fs.readdirSync(p); } catch { return []; } },
  // A view of the buffer, not a second copy of it.
  read(p) { const b = fs.readFileSync(p); return new Uint8Array(b.buffer, b.byteOffset, b.byteLength); },
  readInto(p, into, position) {
    const fd = fs.openSync(p, 'r');
    try { return fs.readSync(fd, into, 0, into.length, position); } finally { fs.closeSync(fd); }
  },
  readlink(p) { return fs.readlinkSync(p); },
};

export function nodeOptions(file, args) {
  const program = file.replace(/\.wasm$/, '');
  const input = Buffer.alloc(65536);
  const mounts = {};
  for (const name of fs.readdirSync('/')) {
    // A dangling link below / (seen in containers) is not mounted.
    if (!['dev', 'proc', 'sys', 'tmp'].includes(name) && fs.statSync('/' + name, { throwIfNoEntry: false })?.isDirectory()) mounts['/' + name] = disk;
  }
  return {
    args: [program, ...args],
    env: process.env,
    mounts,
    files: {},
    cwd: process.cwd(),
    write(fd, bytes) {
      for (let at = 0; at < bytes.length;) {
        try { at += fs.writeSync(fd, bytes, at); } catch (e) { if (e.code !== 'EAGAIN') throw e; }
      }
    },
    read(max) {
      for (;;) {
        try { return input.subarray(0, fs.readSync(0, input, 0, Math.min(max, input.length))); } catch (e) {
          if (e.code === 'EOF') return new Uint8Array(0);
          if (e.code !== 'EAGAIN') throw e;
        }
      }
    },
    missing(n) { process.stderr.write(`undefined runtime function ${n}\n`); },
    trace: process.env.NELISP_WASM_TRACE
      ? (nr, args, r) => process.stderr.write(`sys ${nr}(${args.join(', ')}) = ${r}\n`) : undefined,
  };
}

const self = fileURLToPath(import.meta.url);
if (isMainThread && process.argv[1] && path.resolve(process.argv[1]) === self) {
  const [file, ...args] = process.argv.slice(2);
  if (!file) {
    process.stderr.write('usage: nelisp-node.mjs MODULE.wasm [ARG...]\n');
    process.exit(2);
  }
  const worker = new Worker(self, {
    workerData: { file: path.resolve(file), args },
    resourceLimits: { stackSizeMb: STACK_MB, maxOldGenerationSizeMb: 4096 },
  });
  worker.on('error', (e) => { process.stderr.write(`${e.stack || e}\n`); process.exitCode = 134; });
  worker.on('exit', (code) => { if (code) process.exitCode = code; });
} else if (!isMainThread && workerData?.file) {
  const module = new WebAssembly.Module(fs.readFileSync(workerData.file));
  const save = (host) => {
    const under = process.env.NELISP_WASM_SAVE_UNDER;
    const names = (process.env.NELISP_WASM_SAVE || '').split(':').filter(Boolean);
    if (under) names.push(...host.written(path.resolve(under)));
    for (const p of names) {
      try { fs.mkdirSync(path.dirname(p), { recursive: true }); fs.writeFileSync(p, host.get(path.resolve(p))); } catch (e) { process.stderr.write(`${p}: not saved (${e.message})\n`); }
    }
  };
  process.exit(await run(module, nodeOptions(workerData.file, workerData.args), save));
}
export { createHost };
