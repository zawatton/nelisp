// Run a module built by lisp/nelisp-wasm-lisp.el and print each test form's
// value as `prin1' would.
// usage: node wasm-lisp-driver.mjs FILE.wasm COUNT [HOST.mjs]
// HOST.mjs exports a function taking {string} and returning the program's
// `nlw-import' functions, over BigInts.
import fs from 'node:fs';
import { pathToFileURL } from 'node:url';
import { resolve } from 'node:path';

const [, , path, countText, hostPath] = process.argv;
const bytes = fs.readFileSync(path);
if (!WebAssembly.validate(bytes)) {
  console.error('invalid module');
  process.exit(1);
}

class Declined extends Error {}
let memory;
const env = {
  nlw_decline: (code) => { throw new Declined(`declined ${code}`); },
  // `string' is declared below; it only runs after instantiation.
  nlw_write: (address, stream) => {
    (stream === 0n ? process.stdout : process.stderr).write(string(Number(address)));
    if (stream !== 0n) process.stderr.write('\n');
    return 0n;
  },
};
if (hostPath) {
  const host = await import(pathToFileURL(resolve(hostPath)).href);
  const functions = host.default({ string: (a) => string(Number(a)) });
  for (const [name, f] of Object.entries(functions)) {
    env[name] = (...args) => f(...args) ?? 0n;
  }
}

const { instance } = await WebAssembly.instantiate(bytes, { env });
memory = instance.exports.memory;

const u64 = (a) => new DataView(memory.buffer).getBigUint64(a, true);
const u32 = (a) => new DataView(memory.buffer).getUint32(a, true);
const NIL = 4096n;

function string(a) {
  const n = Number(u64(a + 8));
  let s = '';
  for (let i = 0; i < n; i += 1) s += String.fromCodePoint(u32(a + 16 + 4 * i));
  return s;
}

function symbolText(name) {
  if (name === '') return '##';
  let out = name.replace(/[\s"'`,()\[\];#\\]/g, '\\$&');
  if (/^[+-]?(\d+\.?\d*|\.\d+)$/.test(name) || name === '.') out = `\\${out}`;
  if (out.startsWith('?')) out = `\\${out}`;
  return out;
}

function print(w) {
  if ((w & 3n) === 1n) return String(BigInt.asIntN(64, w) >> 2n);
  const a = Number(w);
  const type = u64(a);
  if (type === 1n) return symbolText(string(Number(u64(a + 8))));
  if (type === 3n) return `"${string(a).replace(/[\\"]/g, '\\$&')}"`;
  if (type === 4n) {
    const n = Number(u64(a + 8));
    const items = [];
    for (let i = 0; i < n; i += 1) items.push(print(u64(a + 16 + 8 * i)));
    return `[${items.join(' ')}]`;
  }
  if (type === 2n) {
    const head = u64(a + 8);
    const rest = u64(a + 16);
    if ((head & 3n) !== 1n && u64(Number(head)) === 1n && rest !== NIL
        && (rest & 3n) !== 1n && u64(Number(rest)) === 2n
        && u64(Number(rest) + 16) === NIL) {
      const prefix = { quote: "'", function: "#'" }[string(Number(u64(Number(head) + 8)))];
      if (prefix) return prefix + print(u64(Number(rest) + 8));
    }
    const items = [];
    let tail = w;
    while ((tail & 3n) !== 1n && tail !== NIL && u64(Number(tail)) === 2n) {
      items.push(print(u64(Number(tail) + 8)));
      tail = u64(Number(tail) + 16);
    }
    if (tail !== NIL) items.push('.', print(tail));
    return `(${items.join(' ')})`;
  }
  return '#<wasm-object>';
}

for (let k = 0; k < Number(countText); k += 1) {
  try {
    const result = BigInt.asUintN(64, instance.exports['nlw-run'](BigInt(k)));
    if (u64(Number(result) + 8) !== 0n) process.stdout.write(`${print(u64(Number(result) + 16))}\n`);
  } catch (e) {
    process.stdout.write(`${e instanceof Declined ? e.message : `trap: ${e.message}`}\n`);
  }
}
