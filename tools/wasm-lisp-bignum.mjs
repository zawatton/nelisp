// Integers beyond the fixnum range, for modules built by
// lisp/nelisp-wasm-lisp.el.  A bignum in wasm memory is
// [u64 9][u64 n][u64 sign][n u32 limbs, least significant first].
// An operand is the tagged word of a fixnum, a float or a bignum.
//
// A result comes back as a word: the tagged fixnum; 0 for GNU's
// `overflow-error'; or (n << 2) | 2 for a bignum of n limbs, which the
// module then allocates and has `store' fill in.

import { quotient } from './wasm-lisp-float.mjs';

const TYPE_FLOAT = 6n;
const TYPE_BIGNUM = 9n;
// GNU's `integer-width'.
const WIDTH = 65536;
const LIMIT = 1n << 61n;

export function bignumImports(memory) {
  const view = () => new DataView(memory().buffer);
  let pending = null;
  let text = '';

  const bits = (x) => {
    const b = new ArrayBuffer(8);
    new DataView(b).setFloat64(0, x);
    return new DataView(b).getBigUint64(0);
  };
  const float = (u) => {
    const b = new ArrayBuffer(8);
    new DataView(b).setBigUint64(0, u);
    return new DataView(b).getFloat64(0);
  };

  // A BigInt for an integer, a Number for a float.
  function read(word) {
    const w = BigInt.asIntN(64, word);
    if ((w & 3n) === 1n) return w >> 2n;
    const a = Number(w);
    const data = view();
    if (data.getBigUint64(a, true) === TYPE_FLOAT) return float(data.getBigUint64(a + 8, true));
    const n = Number(data.getBigUint64(a + 8, true));
    let value = 0n;
    for (let i = n - 1; i >= 0; i -= 1) {
      value = (value << 32n) | BigInt(data.getUint32(a + 24 + 4 * i, true));
    }
    return data.getBigUint64(a + 16, true) === 0n ? value : -value;
  }

  const width = (v) => (v < 0n ? -v : v).toString(2).length;

  function result(v) {
    if (v === null) return 0n;
    if (v >= -LIMIT && v < LIMIT) return (v << 2n) | 1n;
    if (width(v) > WIDTH) return 0n;
    const limbs = [];
    let magnitude = v < 0n ? -v : v;
    while (magnitude !== 0n) {
      limbs.push(Number(magnitude & 0xffffffffn));
      magnitude >>= 32n;
    }
    pending = { negative: v < 0n, limbs };
    return (BigInt(limbs.length) << 2n) | 2n;
  }

  function shift(value, count) {
    if (value === 0n) return 0n;
    if (count > 0n) {
      if (count + BigInt(width(value)) > BigInt(WIDTH)) return null;
      return value << count;
    }
    if (-count > BigInt(WIDTH)) return value < 0n ? -1n : 0n;
    return value >> -count;
  }

  const operations = [
    (a, b) => a + b,
    (a, b) => a - b,
    (a, b) => a * b,
    (a, b) => a / b,
    (a, b) => a % b,
    // `mod' takes the divisor's sign.
    (a, b) => {
      const r = a % b;
      return r !== 0n && (r < 0n) !== (b < 0n) ? r + b : r;
    },
    (a, b) => a & b,
    (a, b) => a | b,
    (a, b) => a ^ b,
    shift,
  ];

  // -1, 0 or 1; 2 when unordered.  Exact between integers and floats.
  function compare(x, y) {
    if (typeof x === 'bigint' && typeof y === 'bigint') return x < y ? -1 : x > y ? 1 : 0;
    if (Number.isNaN(x) || Number.isNaN(y)) return 2;
    // JavaScript compares a BigInt with a Number mathematically.
    return x < y ? -1 : x > y ? 1 : 0;
  }

  return {
    nlw_big_op: (op, a, b) => result(operations[Number(op)](read(a), read(b))),
    nlw_big_from_i64: (n) => result(BigInt.asIntN(64, n)),
    nlw_big_store: (address) => {
      const a = Number(address);
      const data = view();
      data.setBigUint64(a, TYPE_BIGNUM, true);
      data.setBigUint64(a + 8, BigInt(pending.limbs.length), true);
      data.setBigUint64(a + 16, pending.negative ? 1n : 0n, true);
      pending.limbs.forEach((limb, i) => data.setUint32(a + 24 + 4 * i, limb, true));
      return address;
    },
    nlw_big_compare: (a, b) => BigInt(compare(read(a), read(b))),
    nlw_big_double: (a) => bits(Number(read(a))),
    nlw_float_quotient: (a, b, mode) => {
      const x = read(a);
      const y = read(b);
      const integer = (v) => typeof v === 'bigint';
      return result(quotient(integer(x) ? x : bits(x), integer(x),
        integer(y) ? y : bits(y), integer(y), Number(mode)));
    },
    nlw_big_text: (a) => {
      text = read(a).toString();
      return BigInt(text.length);
    },
    nlw_big_text_store: (string) => {
      const a = Number(string) + 16;
      const data = view();
      for (let i = 0; i < text.length; i += 1) data.setUint32(a + 4 * i, text.charCodeAt(i), true);
      return string;
    },
  };
}
