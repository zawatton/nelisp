// The C library calls the wasm Lisp subset needs: printf of a double with
// exact digits, strtod, fmod and an exact rounded quotient.  A double is
// passed as its 64 bits.
const view = new DataView(new ArrayBuffer(8));
export const toDouble = (bits) => {
  view.setBigUint64(0, BigInt.asUintN(64, bits));
  return view.getFloat64(0);
};
export const toBits = (x) => {
  view.setFloat64(0, x);
  return view.getBigInt64(0);
};

// BITS or a plain integer as [negative, numerator, denominator].
function rational(value, isInteger) {
  if (isInteger) return [value < 0n, value < 0n ? -value : value, 1n];
  const u = BigInt.asUintN(64, value);
  const exponent = Number((u >> 52n) & 0x7ffn);
  const fraction = u & 0xfffffffffffffn;
  const mantissa = exponent === 0 ? fraction : fraction | (1n << 52n);
  const scale = (exponent === 0 ? 1 : exponent) - 1075;
  return [u >> 63n === 1n, scale >= 0 ? mantissa << BigInt(scale) : mantissa,
          scale >= 0 ? 1n : 1n << BigInt(-scale)];
}

const roundHalfEven = (a, b) => {
  const q = a / b;
  const twice = 2n * (a - q * b);
  return twice > b || (twice === b && (q & 1n) === 1n) ? q + 1n : q;
};

// Digits of num/den with `precision' digits after the point.
function fixed(num, den, precision, alt) {
  const s = roundHalfEven(num * 10n ** BigInt(precision), den)
    .toString().padStart(precision + 1, '0');
  if (precision === 0) return alt ? `${s}.` : s;
  return `${s.slice(0, -precision)}.${s.slice(-precision)}`;
}

// The decimal exponent of num/den rounded to precision + 1 digits.
function scientificDigits(num, den, precision) {
  if (num === 0n) return ['0'.repeat(precision + 1), 0];
  let x = num.toString().length - den.toString().length;
  const atLeast = (e) => (e >= 0 ? num >= den * 10n ** BigInt(e)
    : num * 10n ** BigInt(-e) >= den);
  while (!atLeast(x)) x -= 1;
  while (atLeast(x + 1)) x += 1;
  const shift = precision - x;
  let q = shift >= 0 ? roundHalfEven(num * 10n ** BigInt(shift), den)
    : roundHalfEven(num, den * 10n ** BigInt(-shift));
  if (q >= 10n ** BigInt(precision + 1)) {
    q /= 10n;
    x += 1;
  }
  return [q.toString(), x];
}

const mantissaText = (digits, alt) => (digits.length === 1 && !alt ? digits
  : `${digits[0]}.${digits.slice(1)}`);
const exponentText = (x) => `e${x < 0 ? '-' : '+'}${String(Math.abs(x)).padStart(2, '0')}`;

function conversion(num, den, kind, precision, alt) {
  if (kind === 'f') return fixed(num, den, precision, alt);
  if (kind === 'e') {
    const [digits, x] = scientificDigits(num, den, precision);
    return mantissaText(digits, alt) + exponentText(x);
  }
  const p = precision === 0 ? 1 : precision;
  const [digits, x] = scientificDigits(num, den, p - 1);
  const scientific = x < -4 || x >= p;
  let text = scientific ? mantissaText(digits, alt)
    : fixed(num, den, p - 1 - x, alt);
  if (!alt && text.includes('.')) text = text.replace(/\.?0+$/, '');
  return scientific ? text + exponentText(x) : text;
}

// CONV is 0 for Lisp's printed form, else the printf conversion.  FLAGS:
// 1 `#', 2 `+', 4 space, 8 VALUE is an integer and not double bits.
export function formatFloat(value, conv, precision, flags) {
  const isInteger = (flags & 8) !== 0;
  const x = isInteger ? Number(value) : toDouble(value);
  const [negative, num, den] = rational(value, isInteger);
  const sign = negative ? '-' : (flags & 2) ? '+' : (flags & 4) ? ' ' : '';
  if (conv === 0) {
    if (Number.isNaN(x)) {
      const payload = BigInt.asUintN(64, value) & 0x7ffffffffffffn;
      return `${negative ? '-' : ''}${payload}.0e+NaN`;
    }
    if (!Number.isFinite(x)) return `${negative ? '-' : ''}1.0e+INF`;
    // gnulib's dtoastr: the first precision from DBL_DIG that reads back.
    const start = x !== 0 && Math.abs(x) < 2.2250738585072014e-308 ? 1 : 15;
    let text = '';
    for (let p = start; p <= 17; p += 1) {
      text = conversion(num, den, 'g', p, false);
      if (Number(text) === Math.abs(x)) break;
    }
    if (/^\d*$/.test(text)) text += '.0';
    return (negative ? '-' : '') + text;
  }
  const kind = String.fromCharCode(conv);
  if (!isInteger && !Number.isFinite(x)) return sign + (Number.isNaN(x) ? 'nan' : 'inf');
  return sign + conversion(num, den, kind, precision < 0 ? 6 : precision, (flags & 1) !== 0);
}

// TEXT is a number in Lisp's float syntax.
export function parseFloatText(text) {
  const special = /^([+-]?)([0-9.]*)e\+(INF|NaN)$/i.exec(text);
  if (!special) return toBits(Number(text));
  const sign = special[1] === '-' ? 1n << 63n : 0n;
  if (special[3] === 'INF') return BigInt.asIntN(64, sign | (0x7ffn << 52n));
  const payload = BigInt(special[2].split('.')[0] || '0') & 0x7ffffffffffffn;
  return BigInt.asIntN(64, sign | (0x7ff8n << 48n) | payload);
}

// x86's default NaN is negative; a NaN operand passes through.
export function fmod(a, b) {
  const x = toDouble(a);
  const y = toDouble(b);
  let r = x % y;
  if (Number.isNaN(r)) {
    if (Number.isNaN(x)) return a;
    if (Number.isNaN(y)) return b;
    return BigInt.asIntN(64, 0xfff8n << 48n);
  }
  if (y < 0 ? r > 0 : r < 0) r += y;
  return toBits(r);
}

// A/B rounded by MODE (0 truncate, 1 floor, 2 ceiling, 3 to even), exactly,
// as a decimal string; null when there is no integer result.
export function quotient(a, aIsInteger, b, bIsInteger, mode) {
  const x = aIsInteger ? Number(a) : toDouble(a);
  const y = bIsInteger ? Number(b) : toDouble(b);
  if (!Number.isFinite(x)) return null;
  if (!Number.isFinite(y)) return Number.isNaN(y) ? null : 0n;
  const [an, num, den] = rational(a, aIsInteger);
  const [bn, num2, den2] = rational(b, bIsInteger);
  const n = num * den2;
  const d = den * num2;
  const negative = an !== bn;
  let q = n / d;
  const r = n - q * d;
  if (r !== 0n) {
    const up = mode === 3 ? 2n * r > d || (2n * r === d && (q & 1n) === 1n)
      : mode === (negative ? 1 : 2);
    if (up) q += 1n;
  }
  return negative ? -q : q;
}
