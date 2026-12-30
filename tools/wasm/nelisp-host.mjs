// SPDX-License-Identifier: GPL-3.0-or-later
// The host of the wasm runtime (Doc 192 section 9).  The module imports one
// function, env.syscall(nr, a0..a5), with Linux x86-64 numbers, structures
// and negative error codes.  This file serves the calls a Lisp evaluator
// needs: memory, a console, clocks, random bytes and files in memory.
// Everything else answers -ENOSYS, as on a kernel without that call.
//
// It uses nothing that differs between a browser, a worker and Node.  Files
// from elsewhere come in through `files' or a `mount' (see createHost).

const E = { PERM: 1, NOENT: 2, IO: 5, BADF: 9, NOMEM: 12, ACCES: 13, FAULT: 14, EXIST: 17,
  XDEV: 18, NOTDIR: 20, ISDIR: 21, INVAL: 22, NOTTY: 25, ROFS: 30, SPIPE: 29, RANGE: 34,
  NAMETOOLONG: 36, NOSYS: 38, NOTEMPTY: 39, LOOP: 40, AFNOSUPPORT: 97, NODATA: 61 };
const S_DIR = 0o040000, S_CHR = 0o020000, S_REG = 0o100000, S_LNK = 0o120000, S_FMT = 0o170000;
const PAGE = 4096;

export class Exit extends Error {
  constructor(code) { super('exit ' + code); this.code = code; }
}
class Errno extends Error {
  constructor(n) { super('errno ' + n); this.errno = n; }
}
const fail = (n) => { throw new Errno(n); };

// createHost({ args, env, files, mounts, cwd, write, read, now, random })
//   args    the command line, args[0] being the program's name
//   env     object of environment variables
//   files   object: absolute path -> string or Uint8Array
//   mounts  object: absolute directory -> { stat, list, read, readlink }, asked
//           on first use; what Lisp writes there stays in memory.  With
//           `readInto(path, bytes, position)' large files are read straight
//           into the program's memory and never kept here
//   transient  paths of `files' only needed to start: their bytes are dropped
//           when the program first reads the console
//   write   (fd, Uint8Array) for the console, fd 1 or 2
//   read    (max) -> Uint8Array for standard input, empty at its end
//   now     () -> milliseconds since 1970; monotonic () -> milliseconds
//   random  (Uint8Array) fills it
//   missing (number) an undefined function of the module was called
export function createHost(options = {}) {
  const encoder = new TextEncoder(), decoder = new TextDecoder('utf-8', { fatal: true });
  const now = options.now || (() => Date.now());
  const monotonic = options.monotonic
    || (() => (globalThis.performance ? performance.now() : Date.now()));
  const random = options.random || ((b) => {
    for (let i = 0; i < b.length; i += 65536) crypto.getRandomValues(b.subarray(i, i + 65536));
  });
  const write = options.write || (() => {});
  const read = options.read || (() => new Uint8Array(0));
  let memory = null, u8 = null, dv = null;
  const refresh = () => { u8 = new Uint8Array(memory.buffer); dv = new DataView(memory.buffer); };
  const view = () => { if (u8.byteLength !== memory.buffer.byteLength || u8.byteLength === 0) refresh(); return u8; };
  const u64 = (p, v) => dv.setBigUint64(p, BigInt.asUintN(64, BigInt(v)), true);
  const u32 = (p, v) => dv.setUint32(p, v >>> 0, true);

  // ---- files ----------------------------------------------------------
  let inodes = 1;
  const time = () => BigInt(Math.floor(now() * 1000)) * 1000n;
  const node = (mode, more) => ({ ino: inodes++, mode, mtime: time(), nlink: 1, uid: 0, gid: 0, ...more });
  const directory = (parent, mode = 0o755) => {
    const d = node(S_DIR | mode, { names: new Map() });
    d.parent = parent || d;
    return d;
  };
  const root = directory(null);
  const bytesOf = (v) => (typeof v === 'string' ? encoder.encode(v) : v);

  // A directory under a mount fills in its entries on demand.
  const child = (dir, name) => {
    if (dir.names.has(name)) return dir.names.get(name);
    if (!dir.mount) return null;
    const path = dir.path + '/' + name, st = dir.mount.stat(path);
    let found = null;
    if (st) {
      const extra = { mtime: st.mtime ?? time(), uid: st.uid ?? 0, gid: st.gid ?? 0 };
      if ((st.mode & S_FMT) === S_DIR) {
        found = Object.assign(directory(dir), extra, { mode: st.mode, mount: dir.mount, path });
      } else if ((st.mode & S_FMT) === S_LNK) {
        found = node(st.mode, { ...extra, target: dir.mount.readlink(path) });
      } else {
        found = node(st.mode, { ...extra, data: null, size: st.size, load: () => dir.mount.read(path) });
        // Large files of a mount that can, are read where they are wanted.
        if (st.size > 1 << 22 && dir.mount.readInto) found.into = (b, at) => dir.mount.readInto(path, b, at);
      }
    }
    dir.names.set(name, found);
    return found;
  };
  const listing = (dir) => {
    if (dir.mount && !dir.listed) {
      dir.listed = true;
      for (const name of dir.mount.list(dir.path)) child(dir, name);
    }
    return [...dir.names].filter(([, n]) => n).sort((a, b) => (a[0] < b[0] ? -1 : 1));
  };
  // Return { dir, name, node }; the final component may be missing.
  const walk = (path, follow = true, base = null, depth = 0) => {
    if (depth > 40) fail(E.LOOP);
    if (path === '') fail(E.NOENT);
    let dir = path[0] === '/' ? root : base || cwd;
    const parts = path.split('/').filter((p) => p !== '' && p !== '.');
    if (!parts.length) return { dir, name: '.', node: dir };
    for (let i = 0; i < parts.length; i++) {
      const name = parts[i], last = i === parts.length - 1;
      if (!dir.names) fail(E.NOTDIR);
      if (name.length > 255) fail(E.NAMETOOLONG);
      let next = name === '..' ? dir.parent : child(dir, name);
      const trailing = path.endsWith('/');
      if (next && next.target !== undefined && (!last || follow || trailing)) {
        const w = walk(next.target, true, dir, depth + 1);
        if (last) {
          // "link-to-file/" names a directory, which the target is not.
          if (trailing && w.node && !w.node.names) fail(E.NOTDIR);
          return w;
        }
        next = w.node;
      }
      if (last) {
        if (next && trailing && !next.names) fail(E.NOTDIR);
        return { dir, name, node: next };
      }
      if (!next) fail(E.NOENT);
      dir = next;
    }
    return null;
  };
  const need = (path, follow, base) => walk(path, follow, base).node || fail(E.NOENT);
  const mkdirs = (path) => {
    let dir = root;
    for (const name of path.split('/').filter(Boolean)) {
      let next = child(dir, name);
      if (!next) { next = directory(dir); dir.names.set(name, next); }
      dir = next;
    }
    return dir;
  };
  const load = (n) => {
    if (n.data === null) { n.data = n.load(); n.size = n.data.length; }
    return n;
  };
  const resize = (n, size) => {
    load(n);
    if (size > n.data.length || n.shared) {
      const grown = new Uint8Array(Math.max(size, n.shared ? 0 : n.data.length * 2, 64));
      grown.set(n.data.subarray(0, Math.min(n.size, size)));
      n.data = grown; n.shared = false;
    } else if (size > n.size) n.data.fill(0, n.size, size);
    n.size = size;
  };
  const put = (path, contents, mode = 0o644) => {
    const slash = path.lastIndexOf('/');
    const data = bytesOf(contents);
    mkdirs(path.slice(0, slash)).names.set(path.slice(slash + 1),
      node(S_REG | mode, { data, size: data.length, shared: true }));
  };
  mkdirs('/tmp').mode = S_DIR | 0o1777;
  mkdirs('/proc/self');
  for (const name of ['null', 'zero', 'random', 'urandom', 'tty']) {
    mkdirs('/dev').names.set(name, node(S_CHR | 0o666, { device: name }));
  }
  for (const [path, contents] of Object.entries(options.files || {})) put(path, contents);
  const transient = (options.transient || []).map((path) => {
    delete options.files[path];
    return need(path, true);
  });
  for (const [path, mount] of Object.entries(options.mounts || {})) {
    Object.assign(mkdirs(path), { mount, path: path.replace(/\/$/, '') });
  }
  let cwd = mkdirs(options.cwd || '/');
  let umask = 0o022;
  const pathOf = (dir) => {
    const parts = [];
    for (; dir !== root; dir = dir.parent) {
      parts.unshift([...dir.parent.names].find(([, n]) => n === dir)?.[0] ?? '(deleted)');
    }
    return '/' + parts.join('/');
  };

  // ---- descriptors ------------------------------------------------------
  const terminal = (fd) => ({ console: fd, flags: fd ? 1 : 0, node: node(S_CHR | 0o620, {}) });
  const fds = [terminal(0), terminal(1), terminal(2)];
  const fileOf = (fd) => fds[fd] || fail(E.BADF);
  const place = (file, from = 0) => {
    let fd = from;
    while (fds[fd]) fd++;
    fds[fd] = file;
    return fd;
  };
  const open = (path, flags, mode, base) => {
    const create = flags & 0o100, exclusive = flags & 0o200, truncate = flags & 0o1000;
    let { dir, name, node: n } = walk(path, !(create && exclusive) && !(flags & 0o400000), base);
    const writing = flags & 3;
    if (n && create && exclusive) fail(E.EXIST);
    if (n && n.target !== undefined && !(flags & 0o10000000)) fail(E.LOOP);
    if (n && n.names && (writing || create)) fail(E.ISDIR);
    if (n && !n.names && (flags & 0o200000)) fail(E.NOTDIR);
    if (!n) {
      if (!create) fail(E.NOENT);
      if (path.endsWith('/')) fail(E.ISDIR);
      n = node(S_REG | (mode & 0o777 & ~umask), { data: new Uint8Array(0), size: 0, written: true });
      dir.names.set(name, n);
      dir.mtime = n.mtime;
    } else if (truncate && writing && !n.device) {
      n.data = new Uint8Array(0); n.size = 0; n.shared = false; n.mtime = time();
    }
    return place({ node: n, position: 0, flags });
  };
  const copy = (n, p, from, count) => {
    if (n.data === null && n.into) {
      for (let done = 0; done < count;) {
        const got = n.into(view().subarray(p + done, p + count), from + done);
        if (!got) fail(E.IO);
        done += got;
      }
    } else view().set(load(n).data.subarray(from, from + count), p);
  };
  const readFile = (file, p, count, at) => {
    const m = view();
    if (file.console !== undefined) {
      for (const n of transient.splice(0)) { n.data = new Uint8Array(0); n.size = 0; }
      const got = read(count).subarray(0, count);
      m.set(got, p);
      return got.length;
    }
    const n = file.node;
    if (n.names) fail(E.ISDIR);
    if ((file.flags & 3) === 1) fail(E.BADF);
    if (n.device) {
      if (n.device === 'null' || n.device === 'tty') return 0;
      if (n.device === 'zero') m.fill(0, p, p + count);
      else random(m.subarray(p, p + count));
      return count;
    }
    const from = at ?? file.position;
    const some = Math.max(0, Math.min(count, n.size - from));
    copy(n, p, from, some);
    if (at === undefined) file.position += some;
    return some;
  };
  const writeFile = (file, p, count, at) => {
    const m = view();
    if (file.console !== undefined) { write(file.console, m.slice(p, p + count)); return count; }
    const n = file.node;
    if (!(file.flags & 3)) fail(E.BADF);
    if (n.device) return count;
    load(n);
    const from = file.flags & 0o2000 ? n.size : at ?? file.position;
    if (from + count > n.size || n.shared) resize(n, Math.max(n.size, from + count));
    n.written = true;
    n.data.set(m.subarray(p, p + count), from);
    n.mtime = time();
    if (at === undefined) file.position = from + count;
    return count;
  };

  // ---- structures -------------------------------------------------------
  const cstring = (p) => {
    const m = view();
    let end = p;
    while (m[end]) end++;
    const bytes = m.slice(p, end);
    try { return decoder.decode(bytes); } catch { return String.fromCharCode(...bytes); }
  };
  const seconds = (ns) => ns / 1000000000n, rest = (ns) => ns % 1000000000n;
  const sizeOf = (n) => (n.names ? 4096 : n.target !== undefined ? encoder.encode(n.target).length : n.size ?? 0);
  const stat = (n, p) => {
    view().fill(0, p, p + 144);
    u64(p, 1); u64(p + 8, n.ino); u64(p + 16, n.names ? 2 : n.nlink);
    u32(p + 24, n.mode); u32(p + 28, n.uid); u32(p + 32, n.gid);
    u64(p + 48, sizeOf(n)); u64(p + 56, 4096); u64(p + 64, Math.ceil(sizeOf(n) / 512));
    for (const at of [72, 88, 104]) { u64(p + at, seconds(n.mtime)); u64(p + at + 8, rest(n.mtime)); }
    return 0;
  };
  const statx = (n, p) => {
    view().fill(0, p, p + 256);
    u32(p, 0x7ff); u32(p + 4, 4096); u32(p + 16, n.names ? 2 : n.nlink);
    u32(p + 20, n.uid); u32(p + 24, n.gid);
    dv.setUint16(p + 28, n.mode, true);
    u64(p + 32, n.ino); u64(p + 40, sizeOf(n)); u64(p + 48, Math.ceil(sizeOf(n) / 512));
    for (const at of [64, 80, 96, 112]) { u64(p + at, seconds(n.mtime)); u32(p + at + 8, Number(rest(n.mtime))); }
    u32(p + 140, 1);
    return 0;
  };
  const TYPES = new Map([[S_DIR, 4], [S_CHR, 2], [S_REG, 8], [S_LNK, 10]]);
  const getdents = (file, p, count) => {
    if (!file.node.names) fail(E.NOTDIR);
    if (!file.entries) {
      file.entries = [['.', file.node], ['..', file.node.parent], ...listing(file.node)];
      file.position = 0;
    }
    let at = p;
    view();
    while (file.position < file.entries.length) {
      const [name, n] = file.entries[file.position];
      const bytes = encoder.encode(name), length = (19 + bytes.length + 1 + 7) & ~7;
      if (at + length > p + count) {
        if (at === p) fail(E.INVAL);
        break;
      }
      file.position++;
      u8.fill(0, at, at + length);
      u64(at, n.ino); u64(at + 8, file.position);
      dv.setUint16(at + 16, length, true);
      u8[at + 18] = TYPES.get(n.mode & S_FMT) || 0;
      u8.set(bytes, at + 19);
      at += length;
    }
    return at - p;
  };

  // ---- memory -----------------------------------------------------------
  // Mappings come from the end of the memory, or from what munmap gave back.
  let top = 0;
  const holes = [];
  // Store zeros only where something else is: reading a page that was never
  // written takes no real memory, writing zeros over it does.
  const zero = (start, length) => {
    view();
    for (let at = start, end = start + length; at < end; at += 65536) {
      const size = Math.min(65536, end - at);
      const words = new Int32Array(u8.buffer, at, size >> 2);
      let i = 0;
      while (i < words.length && words[i] === 0) i++;
      if (i < words.length || size & 3) u8.fill(0, at, at + size);
    }
  };
  const grab = (length) => {
    const size = Math.ceil(length / PAGE) * PAGE;
    if (!size) fail(E.INVAL);
    for (let i = 0; i < holes.length; i++) {
      const h = holes[i];
      if (h.size >= size) {
        const p = h.start;
        h.start += size; h.size -= size;
        if (!h.size) holes.splice(i, 1);
        zero(p, size);
        return p;
      }
    }
    if (!top) top = memory.buffer.byteLength;
    const end = top + size, have = memory.buffer.byteLength;
    if (end > have) {
      if (end > 2 ** 32 - 65536) fail(E.NOMEM);
      try { memory.grow(Math.ceil((end - have) / 65536)); } catch { fail(E.NOMEM); }
      refresh();
    }
    const p = top;
    top = end;
    return p;
  };
  const release = (start, length) => {
    const size = Math.ceil(length / PAGE) * PAGE;
    if (start + size === top) {
      top = start;
      // What is above `top' must read as zeros when it is given out again.
      zero(start, size);
      return 0;
    }
    holes.push({ start, size });
    holes.sort((a, b) => a.start - b.start);
    for (let i = holes.length - 1; i > 0; i--) {
      if (holes[i - 1].start + holes[i - 1].size === holes[i].start) {
        holes[i - 1].size += holes[i].size;
        holes.splice(i, 1);
      }
    }
    return 0;
  };
  const mmap = (address, length, protection, flags, fd, offset) => {
    if (protection & 4) fail(E.ACCES);
    let p;
    if (flags & 0x10) {
      if (address + length > memory.buffer.byteLength) fail(E.NOMEM);
      zero(address, length);
      p = address;
    } else p = grab(length);
    if (!(flags & 0x20)) {
      const n = fileOf(fd).node;
      // A shared mapping writes back into the bytes kept here.
      if (flags & 1) load(n);
      copy(n, p, offset, Math.max(0, Math.min(n.size - offset, length)));
      if (flags & 1) shared.set(p, { n, offset, length });
    }
    return p;
  };
  // A shared file mapping reaches its file when it is unmapped.
  const shared = new Map();
  const flush = (p) => {
    const m = shared.get(p);
    if (!m) return;
    shared.delete(p);
    const count = Math.min(m.length, m.n.size - m.offset);
    if (count <= 0) return;
    if (m.n.shared) resize(m.n, m.n.size);
    m.n.data.set(view().subarray(p, p + count), m.offset);
    m.n.written = true;
    m.n.mtime = time();
  };
  const munmap = (p, length) => { flush(p); return release(p, length); };

  // ---- calls --------------------------------------------------------------
  const AT_CWD = -100;
  const base = (fd) => (fd === AT_CWD ? null : fileOf(fd).node);
  const setTimes = (n, p, scale) => {
    if (p) { view(); n.mtime = dv.getBigInt64(p + 16, true) * 1000000000n + dv.getBigInt64(p + 24, true) * scale; } else n.mtime = time();
    return 0;
  };
  const unlink = (path, dirP) => {
    const { dir, name, node: n } = walk(path, false);
    if (!n) fail(E.NOENT);
    if (dirP) {
      if (!n.names) fail(E.NOTDIR);
      if (listing(n).length) fail(E.NOTEMPTY);
    } else if (n.names) fail(E.ISDIR);
    if (dir.mount) dir.names.set(name, null); else dir.names.delete(name);
    n.nlink--;
    dir.mtime = time();
    return 0;
  };
  const link = (path, n) => {
    const { dir, name, node: old } = walk(path, false);
    if (old) fail(E.EXIST);
    dir.names.set(name, n);
    dir.mtime = time();
    return 0;
  };
  const rename = (from, to) => {
    const a = walk(from, false), b = walk(to, false);
    if (!a.node) fail(E.NOENT);
    if (a.node === b.node) return 0;
    if (b.node) {
      if (b.node.names && !a.node.names) fail(E.ISDIR);
      if (!b.node.names && a.node.names) fail(E.NOTDIR);
      if (b.node.names && listing(b.node).length) fail(E.NOTEMPTY);
    }
    for (let d = b.dir; a.node.names; d = d.parent) {
      if (d === a.node) fail(E.INVAL);
      if (d === d.parent) break;
    }
    if (a.dir.mount) a.dir.names.set(a.name, null); else a.dir.names.delete(a.name);
    b.dir.names.set(b.name, a.node);
    if (a.node.names) a.node.parent = b.dir;
    return 0;
  };
  const clock = (id, p) => {
    view();
    const ns = id === 0 || id === 5 ? time() : BigInt(Math.floor(monotonic() * 1e6));
    u64(p, seconds(ns)); u64(p + 8, rest(ns));
    return 0;
  };
  const calls = {
    0: (fd, p, n) => readFile(fileOf(fd), p, n),
    1: (fd, p, n) => writeFile(fileOf(fd), p, n),
    2: (p, flags, mode) => open(cstring(p), flags, mode),
    3: (fd) => {
      fileOf(fd);
      fds[fd] = undefined;
      return 0;
    },
    4: (p, out) => stat(need(cstring(p), true), out),
    5: (fd, out) => stat(fileOf(fd).node, out),
    6: (p, out) => stat(need(cstring(p), false), out),
    8: (fd, offset, whence) => {
      const f = fileOf(fd);
      if (f.console !== undefined) fail(E.SPIPE);
      const from = [0, f.position, sizeOf(f.node)][whence] + offset;
      if (!(from >= 0)) fail(E.INVAL);
      f.position = from;
      f.entries = null;
      return from;
    },
    9: mmap,
    10: (_p, _n, protection) => (protection & 4 ? fail(E.ACCES) : 0),
    11: munmap,
    16: () => fail(E.NOTTY),
    17: (fd, p, n, at) => readFile(fileOf(fd), p, n, at),
    18: (fd, p, n, at) => writeFile(fileOf(fd), p, n, at),
    21: (p) => { need(cstring(p), true); return 0; },
    28: (p, n, advice) => { if (advice === 4) zero(p, Math.max(0, Math.min(n, view().length - p))); return 0; },
    32: (fd) => place(fileOf(fd)),
    33: (from, to) => { fds[to] = fileOf(from); return to; },
    35: () => 0,
    39: () => 1,
    72: (fd, command, arg) => {
      const f = fileOf(fd);
      if (command === 0 || command === 1030) return place(f, arg);
      if (command === 3) return f.flags;
      return 0;
    },
    73: () => 0,
    74: () => 0,
    75: () => 0,
    76: (p, n) => { resize(need(cstring(p), true), n); return 0; },
    77: (fd, n) => { resize(fileOf(fd).node, n); return 0; },
    79: (p, size) => {
      const bytes = encoder.encode(pathOf(cwd) + '\0');
      if (bytes.length > size) fail(E.RANGE);
      view().set(bytes, p);
      return bytes.length;
    },
    80: (p) => { const n = need(cstring(p), true); if (!n.names) fail(E.NOTDIR); cwd = n; return 0; },
    82: (a, b) => rename(cstring(a), cstring(b)),
    83: (p, mode) => {
      const { dir, name, node: n } = walk(cstring(p).replace(/\/+$/, '') || '/', false);
      if (n) fail(E.EXIST);
      dir.names.set(name, directory(dir, mode & 0o1777 & ~umask));
      return 0;
    },
    84: (p) => unlink(cstring(p).replace(/\/+$/, '') || '/', true),
    86: (a, b) => {
      const n = need(cstring(a), false);
      if (n.names) fail(E.PERM);
      link(cstring(b), n); n.nlink++;
      return 0;
    },
    87: (p) => unlink(cstring(p), false),
    88: (target, p) => link(cstring(p), node(S_LNK | 0o777, { target: cstring(target) })),
    89: (p, out, size) => {
      const n = need(cstring(p), false);
      if (n.target === undefined) fail(E.INVAL);
      const bytes = encoder.encode(n.target).subarray(0, size);
      view().set(bytes, out);
      return bytes.length;
    },
    90: (p, mode) => { const n = need(cstring(p), true); n.mode = (n.mode & S_FMT) | (mode & 0o7777); return 0; },
    91: (fd, mode) => { const n = fileOf(fd).node; n.mode = (n.mode & S_FMT) | (mode & 0o7777); return 0; },
    92: (p) => { need(cstring(p), true); return 0; },
    95: (mask) => { const old = umask; umask = mask & 0o777; return old; },
    96: (p) => { view(); const ns = time(); u64(p, seconds(ns)); u64(p + 8, rest(ns) / 1000n); return 0; },
    102: () => 0, 104: () => 0, 107: () => 0, 108: () => 0, 110: () => 0,
    60: (code) => { throw new Exit(code & 255); },
    231: (code) => { throw new Exit(code & 255); },
    186: () => 1,
    201: (p) => { const s = Math.floor(now() / 1000); if (p) { view(); u64(p, s); } return s; },
    217: (fd, p, n) => getdents(fileOf(fd), p, n),
    228: clock,
    229: (_id, p) => { view(); if (p) { u64(p, 0); u64(p + 8, 1000); } return 0; },
    235: (p, times) => setTimes(need(cstring(p), true), times, 1000n),
    257: (fd, p, flags, mode) => open(cstring(p), flags, mode, base(fd)),
    262: (fd, p, out, flags) => stat(need(cstring(p), !(flags & 0x100), base(fd)), out),
    269: (fd, p) => { need(cstring(p), true, base(fd)); return 0; },
    280: (fd, p, times) => setTimes(p ? need(cstring(p), true, base(fd)) : fileOf(fd).node, times, 1n),
    318: (p, n) => { random(view().subarray(p, p + n)); return n; },
    332: (fd, p, flags, _mask, out) => {
      const path = cstring(p);
      return statx(path === '' ? fileOf(fd).node : need(path, !(flags & 0x100), base(fd)), out);
    },
    439: (fd, p) => { need(cstring(p), true, base(fd)); return 0; },
  };
  const trace = options.trace;
  const number = (b) => Number(b);
  function syscall(nr, a, b, c, d, e, f) {
    nr = Number(nr);
    if (nr < 0) {
      if (options.missing) options.missing(-1 - nr);
      throw new Error('call of undefined runtime function ' + (-1 - nr));
    }
    const call = calls[nr];
    let result = -E.NOSYS;
    if (call) {
      try {
        result = call(number(a), number(b), number(c), number(d), number(e), number(f));
      } catch (error) {
        if (!(error instanceof Errno)) throw error;
        result = -error.errno;
      }
    }
    if (trace) trace(nr, [a, b, c, d, e, f], result);
    return BigInt(result);
  }

  // The kernel's view of a new process: argc, argv, environment, auxv.
  const processBlock = () => {
    const args = options.args || ['nelisp'];
    // The runtime asks this variable whether it can start processes.
    const env = Object.entries({ ...options.env, NELISP_NO_PROCESSES: '1' }).map(([k, v]) => k + '=' + v);
    const strings = [...args, ...env].map((s) => encoder.encode(s + '\0'));
    const words = 1 + args.length + 1 + env.length + 1 + 4;
    const p = grab(words * 8 + strings.reduce((n, s) => n + s.length, 0));
    let at = p + words * 8;
    const pointers = strings.map((s) => { view().set(s, at); at += s.length; return at - s.length; });
    const block = [args.length, ...pointers.slice(0, args.length), 0,
      ...pointers.slice(args.length), 0, 6, PAGE, 0, 0];
    view();
    block.forEach((w, i) => u64(p + 8 * i, w));
    return p;
  };
  return {
    imports: { env: { syscall } },
    attach(m) { memory = m; refresh(); },
    processBlock,
    put,
    get(path) { const n = load(need(path, true)); return n.data.slice(0, n.size); },
    // The paths of the files below the directory `path' that the program wrote.
    written(path) {
      const found = [];
      const visit = (dir, at) => {
        for (const [name, n] of dir.names) {
          if (n?.names) visit(n, at + '/' + name);
          else if (n?.written) found.push(at + '/' + name);
        }
      };
      const n = walk(path, true).node;
      if (n?.names) visit(n, path.replace(/\/$/, ''));
      return found;
    },
    allocate: grab,
    release,
    state: () => ({ top, holes: holes.map((h) => ({ ...h })) }),
    restore(s) { top = s.top; holes.splice(0, holes.length, ...s.holes.map((h) => ({ ...h }))); },
  };
}

// Run the program of MODULE to its exit; return the exit status.
export async function run(module, options, onExit) {
  const host = createHost(options);
  const { exports } = await WebAssembly.instantiate(module, host.imports);
  host.attach(exports.memory);
  try {
    return Number(exports.start(BigInt(host.processBlock()))) & 255;
  } catch (error) {
    if (error instanceof Exit) return error.code;
    throw error;
  } finally {
    if (onExit) onExit(host);
  }
}
