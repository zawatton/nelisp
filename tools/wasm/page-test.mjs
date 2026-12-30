// SPDX-License-Identifier: GPL-3.0-or-later
// The demo page in a real browser: load it headless, type forms, show an
// error, keep running.  Needs an installed Firefox ($FIREFOX) and a build
// (make wasm-runtime wasm-runtime-dump).  The browser gets its own temporary
// profile and home, the server listens on 127.0.0.1 and every other host goes
// to a closed proxy port.  Driven by WebDriver BiDi, so nothing is installed.
// No browser starts under `ulimit -v' (they reserve far more address space
// than they use): cap the memory with a control group instead, as
// `make wasm-page-test' does.
import { spawn } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const here = path.dirname(fileURLToPath(import.meta.url));
const firefox = process.env.FIREFOX || ['/usr/bin/firefox-esr', '/usr/bin/firefox'].find((p) => fs.existsSync(p));
if (!firefox) { console.error('page-test: no Firefox; set FIREFOX'); process.exit(2); }
if (/Max address space\s+\d/.test(fs.readFileSync('/proc/self/limits', 'utf8'))) {
  console.error('page-test: an address-space limit is set, no browser runs under it (see make wasm-page-test)');
  process.exit(2);
}
const profile = fs.mkdtempSync(path.join(os.tmpdir(), 'nelisp-wasm-page-'));
const children = [];
const started = Date.now();
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const until = async (what, probe, ms = 120000) => {
  for (const end = Date.now() + ms; Date.now() < end; await sleep(100)) {
    const value = await probe();
    if (value) return value;
  }
  throw new Error(`timed out waiting for ${what}`);
};

async function main() {
  const server = spawn('python3', [path.join(here, 'serve.py'), '--port', '0',
    ...(process.env.NELISP_WASM_BUILD ? ['--build', process.env.NELISP_WASM_BUILD] : [])],
  { stdio: ['ignore', 'pipe', 'ignore'] });
  children.push(server);
  let said = '';
  server.stdout.on('data', (d) => { said += d; });
  const port = await until('the server', () => said.match(/localhost:(\d+)/)?.[1]);

  fs.writeFileSync(path.join(profile, 'user.js'), Object.entries({
    'network.proxy.type': 1, 'network.proxy.http': '127.0.0.1', 'network.proxy.http_port': 9,
    'network.proxy.ssl': '127.0.0.1', 'network.proxy.ssl_port': 9,
    'network.proxy.no_proxies_on': '127.0.0.1', 'app.update.disabledForTesting': true,
    'datareporting.policy.dataSubmissionEnabled': false, 'browser.shell.checkDefaultBrowser': false,
  }).map(([k, v]) => `user_pref(${JSON.stringify(k)}, ${JSON.stringify(v)});`).join('\n'));
  const browser = spawn(firefox, ['--headless', '--no-remote', '--profile', profile,
    '--remote-debugging-port', '0', 'about:blank'],
  { stdio: ['ignore', 'ignore', 'pipe'], env: { ...process.env, HOME: profile } });
  children.push(browser);
  let noise = '';
  browser.stderr.on('data', (d) => { noise += d; });
  const address = await until('the browser', () => noise.match(/BiDi listening on (ws:\S+)/)?.[1]);
  const socket = new WebSocket(`${address}/session`);
  await new Promise((resolve, reject) => { socket.onopen = resolve; socket.onerror = reject; });
  let id = 0;
  const waiting = new Map(), thrown = [];
  socket.onmessage = ({ data }) => {
    const m = JSON.parse(data);
    if (m.method === 'log.entryAdded' && m.params.level === 'error') thrown.push(m.params.text);
    waiting.get(m.id)?.(m);
    waiting.delete(m.id);
  };
  const call = (method, params = {}) => new Promise((resolve, reject) => {
    waiting.set(++id, (m) => (m.type === 'error' ? reject(new Error(`${method}: ${m.message}`)) : resolve(m.result)));
    socket.send(JSON.stringify({ id, method, params }));
  });
  await call('session.new', { capabilities: {} });
  await call('session.subscribe', { events: ['log.entryAdded'] });
  const context = (await call('browsingContext.getTree')).contexts[0].context;
  const js = async (expression) => (await call('script.evaluate',
    { expression, target: { context }, awaitPromise: false })).result.value;
  await call('browsingContext.navigate', { context, url: `http://127.0.0.1:${port}/`, wait: 'complete' });
  const state = () => js("document.getElementById('state')?.textContent");
  const ready = async (what) => {
    await until(what, async () => {
      const s = await state();
      if (s === 'stopped') throw new Error(`${what}: the runtime stopped: ${await log()}`);
      return s === 'ready';
    });
  };
  const log = () => js("document.getElementById('log').textContent");
  await ready('the runtime');
  console.log(`loaded in ${((Date.now() - started) / 1000).toFixed(1)} s (browser start included)`);

  let failures = 0, checked = 0;
  const check = (what, ok, got) => {
    checked++;
    if (!ok) failures++;
    console.log(`${ok ? 'ok  ' : 'FAIL'} ${what}${ok ? '' : `: got ${JSON.stringify(got)}`}`);
  };
  // Type FORM into the input line and press Enter; return what the log gained.
  const type = async (form) => {
    const before = (await log()).length;
    await js("document.getElementById('input').focus()");
    const keys = [...form, '\uE007'].flatMap((value) => [{ type: 'keyDown', value }, { type: 'keyUp', value }]);
    await call('input.performActions', { context, actions: [{ type: 'key', id: 'keyboard', actions: keys }] });
    // Enter disables the input line until the answer is there.
    await ready(form);
    return (await log()).slice(before);
  };
  const expect = async (form, pattern) => {
    const got = await type(form);
    check(form, pattern.test(got), got.slice(0, 300));
  };
  await expect('(+ 1 2)', /\n3\n$/);
  await expect('(defun page-twice (x) (* 2 x))', /\npage-twice\n$/);
  await expect('(error "boom %d" 7)', /\nerror: boom 7\n$/);
  await expect('(page-twice 21)', /\n42\n$/);
  await expect('(car 1)', /\nerror: Wrong type argument: listp, 1\n$/);
  await expect('(call-process "true")', /\nerror: .*Processes are not available/);
  await expect('(progn (defun page-down (n) (page-down (1+ n))) (page-down 0))', /\nerror: /);
  await expect('(progn (princ "printed") (mapcar #\'page-twice (list 1 2 3)))', /\nprinted\(2 4 6\)\n$/);
  await js("document.getElementById('eval').click()");
  await ready('evaluate buffer');
  const text = await js("document.getElementById('buffer').value");
  check('evaluate buffer', text.includes(';; squares: (1 4 9 16 25 36 49 64)'), text.slice(-120));
  check('no page exceptions', !thrown.length, thrown);
  socket.close();
  // The peak of this control group: browser, server and test together.
  try {
    const group = fs.readFileSync('/proc/self/cgroup', 'utf8').trim().split('::')[1];
    const peak = Number(fs.readFileSync(`/sys/fs/cgroup${group}/memory.peak`, 'utf8'));
    console.log(`peak memory of the control group: ${Math.round(peak / 1048576)} MB`);
  } catch { /* no control group of its own */ }
  console.log(`PAGE checked=${checked} failures=${failures} seconds=${((Date.now() - started) / 1000).toFixed(1)}`);
  return failures ? 1 : 0;
}

let status = 1;
try { status = await main(); } catch (e) { console.error(`page-test: ${e.message}`); } finally {
  // Only the processes this script started.
  for (const child of children) child.kill();
  await sleep(500);
  fs.rmSync(profile, { recursive: true, force: true, maxRetries: 5, retryDelay: 200 });
}
process.exit(status);
