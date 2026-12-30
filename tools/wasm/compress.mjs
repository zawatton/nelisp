// SPDX-License-Identifier: GPL-3.0-or-later
// Write FILE.gz beside each FILE, and FILE.br beside a .wasm one, for
// tools/wasm/serve.py or any static server: node compress.mjs FILE...
// The image gets no .br: Firefox took 74 s to load the page with it, 6 s
// with gzip.
import fs from 'node:fs';
import zlib from 'node:zlib';

for (const file of process.argv.slice(2)) {
  const data = fs.readFileSync(file);
  const gz = zlib.gzipSync(data, { level: 9 });
  fs.writeFileSync(`${file}.gz`, gz);
  let br = null;
  if (file.endsWith('.wasm')) {
    br = zlib.brotliCompressSync(data, { params: {
      [zlib.constants.BROTLI_PARAM_QUALITY]: 9, [zlib.constants.BROTLI_PARAM_SIZE_HINT]: data.length } });
    fs.writeFileSync(`${file}.br`, br);
  }
  console.log(`${file}: ${data.length} bytes, gz ${gz.length}${br ? `, br ${br.length}` : ''}`);
}
