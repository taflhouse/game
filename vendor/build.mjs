// Bundles the third-party scripts the site needs into static/vendor, so it
// starts without reaching a CDN. The output is checked in: to update a library,
// change its version in package.json, then run `npm install && npm run build`.
import { copyFileSync, mkdirSync, readdirSync, readFileSync, writeFileSync } from 'node:fs';
import { build } from 'esbuild';

const out = '../static/vendor';
mkdirSync(out, { recursive: true });

const bundle = (name, contents) => build({
  stdin: { contents, resolveDir: '.' },
  outfile: `${out}/${name}.js`,
  bundle: true,
  format: 'esm',
  minify: true,
  platform: 'browser',
  target: 'es2022',
  legalComments: 'inline',
});

await bundle('supabase', `export { createClient } from '@supabase/supabase-js';`);
await bundle('qrcode', `export { default } from 'qrcode-generator';`);
await bundle('wasi-shim', `export { WASI, OpenFile, File, ConsoleStdout } from '@bjorn3/browser_wasi_shim';`);
copyFileSync('node_modules/basecoat-css/dist/js/all.min.js', `${out}/basecoat.js`);

// Their licenses ask for the notice to travel with the code.
const licenses = readdirSync('node_modules', { recursive: true })
  .filter((path) => /(^|\/)LICEN[CS]E[^/]*$/i.test(path) && !/esbuild/.test(path))
  .sort()
  .map((path) => `${path}\n\n${readFileSync(`node_modules/${path}`, 'utf8').trim()}\n`);
writeFileSync(`${out}/LICENSES.txt`, licenses.join('\n---\n\n'));
