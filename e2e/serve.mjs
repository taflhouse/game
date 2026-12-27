// Serves the built site the way Cloudflare does (see wrangler.*.toml): files,
// pages without their .html, the rewrites in _redirects, and 404.html.
import { createReadStream, readFileSync, statSync } from 'node:fs';
import { createServer } from 'node:http';
import { extname, join, normalize } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../public/', import.meta.url));
const types = {
  '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.json': 'application/json',
  '.wasm': 'application/wasm', '.svg': 'image/svg+xml', '.png': 'image/png', '.ico': 'image/x-icon',
  '.txt': 'text/plain', '.xml': 'application/xml',
};
const isFile = (path) => statSync(path, { throwIfNoEntry: false })?.isFile() ?? false;

function rules() {
  return readFileSync(join(root, '_redirects'), 'utf8').split('\n')
    .filter((line) => line.trim() && !line.startsWith('#'))
    .map((line) => line.trim().split(/\s+/))
    .map(([from, to, code]) => ({ from, to, code: Number(code) }));
}
const matches = (from, path) => (from.endsWith('*') ? path.startsWith(from.slice(0, -1)) : path === from);

export function serve(port) {
  const server = createServer((req, res) => {
    // normalize() on a rooted path can't climb above it.
    let path = normalize(decodeURIComponent(new URL(req.url, 'http://localhost').pathname));
    const rule = rules().find(({ from }) => matches(from, path));
    if (rule && rule.code !== 200) return res.writeHead(rule.code, { location: rule.to }).end();
    if (rule) path = rule.to;
    if (path === '/') path = '/index.html';
    const found = [path, `${path}.html`].map((p) => join(root, p)).find(isFile);
    const file = found ?? join(root, '404.html');
    res.writeHead(found ? 200 : 404, { 'content-type': types[extname(file)] ?? 'application/octet-stream', 'cache-control': 'no-store' });
    createReadStream(file).pipe(res);
  });
  return new Promise((resolve) => server.listen(port, '127.0.0.1', () => resolve(server)));
}

if (process.argv[1] === fileURLToPath(import.meta.url)) await serve(Number(process.env.PORT ?? 8090));
