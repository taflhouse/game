// Saves every public page of the built site as HTML, so search engines, link
// previews and visitors have its text before the app loads. Run after a build:
// `npm run prerender`. Pages are found by following links from the home page,
// and the app decides which are public by giving them an address
// (app/App/PageMeta.hs).
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname } from 'node:path';
import { fileURLToPath } from 'node:url';
import { chromium } from '@playwright/test';
import { serve } from './serve.mjs';

const SITE = 'https://taflhouse.com';
const SUPABASE = 'http://supabase.invalid'; // nothing real is reached
const publicDir = fileURLToPath(new URL('../public/', import.meta.url));
const template = readFileSync(new URL('../static/index.html', import.meta.url), 'utf8');

const escape = (s) => s.replace(/[&<>"]/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' })[c]);

function swap(html, pattern, replacement) {
  if (!pattern.test(html)) throw new Error(`static/index.html has nothing matching ${pattern}`);
  return html.replace(pattern, () => replacement);
}

function pageHtml({ title, description, canonical, body }) {
  let html = swap(template, /<title>.*?<\/title>/, `<title>${escape(title)}</title>`);
  html = swap(html, /<meta name="description"[^>]*>/, `<meta name="description" content="${escape(description)}">
    <link rel="canonical" href="${canonical}">
    <meta property="og:url" content="${canonical}">`);
  html = swap(html, /<meta property="og:title"[^>]*>/, `<meta property="og:title" content="${escape(title)}">`);
  html = swap(html, /<meta property="og:description"[^>]*>/, `<meta property="og:description" content="${escape(description)}">`);
  return swap(html, /<body>/, `<body>\n    <div id="saved-page">${body}</div>`);
}

const save = (file, text) => {
  mkdirSync(dirname(publicDir + file), { recursive: true });
  writeFileSync(publicDir + file, text);
};

// The page the app itself starts from, for addresses in _redirects and for 404s.
const shell = swap(template, /<title>.*?<\/title>/, '<title>Taflhouse</title>\n    <meta name="robots" content="noindex">');
save('index.html', template);
save('app.html', shell);
save('404.html', shell);

const server = await serve(0);
const origin = `http://127.0.0.1:${server.address().port}`;
const browser = await chromium.launch();
const context = await browser.newContext({ colorScheme: 'light', reducedMotion: 'reduce', viewport: { width: 1280, height: 900 } });

await context.route((url) => url.origin !== origin, (route) =>
  route.request().url().startsWith(SUPABASE) ? route.fulfill({ json: [], headers: { 'access-control-allow-origin': '*', 'access-control-allow-headers': '*' } }) : route.abort());
await context.route('**/index.js', (route) => route.fulfill({
  contentType: 'text/javascript',
  body: readFileSync(new URL('../static/index.js', import.meta.url), 'utf8')
    .replaceAll('__SUPABASE_URL__', SUPABASE).replaceAll('__SUPABASE_KEY__', 'none').replaceAll('__VAPID_PUBLIC_KEY__', ''),
}));

// A headless browser refuses notifications, which would save a red bell.
await context.addInitScript(() => Object.defineProperty(Notification, 'permission', { get: () => 'default' }));

const pages = new Map();
const seen = new Set(['/']);
let queue = ['/'];

async function read(path) {
  const page = await context.newPage();
  try {
    // The shell, so the page is always drawn by the app and never copied from a file.
    await page.route(origin + path, (route) => route.fulfill({ contentType: 'text/html', body: template }));
    await page.goto(origin + path);
    // The title is set before the page is drawn. A lesson draws itself a moment
    // after the page around it, and its title starts with its heading.
    await page.waitForFunction((lesson) => {
      if (document.querySelector('meta[name=robots]')) return true; // not saved
      const heading = document.querySelector('h1');
      return heading && document.querySelector('link[rel=canonical]')
        && document.querySelector('[data-drawn]')?.dataset.drawn === location.pathname
        && (!lesson || document.title.startsWith(heading.textContent));
    }, /^\/learn\/(?!boards\/|tips\/)[^/]+\/[^/]+$/.test(path), { timeout: 30_000 });
    return await page.evaluate(async () => {
      await new Promise((resolve) => setTimeout(resolve, 300)); // let the first drawing finish
      return {
        title: document.title,
        description: document.querySelector('meta[name=description]').content,
        canonical: document.querySelector('link[rel=canonical]')?.href,
        headings: document.querySelectorAll('h1').length,
        heading: document.querySelector('h1')?.textContent,
        body: document.querySelector('body > div').outerHTML,
        links: [...document.querySelectorAll('a[data-app-link]')].map((a) => new URL(a.href).pathname),
      };
    });
  } finally {
    await page.close();
  }
}

while (queue.length) {
  const batch = queue.splice(0, 4);
  for (const [i, page] of (await Promise.all(batch.map(read))).entries()) {
    const path = batch[i];
    // Pages that need an account or a game have no address for search engines.
    if (!page.canonical) continue;
    if (page.canonical !== SITE + path) throw new Error(`${path} gives its address as ${page.canonical}`);
    if (page.headings !== 1) throw new Error(`${path} has ${page.headings} h1 headings`);
    pages.set(path, page);
    for (const link of page.links) if (!seen.has(link)) { seen.add(link); queue.push(link); }
  }
}
await browser.close();
server.close();

// A repeated heading means a page was saved with another one's content.
for (const field of ['title', 'description', 'heading']) {
  const values = [...pages.values()].map((p) => p[field]);
  const repeated = values.find((v, i) => values.indexOf(v) !== i);
  if (repeated) throw new Error(`Two pages share the ${field} "${repeated}"`);
}

for (const [path, page] of pages) save(path === '/' ? 'index.html' : `${path.slice(1)}.html`, pageHtml(page));
save('sitemap.xml', `<?xml version="1.0" encoding="UTF-8"?>
<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">
${[...pages.keys()].sort().map((path) => `  <url><loc>${SITE}${path}</loc></url>`).join('\n')}
</urlset>
`);
console.log(`Saved ${pages.size} pages:\n${[...pages].map(([path, p]) => `  ${path}  ${p.title}`).join('\n')}`);
