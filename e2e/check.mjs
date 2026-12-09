// Opens every app of a site made by shinystatic::export() in headless Chrome and
// checks it. An app with a #state output must print only "name: ok: value"
// lines there (see e2e/check.R); any other app must connect to Shiny.
//
//   node e2e/check.mjs <site folder> [app ...] [--timeout 300] [--base /repo/]
//
// --base serves the site under a subpath, as GitHub Pages serves a project site.
// --url http://localhost:8008/repo/ checks a site another server serves
// (shinystatic::serve(), a real host); the site folder still lists the apps.
//
// Needs playwright-core (npm install in e2e/) and Google Chrome.
import { chromium } from "playwright-core";
import { createServer } from "node:http";
import { createReadStream, existsSync, readdirSync, statSync } from "node:fs";
import { extname, join, normalize, resolve } from "node:path";

const argv = process.argv.slice(2);
const opt = (name, d) => (argv.includes(name) ? argv[argv.indexOf(name) + 1] : d);
const timeout = Number(opt("--timeout", 300)) * 1000;
const prefix = `/${opt("--base", "/").replace(/^\/+|\/+$/g, "")}`.replace(/\/$/, "");
const positional = argv.filter((a, i) => !a.startsWith("--") && !argv[i - 1]?.startsWith("--"));
const site = resolve(positional[0] ?? "e2e/site");
const apps = positional.length > 1
  ? positional.slice(1)
  : readdirSync(site).filter((d) => existsSync(join(site, d, "app.json")));

const TYPES = {
  ".html": "text/html", ".js": "text/javascript", ".mjs": "text/javascript", ".css": "text/css",
  ".json": "application/json", ".wasm": "application/wasm", ".svg": "image/svg+xml", ".png": "image/png",
  ".woff2": "font/woff2", ".jar": "application/java-archive", ".py": "text/plain", ".txt": "text/plain",
};

// Static hosts answer Range requests, and CheerpJ needs them for jars.
function sendFile(req, res, file, type) {
  const size = statSync(file).size;
  const m = /^bytes=(\d*)-(\d*)$/.exec(req.headers.range ?? "");
  if (m && (m[1] || m[2])) {
    const start = m[1] ? Number(m[1]) : Math.max(0, size - Number(m[2]));
    const end = m[1] && m[2] ? Math.min(Number(m[2]), size - 1) : size - 1;
    if (start >= size || start > end) return res.writeHead(416, { "content-range": `bytes */${size}` }).end();
    res.writeHead(206, { "content-type": type, "accept-ranges": "bytes", "content-length": end - start + 1,
                         "content-range": `bytes ${start}-${end}/${size}` });
    return req.method === "HEAD" ? res.end() : createReadStream(file, { start, end }).pipe(res);
  }
  res.writeHead(200, { "content-type": type, "accept-ranges": "bytes", "content-length": size });
  return req.method === "HEAD" ? res.end() : createReadStream(file).pipe(res);
}

function serve(root) {
  const server = createServer((req, res) => {
    let path = decodeURIComponent(new URL(req.url, "http://x").pathname);
    if (prefix) {
      if (path !== prefix && !path.startsWith(`${prefix}/`)) return res.writeHead(404).end();
      path = path.slice(prefix.length) || "/";
    }
    let file = normalize(join(root, path));
    if (!file.startsWith(root)) return res.writeHead(403).end();
    if (existsSync(file) && statSync(file).isDirectory()) file = join(file, "index.html");
    if (!existsSync(file)) return res.writeHead(404).end();
    sendFile(req, res, file, TYPES[extname(file)] ?? "application/octet-stream");
  });
  return new Promise((r) => server.listen(0, "127.0.0.1", () => r(server)));
}

const external = opt("--url", null)?.replace(/\/+$/, "");
const server = external ? null : await serve(site);
const base = external ?? `http://127.0.0.1:${server.address().port}${prefix}`;
const browser = await chromium.launch({ channel: process.env.CHROME_CHANNEL ?? "chrome", headless: true });
let failed = 0;

for (const app of apps) {
  const t0 = Date.now();
  const page = await browser.newPage();
  const errors = [];
  page.on("pageerror", (e) => errors.push(String(e).slice(0, 200)));
  let verdict = "", detail = "";
  try {
    await page.goto(`${base}/${app}/`);
    const frame = await page.waitForSelector("iframe", { timeout: 120000 }).then((h) => h.contentFrame());
    for (;;) {
      if (Date.now() - t0 > timeout) throw new Error("timed out");
      const s = await frame.evaluate(() => ({
        connected: !!(window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.isConnected()),
        state: document.querySelector("#state")?.innerText ?? null,
        hasState: !!document.querySelector("#state"),
      })).catch(() => ({ connected: false, state: null, hasState: false }));
      if (s.connected && !s.hasState) { verdict = "ok"; detail = "Shiny connected"; break; }
      if (s.state && !/: (pending|starting)/.test(s.state)) {
        const lines = s.state.split("\n").filter(Boolean);
        const bad = lines.filter((l) => !/^[\w.-]+: ok:/.test(l));
        verdict = bad.length ? "FAIL" : "ok";
        detail = bad.length ? `\n    ${bad.join("\n    ")}` : `${lines.length} checks`;
        break;
      }
      await page.waitForTimeout(1000);
    }
  } catch (e) {
    verdict = "FAIL";
    detail = `${e.message.split("\n")[0]}${errors.length ? `\n    ${errors.join("\n    ")}` : ""}`;
  }
  if (verdict !== "ok") failed++;
  console.log(`${verdict.padEnd(4)} ${app.padEnd(20)} ${((Date.now() - t0) / 1000).toFixed(1)}s  ${detail}`);
  await page.close();
}

await browser.close();
server?.close();
console.log(failed ? `\n${failed} of ${apps.length} app(s) failed` : `\nAll ${apps.length} apps passed`);
process.exit(failed ? 1 : 0);
