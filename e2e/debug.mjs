// Opens one app of a site in headless Chrome and prints its console and errors:
//   node e2e/debug.mjs <site folder> <app> [seconds, default 60]
import { chromium } from "playwright-core";
import { createServer } from "node:http";
import { createReadStream, existsSync, statSync } from "node:fs";
import { extname, join, normalize, resolve } from "node:path";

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

const [siteArg, app, secs = "60"] = process.argv.slice(2);
const root = resolve(siteArg);
const TYPES = { ".html": "text/html", ".js": "text/javascript", ".mjs": "text/javascript", ".css": "text/css",
  ".json": "application/json", ".wasm": "application/wasm", ".jar": "application/java-archive" };
const server = createServer((req, res) => {
  let file = normalize(join(root, decodeURIComponent(new URL(req.url, "http://x").pathname)));
  if (!file.startsWith(root)) return res.writeHead(403).end();
  if (existsSync(file) && statSync(file).isDirectory()) file = join(file, "index.html");
  if (!existsSync(file)) { console.log(`404 ${req.url}`); return res.writeHead(404).end(); }
    sendFile(req, res, file, TYPES[extname(file)] ?? "application/octet-stream");
});
await new Promise((r) => server.listen(0, "127.0.0.1", r));
const browser = await chromium.launch({ channel: process.env.CHROME_CHANNEL ?? "chrome", headless: true });
const page = await browser.newPage();
const show = (s) => console.log(String(s).slice(0, 400));
page.on("console", (m) => show(`[${m.type()}] ${m.text()}`));
page.on("pageerror", (e) => show(`[pageerror] ${e}`));
page.on("worker", (w) => w.on("console", (m) => show(`[worker ${m.type()}] ${m.text()}`)));
await page.goto(`http://127.0.0.1:${server.address().port}/${app}/`);
await page.waitForTimeout(Number(secs) * 1000);
const frame = page.frames()[1];
if (frame) show(`#state: ${await frame.evaluate(() => document.querySelector("#state")?.innerText ?? "(none)").catch((e) => e.message)}`);
await browser.close(); server.close();
