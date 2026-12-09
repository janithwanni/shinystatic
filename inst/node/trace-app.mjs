// Runs one staged app natively and drives it in headless Chrome, so that R can
// record every package the app tries to load (see R/trace.R, which writes the
// runner script and reads the result). Needs playwright-core and Google Chrome.
//
//   node trace-app.mjs <runner.R> [--timeout 90]
//
// Starts `Rscript <runner.R> <port>`, opens the app, waits until Shiny is connected
// and idle, clicks each tab (outputs in hidden tabs never render, so their packages
// would not load), then closes the page. The runner writes its record when the
// session ends and stops the app. Prints one JSON line:
//   { ok, error?, log?, tabs, outputErrors: [...], messages: [...] }
// outputErrors are the texts of outputs showing an error; messages are lines R
// printed that mention a package (such as "The package "maps" is required").
import { chromium } from "playwright-core";
import { spawn } from "node:child_process";
import { createServer } from "node:net";

const args = process.argv.slice(2);
const runner = args[0];
const ti = args.indexOf("--timeout");
const TIMEOUT_MS = (ti >= 0 ? Number(args[ti + 1]) : 90) * 1000;
const t0 = Date.now();
const left = () => TIMEOUT_MS - (Date.now() - t0);
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

const port = await new Promise((resolve) => {
  const s = createServer().listen(0, "127.0.0.1", () => {
    const p = s.address().port;
    s.close(() => resolve(p));
  });
});

let log = "";
const r = spawn("Rscript", ["--vanilla", runner, String(port)], { stdio: ["ignore", "pipe", "pipe"] });
r.stdout.on("data", (d) => (log += d));
r.stderr.on("data", (d) => (log += d));
const exited = new Promise((resolve) => r.on("exit", (code) => resolve(code)));
let rDone = false;
exited.then(() => (rDone = true));

const outputErrors = new Set();
function finish(result) {
  result.outputErrors = [...outputErrors];
  result.messages = log.split("\n").filter((l) => /package|namespace/i.test(l)).slice(0, 50);
  if (!result.ok) result.log = log.split("\n").filter(Boolean).slice(-15).join("\n");
  process.stdout.write(JSON.stringify(result) + "\n");
  if (!rDone) r.kill("SIGKILL");
  process.exit(0);
}

// Wait for the app to answer.
const url = `http://127.0.0.1:${port}/`;
for (;;) {
  if (rDone) finish({ ok: false, error: "the app stopped before it started" });
  if (left() <= 0) finish({ ok: false, error: "the app did not start in time" });
  try {
    if ((await fetch(url)).ok) break;
  } catch {}
  await sleep(300);
}

// Same readiness rule as the smoke test, simplified: connected, idle, unchanged.
function appState() {
  const S = window.Shiny;
  const connected = !!(S && S.shinyapp && S.shinyapp.isConnected && S.shinyapp.isConnected());
  // Only visible outputs count: outputs in hidden tabs do not render until opened.
  const visible = (el) => el.offsetParent !== null || el.getClientRects().length > 0;
  const outputs = [...document.querySelectorAll(".shiny-bound-output")].filter(visible);
  const busy = document.documentElement.classList.contains("shiny-busy") ||
    outputs.some((el) => el.classList.contains("recalculating"));
  const sig = outputs.map((el) => el.id + ":" + el.innerHTML.length).join("|");
  const errors = [...document.querySelectorAll(".shiny-output-error:not(.shiny-output-error-validation)")]
    .map((el) => el.id + ": " + el.textContent.trim().slice(0, 300));
  return { connected, busy, sig, errors };
}

async function settle(page, maxMs) {
  const start = Date.now();
  let last = null, since = Date.now();
  while (Date.now() - start < maxMs && left() > 0 && !rDone) {
    const st = await page.evaluate(appState).catch(() => null);
    for (const e of st?.errors ?? []) outputErrors.add(e);
    if (st?.connected) {
      if (st.busy || st.sig !== last) {
        last = st.sig;
        since = Date.now();
      } else if (Date.now() - since > 1500) return true;
    }
    await sleep(250);
  }
  return false;
}

const browser = await chromium.launch({ channel: "chrome", headless: true });
const page = await browser.newPage({ viewport: { width: 1280, height: 800 } });
await page.goto(url).catch(() => {});
const ready = await settle(page, 45000);
let tabs = 0;
if (ready) {
  const links = await page.$$('[data-bs-toggle="tab"], [data-toggle="tab"], [data-bs-toggle="pill"], [data-toggle="pill"]');
  for (const link of links) {
    if (left() < 5000 || rDone) break;
    if (!(await link.isVisible().catch(() => false))) continue;
    await link.click().catch(() => {});
    tabs += 1;
    await settle(page, 15000);
  }
}
// Closing the page ends the session; the runner then records and stops the app.
await page.close();
await browser.close();
const code = await Promise.race([exited, sleep(10000).then(() => "timeout")]);
if (!ready) finish({ ok: false, error: "the app did not become ready natively" });
if (code === "timeout") finish({ ok: false, error: "the app did not stop after the session ended" });
finish({ ok: true, tabs });
