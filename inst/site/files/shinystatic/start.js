// Starts an app page (loaded by shinystatic's page template, site/template).
//
// shinylive's own loader registers shinylive-sw.js and the page imports
// shinylive.js. Here the page registers shinystatic-sw.js instead (shinylive's
// service worker plus shinystatic's routes, see sw-site.js), waits until it
// controls the page, and imports shinylive.js through a per-page address:
//
//   <site>/_ss/<app id>/<token>/shinylive/shinylive.js
//
// The service worker serves that address from <site>/shinylive/shinylive.js.
// shinylive loads webR from the folder of its own script, so webR's worker
// lives under the same prefix, and so do its requests. That gives R two
// things without changing shinylive:
//   - the token, which names this page's runtime workers (rJava, V8): R reads
//     it from the worker's address (see runtime_prelude() in R/served.R);
//   - the app id, which lets the service worker answer webR's request for the
//     package list with this app's packages only (<app>/_shinystatic/metadata.rds).
const script = document.querySelector("script[data-shinystatic-app]");
const site = new URL("..", import.meta.url);

function fail(message) {
  document.body.innerText = message;
  throw new Error(message);
}

const local = ["localhost", "127.0.0.1", "[::1]"];
if (location.protocol !== "https:" && !local.includes(location.hostname)) {
  fail("Shinylive uses a Service Worker, which requires either a connection to localhost, or a connection via https.");
}
if (!("serviceWorker" in navigator)) fail("This app needs a browser with Service Workers.");

const sw = navigator.serviceWorker;
try {
  const reg = await sw.register(new URL("shinystatic-sw.js", site), { type: "module", scope: site.pathname });
  reg.update().catch(() => {});
} catch (e) {
  console.error("shinystatic: could not register the service worker", e);
}
await sw.ready;
if (!sw.controller) {
  // A new service worker claims the page when it activates. A hard reload
  // bypasses an active one; a normal reload brings it back.
  const claimed = await Promise.race([
    new Promise((resolve) => sw.addEventListener("controllerchange", () => resolve(true), { once: true })),
    new Promise((resolve) => setTimeout(() => resolve(false), 3000)),
  ]);
  if (!claimed) location.reload();
}

if (sw.controller) {
  // Shared with the runtime host scripts (jvm-host.js, js-host.js), which run first.
  window.__shinystaticToken = window.__shinystaticToken ||
    (crypto.randomUUID ? crypto.randomUUID() : String(Math.random()).slice(2));
  const app = script.dataset.shinystaticApp || "";
  const prefix = `_ss/${encodeURIComponent(app)}/${window.__shinystaticToken}/`;
  const { runExportedApp } = await import(new URL(prefix + "shinylive/shinylive.js", site).href);
  runExportedApp({ id: "root", appEngine: script.dataset.engine || "r", relPath: script.dataset.rel || "" });
}
