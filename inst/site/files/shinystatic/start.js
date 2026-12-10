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

// HTML dependencies that arrive in a custom message, such as the marker-cluster
// plugin that leaflet::leafletProxy() adds while the app runs, are rendered
// by Shiny's synchronous renderDependencies(), whose jQuery loads each script
// with a synchronous XHR. shinylive's service worker answers an app's requests
// through this page, and that XHR blocks the page's main thread (the app's
// frame shares it), so the browser sends the request to the network instead,
// where the path does not exist: the script 404s and the call that needs it
// fails. Shiny awaits Shiny.oncustommessage before a message's handlers run.
// Rendering the message's dependencies there with renderDependenciesAsync(),
// which adds script tags that do go through the service worker, registers
// them, and the handler's own synchronous render then skips them.
function htmlDependenciesIn(value, found = [], depth = 0) {
  if (!value || typeof value !== "object" || depth > 8) return found;
  if (Array.isArray(value)) {
    for (const v of value) if (v && typeof v === "object") htmlDependenciesIn(v, found, depth + 1);
    return found;
  }
  if (typeof value.name === "string" && typeof value.version === "string" &&
      value.src && typeof value.src.href === "string" && value.script) {
    found.push(value);
    return found;
  }
  for (const k of Object.keys(value)) htmlDependenciesIn(value[k], found, depth + 1);
  return found;
}

function hookShiny(win) {
  const shiny = win.Shiny;
  if (!shiny || typeof shiny.renderDependenciesAsync !== "function") return;
  const current = shiny.oncustommessage;
  if (current && current.__shinystatic) return;
  const hook = async (message) => {
    const deps = htmlDependenciesIn(message);
    if (deps.length) await shiny.renderDependenciesAsync(deps);
    if (current) await current(message);
  };
  hook.__shinystatic = true;
  shiny.oncustommessage = hook;
}

// shinylive puts the app in a same-origin frame (and a new one when the app
// restarts). Shiny reads oncustommessage for each message, and custom messages
// only come after Shiny has connected, so hooking soon after shiny.js has run
// is in time.
setInterval(() => {
  for (const frame of document.querySelectorAll("iframe")) {
    try {
      if (frame.contentWindow) hookShiny(frame.contentWindow);
    } catch {
      // A cross-origin frame: not an app.
    }
  }
}, 20);

if (sw.controller) {
  // Shared with the runtime host scripts (jvm-host.js, js-host.js), which run first.
  window.__shinystaticToken = window.__shinystaticToken ||
    (crypto.randomUUID ? crypto.randomUUID() : String(Math.random()).slice(2));
  const app = script.dataset.shinystaticApp || "";
  const prefix = `_ss/${encodeURIComponent(app)}/${window.__shinystaticToken}/`;
  const { runExportedApp } = await import(new URL(prefix + "shinylive/shinylive.js", site).href);
  runExportedApp({ id: "root", appEngine: script.dataset.engine || "r", relPath: script.dataset.rel || "" });
}
