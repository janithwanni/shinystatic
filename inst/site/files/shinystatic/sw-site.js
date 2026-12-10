// Part of shinystatic's service worker (shinystatic-sw.js), loaded before
// shinylive's. Two routes:
//
// 1. Per-page addresses. start.js loads shinylive from
//    <site>/_ss/<app id>/<token>/..., so webR's worker and every request it
//    makes carry the page's app id and token. Such a request is served from
//    the same path without the prefix, except webR's package list
//    (shinylive/webr/packages/metadata.rds), which is served from
//    <app>/_shinystatic/metadata.rds: only the packages this app needs, so it
//    does not download the packages of every other app on the site. Requests
//    to an app's own server (.../app_<name>/...) are left to shinylive, which
//    ignores what comes before app_<name>/.
//
// 2. The query string. shinylive opens the app in an inner frame at
//    app_<name>/ without the page's query string, so Shiny's
//    session$clientData$url_search would always be empty. The frame's first
//    request is redirected to the same address plus the page's query string
//    (minus shinylive's own parameters).
//
// The response to a per-page address is a new Response, not the one fetch()
// returned: a script's address is its response's URL, and it must stay the
// per-page one so the next relative request keeps the prefix.
const base = self.location.pathname.replace(/\/[^/]*$/, "");
const escaped = base.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
const PER_PAGE = new RegExp(`^${escaped}/_ss/([^/]+)/([^/]+)/(.*)$`);
const APP_PATH = /(^|\/)app_[^/]+\//;
const APP_ROOT = /\/app_[^/]+\/$/;
const SHINYLIVE_PARAMS = ["_shinylive-mode", "webworker"];
const METADATA = "shinylive/webr/packages/metadata.rds";

function coiRequested(request, url) {
  return url.searchParams.get("coi") === "1" || request.referrer.includes("coi=1");
}

function copy(response, coi) {
  const headers = new Headers(response.headers);
  if (coi) {
    // As shinylive's service worker does for ?coi=1 (cross-origin isolation).
    headers.set("Cross-Origin-Embedder-Policy", "require-corp");
    headers.set("Cross-Origin-Resource-Policy", "cross-origin");
    headers.set("Cross-Origin-Opener-Policy", "same-origin");
  }
  return new Response(response.body, { status: response.status, statusText: response.statusText, headers });
}

async function serve(request, url, app, rest) {
  const targets = [`${base}/${rest}${url.search}`];
  if (rest === METADATA) {
    const dir = app.split("/").map(encodeURIComponent).join("/");
    targets.unshift(`${base}/${dir}/_shinystatic/metadata.rds`);
  }
  let response;
  for (const target of targets) {
    response = await fetch(new URL(target, self.location.origin), {
      method: request.method,
      headers: request.headers,
      credentials: "same-origin",
    });
    if (response.ok) break;
  }
  return copy(response, coiRequested(request, url));
}

self.addEventListener("fetch", (event) => {
  const request = event.request;
  const url = new URL(request.url);
  if (url.origin !== self.location.origin) return;

  if (request.mode === "navigate" && APP_ROOT.test(url.pathname) && !url.search && request.referrer) {
    let query;
    try {
      query = new URL(request.referrer).searchParams;
    } catch {
      return;
    }
    for (const k of SHINYLIVE_PARAMS) query.delete(k);
    const s = query.toString();
    if (!s) return;
    event.stopImmediatePropagation();
    event.respondWith(Response.redirect(`${url.href}?${s}`, 302));
    return;
  }

  const m = PER_PAGE.exec(url.pathname);
  if (!m || APP_PATH.test(m[3])) return;
  if (request.method !== "GET" && request.method !== "HEAD") return;
  // Answered here; shinylive's listener must not answer it too.
  event.stopImmediatePropagation();
  event.respondWith(serve(request, url, decodeURIComponent(m[1]), m[3]));
});
