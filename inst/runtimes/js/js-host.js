// Runs in the app's page (added to index.html by the build). Starts the js
// runtime's worker and gives the service worker a MessagePort to it, keyed by a
// token unique to this page. The V8 shim makes its synchronous calls to
// .../__js/<token>, which the service worker forwards (sw-runtime.js).
//
//   <script src="runtimes/js/js-host.js"></script>
(function () {
  const here = new URL(".", document.currentScript.src);
  // One token per page, shared by every runtime and by start.js, which puts it
  // in the address webR loads from; R reads it there (runtime_prelude()).
  const token = (window.__shinystaticToken = window.__shinystaticToken ||
    (crypto.randomUUID && crypto.randomUUID()) || String(Math.random()).slice(2));
  const url = new URL(`__js/${token}`, window.location.href).href;
  const worker = new Worker(new URL("js-worker.js", here));
  window.__shinystaticJs = { token, url, worker };

  const sendPort = (sw) => {
    const ch = new MessageChannel();
    worker.postMessage({ type: "port" }, [ch.port1]);
    sw.postMessage({ type: "runtime-port", kind: "js", token }, [ch.port2]);
  };
  if (!("serviceWorker" in navigator)) return;
  // A restarted service worker has lost its ports and asks for this page's again.
  navigator.serviceWorker.addEventListener("message", (e) => {
    if (e.data && e.data.type === "runtime-port-wanted" && e.data.kind === "js" && e.data.token === token && navigator.serviceWorker.controller) {
      sendPort(navigator.serviceWorker.controller);
    }
  });
  if (navigator.serviceWorker.controller) sendPort(navigator.serviceWorker.controller);
  else navigator.serviceWorker.addEventListener("controllerchange", () => sendPort(navigator.serviceWorker.controller), { once: true });
})();
