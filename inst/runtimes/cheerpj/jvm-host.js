// Runs in the app's page (added to index.html by the build). Starts the JVM
// worker while webR boots, and gives the service worker a MessagePort to it,
// keyed by a token unique to this page, so two tabs never share a JVM.
// The rJava shim makes its synchronous calls to .../__jvm/<token>, which the
// service worker forwards (sw-runtime.js).
//
//   <script src="runtimes/cheerpj/jvm-host.js" data-config="runtimes/cheerpj/jvm.json"></script>
(function () {
  const script = document.currentScript;
  const here = new URL(".", script.src);
  const config = new URL(script.dataset.config || "jvm.json", here);
  // One token per page, shared by every runtime and by start.js, which puts it
  // in the address webR loads from; R reads it there (runtime_prelude()).
  const token = (window.__shinystaticToken = window.__shinystaticToken ||
    (crypto.randomUUID && crypto.randomUUID()) || String(Math.random()).slice(2));
  const url = new URL(`__jvm/${token}`, window.location.href).href;
  const worker = new Worker(new URL("jvm-worker.js", here));
  window.__shinystaticJvm = { token, url, worker };

  fetch(config)
    .then((r) => r.json())
    .then((spec) => {
      // Paths in jvm.json are relative to the runtime folder (apps/<id>/runtimes/cheerpj/),
      // so the same file works from the app page and from its edit/ page.
      spec.appBase = new URL(spec.appBase || "../../", here).href;
      spec.rj = new URL(spec.rj || "rj/rj.jar", here).href;
      worker.postMessage({ type: "init", spec });
    })
    .catch((e) => console.error("shinystatic: cannot read the JVM config", e));

  const sendPort = (sw) => {
    const ch = new MessageChannel();
    worker.postMessage({ type: "port" }, [ch.port1]);
    sw.postMessage({ type: "runtime-port", kind: "jvm", token }, [ch.port2]);
  };
  if (!("serviceWorker" in navigator)) return;
  // A restarted service worker has lost its ports and asks for this page's again.
  navigator.serviceWorker.addEventListener("message", (e) => {
    if (e.data && e.data.type === "runtime-port-wanted" && e.data.kind === "jvm" && e.data.token === token && navigator.serviceWorker.controller) {
      sendPort(navigator.serviceWorker.controller);
    }
  });
  if (navigator.serviceWorker.controller) sendPort(navigator.serviceWorker.controller);
  else navigator.serviceWorker.addEventListener("controllerchange", () => sendPort(navigator.serviceWorker.controller), { once: true });
})();
