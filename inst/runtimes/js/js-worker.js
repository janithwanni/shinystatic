// The js runtime's worker, started by js-host.js in the app's page. R blocks the
// webR worker while it waits for an answer, so the contexts cannot live there:
// they live here (index.js), and the service worker forwards R's synchronous
// requests over a MessagePort (sw-runtime.js).
//
// On a port: {id, op, ...args} -> {id, ok: true, value} or {id, ok: false, error};
// `id` numbers the request (set by the service worker).

const mod = import(new URL("./index.js", self.location.href).href).then((m) => m.default);

const text = (e) => {
  try {
    return String((e && e.message) || e);
  } catch {
    return "error";
  }
};

self.onmessage = (e) => {
  if ((e.data || {}).type !== "port") return;
  const port = e.ports[0];
  port.onmessage = async (m) => {
    const { id, op, ...args } = m.data;
    try {
      const value = await (await mod).call(null, op, args);
      port.postMessage({ id, ok: true, value });
    } catch (err) {
      port.postMessage({ id, ok: false, error: text(err) });
    }
  };
};
