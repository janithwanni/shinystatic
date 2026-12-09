// Appended to the exported shinylive-sw.js by the build. Answers the rJava
// shim's synchronous XHRs (POST .../__jvm/<token>) by forwarding them to the
// page's JVM worker over the MessagePort that page registered for <token>.
// Ports live in a global and are lost when the browser stops an idle service
// worker; the page is then asked for a new one (shinylive keeps its own app
// ports the same way).
(() => {
  const ports = new Map(); // token -> MessagePort
  const waiting = new Map(); // token -> [resolve]
  const pending = new Map(); // call id -> resolve
  let next = 0;

  self.addEventListener("message", (e) => {
    const d = e.data;
    if (!d || d.type !== "jvm-port" || !e.ports[0]) return;
    const port = e.ports[0];
    port.onmessage = (m) => {
      const done = pending.get(m.data.id);
      pending.delete(m.data.id);
      if (done) done(m.data);
    };
    ports.set(d.token, port);
    for (const f of waiting.get(d.token) || []) f(port);
    waiting.delete(d.token);
  });

  async function portFor(token) {
    if (ports.has(token)) return ports.get(token);
    const got = new Promise((resolve) => {
      if (!waiting.has(token)) waiting.set(token, []);
      waiting.get(token).push(resolve);
    });
    for (const c of await self.clients.matchAll({ type: "window", includeUncontrolled: true })) {
      c.postMessage({ type: "jvm-port-wanted", token });
    }
    const timeout = new Promise((resolve) => setTimeout(() => resolve(null), 15000));
    return Promise.race([got, timeout]);
  }

  const reply = (body, status = 200) =>
    new Response(JSON.stringify(body), { status, headers: { "content-type": "application/json" } });

  self.addEventListener("fetch", (event) => {
    const m = /\/__jvm\/([^/?]+)$/.exec(new URL(event.request.url).pathname);
    if (!m || event.request.method !== "POST") return;
    event.respondWith(
      (async () => {
        const msg = await event.request.json();
        const port = await portFor(m[1]);
        if (!port) return reply({ ok: false, error: "no JVM for this page (reload the page)" }, 503);
        const id = ++next;
        const answer = await new Promise((resolve) => {
          pending.set(id, resolve);
          port.postMessage({ ...msg, id });
        });
        return reply(answer);
      })(),
    );
  });
})();
