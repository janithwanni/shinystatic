// The JVM's own worker. It is started by jvm-host.js in the app's page, never by
// the webR worker: R blocks its worker while it waits for an answer, so a JVM
// living there could never answer. A classic worker, because CheerpJ's loader is
// a classic script (importScripts); the backend module comes in with import().
//
// Messages:
//   {type: "init", spec}       boot the JVM (see index.js init())
//   {type: "port"} + port      a channel the service worker forwards calls on;
//                              a restarted service worker asks for a new one
// On a port: {id, op: "status"} -> boot state, {id, op: "call", call} -> result.

let mod = null;
let boot = { state: "pending" };
let booted = null;

async function start(spec) {
  mod = (await import(new URL("./index.js", self.location.href).href)).default;
  const t0 = performance.now();
  const info = await mod.init(spec);
  info.ms = Math.round(performance.now() - t0);
  return info;
}

function text(e) {
  try {
    return String((e && e.message) || e);
  } catch {
    return "error";
  }
}

async function answer(msg) {
  if (msg.op === "status") return boot;
  if (msg.op === "call") {
    await booted;
    if (boot.state !== "ready") throw new Error(`the JVM did not start: ${boot.error || boot.state}`);
    return mod.call(msg.call);
  }
  throw new Error(`unknown op ${msg.op}`);
}

self.onmessage = (e) => {
  const data = e.data || {};
  if (data.type === "init" && !booted) {
    booted = start(data.spec).then(
      (info) => {
        boot = { state: "ready", info };
      },
      (err) => {
        boot = { state: "error", error: text(err) };
      },
    );
  } else if (data.type === "port") {
    const port = e.ports[0];
    port.onmessage = (m) => {
      const msg = m.data;
      answer(msg).then(
        (value) => port.postMessage({ id: msg.id, ok: true, value }),
        // ex: the Java exception, kept as a handle (RJ.java), for .jgetEx() and $jobj.
        (err) => port.postMessage({ id: msg.id, ok: false, error: text(err), ex: err?.ex ?? null }),
      );
    };
  }
};
