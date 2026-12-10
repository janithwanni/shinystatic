// CheerpJ backend: a JVM in its own worker, answering R synchronously.
//
// R cannot wait on another thread without SharedArrayBuffer, but a dedicated
// worker can make a synchronous XHR, and the page's service worker can answer it
// after an asynchronous wait. So the JVM runs in jvm-worker.js (this module),
// the webR worker blocks on a sync XHR per call, and the service worker
// (../sw-runtime.js) forwards each call here over a MessagePort and returns the reply.
// One call costs ~0.3 ms on top of the Java work. See plans/generalize.md.
//
// Every call goes through shinystatic.RJ (rj/rj.jar, always on the class path):
// arguments arrive as typed JSON (objects as handle ids), overloads
// are resolved by reflection as rJava does, failures come back as text, and
// Java objects stay in RJ's handle table; R holds their integer ids.

const LOADER = "https://cjrtnc.leaningtech.com/5.0/loader.js";

let library = null;
let RJ = null;

// CheerpJ is single-threaded: a Java call made while one is running fails with
// "Java code still running". The service worker may deliver calls from several
// R sessions at once, so they queue here.
let chain = Promise.resolve();
function serialize(run) {
  const p = chain.then(run);
  chain = p.then(() => {}, () => {});
  return p;
}

function assert(cond, message) {
  if (!cond) throw new Error(`cheerpj: ${message}`);
}

// CheerpJ reads the site's files through its own root, mounted at /app: a jar at
// <site>/apps/<id>/files/x.jar is /app/apps/<id>/files/x.jar to the JVM.
function toAppPath(url) {
  let path;
  try {
    path = new URL(url).pathname;
  } catch {
    path = url;
  }
  return path.startsWith("/app/") ? path : `/app${path.startsWith("/") ? "" : "/"}${path}`;
}

async function loadLoader() {
  if (typeof cheerpjInit === "function") return;
  if (typeof importScripts === "function") {
    importScripts(LOADER);
  } else {
    (0, eval)(await (await fetch(LOADER)).text());
  }
  assert(typeof cheerpjInit === "function", `could not load ${LOADER}`);
}

async function fetchBytes(url) {
  const res = await fetch(url, { cache: "force-cache" });
  assert(res.ok, `${res.status} for ${url}`);
  return new Uint8Array(await res.arrayBuffer());
}

// A CheerpJ error object is not a JS Error, and String() on it can throw.
function reason(error) {
  if (!error) return "unknown error";
  if (typeof error === "string") return error;
  try {
    if (typeof error.message === "string" && error.message) return error.message;
  } catch {
    // a Java object where a message was expected
  }
  try {
    return String(error);
  } catch {
    return "Java error object";
  }
}

// Packages are plain objects and must not be awaited; only the class is a promise.
async function aclass(name) {
  let node = library;
  for (const part of name.split(".")) {
    node = node?.[part];
    assert(node !== null && node !== undefined, `cannot resolve class ${name}`);
  }
  return typeof node.then === "function" ? await node : node;
}

// options.files: [{url, path}] or [{manifest: url}] (a JSON {files: [{url, path}]}).
// Entries that share a path are one file split into parts, concatenated in order.
async function expandFiles(files, base) {
  const abs = (u) => (/^[a-z]+:|^\//.test(u) ? u : base + u);
  const out = [];
  for (const entry of files) {
    if (entry && entry.manifest) {
      const url = abs(entry.manifest);
      const doc = JSON.parse(new TextDecoder().decode(await fetchBytes(url)));
      const dir = url.replace(/[^/]*$/, "");
      for (const f of doc.files || []) out.push({ path: f.path, url: /^[a-z]+:|^\//.test(f.url) ? f.url : dir + f.url });
    } else if (entry) {
      out.push({ path: entry.path || `/str/${entry.name}`, url: abs(entry.url) });
    }
  }
  return out;
}

function concatBytes(chunks) {
  if (chunks.length === 1) return chunks[0];
  const out = new Uint8Array(chunks.reduce((n, c) => n + c.length, 0));
  let at = 0;
  for (const c of chunks) {
    out.set(c, at);
    at += c.length;
  }
  return out;
}

export default {
  name: "cheerpj",

  capabilities() {
    return { reflection: true, threads: false, jni: false, synchronous: true };
  },

  // spec: { appBase, options: { jars: [...], files: [...], version }, rj: url of rj.jar }
  async init(spec) {
    const options = spec.options || {};
    const appBase = spec.appBase || "";
    const jars = [spec.rj, ...(options.jars || [])]
      .filter(Boolean)
      .map((j) => toAppPath(/^[a-z]+:|^\//.test(j) ? j : appBase + j));
    const timings = {};
    let t0 = performance.now();
    const lap = (name) => {
      const now = performance.now();
      timings[name] = Math.round(now - t0);
      t0 = now;
    };
    await loadLoader();
    // status "none": there is no document in a worker to draw progress into.
    await cheerpjInit({ version: Number(options.version || 8), status: "none" });
    lap("jvm");
    library = await cheerpjRunLibrary(jars.join(":"));
    RJ = await aclass("shinystatic.RJ");
    lap("jars");
    // Data the JVM reads. JavaScript can only put files into /str, which has no
    // sub-directories and which Java cannot write to; a file whose `path` is
    // elsewhere (/files/<store>/edges) is put into /str under a flat name and
    // copied into place by Java, so the app's Java code can also write next to it
    // (GraphHopper takes a lock file in its store). Entries that share a path are
    // one file split into parts, joined in order.
    const entries = await expandFiles(options.files || [], appBase);
    const groups = new Map();
    for (const e of entries) {
      if (!groups.has(e.path)) groups.set(e.path, []);
      groups.get(e.path).push(e);
    }
    const fetched = await Promise.all(
      [...groups].map(async ([path, parts]) => [path, concatBytes(await Promise.all(parts.map((p) => fetchBytes(p.url))))]),
    );
    lap("download");
    let copied = 0;
    for (const [path, bytes] of fetched) {
      if (path.startsWith("/str/") && path.indexOf("/", 5) < 0) {
        cheerpOSAddStringFile(path, bytes);
        continue;
      }
      const flat = `/str/_${++copied}_${path.replace(/[^A-Za-z0-9._-]/g, "_")}`;
      cheerpOSAddStringFile(flat, bytes);
      const failed = await RJ.copyFile(flat, path);
      assert(!failed, `cannot copy ${path} into place: ${failed}`);
    }
    lap("store");
    return { jars, files: groups.size, chunks: entries.length, timings };
  },

  // msg: { kind: new|static|invoke|field|sfield|class|release, cls, target: id
  //        (0 for none), name, args: "<typed JSON>", keep: bool, release: "1,2" }
  // RJ.call() never throws: it answers {"ok":..,"value"|"error":..} as a string.
  call(msg) {
    return serialize(async () => {
      assert(library, "call() before init()");
      const out = JSON.parse(
        await RJ.call(msg.kind, msg.cls ?? null, msg.target || 0, msg.name ?? null, msg.args || "[]", !!msg.keep, msg.release || ""),
      );
      if (!out.ok) throw Object.assign(new Error(out.error), { ex: out.ex });
      return out.value;
    });
  },

  async handles() {
    return serialize(() => RJ.handleCount());
  },
};
