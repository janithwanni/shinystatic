// The "pyodide" runtime: CPython (Pyodide) inside the webR worker, for the
// reticulate shim (shims/reticulate). A classic script, loaded with
// importScripts(), so the shim can call it synchronously.
//
// Only booting is asynchronous (download and compile Pyodide, load the
// packages, run gallery.py). After that every call is a plain function call:
// Pyodide runs in this same worker, so py_run_string(), import() and np$mean()
// answer at once, as reticulate does. The gallery waits for the boot before it
// sources app.R (the shinylive.js boot patch, builder/R/export.R), so an app
// may call import("numpy") at its top level.
//
//   __galleryPy.boot(indexURL, packages, helperURL) -> "pending" | "ready" | "error: …"
//   __galleryPy.state()                             -> the same, without starting
//   __galleryPy.op(name, json, cwd)                 -> JSON (see gallery.py)
//
// Python sees R's files: webR's own file system (globalThis.Module.FS, in this
// same worker) is mounted into Pyodide's with Emscripten's PROXYFS at the same
// paths, and every op runs in R's working directory. So pd.read_csv("data.csv")
// reads the file R sees, and plt.savefig("plot.png") writes one R can read.
globalThis.__galleryPy = globalThis.__galleryPy || (function () {
  const st = { state: "idle", error: null, py: null, dispatch: null, ms: null, cwd: null, mounts: [] };
  const R_DIRS = ["/home/web_user", "/tmp"];
  const view = () => (st.state === "error" ? "error: " + st.error : st.state);

  return {
    boot(indexURL, packages, helperURL) {
      if (st.state !== "idle") return view();
      st.state = "pending";
      const t0 = Date.now();
      (async () => {
        // Synchronous in a classic worker; defines loadPyodide().
        if (typeof globalThis.loadPyodide !== "function") importScripts(indexURL + "pyodide.js");
        const helper = fetch(helperURL).then((r) => {
          if (!r.ok) throw new Error(`could not load ${helperURL}: ${r.status}`);
          return r.text();
        });
        const py = await globalThis.loadPyodide({
          indexURL,
          // Python runs in webR's worker, which has no DOM: matplotlib's default
          // Pyodide backend draws into the page, so files (savefig) it is.
          env: { MPLBACKEND: "Agg" },
          // Python's own prints during the boot go to the console; during an op
          // gallery.py captures them and R prints them.
          stdout: (s) => console.log(s),
          stderr: (s) => console.warn(s),
        });
        if (packages && packages.length) await py.loadPackage(packages, { messageCallback: () => {} });
        const rfs = globalThis.Module && globalThis.Module.FS;
        const PROXYFS = py.FS.filesystems && py.FS.filesystems.PROXYFS;
        if (rfs && PROXYFS) {
          for (const dir of R_DIRS) {
            try {
              if (!rfs.analyzePath(dir).exists) continue;
              if (!py.FS.analyzePath(dir).exists) py.FS.mkdirTree(dir);
              py.FS.mount(PROXYFS, { root: dir, fs: rfs }, dir);
              st.mounts.push(dir);
            } catch (e) {
              console.warn(`pyodide runtime: could not share ${dir} with Python: ${e}`);
            }
          }
        }
        py.runPython(await helper, { filename: "gallery.py" });
        st.dispatch = py.globals.get("_gallery_dispatch");
        st.py = py;
        st.ms = Date.now() - t0;
        st.state = "ready";
      })().catch((e) => {
        st.state = "error";
        st.error = String((e && e.message) || e);
      });
      return view();
    },

    state() {
      return view();
    },

    info() {
      return JSON.stringify({ state: view(), ms: st.ms, version: st.py ? st.py.version : null, mounts: st.mounts });
    },

    op(name, json, cwd) {
      if (st.state !== "ready") {
        return JSON.stringify({
          error: st.state === "error"
            ? `Python could not start in the browser: ${st.error}`
            : "Python is still starting in the browser (reticulate shim); this call came before the boot finished",
        });
      }
      if (cwd && cwd !== st.cwd) {
        try {
          st.py.FS.chdir(cwd);
          st.cwd = cwd;
        } catch (e) {
          /* a folder Python cannot see: stay where it is */
        }
      }
      return st.dispatch(name, json);
    },
  };
})();
