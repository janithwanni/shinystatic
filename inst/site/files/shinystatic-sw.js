// shinystatic's service worker: shinylive's, unchanged, plus shinystatic's own
// routes. Those are imported first, so their fetch listeners run before
// shinylive's and can answer a request before it does.
//   shinystatic/sw-runtime.js  synchronous calls from R to the page's runtimes
//   shinystatic/sw-site.js     per-page addresses and the app's query string
import "./shinystatic/sw-runtime.js";
import "./shinystatic/sw-site.js";
import "./shinylive-sw.js";
