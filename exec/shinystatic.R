#!/usr/bin/env Rapp
#| name: shinystatic
#| title: Static sites from Shiny apps
#| description: >-
#|   Turn Shiny apps into folders of static files that run entirely in the
#|   browser (shinylive + webR). Apps that use rJava, reticulate or V8 run
#|   unchanged, on a JVM, Python and JavaScript in the page. Per-app settings
#|   live in _shinystatic.yml next to app.R.
#| examples:
#|   - shinystatic assess myapp
#|   - shinystatic export myapp --dest site
#|   - shinystatic export app1 app2 --dest site --clean
#|   - shinystatic serve site
#|   - shinystatic doctor

# Hints in messages are written as commands to type here, not R calls.
options(shinystatic.cli = TRUE)

switch(
  "",

  #| title: Export apps into a static site
  #| description: >-
  #|   Each app goes into <dest>/<id>/, next to one shared copy of shinylive
  #|   and its packages. Apps already in <dest> are kept unless --clean.
  export = {
    #| description: App folders (each with app.R, or ui.R and server.R), the current folder if none.
    apps... <- NULL
    #| description: The site folder to write.
    #| short: o
    dest <- "site"
    #| description: Empty the site folder first.
    clean <- FALSE
    res <- shinystatic::export(if (length(apps...)) apps... else ".", dest = dest, clean = clean)
    if (any(vapply(res, function(r) identical(r$status, "blocked"), logical(1)))) quit(status = 1)
  },

  #| title: Check what would stop apps running in the browser
  #| description: >-
  #|   Packages with no WebAssembly build, functions that need a server,
  #|   runtimes an app needs (Java, Python, V8), files over the host's limits.
  #|   Nothing is exported.
  assess = {
    #| description: App folders, the current folder if none.
    apps... <- NULL
    res <- shinystatic::assess(if (length(apps...)) apps... else ".")
    if (any(vapply(res, function(r) identical(r$status, "blocked"), logical(1)))) quit(status = 1)
  },

  #| title: Serve a site folder on localhost
  #| description: >-
  #|   shinylive needs a service worker, which browsers allow only on https and
  #|   on localhost.
  serve = {
    #| description: The site folder.
    #| required: false
    site <- NULL
    #| description: Port to listen on.
    #| short: p
    port <- 8008L
    #| description: Path to serve the site under, e.g. /myrepo/ as on GitHub Pages.
    base <- "/"
    shinystatic::serve(if (is.null(site)) "site" else site, port = port, base = base)
  },

  #| title: Check the tools the build uses
  #| description: >-
  #|   R, network access to webR's packages, git, Node.js, npm, Google Chrome
  #|   and Docker: what each is for, and how to get the ones that are missing.
  doctor = {
    res <- shinystatic::doctor()
    if (any(res$status == "missing")) quit(status = 1)
  }
)
