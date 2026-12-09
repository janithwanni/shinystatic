# Shared by the e2e apps (copied into each one by e2e/setup.sh).
# check(name, expr, expect): one line "name: ok: value" when expr gives expect
# (all.equal), or "name: error: ..." otherwise. The probe reads these lines.
check <- function(name, expr, expect) {
  got <- tryCatch(expr, error = function(e) structure(list(msg = conditionMessage(e)), class = "check_error"))
  if (inherits(got, "check_error")) return(sprintf("%s: error: %s", name, gsub("\n", " ", got$msg)))
  show <- function(x) paste(utils::capture.output(utils::str(x, give.attr = FALSE)), collapse = " ")
  if (!missing(expect) && !isTRUE(all.equal(got, expect, check.attributes = FALSE, tolerance = 1e-6))) {
    return(sprintf("%s: error: got %s; expected %s", name, show(got), show(expect)))
  }
  sprintf("%s: ok: %s", name, substr(gsub("\\s+", " ", show(got)), 1, 120))
}
