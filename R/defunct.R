# ==============================================================================
# Defunct functions
# ==============================================================================
#
# The vscode backend (hal-bridge, a Positron extension using vscode.lm) was
# removed: Positron 2026.12 stopped bundling GitHub Copilot Chat, which
# supplied its models. These stubs keep old scripts from failing with a bare
# "could not find function"; they can be deleted in a later release.

#' Defunct: the hal-bridge (vscode) backend was removed
#'
#' `hal_install_bridge()` and `hal_bridge_status()` belonged to the vscode
#' backend, which talked to Positron's `vscode.lm` API through the hal-bridge
#' extension. Positron 2026.12 stopped bundling GitHub Copilot Chat, which
#' supplied the models behind `vscode.lm`, so the backend had nothing to use
#' and was removed. Both functions now stop with an error.
#'
#' Use the copilot backend instead: it works in Positron (and anywhere else)
#' with the same GitHub Copilot subscription. Run
#' `hal_configure(backend = "copilot")`, then [hal_setup()].
#'
#' @param ... Ignored.
#' @return Does not return; always errors.
#' @seealso [hal_setup()], [hal_configure()]
#' @name hal-defunct
#' @keywords internal
NULL

.hal_bridge_defunct <- function(fn) {
  .Defunct(
    msg = paste0(
      "`", fn, "()` was removed with hal's vscode backend: Positron no longer ",
      "bundles GitHub Copilot Chat, which supplied its models. ",
      "Use hal_configure(backend = \"copilot\"); it works in Positron with the ",
      "same Copilot subscription. See help(\"hal-defunct\")."
    )
  )
}

#' @rdname hal-defunct
#' @export
hal_install_bridge <- function(...) .hal_bridge_defunct("hal_install_bridge")

#' @rdname hal-defunct
#' @export
hal_bridge_status <- function(...) .hal_bridge_defunct("hal_bridge_status")
