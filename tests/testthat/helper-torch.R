# torchdann is optional (Suggests). Its engines are tested only when it is
# installed and its torch backend can actually run.
skip_if_no_torchdann <- function() {
  testthat::skip_if_not_installed("torchdann")
  testthat::skip_if_not(
    torchdann::dann_torch_available(),
    "The torch backend for torchdann is not usable."
  )
}
