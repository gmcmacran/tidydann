# CRAN allows at most two cores during checks. dann's prediction loop is
# parallelized, so cap it for the whole test suite.
tidydann::tidydann_set_threads(2)

# torchdann is optional. When it can run, cap torch's thread pool as well.
torch_usable <- requireNamespace("torchdann", quietly = TRUE) &&
  torchdann::dann_torch_available()
if (torch_usable) {
  torchdann::dann_set_threads(2)
}
rm(torch_usable)
