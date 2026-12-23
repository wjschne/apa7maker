# Puts pandoc's browser version in converter/, where the "Start from a Word
# paper" box looks for it. It is 58 MB, so it is fetched rather than kept in
# the repository. The website's workflow runs this, and so should you, once,
# to try that box in a local run:
#
#   Rscript dev/get-pandoc.R
#
# To move to a newer pandoc, change the version and both checksums, and
# compare converter/pandoc.js with the one in pandoc's wasm/ folder (see
# converter/README.md).
version <- "3.10"
zip_sha256 <- "e0865674db6fa2698d29811ca2fcb91ab00a2f8b7d0220eae4ea28405d9cab2b"
wasm_sha256 <- "b47c9de52b5b45f103c2dac6fea52591aeafe3dd6cafed13331b67575233a2ff"

target <- file.path("converter", "pandoc.wasm")
stopifnot("Run this from the app's folder" = dir.exists("converter"))
sha256 <- function(path) unname(tools::sha256sum(path))

if (file.exists(target) && identical(sha256(target), wasm_sha256)) {
  message("pandoc ", version, " is already in converter/")
} else {
  options(timeout = 600)
  folder <- tempfile("pandoc")
  dir.create(folder)
  zip <- file.path(folder, "pandoc.zip")
  download.file(
    paste0("https://github.com/jgm/pandoc/releases/download/", version,
           "/pandoc-", version, ".wasm.zip"),
    zip, mode = "wb")
  if (!identical(sha256(zip), zip_sha256)) {
    stop("The file downloaded is not the pandoc ", version, " expected.")
  }
  files <- utils::unzip(zip, exdir = folder)
  wasm <- files[basename(files) == "pandoc.wasm"]
  stopifnot(length(wasm) == 1, identical(sha256(wasm), wasm_sha256),
            file.copy(wasm, target, overwrite = TRUE))
  message("pandoc ", version, " is in converter/")
}
