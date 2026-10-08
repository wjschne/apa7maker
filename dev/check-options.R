#!/usr/bin/env Rscript
#
# Says where apa7maker and apaquarto have drifted apart.
#
# apaquarto documents its options in options.yml and declares their defaults
# in _extensions/apaquarto/_extension.yml. This app offers them, and falls
# behind whenever apaquarto gains one. The ledger of what the app offers is
# dev/options-coverage.yml; this script reads the three of them together and
# reports:
#
#   1. documented, not in the app  --- apaquarto has moved on
#   2. in the ledger, not documented --- apaquarto dropped or renamed one
#   3. named in the ledger, missing from app.R --- the ledger went stale
#   4. declared by the extension, not documented --- a gap in options.yml
#
# Run it from anywhere:
#
#     Rscript dev/check-options.R
#     Rscript dev/check-options.R --apaquarto=../../packages/apaquarto
#
# apaquarto is looked for in APAQUARTO_DIR, then in the usual places beside
# this repo, and failing that its two files are read from GitHub. Pass
# --offline to stop rather than reach for the network.
#
# It exits 1 when anything in group 1, 2 or 3 is found, so that it can stand
# as a check in CI; group 4 is apaquarto's business and is reported without
# failing.

suppressPackageStartupMessages({
  if (!requireNamespace("yaml", quietly = TRUE)) {
    stop("The yaml package is needed to run this check.", call. = FALSE)
  }
})

args <- commandArgs(trailingOnly = TRUE)
offline <- "--offline" %in% args
arg_value <- function(flag) {
  hit <- grep(paste0("^", flag, "="), args, value = TRUE)
  if (length(hit) == 0) NULL else sub(paste0("^", flag, "="), "", hit[1])
}

# This script's own directory, so that the app and the ledger are found
# whatever the working directory is.
this_file <- local({
  hit <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(hit)) normalizePath(sub("^--file=", "", hit[1])) else NA_character_
})
repo <- if (is.na(this_file)) getwd() else dirname(dirname(this_file))

RAW <- "https://raw.githubusercontent.com/wjschne/apaquarto/main"

# apaquarto's two files, from a local checkout when there is one.
apaquarto_sources <- function() {
  candidates <- c(
    arg_value("--apaquarto"),
    Sys.getenv("APAQUARTO_DIR", unset = NA),
    file.path(dirname(repo), "apaquarto"),
    file.path(dirname(dirname(repo)), "packages", "apaquarto"),
    file.path(dirname(dirname(repo)), "apaquarto")
  )
  candidates <- candidates[!is.na(candidates) & nzchar(candidates)]
  for (dir in candidates) {
    options_yml <- file.path(dir, "options.yml")
    if (file.exists(options_yml)) {
      return(list(
        where = normalizePath(dir),
        options = options_yml,
        extension = file.path(dir, "_extensions", "apaquarto", "_extension.yml")
      ))
    }
  }
  if (offline) {
    stop(
      "apaquarto was not found. Give it with --apaquarto=<path> or set ",
      "APAQUARTO_DIR.",
      call. = FALSE
    )
  }
  list(
    where = RAW,
    options = file.path(RAW, "options.yml"),
    extension = file.path(RAW, "_extensions", "apaquarto", "_extension.yml")
  )
}

# The options options.yml documents, as group/name. An entry written as a
# `term` names no one option --- it is a note about several at once --- and
# is passed over.
documented_options <- function(path) {
  groups <- tryCatch(yaml::read_yaml(path), error = function(e) {
    stop(
      "options.yml could not be read from\n  ", path, "\n",
      if (grepl("^https", path))
        paste0(
          "The published apaquarto may not carry it yet. Point at a local\n",
          "checkout with --apaquarto=<path>, or set APAQUARTO_DIR.\n"
        )
      else
        "",
      call. = FALSE
    )
  })
  keys <- character(0)
  for (group in names(groups)) {
    for (entry in groups[[group]]) {
      if (!is.null(entry$name)) {
        keys <- c(keys, paste0(group, "/", entry$name))
      }
    }
  }
  keys
}

# The fields the extension declares for every format, which is the nearest
# thing apaquarto has to a list of what it really reads. Nested blocks and
# the filter list are not options a document sets, so they are left out.
declared_fields <- function(path) {
  extension <- tryCatch(yaml::read_yaml(path), error = function(e) NULL)
  common <- tryCatch(extension$contributes$formats$common, error = function(e) NULL)
  if (!is.list(common)) {
    return(character(0))
  }
  names(common)[!vapply(common, is.list, logical(1))]
}

src <- apaquarto_sources()
documented <- documented_options(src$options)
declared <- declared_fields(src$extension)

ledger_path <- file.path(repo, "dev", "options-coverage.yml")
ledger <- yaml::read_yaml(ledger_path)
offered <- unlist(ledger$offered)
not_offered <- names(ledger$`not-offered`)
known_undocumented <- c(
  names(ledger$`undocumented-but-written`),
  unlist(ledger$`quarto-defaults`)
)
accounted <- c(names(offered), not_offered)

app <- paste(
  readLines(file.path(repo, "app.R"), warn = FALSE, encoding = "UTF-8"),
  collapse = "\n"
)

# 1 and 2: the two directions of the ledger against the documentation.
missing_from_app <- setdiff(documented, accounted)
stale_entries <- setdiff(accounted, documented)

# 3: an input the ledger names that app.R has not got. The inputs built from
# the word tables are named `language-<key>` and never written out in full,
# so those are checked against the tables instead of against the file.
word_table_keys <- unlist(regmatches(
  app,
  gregexpr('(?<=\n  ")[a-z][a-z0-9-]*(?=",)', app, perl = TRUE)
))
has_input <- function(id) {
  if (grepl("^language-", id) &&
      sub("^language-", "", id) %in% word_table_keys) {
    return(TRUE)
  }
  grepl(paste0('"', id, '"'), app, fixed = TRUE) ||
    grepl(paste0("input$`", id, "`"), app, fixed = TRUE) ||
    grepl(paste0("input$", id), app, fixed = TRUE)
}
unknown_inputs <- unique(offered[!vapply(offered, has_input, logical(1))])

# 4: what the extension declares and options.yml never says.
documented_names <- unique(sub("^[^/]+/", "", documented))
undocumented <- setdiff(declared, c(documented_names, known_undocumented))

say <- function(...) cat(..., "\n", sep = "")
bullet <- function(x) if (length(x)) say("    ", paste(sort(x), collapse = "\n    "))

say("apaquarto: ", src$where)
say("documented options: ", length(documented),
    "   offered: ", length(offered),
    "   not offered on purpose: ", length(not_offered))
say("")

problems <- 0

if (length(missing_from_app)) {
  problems <- problems + length(missing_from_app)
  say("Documented by apaquarto, not in the app (", length(missing_from_app), "):")
  bullet(missing_from_app)
  say("")
}

if (length(stale_entries)) {
  problems <- problems + length(stale_entries)
  say("In the ledger, no longer documented by apaquarto (",
      length(stale_entries), "):")
  bullet(stale_entries)
  say("")
}

if (length(unknown_inputs)) {
  problems <- problems + length(unknown_inputs)
  say("Named in the ledger, not found in app.R (", length(unknown_inputs), "):")
  bullet(unknown_inputs)
  say("")
}

if (length(undocumented)) {
  say("Declared in _extension.yml, not documented in options.yml (",
      length(undocumented), "):")
  bullet(undocumented)
  say("  These are apaquarto's to document; they do not fail this check.")
  say("")
}

if (problems == 0) {
  say("In step with apaquarto.")
  quit(status = 0)
}

say(problems, " to settle.")
quit(status = 1)
