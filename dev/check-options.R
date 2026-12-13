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
#   5. changed since the app last caught up with it --- apaquarto changed
#      what an option does, or its default, and the app may not know
#   6. the app's reference document differs from apaquarto's
#
# Group 6: the app builds its .docx on www/apaquarto.docx, a copy of
# apaquarto's reference document (_extensions/apaquarto/apaquarto.docx),
# which carries every APA style, the page and the running head. When
# apaquarto changes its copy, the app's Word files fall behind without any
# option changing. The copy is meant to be exact, so the two files are
# compared byte for byte, and the fix is to copy apaquarto's over the app's.
# Where the app has no www/apaquarto.docx yet the comparison is skipped.
#
# Group 5 is what the first three cannot see: an option that keeps its name
# and changes its meaning. dev/options-reviewed.yml holds, for every option
# the ledger accounts for, a fingerprint of its entry in options.yml and of
# its default in _extension.yml as they stood when the app was last brought
# into step with it. apaquarto's rule is that a change to what an option does
# or to its default changes its entry in options.yml too (dev/CONVENTIONS.md
# there), so a changed fingerprint is the cue to look at the option again.
# Once the app has caught up, record the fingerprints as they now stand:
#
#     Rscript dev/check-options.R --reviewed=suppress/suppress-author-note
#     Rscript dev/check-options.R --reviewed=all
#
# --reviewed takes keys as the report prints them, comma-separated.
#
# Run it from anywhere:
#
#     Rscript dev/check-options.R
#     Rscript dev/check-options.R --apaquarto=../../packages/apaquarto
#
# apaquarto is looked for in APAQUARTO_DIR, then in the usual places beside
# this repo, and failing that its files are read from GitHub. Pass
# --offline to stop rather than reach for the network.
#
# It exits 1 when anything in group 1, 2, 3, 5 or 6 is found, so that it can stand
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
        extension = file.path(dir, "_extensions", "apaquarto", "_extension.yml"),
        reference = file.path(dir, "_extensions", "apaquarto", "apaquarto.docx")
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
    extension = file.path(RAW, "_extensions", "apaquarto", "_extension.yml"),
    reference = file.path(RAW, "_extensions", "apaquarto", "apaquarto.docx")
  )
}

# 6: whether the app's reference document is apaquarto's, byte for byte.
# Gives "same", "differs", "no copy" (the app has none) or "unreachable"
# (apaquarto's could not be read). A copy from GitHub is downloaded as
# bytes, since a .docx is a zip.
reference_state <- function(theirs, ours) {
  if (!file.exists(ours)) {
    return("no copy")
  }
  if (grepl("^https", theirs)) {
    file <- tempfile(fileext = ".docx")
    ok <- tryCatch(
      utils::download.file(theirs, file, mode = "wb", quiet = TRUE) == 0,
      error = function(e) FALSE, warning = function(w) FALSE
    )
    if (!ok) {
      return("unreachable")
    }
    theirs <- file
  }
  if (!file.exists(theirs)) {
    return("unreachable")
  }
  if (identical(unname(tools::md5sum(theirs)), unname(tools::md5sum(ours)))) "same" else "differs"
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
  entries <- list()
  for (group in names(groups)) {
    for (entry in groups[[group]]) {
      if (!is.null(entry$name)) {
        entries[[paste0(group, "/", entry$name)]] <- entry
      }
    }
  }
  entries
}

# The defaults the extension declares for every format, by name.
declared_defaults <- function(path) {
  extension <- tryCatch(yaml::read_yaml(path), error = function(e) NULL)
  common <- tryCatch(extension$contributes$formats$common, error = function(e) NULL)
  if (!is.list(common)) list() else common
}

# A short fingerprint of an option as apaquarto documents and declares it:
# its whole entry in options.yml (the description, and a default or type
# where it gives one) and its default in _extension.yml, or the absence of
# one. Runs of white space count as one, so that rewrapping a description
# does not count as a change. No package is needed for the hash: md5sum
# reads a file, so the text is written to one --- as bytes, with no line
# ending added, since writeLines ends a line with \r\n on Windows and \n
# elsewhere, and a fingerprint recorded on one would never match on the
# other.
#
# The text is built here, field by field, rather than by yaml::as.yaml,
# whose layout could change with a release of the yaml package and turn
# every fingerprint over at once.
canonical <- function(x) {
  if (is.null(x)) return("(none)")
  flat <- unlist(x)
  if (is.null(flat)) return("(none)")
  keys <- names(flat)
  if (is.null(keys)) keys <- rep("", length(flat))
  paste(paste0(keys, "=", as.character(flat)), collapse = " ; ")
}
fingerprint <- function(entry, default) {
  text <- paste(canonical(entry), "default:", canonical(default))
  text <- trimws(gsub("[[:space:]]+", " ", text))
  file <- tempfile()
  on.exit(unlink(file))
  writeBin(charToRaw(enc2utf8(text)), file)
  substr(unname(tools::md5sum(file)), 1, 8)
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
entries <- documented_options(src$options)
documented <- names(entries)
declared <- declared_fields(src$extension)
defaults <- declared_defaults(src$extension)
current_prints <- vapply(documented, function(key) {
  fingerprint(entries[[key]], defaults[[sub("^[^/]+/", "", key)]])
}, character(1))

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

# 5: what has changed since the app last caught up with it, among the
# options the ledger accounts for and apaquarto still documents.
reviewed_path <- file.path(repo, "dev", "options-reviewed.yml")
reviewed <- if (file.exists(reviewed_path)) yaml::read_yaml(reviewed_path) else list()
if (is.null(reviewed)) reviewed <- list()
watched <- intersect(accounted, documented)

# --reviewed records the fingerprints as they stand now, for the keys named
# or for all of them, and the check then runs against what it recorded.
asked <- arg_value("--reviewed")
if (!is.null(asked)) {
  keys <- if (identical(asked, "all")) watched else trimws(strsplit(asked, ",")[[1]])
  unknown <- setdiff(keys, watched)
  if (length(unknown)) {
    stop("Not an option the ledger accounts for: ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }
  for (key in keys) reviewed[[key]] <- unname(current_prints[[key]])
  reviewed <- reviewed[sort(names(reviewed))]
  writeLines(c(
    "# How apaquarto documented and declared each option when apa7maker was",
    "# last brought into step with it: a fingerprint of its entry in",
    "# options.yml and of its default in _extension.yml. Written by",
    "# dev/check-options.R --reviewed; see the head of that script.",
    "",
    # Quoted: a fingerprint of all digits, or digits round an e, is a
    # number to yaml, and would never match again.
    sprintf("%s: \"%s\"", names(reviewed), unlist(reviewed))
  ), reviewed_path, useBytes = TRUE)
  cat("Recorded ", length(keys), " fingerprint", if (length(keys) != 1) "s",
      " in dev/options-reviewed.yml.\n\n", sep = "")
}

never_reviewed <- setdiff(watched, names(reviewed))
changed <- watched[vapply(watched, function(key) {
  !is.null(reviewed[[key]]) && !identical(reviewed[[key]], current_prints[[key]])
}, logical(1))]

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

if (length(changed)) {
  problems <- problems + length(changed)
  say("Changed in apaquarto since the app last caught up with it (",
      length(changed), "):")
  for (key in sort(changed)) {
    entry <- entries[[key]]
    default <- defaults[[sub("^[^/]+/", "", key)]]
    say("    ", key, "  (input: ", if (key %in% names(offered)) offered[[key]]
        else "not offered", ")")
    if (!is.null(entry$description)) {
      text <- strwrap(gsub("[[:space:]]+", " ", entry$description), 68)
      say("        ", paste(text, collapse = "\n        "))
    }
    say("        _extension.yml default: ",
        if (is.null(default)) "none" else format(default))
  }
  say("  Bring the app into step, then record it with --reviewed=<key>.")
  say("")
}

if (length(never_reviewed)) {
  problems <- problems + length(never_reviewed)
  say("Accounted for in the ledger, no fingerprint recorded (",
      length(never_reviewed), "):")
  bullet(never_reviewed)
  say("  Record them with --reviewed=<key> once the app handles them.")
  say("")
}

if (length(undocumented)) {
  say("Declared in _extension.yml, not documented in options.yml (",
      length(undocumented), "):")
  bullet(undocumented)
  say("  These are apaquarto's to document; they do not fail this check.")
  say("")
}

reference <- reference_state(src$reference, file.path(repo, "www", "apaquarto.docx"))
if (reference == "differs") {
  problems <- problems + 1
  say("www/apaquarto.docx is not apaquarto's reference document:")
  say("    apaquarto has changed _extensions/apaquarto/apaquarto.docx since the")
  say("    app's copy was taken, so the app's .docx no longer matches apaquarto's.")
  say("  Copy apaquarto's over it, and check the app's .docx still builds.")
  say("")
} else if (reference == "no copy") {
  say("www/apaquarto.docx is not here, so the reference document was not compared.")
  say("")
} else if (reference == "unreachable") {
  say("apaquarto's reference document could not be read, so it was not compared.")
  say("")
}

if (problems == 0) {
  say("In step with apaquarto.")
  quit(status = 0)
}

say(problems, " to settle.")
quit(status = 1)
