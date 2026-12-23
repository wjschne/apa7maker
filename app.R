library(conflicted)
library(toastui)
library(shiny)
library(dplyr)
library(tippy)
library(bslib)
library(bsicons)
library(shinyWidgets)
library(tidyr)
library(stringr)
library(purrr)
library(yaml)
library(rclipboard)
library(readr)
library(snakecase)
library(tibble)
library(fresh)
library(rmarkdown)

adding_author <- FALSE

current_year <- format(Sys.Date(), "%Y")

mytheme <- create_theme(
  theme = "default",
  bs_vars_button(
    default_color = "#FFF",
    default_bg = "#112446",
    default_border = "#112446",
    border_radius_base = "15px"
  ),
  bs_vars_wells(bg = "#FFF", border = "#112446")
)

conflict_prefer("page", "bslib", "utils", quiet = TRUE)
conflict_prefer_all("dplyr", c("base", "stats"), quiet = TRUE)
set_grid_theme(
  # row.even.background = "#f0f3f5",
  cell.normal.border = "#f0f3f5",
  cell.normal.showVerticalBorder = TRUE,
  cell.normal.showHorizontalBorder = TRUE,
  cell.header.background = "#1f6187",
  cell.header.text = "#FFF",
  cell.normal.text = "#333333",
  cell.selectedHeader.background = "#1f6187",
  cell.focused.border = "#1f6187",
)
# A count, written as a whole number. A numericInput hands back a double, and
# yaml::as.yaml writes that as 2.0, which quarto reads as a number but which
# reads oddly in a file a person is meant to edit.
whole <- function(x, unless = NULL) {
  if (is.null(x) || length(x) == 0) {
    return(NULL)
  }
  if (is.na(x)) {
    return(NULL)
  }
  if (!is.null(unless) && x == unless) {
    return(NULL)
  }
  as.integer(x)
}

# The four formats the app writes for itself. A document may name others,
# and those are left as they were written.
apa_formats <- c("apaquarto-docx",
                 "apaquarto-html",
                 "apaquarto-typst",
                 "apaquarto-pdf")

# The top-level fields the app writes for itself, and so the ones it is
# entitled to replace. Everything else an imported document carried --- a csl,
# an execute block, knitr options, an editor setting, a crossref, a field
# apaquarto has not got round to yet --- is written back out untouched, so
# that a document can go through the app and come out whole.
#
# affiliations belongs here because the app reads that block, resolves what
# the authors name in it, and writes the result under each author instead.
owned_fields <- c(
  "title",
  "shorttitle",
  "author",
  "author-note",
  "affiliations",
  "abstract",
  "impact-statement",
  "keywords",
  "supplemental-materials",
  "word-count",
  "bibliography",
  "nocite",
  "masked-citations",
  "floatsintext",
  "table-spacing",
  "continued-titles",
  "numbered-lines",
  "mask",
  "no-ampersand-parenthetical",
  "meta-analysis",
  "documentmode",
  "fontsize",
  "papersize",
  "first-page",
  "mainfont",
  "monofont",
  "linenumber-font",
  "margin",
  "geometry",
  "draft-date",
  "leading",
  "spacing",
  "cols",
  "keep-introduction-heading",
  "toc-depth",
  "linkcolor",
  "urlcolor",
  "citecolor",
  "filecolor",
  "toccolor",
  "course",
  "professor",
  "duedate",
  "note",
  "journal",
  "thesis",
  "dedication",
  "acknowledgments",
  "acknowledgements",
  "lang",
  "language",
  "blank-lines-above-title",
  "blank-lines-above-author-note",
  "format"
)

# The same, for what sits inside one of the four format blocks. The import
# reads most of these from either place, and the app writes them back at the
# top level, so leaving them here as well would say the same thing twice.
owned_format_fields <- c(
  setdiff(owned_fields, "format"),
  "toc",
  "pdf-standard",
  "notebook-view",
  "crossref",
  "list-of-contents",
  "list-of-figures",
  "list-of-tables",
  "list-of-illustrations"
)

# The fields of a block that the app does not write, in the order they were
# written. A suppress- field is the app's whatever it is called, since the
# whole family is offered on the Format Options tab.
unowned_fields <- function(block, owned) {
  if (!is.list(block)) {
    return(list())
  }
  keys <- names(block)
  if (is.null(keys)) {
    return(list())
  }
  keys <- keys[keys != "" & !is.na(keys)]
  keys <- keys[!(keys %in% owned)]
  keys <- keys[!str_starts(keys, "suppress-")]
  block[keys]
}

# The document's own crossref settings with the app's added to them, rather
# than in place of them: a document may have set fig-title or a float of its
# own, and replacing the block outright would take those away. Where both
# name a float of the same key, the document's is kept, since it was written
# by hand.
merge_crossref <- function(theirs, ours) {
  if (!is.list(theirs)) {
    return(ours)
  }
  if (!is.list(ours)) {
    return(theirs)
  }
  custom <- theirs[["custom"]]
  if (is.null(custom)) {
    custom <- list()
  } else if (!is.null(names(custom))) {
    # One float written without a list around it.
    custom <- list(custom)
  }
  keys <- vapply(custom, \(x) as.character(ornull(x[["key"]], ""))[1], character(1))
  for (entry in ours[["custom"]]) {
    if (!(as.character(entry[["key"]])[1] %in% keys)) {
      custom[[length(custom) + 1]] <- entry
    }
  }
  theirs[["custom"]] <- custom
  theirs
}

# Everything after the YAML of a .qmd: the prose, the headings, the code
# chunks, the refs div, the appendices. rmarkdown::yaml_front_matter reads the
# options and throws this away, so the file is split here as well, and what
# comes back is handed to the writer untouched when the document is rebuilt.
#
# The front matter is the block between the first --- on a line of its own and
# the next --- or ... that closes it. A file with no front matter at all is
# body from its first line.
document_body <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (length(lines) == 0) {
    return("")
  }
  # A UTF-8 byte order mark would otherwise hide the opening ---.
  lines[1] <- sub("^\uFEFF", "", lines[1])
  
  opening <- which(trimws(lines) != "")[1]
  if (is.na(opening) || trimws(lines[opening]) != "---") {
    return(paste(lines, collapse = "\n"))
  }
  rest <- seq_along(lines) > opening
  closing <- which(rest & trimws(lines) %in% c("---", "..."))[1]
  if (is.na(closing)) {
    return("")
  }
  if (closing == length(lines)) {
    return("")
  }
  
  body <- lines[seq(closing + 1, length(lines))]
  # The blank lines that separate the front matter from the prose belong to
  # neither, and the writer puts its own back.
  while (length(body) > 0 && trimws(body[1]) == "") {
    body <- body[-1]
  }
  paste(body, collapse = "\n")
}

# Whether a yaml field says yes. A field may be written as a bare true, or
# quoted, or spelled yes, and a field that is there but false is not on ---
# `suppress-title-page: false` asks for the title page to be kept.
is_yes <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(FALSE)
  }
  if (is.logical(x)) {
    return(isTRUE(x[1]))
  }
  tolower(trimws(as.character(x[1]))) %in% c("true", "yes")
}

# The first of its arguments that is not NULL, or NULL when none of them is.
ornull <- function(...) {
  for (x in list(...)) {
    if (!is.null(x)) {
      return(x)
    }
  }
  NULL
}

# What is left of a field once the empty parts of it are taken out, or NULL
# when nothing is left, so that the writer can leave the field out.
#
# NA counts as empty: a grid hands back NA for a cell nobody typed in, and
# the old comparison `x == is.na(x)` turned that into NA, which is neither
# TRUE nor FALSE and so stopped the render. A field holding more than one
# value counts too --- two bibliography files made those comparisons two long
# and `if` refuses a condition of that length.
ifempty <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  x <- x[!is.na(x)]
  if (is.character(x)) {
    x <- x[trimws(x) != ""]
  }
  if (length(x) == 0) {
    return(NULL)
  }
  x
}

# A margin field read back out of a document, as the boxes the Margins panel
# shows: `all` and the six sides. The inverse of margin_value, so that a
# document goes back out as it came in --- a map whose x and y agree is what
# the "all sides" box writes, so it is what that box reads.
#
# A document written by hand may carry a bare length or a `rest` key, which
# apaquarto's own lua reads although quarto's schema refuses them. Both are
# read into the "all sides" box, from which they are written back in a form
# that renders.
margin_boxes <- function(value) {
  empty <- as.list(stats::setNames(
    rep("", 7),
    c("all", "x", "y", "top", "bottom", "left", "right")
  ))
  if (is.null(value)) {
    return(empty)
  }
  if (!is.list(value)) {
    value <- list(x = value, y = value)
  }
  if (!is.null(value$rest)) {
    value$x <- ornull(value$x, value$rest)
    value$y <- ornull(value$y, value$rest)
  }
  if (!is.null(value$x) && identical(value$x, value$y)) {
    empty$all <- as.character(value$x)
    value$x <- NULL
    value$y <- NULL
  }
  for (side in c("x", "y", "top", "bottom", "left", "right")) {
    if (!is.null(value[[side]])) {
      empty[[side]] <- as.character(value[[side]])
    }
  }
  empty
}

# A margin field, as a map of the sides that differ from the mode's own:
# `x` for left and right, `y` for top and bottom, and each side by its own
# name, the more particular key winning.
#
# The "all sides" box is written as `x` and `y` together rather than as one
# length. apaquarto's own lua reads a bare length, and reads a `rest` key as
# well, but neither survives the trip: quarto validates the front matter
# against its schema before any filter runs, and refuses `margin: 1in` ("is
# of type string") and `margin: {rest: 1in}` ("property name rest is
# invalid") alike. x and y are the widest pair the schema allows.
margin_value <- function(all, sides) {
  sides <- lapply(sides, ifempty)
  sides[lapply(sides, length) == 0] <- NULL
  all <- ifempty(all)
  if (!is.null(all)) {
    # The pair the "all sides" box stands for, where a box of its own has
    # not already set it.
    for (pair in c("x", "y")) {
      if (is.null(sides[[pair]])) {
        sides[[pair]] <- all
      }
    }
  }
  if (length(sides) == 0) {
    return(NULL)
  }
  # A side of its own beside x or y is the more particular of the two, and
  # both are kept: quarto, typst and apaquarto's lua all lay the pair down
  # first and the side over it. Written in that order so that the file reads
  # the way it is resolved.
  order <- c("x", "y", "top", "bottom", "left", "right")
  sides[order[order %in% names(sides)]]
}

# The words apaquarto and Quarto set in English, so that a document written
# in another language can give its own. Each row is one key written under
# `language`: `key` is the yaml key, and `default` is what is used when the
# document says nothing, shown as the box's placeholder so that a box left
# empty plainly means "leave this as it is".
#
# The input is the key behind `language-`, because several of these words
# share a name with a field that means something else: `thesis-submitted-to`
# is the wording of a line on the title page, while the Dissertation tab's
# input of that name is who the work is submitted to. Two inputs of one name
# is one input as far as the browser is concerned, and the second silently
# takes the first one's value.
#
# A new word is a row here and a row in dev/options-coverage.yml, and
# nothing else: the UI, the writer and the import all read these tables.
language_word_input_id <- function(key) {
  paste0("language-", key)
}

language_word_inputs <- function(words) {
  lapply(seq_len(nrow(words)), function(i) {
    textInput(
      inputId = language_word_input_id(words$key[i]),
      label = words$label[i],
      placeholder = paste0("Default: ", words$default[i]),
      width = "100%"
    )
  })
}

# Quarto's own translation keys, which apaquarto sets in title case or
# otherwise leans on.
quarto_words <- tibble::tribble(
  ~key, ~label, ~default,
  "section-title-abstract", "Abstract heading", "Abstract",
  "section-title-references", "References heading", "References",
  "section-title-appendices", "The appendices as a group", "Appendices",
  "title-block-keywords", "Keywords label", "Keywords",
  "crossref-fig-title", "Figure prefix", "Figure",
  "crossref-tbl-title", "Table prefix", "Table",
  "crossref-apx-prefix", "Appendix prefix", "Appendix",
  "crossref-eq-prefix", "Equation prefix", "Equation",
  "crossref-lof-title", "List of figures heading", "List of Figures",
  "crossref-lot-title", "List of tables heading", "List of Tables",
  "toc-title-document", "Table of contents heading", "Table of Contents"
)

# The front matter of a dissertation, which apaquarto sets out line by line.
thesis_words <- tibble::tribble(
  ~key, ~label, ~default,
  "thesis-article", "The article before the kind of work", "A",
  "thesis-submitted-to", "Submitted-to line", "Submitted to",
  "thesis-fulfillment", "First line above the degree", "In Partial Fulfillment",
  "thesis-requirements", "Second line above the degree", "of the Requirements for the Degree",
  "thesis-by", "Before the author's name", "by",
  "thesis-committee", "Above the committee", "Examining Committee Members:",
  "thesis-copyright", "The word for copyright", "Copyright",
  "thesis-copyright-by", "Before the name on the copyright page", "by",
  "thesis-rights-reserved", "The reservation of rights", "All Rights Reserved",
  "thesis-abstract", "Abstract heading", "ABSTRACT",
  "thesis-dedication", "Dedication heading", "DEDICATION",
  "thesis-acknowledgments", "Acknowledgments heading", "ACKNOWLEDGMENTS",
  "thesis-contents", "Contents heading", "TABLE OF CONTENTS",
  "thesis-page-column", "The page column of the contents", "Page",
  "thesis-chapter-column", "The chapter column of the contents", "CHAPTER",
  "thesis-chapter-label", "Above each chapter heading", "CHAPTER",
  "thesis-appendices", "The appendices in the contents", "APPENDICES"
)

# ---- a .docx for people who will not use Quarto -------------------------
#
# www/apaquarto.docx is apaquarto's own reference document: a blank APA
# paper with every APA style defined, letter paper, inch margins, and the
# running head and page numbers wired up. Quarto fills its body in from a
# .qmd; here the app fills the same body in itself, so that somebody who
# only wants a Word file to type into can have one without installing
# anything.
#
# What this cannot carry is whatever apaquarto's lua filters do while pandoc
# runs: citations and the reference list, markdown written in the body,
# figures, tables, cross references, and the options applied at render time.
# The .qmd is still the way to those.
#
# The styles and the order of the parts are not guessed at. A document was
# rendered in each mode and read back, and what follows writes the same
# paragraphs in the same styles.

# The heading skeleton the document opens with, as level and heading. The
# same skeleton the .qmd gets, so that the two come out the same shape.
apa_skeleton <- function(mode) {
  if (identical(mode, "thesis")) {
    list(
      c(1, "Introduction"),
      c(2, "Background"),
      c(2, "Statement of the Problem"),
      c(1, "Review of the Literature"),
      c(1, "Method"),
      c(2, "Participants"),
      c(2, "Measures"),
      c(2, "Procedure"),
      c(1, "Results"),
      c(1, "Discussion"),
      c(2, "Limitations and Future Directions"),
      c(2, "Conclusion")
    )
  } else {
    list(
      c(2, "Section in Introduction"),
      c(2, "Another Section in Introduction"),
      c(1, "Method"),
      c(2, "Participants"),
      c(2, "Measures"),
      c(2, "Procedure"),
      c(1, "Results"),
      c(1, "Discussion"),
      c(2, "Limitations and Future Directions"),
      c(2, "Conclusion")
    )
  }
}

# A centred block whose lines are broken inside one paragraph, which is how
# apaquarto sets the blocks of a dissertation title page.
docx_centred <- function(lines, bold = FALSE) {
  lines <- lines[!is.na(lines) & nzchar(lines)]
  if (length(lines) == 0) {
    return(NULL)
  }
  fmt <- officer::fp_text(bold = bold)
  runs <- list()
  for (i in seq_along(lines)) {
    if (i > 1) {
      runs[[length(runs) + 1]] <- officer::run_linebreak()
    }
    runs[[length(runs) + 1]] <- officer::ftext(lines[i], prop = fmt)
  }
  do.call(officer::fpar,
          c(runs, list(fp_p = officer::fp_par(text.align = "center"))))
}

# The author line, "Name<sup>1</sup> and Name<sup>2</sup>", and under it one
# numbered line per affiliation. When nobody has an affiliation the numbers
# are left off altogether.
docx_author_block <- function(authors, affiliations) {
  sup <- officer::fp_text(vertical.align = "superscript")
  numbered <- length(affiliations) > 0 &&
    any(vapply(authors, \(a) length(a$affiliation) > 0, logical(1)))
  runs <- list()
  for (i in seq_along(authors)) {
    if (i > 1) {
      runs[[length(runs) + 1]] <- officer::ftext(
        if (i == length(authors)) " and " else ", "
      )
    }
    runs[[length(runs) + 1]] <- officer::ftext(authors[[i]]$name)
    if (numbered && length(authors[[i]]$affiliation) > 0) {
      runs[[length(runs) + 1]] <- officer::ftext(
        paste(authors[[i]]$affiliation, collapse = ","), prop = sup)
    }
  }
  list(
    line = do.call(officer::fpar, runs),
    affiliations = lapply(seq_along(affiliations), function(i) {
      if (numbered) {
        officer::fpar(officer::ftext(as.character(i), prop = sup),
                      officer::ftext(affiliations[i]))
      } else {
        officer::fpar(officer::ftext(affiliations[i]))
      }
    })
  )
}

# The ORCID icon, drawn at the size apaquarto draws it (4.23mm). A .png and
# not the extension's .svg: officer needs rsvg to put an svg into a .docx,
# and rsvg is not in the webR repository the browser build installs from.
orcid_icon_file <- "www/orcid.png"

# One line in the author note for each author who gave an ORCID: the name,
# the icon, and the ORCID as a link, which is the order apaquarto sets them
# in (frontmatter.lua, orcid_lines). An ORCID pasted in as a whole address
# is read as the identifier it ends with.
docx_orcid_lines <- function(meta) {
  if (isTRUE(meta$mask) || isTRUE(meta$suppress_orcid)) {
    return(list())
  }
  # fp_text_lite writes only what it is given, so the run keeps Body Text's
  # font and size and takes nothing but the colour and the underline.
  link <- officer::fp_text_lite(color = "#0000FF", underlined = TRUE)
  out <- list()
  for (a in meta$authors) {
    id <- ifempty(a$orcid)
    if (is.null(id)) next
    id <- sub("^.*orcid\\.org/", "", trimws(id[1]))
    url <- paste0("https://orcid.org/", id)
    runs <- list(officer::ftext(a$name), officer::ftext(" "))
    if (file.exists(orcid_icon_file)) {
      runs <- c(runs, list(
        officer::external_img(orcid_icon_file, width = 1 / 6, height = 1 / 6),
        officer::ftext(" ")))
    }
    runs <- c(runs, list(
      officer::hyperlink_ftext(href = url, text = url, prop = link)))
    out[[length(out) + 1]] <- do.call(officer::fpar, runs)
  }
  out
}

# Manuscript and student share a title page; student adds the course, the
# professor, the due date and the student note under the affiliations.
docx_manuscript_front <- function(d, meta) {
  # The blank lines above the title.
  d <- officer::body_add_par(d, "", style = "First Paragraph")
  d <- officer::body_add_par(d, "", style = "Body Text")

  d <- officer::body_add_par(d, meta$title, style = "Apa Unlisted Heading 1")
  d <- officer::body_add_par(d, "", style = "Author")

  block <- docx_author_block(meta$authors, meta$affiliations)
  d <- officer::body_add_fpar(d, block$line, style = "Author")
  for (p in block$affiliations) {
    d <- officer::body_add_fpar(d, p, style = "Author")
  }

  if (identical(meta$mode, "student")) {
    for (line in c(meta$course, meta$professor, meta$duedate, meta$note)) {
      if (length(line) && nzchar(line)) {
        d <- officer::body_add_par(d, line, style = "Author")
      }
    }
  }

  # The Author Note heading stands whether or not anything has been written
  # under it yet, as apaquarto sets it: a title page with an author on it gets
  # the heading, and an empty note is a heading with nothing after it, left
  # for whoever picks the document up in Word. Masking it or suppressing it
  # takes the whole section away.
  if (!isTRUE(meta$mask) && !isTRUE(meta$suppress_author_note)) {
    d <- officer::body_add_par(d, "", style = "Body Text")
    d <- officer::body_add_par(d, "", style = "Body Text")
    d <- officer::body_add_par(d, meta$words[["title-block-author-note"]],
                               style = "Apa Unlisted Heading 1")
    for (p in docx_orcid_lines(meta)) {
      d <- officer::body_add_fpar(d, p, style = "Body Text")
    }
    for (p in meta$author_note) {
      d <- officer::body_add_par(d, p, style = "Body Text")
    }
  }

  ## the abstract, on a page of its own
  d <- officer::body_add_break(d)
  d <- officer::body_add_par(d, meta$words[["section-title-abstract"]],
                             style = "Apa Unlisted Heading 1")
  d <- officer::body_add_par(
    d,
    ornull(ifempty(meta$abstract), "Type the abstract here."),
    style = "AbstractFirstParagraph")
  if (length(meta$keywords) > 0) {
    d <- officer::body_add_par(
      d,
      paste0(meta$words[["title-block-keywords"]], ": ",
             paste(meta$keywords, collapse = ", ")),
      style = "Body Text")
  }
  officer::body_add_break(d)
}

# Temple's dissertation front matter: the title page, the copyright page,
# and a page each for the abstract, the dedication and the acknowledgments.
docx_thesis_front <- function(d, meta) {
  author <- if (length(meta$authors)) meta$authors[[1]]$name else ""
  th <- meta$thesis
  w <- meta$words

  add <- function(d, block) {
    if (is.null(block)) d else officer::body_add_fpar(d, block)
  }

  d <- add(d, docx_centred(toupper(meta$title), bold = TRUE))
  d <- officer::body_add_par(d, "")
  d <- add(d, docx_centred(c(
    trimws(paste(w[["thesis-article"]], ornull(th$type, "Dissertation"))),
    w[["thesis-submitted-to"]],
    ornull(th$submitted_to, ""))))
  d <- officer::body_add_par(d, "")
  d <- add(d, docx_centred(c(
    w[["thesis-fulfillment"]],
    w[["thesis-requirements"]],
    ornull(th$degree, ""))))
  d <- officer::body_add_par(d, "")
  d <- add(d, docx_centred(c(w[["thesis-by"]], author, ornull(th$date, ""))))

  if (length(th$committee) > 0) {
    d <- officer::body_add_par(d, w[["thesis-committee"]])
    for (m in th$committee) {
      d <- officer::body_add_par(d, m)
    }
  }

  ## the copyright page
  if (!isTRUE(th$copyright_suppressed)) {
    year <- ornull(ifempty(th$copyright),
                   sub(".*?(\\d{4}).*", "\\1", ornull(th$date, "")))
    d <- officer::body_add_break(d)
    d <- add(d, docx_centred(c(paste("©", w[["thesis-copyright"]]), year)))
    d <- add(d, docx_centred(c(w[["thesis-copyright-by"]], author)))
    d <- add(d, docx_centred(w[["thesis-rights-reserved"]]))
  }

  ## abstract, dedication and acknowledgments, each on a page of its own
  d <- officer::body_add_break(d)
  d <- officer::body_add_par(d, w[["thesis-abstract"]],
                             style = "Apa Unlisted Heading 1")
  d <- officer::body_add_par(
    d, ornull(ifempty(meta$abstract), "Type the abstract here."),
    style = "AbstractFirstParagraph")

  if (length(ifempty(meta$dedication)) > 0) {
    d <- officer::body_add_break(d)
    d <- officer::body_add_par(d, w[["thesis-dedication"]],
                               style = "Apa Unlisted Heading 1")
    d <- officer::body_add_par(d, meta$dedication,
                               style = "AbstractFirstParagraph")
  }
  if (length(ifempty(meta$acknowledgments)) > 0) {
    d <- officer::body_add_break(d)
    d <- officer::body_add_par(d, w[["thesis-acknowledgments"]],
                               style = "Apa Unlisted Heading 1")
    d <- officer::body_add_par(d, meta$acknowledgments,
                               style = "AbstractFirstParagraph")
  }

  # apaquarto builds the table of contents out of PAGEREF fields, which only
  # a render can number. Word writes its own from the headings below, under
  # References > Table of Contents.
  officer::body_add_break(d)
}

# The paper itself. `meta` is what docx_meta() gathers off the tabs.
build_apa_docx <- function(path, meta, reference = "www/apaquarto.docx") {
  d <- officer::read_docx(reference)

  # The reference document's body is empty but for one stray paragraph,
  # which would otherwise sit at the top of the new file.
  while (length(officer::docx_summary(d)$text) > 0) {
    d <- officer::cursor_end(d)
    d <- officer::body_remove(d)
  }

  # The running head is a content control bound to the document's Comments
  # property, with the placeholder cached as its text. Both are set: the
  # cache is what Word shows, the property is what it re-syncs from.
  #
  # apaquarto's reference document caches "[Comments]", the placeholder Word
  # gives an empty Comments property, and apaquarto's own docxreferencedoc.lua
  # fills the same control (fill_running_head). A copy taken from apaquarto
  # before its 2026-12-04 fix had a second control left over from a render,
  # holding "TEMPLATE FOR THE APAQUARTO EXTENSION"; that is replaced too, so
  # either copy works. fixed = TRUE: "[Comments]" is a character class to a
  # regular expression.
  running <- toupper(ornull(ifempty(meta$shorttitle), meta$title))
  for (placeholder in c("[Comments]", "TEMPLATE FOR THE APAQUARTO EXTENSION")) {
    d <- officer::headers_replace_all_text(
      d, placeholder, running, warn = FALSE, fixed = TRUE)
  }
  d <- officer::set_doc_properties(
    d,
    title = meta$title,
    description = running,
    creator = if (length(meta$authors)) meta$authors[[1]]$name else ""
  )

  if (identical(meta$mode, "thesis")) {
    d <- docx_thesis_front(d, meta)
  } else {
    d <- docx_manuscript_front(d, meta)
  }

  ## the body
  if (identical(meta$mode, "thesis")) {
    chapter <- 0L
    for (h in apa_skeleton(meta$mode)) {
      if (h[1] == "1") {
        chapter <- chapter + 1L
        d <- officer::body_add_par(
          d, paste(meta$words[["thesis-chapter-label"]], chapter),
          style = "Apa Unlisted Heading 1")
        d <- officer::body_add_par(d, toupper(h[2]), style = "heading 1")
      } else {
        d <- officer::body_add_par(d, h[2], style = "heading 2")
      }
      d <- officer::body_add_par(d, "", style = "First Paragraph")
    }
  } else {
    d <- officer::body_add_par(d, meta$title, style = "heading 1")
    d <- officer::body_add_par(
      d,
      paste0("Type the introduction here. APA does not head it “",
             meta$words[["section-title-introduction"]], "”."),
      style = "First Paragraph")
    for (h in apa_skeleton(meta$mode)) {
      d <- officer::body_add_par(
        d, h[2], style = if (h[1] == "1") "heading 1" else "heading 2")
      d <- officer::body_add_par(d, "", style = "First Paragraph")
    }
  }

  ## the reference list, which has to be typed: a .bib is read by pandoc,
  ## and pandoc is what this path does without.
  d <- officer::body_add_break(d)
  d <- officer::body_add_par(d, meta$words[["section-title-references"]],
                             style = "heading 1")
  d <- officer::body_add_par(
    d,
    paste("Type each reference here. This paragraph already carries the",
          "Bibliography style, which gives it its hanging indent."),
    style = "Bibliography")

  print(d, target = path)
  invisible(path)
}

# A download link in a shinylive app is served by the service worker, and
# Chromium will not honour a `download` attribute on one: the file arrives
# empty and misnamed (Chromium issue 468227; posit-dev/r-shinylive#35, #74,
# #79). Taking the attribute off leaves the name to the Content-Disposition
# header the download handler already sets, which both the published app and
# a local run read. This is the workaround posit ships in shinylive's own
# examples/r/010-download/app.R.
downloadButton <- function(...) {
  tag <- shiny::downloadButton(...)
  tag$attribs$download <- NULL
  tag
}

# The files that convert a Word paper, for a run on your own computer. On the
# website they sit beside the app rather than in it (see deploy-app.yaml),
# and www/word-import.js looks for them there.
if (dir.exists("converter")) {
  addResourcePath("converter", "converter")
}

# What is left to do about the citations typed in a Word paper, after
# converter/word-citations.lua looked them up in the writer's .bib file. All of
# them are named, since each one has to be found in the paper.
cited_by_hand <- function(typed) {
  problem <- typed[["problem"]]
  if (length(problem) > 0) {
    return(paste(
      if (identical(problem, "empty")) "No sources were found in your .bib file"
      else "Your .bib file could not be read",
      "so the typed citations were left as they are. Export it again, and choose the new one.",
      sep = ", "
    ))
  }
  if (length(typed[["sources"]]) == 0) return(NULL)
  list_of <- function(x) paste0(paste(as.character(unlist(x)), collapse = ", "), ".")
  # An entry of the typed list, no longer than it takes to find it
  entries <- function(x) {
    x <- as.character(unlist(x))
    list_of(paste0("\u201c", ifelse(nchar(x) > 70, paste0(trimws(substr(x, 1, 70)), "\u2026"), x),
                   "\u201d"))
  }
  left <- typed[["left"]]
  say <- function(x, ..., show = list_of) if (length(x) > 0) paste0(..., " ", show(x))
  c(
    say(left[["year"]],
        "Check the year of these citations. The .bib file has the author with another year:"),
    say(left[["authors"]],
        "Check the authors of these citations. The .bib file has the first author and the year, but not the same authors:"),
    say(left[["unclear"]],
        "Replace these citations by hand. More than one source could be meant:"),
    say(left[["form"]],
        "Replace these citations by hand. They could not be read:"),
    say(left[["missing"]],
        "Add the sources of these citations to references.bib. If one is not a citation, leave it:"),
    if (any(lengths(left) > 0))
      "Citations that share parentheses with one of these were left as well. Once the paper or the .bib file is corrected, you can choose it again here to have them done for you.",
    say(typed[["not_in_bib"]], show = entries,
        "Add these to references.bib if you cite them. They are in your reference list but were not found in the .bib file:"),
    say(typed[["other_year"]], show = entries,
        "Check the year of these. Your reference list and the .bib file disagree:"),
    say(typed[["not_cited"]], show = entries,
        "Check whether you cite these. They are in your reference list, but no citation was matched with them, so they are not in the new list:")
  )
}

# What is left to do by hand after a Word paper has been converted, as one
# sentence each. `found` is what converter/word-import.lua counted. Shown
# under the upload box, and put in the download as to-do.md.
word_todo <- function(found, sources = 0) {
  n <- function(field) {
    value <- suppressWarnings(as.integer(ornull(found[[field]], 0L)))
    if (length(value) == 1 && !is.na(value)) value else 0L
  }
  # "1 table", "3 tables"
  of <- function(count, one, many = paste0(one, "s")) {
    paste(count, if (count == 1) one else many)
  }
  # The first few of a list, in quotation marks
  few <- function(field) {
    x <- as.character(unlist(found[[field]]))
    paste0(paste0("\u201c", head(x, 3), "\u201d", collapse = ", "),
           if (length(x) > 3) paste(", and", length(x) - 3, "more"))
  }
  has <- function(field) length(found[[field]]) > 0
  has_bib <- length(found[["typed"]][["sources"]]) > 0 &&
    length(found[["typed"]][["problem"]]) == 0
  missing <- c("title", "abstract")[!c(has("title"), has("abstract"))]
  todo <- c(
    "Add the authors and their affiliations on the Title and Authors tab. They are not taken from the paper.",
    if (length(missing) > 0)
      paste0("Fill in the ", paste(missing, collapse = " and the "),
             ", which could not be found."),
    # Word's Subtitle style is used for a subtitle by some and for the
    # author's name by others, so it is left for the writer to say.
    if (length(ifempty(found[["subtitle"]])) > 0)
      paste0("Add \u201c", found[["subtitle"]],
             "\u201d to the title if it is a subtitle. It was in Word's Subtitle style."),
    if (n("before_heading") > 0)
      paste0("Check the start of the Document Body. The text before the first heading (",
             of(n("before_heading"), "paragraph"),
             ") may include parts of your title page. Delete those, and keep your introduction."),
    if (has("chapters"))
      paste0("Delete typed chapter numbers from headings, such as ", few("chapters"),
             ". If this is a thesis, choose the thesis mode on the Mode/Output tab, which numbers the chapters."),
    if (has("bold_headings"))
      paste0("Turn bold lines that are really headings into headings, with ## in front: ",
             few("bold_headings"), "."),
    # The tables and pictures word-floats.lua found the title of
    if (has("titled"))
      paste0("Check the titles, notes, and labels given to ",
             of(length(found[["titled"]]), "table or picture", "tables and pictures"),
             "."),
    if (n("tables") > 0)
      paste0("Give ", of(n("tables"), "table"),
             " a label, a title, and a note, if it needs them. No title was found."),
    if (n("figures") > 0)
      paste0("Give ", of(n("figures"), "picture"),
             " a label, a title, and a note, if it needs them. No title was found."),
    if (n("charts") > 0)
      paste0("Add ", of(n("charts"), "chart"),
             " made in Word, which could not be converted. In Word, copy each chart and paste it as a picture."),
    if (n("mentions") > 0)
      paste0("Replace typed mentions such as \u201cTable 1\u201d with labels such as @tbl-means (about ",
             n("mentions"), " of them)."),
    # What converter/word-citations.lua could not match with the .bib file
    cited_by_hand(found[["typed"]]),
    if (n("typed_citations") > 0 && !has_bib)
      paste0("Replace typed citations such as (Austen, 1990) with citation keys (about ",
             n("typed_citations"), " of them).",
             if (length(found[["typed"]][["problem"]]) == 0)
               " Choose a .bib file with your sources above, and most of them are done for you."),
    if (isTRUE(found[["both_lists"]]))
      "Compare the old reference list with the new one, which goes above it, and then delete the old one.",
    if (isTRUE(found[["typed_references"]]) && !isTRUE(found[["both_lists"]]))
      if (sources > 0)
        "Delete the old reference list, and put ::: {#refs} and ::: on two lines where it was. The new list is made from references.bib."
      else
        "Put your sources in a .bib file, and then delete the typed reference list.",
    if (has("appendices"))
      paste0("Rewrite appendix headings such as ", few("appendices"),
             " as the appendix's own title with a label, such as # Interview Questions {#apx-interview}."),
    if (isTRUE(found[["comments"]]))
      "Read the comments in the Word file. They do not come over.",
    if (isTRUE(found[["changes"]]))
      "Check the tracked changes in the Word file. All of them were accepted."
  )
  todo
}

my_css <- tags$head(tags$style(
  HTML(
    ".btn-left {margin-left: 15px}
    .multicol {
      -webkit-column-count: 3; /* Chrome, Safari, Opera */
      -moz-column-count: 3;    /* Firefox */
      column-count: 3;         /* Standard */
    }
    .inline-input .form-group {
        display: flex;
        align-items: center;
      }
    .inline-input .form-group label {
        width: 60%;
        margin-bottom: 0;
      }
    .inline-input .form-group .form-control {
        width: 40%;
    }
    #upload {
    display: block;
    visibility: hidden;
    width: 0;
    height: 0;
}
    "
  )
))

# The picture the browser puts on the tab. www/ is served at the app's root,
# so the logo beside app.R is reached by its name alone.
#
# This is the tab of the app's own page: running locally, or anywhere the
# app is served as itself. The published app is a shinylive export, where
# the app runs in an iframe and the tab belongs to the page around it ---
# that one is set in .github/workflows/deploy-app.yaml, which passes the
# same logo and title to shinylive::export().
# The .svg is listed first and taken by any browser that understands one;
# Safari before 27 and iOS before 26 do not, and fall through to the .png.
# An apple-touch-icon is a .png whatever the favicon is.
my_favicon <- tags$head(
  tags$link(rel = "icon", type = "image/svg+xml", href = "small-logo.svg"),
  tags$link(rel = "icon", type = "image/png", href = "apaquarto-logo.png"),
  tags$link(rel = "apple-touch-icon", href = "apaquarto-logo.png")
)

# ui ----
ui <- page_fluid(
  # header = tagList(
  #   use_theme(mytheme)
  # ),
  rclipboardSetup(),
  # theme = bs_theme(version = 5),
  my_css,
  my_favicon,
  # <title> holds text and nothing else, so the logo cannot go here --- a tag
  # put in this argument is escaped and the tab reads back the markup. The
  # picture on the tab is the favicon, which my_favicon sets.
  title = "Writing in APA Style, 7th Edition with Quarto",
  div(style = "display: inline-flex; align-items: center; gap: 10px;",
      a(tags$img(src = "apaquarto-logo.png", height = "70px", style = "margin-top: 5px;"),
        href = "https://wjschne.github.io/apaquarto/", 
        style = "text-decoration: none;",
        target = "_blank",
        rel = "noopener noreferrer"), h1(
        a("APAQUARTO", 
          href = "https://wjschne.github.io/apaquarto/", 
          style = "text-decoration: none;",
          target = "_blank",
          rel = "noopener noreferrer"), 
        ": Writing Reproducible Documents in APA Style with Quarto")),
  navset_pill_list(
    id = "main",
    widths = c(2, 10),
    ## title/general ----
    nav_panel(
      title = "Title and Authors",
      fileInput(inputId = "importqmd", "Import file (optional)", accept = ".qmd"),
      ## a paper written in Word ----
      #
      # The file inputs have no id, which is how Shiny knows to leave them alone:
      # www/word-import.js converts the file in the browser, and R is sent
      # only the text.
      panel(
        heading = "Start from a Word Paper (Optional)",
        status = "primary",
        tags$div(
          id = "wordbox",
          p(
            "Already have a paper in Word? Choose it here to turn it into",
            " a Quarto document. The title, abstract, and keywords go in",
            " their boxes, and the text goes on the Document Body tab, in",
            " place of what is there now. Citations made with Zotero become",
            " working citations, and tables and figures titled in APA style",
            " get their titles, notes, and labels."
          ),

          tags$label(
            class = "d-block mb-2",
            "Word paper (.docx)",
            tags$input(
              type = "file",
              class = "form-control",
              accept = ".docx"
            )
          ),
          tags$label(
            class = "d-block mb-2",
            "Your sources (.bib), if you typed your citations",
            tags$input(
              type = "file",
              class = "form-control",
              accept = ".bib",
              `data-file` = "bib"
            )
          ),
          p(
            tags$small(
              class = "text-muted",
              "With a .bib file, typed citations such as (Austen, 1990)",
              " become working ones wherever the authors and year agree",
              " with one source in it. The others are left as they are and",
              " listed for you. Zotero, Mendeley, and EndNote can all",
              " export one. Choosing it converts the paper again."
            )
          ),
          tags$small(
            class = "text-muted",
            "Your paper stays on your computer: it is converted in your",
            " browser and not sent anywhere. Accept or reject tracked",
            " changes first. Any that are left are accepted for you."
          ),
          tags$div(id = "wordstatus", role = "status")
        ),
        uiOutput("wordresult")
      ),
      tags$script(src = "word-import.js"),
      panel(
        heading = "Title",
        status = "primary",
        
        textInput("title", label = "Title", width = "100%"),
        textInput(
          "shorttitle",
          tooltip(
            trigger = list("Short Title", bs_icon("info-circle")),
            "Running text in header. If blank, the running header is the title in upper case."
          ),
          width = "100%"
        ),
      ),
      ## authors ----
      panel(
        heading = "Authors and Affiliations",
        status = "primary",
        tags$h3("Author(s)"),
        fluidRow(column(
          width = 12, datagridOutput2("gd_author", height = "auto")
        )),
        actionButton(inputId = "addAuthor", label = "Add Author", class = "btn-primary"),
        
        tags$h3("Affiliation(s)", style = "margin-top: 12px"),
        
        fluidRow(column(
          width = 12, datagridOutput2("gd_affiliation", height = "auto")
        )),
        actionButton(inputId = "addAffiliation", label = "Add Affiliation", class = "btn-primary"),
        p(
          "Before clicking outside the table, be sure to finish editing a cell by clicking Enter on the keyboard or by clicking another cell within the table."
        )
      ),
      ## author note ----
      panel(
        status = "primary",
        heading = "Author Note",
        tags$h3("Status Changes"),
        textInput(
          "affiliation-change",
          label = "Affiliation Change",
          width = "100%",
          placeholder = "Example: Fred Jones is now at Generic State University."
        ),
        textInput(
          "deceased-note",
          label = "Author Deceased",
          width = "100%",
          placeholder = "Example: Fred Jones is deceased."
        ),
        tags$h3("Disclosures"),
        textInput(
          "study-registration",
          label = "Study Registration",
          width = "100%",
          placeholder = "Example: This study was registered at ClinicalTrials.gov (Identifier NTC998877)."
        ),
        textInput(
          "data-sharing",
          label = "Data Sharing",
          width = "100%",
          placeholder = "Example: Data from this study can be accessed at https://academicdata.org/jones2024."
        ),
        textInput(
          "related-report",
          label = "Related Report",
          width = "100%",
          placeholder = "Example: This article is based on the dissertation completed by Jones (2018)"
        ),
        textInput(
          "conflict-of-interest",
          label = "Conflict of Interest",
          width = "100%",
          placeholder = "Example: Fred Jones has been a paid consultant for Corporation X, which funded this study."
        ),
        textInput(
          "financial-support",
          label = "Financial Support",
          width = "100%",
          placeholder = "Example: This study was supported by Grant 123 from Academic Funders United."
        ),
        textInput(
          "gratitude",
          label = "Gratitude/Acknowledgements",
          width = "100%",
          placeholder = "Example: The authors are grateful to Sidney Fiero for thoughtful comments on an early draft of this paper."
        ),
        textInput(
          "author-agreements",
          label = "Authorships Agreements",
          width = "100%",
          placeholder = "Example: Because the authors are equal contributors, order of authorship was determined by a fair coin toss."
        ),
        textInput(
          "correspondence-note",
          label = "Custom Correspondence Note",
          width = "100%",
          placeholder = "Example: Any text here will override the correspondence note that would otherwise be generated automatically."
        ),
        radioButtons(
          inputId = "author-note-columns",
          label = "Author Note Columns (Journal Mode Only)",
          choices = c("auto", "1", "2"),
          selected = "auto",
          inline = TRUE,
          width = "100%"
        )
      )
    ),
    ## Formats ----
    nav_panel(
      title = "Format Options",
      # General -----
      panel(
        heading = "General Options",
        status = "primary",
        selectInput(
          "papersize",
          label = "Paper Size",
          choices = c(
            `8.5 × 11in (letter)` = "letter",
            A3 = "a3",
            A4 = "a4",
            A5 = "a5",
            B5 = "b5",
            Executive = "executive",
            Legal = "legal",
            Tabloid = "tabloid"
          ),
          selected = "letter",
          width = "100%"
        ),
        checkboxInput(
          "floatsintext",
          label = "Plots and figures appear in text instead at the end.",
          value = TRUE,
          width = "100%"
        ),
        selectInput(
          "table-spacing",
          label = tooltip(
            trigger = list("Spacing of a table's rows", bs_icon("info-circle")),
            "APA lets a table body be single, one-and-a-half or double spaced. Left as the mode's own, a table takes the body's double spacing, except in journal and document modes, whose tables are single spaced. A table that flextable or gt writes keeps the spacing that package gives it."
          ),
          choices = c(
            `The mode's own` = "",
            Single = "single",
            `One and a half` = "onehalf",
            Double = "double"
          ),
          selected = "",
          width = "100%"
        ),
        selectInput(
          "continued-titles",
          label = tooltip(
            trigger = list("Title a table again on each page it runs on to", bs_icon("info-circle")),
            "Puts Table 1 (continued) over the repeated headings of a table that runs onto another page. Left as the mode's own, it is on in Thesis/Dissertation mode and off in the others. It does not change journal mode, and .html has no pages. In Word the title is in the page header. Needs apaquarto 7.2.0."
          ),
          choices = c(
            `The mode's own` = "",
            Yes = "true",
            No = "false"
          ),
          selected = "",
          width = "100%"
        ),
        checkboxInput(
          "numbered-lines",
          label = tooltip(
            trigger = list("Numbered lines", bs_icon("info-circle")),
            "Not available in .html format"
          ),
          value = FALSE,
          width = "100%"
        ),
        checkboxInput("keep-introduction-heading", label = tooltip(
          trigger = list("Keep the Introduction heading", bs_icon("info-circle")),
          "A level-one heading reading Introduction at the start of the body is taken out, because APA does not label the introduction. Tick this to keep it."
        )),
        ## Draft date ----
        fluidRow(
          column(
            5,
            checkboxInput(
              "draft-date-show",
              label = tooltip(
                trigger = list("Mark as a draft", bs_icon("info-circle")),
                "A date under the author's name on the title page. Left empty, the box beside this one gives the date of the render."
              ),
              value = FALSE,
              width = "100%"
            )
          ),
          column(
            7,
            textInput(
              "draft-date",
              label = "Draft Date",
              width = "100%",
              placeholder = "Default: the date of the render"
            )
          )
        ),
        ## Margins ----
        panel(
          heading = "Margins",
          p(
            "One length for all four sides, or a side at a time. A side left",
            " empty keeps the document mode's own margin. Write a length the",
            " way LaTeX and Typst both read it — ",
            tags$code("1in"),
            ", ",
            tags$code("2.5cm"),
            ", ",
            tags$code("25mm"),
            " or ",
            tags$code("72pt"),
            "."
          ),
          fluidRow(
            column(
              3,
              textInput(
                "margin",
                tooltip(
                  trigger = list("All sides", bs_icon("info-circle")),
                  "Filled in, this is written on its own and the boxes below are left out."
                ),
                width = "100%",
                placeholder = "Default: 1in"
              )
            ),
            column(3, textInput("margin-x", "Left and right", width = "100%")),
            column(3, textInput("margin-y", "Top and bottom", width = "100%"))
          ),
          fluidRow(
            column(3, textInput("margin-left", "Left", width = "100%")),
            column(3, textInput("margin-right", "Right", width = "100%")),
            column(3, textInput("margin-top", "Top", width = "100%")),
            column(3, textInput("margin-bottom", "Bottom", width = "100%"))
          ),
          selectizeInput(
            inputId = "geometry",
            label = tooltip(
              trigger = list("LaTeX geometry options", bs_icon("info-circle")),
              "The .pdf only, and seldom needed: anything the geometry package can do that the margins above cannot, such as includehead or footskip. Written after the margins, so where both name a side this one wins. Enter each option."
            ),
            width = "100%",
            multiple = TRUE,
            choices = character(0),
            selected = NULL,
            options = list(
              'plugins' = list('remove_button'),
              'create' = TRUE,
              'persist' = TRUE
            )
          )
        ),
        ## Citations ----
        panel(
          heading = "Citations and References",
          checkboxInput(
            "no-ampersand-parenthetical",
            label = tooltip(
              trigger = list(
                "Use \"and\" in parenthetical citations.",
                bs_icon("info-circle")
              ),
              "If checked, the word \"and\" (or its replacement value in the language options) will appear in parenthetical citions. For example, (Schneider and McGrew, 2018) instead of (Schneider & McGrew, 2018). For standard APA citations, leave this box unchecked."
            ),
            value = FALSE,
            width = "100%"
          ),
          selectizeInput(
            inputId = "bibliography",
            label = tooltip(
              trigger = list("Bibliography file(s)", bs_icon("info-circle")),
              "Files must exist in same folder as the Quarto document."
            ),
            width = "100%",
            multiple = TRUE,
            choices = character(0),
            selected = NULL,
            options = list(
              'plugins' = list('remove_button'),
              'create' = TRUE,
              'persist' = TRUE
            )
          ),
          
          checkboxInput(
            "mask",
            label = tooltip(
              trigger = list("Mask authors", bs_icon("info-circle")),
              "If checked, omits title page and masks any citations listed in box below. Words marked in the text, as in [Temple University]{.masked}, are hidden too (apaquarto 7.2.0)."
            ),
            value = FALSE,
            width = "100%"
            
          ),
          selectizeInput(
            inputId = "masked-citations",
            label = "A list of citation keys that should be masked if `mask` is checked. Enter each key.",
            width = "100%",
            multiple = TRUE,
            choices = character(0),
            selected = NULL,
            options = list(
              'plugins' = list('remove_button'),
              'create' = TRUE,
              'persist' = TRUE
            )
            
            
          ),
          selectizeInput(
            inputId = "nocite",
            label = tooltip(
              trigger = list("List of reference-only citations", bs_icon("info-circle")),
              "If meta-analysis is checked, these references will be treated as meta-analytic citations."
            ),
            width = "100%",
            multiple = TRUE,
            choices = character(0),
            selected = NULL,
            options = list(
              'plugins' = list('remove_button'),
              'create' = TRUE,
              'persist' = TRUE
            )
          ),
          checkboxInput(
            "meta-analysis",
            label = span("Reference-only citations are meta-analytic citations."),
            value = TRUE,
            width = "100%"
          )
        ),
        ## Content Lists ----
        panel(
          heading = "Content Lists",
          fluidRow(
            column(3, checkboxInput(
              "list-of-contents",
              label = tooltip(
                trigger = list("Table of Contents", bs_icon("info-circle")),
                "A table of contents in every format. In .html it is added only when Quarto's own contents is not already in the margin, so this turns that one off."
              )
            )),
            column(3, checkboxInput("list-of-figures", label = "List of Figures", )),
            column(3, checkboxInput("list-of-tables", label = "List of Tables")),
            column(3, checkboxInput(
              "list-of-illustrations",
              label = tooltip(
                trigger = list("List of Illustrations", bs_icon("info-circle")),
                "An Illustration is a float of its own, numbered apart from the figures. Tick \"Declare an Illustration float\" below to use one."
              )
            ))
          ),
          checkboxInput(
            "illustration-float",
            label = tooltip(
              trigger = list("Declare an Illustration float", bs_icon("info-circle")),
              "A float a document declares for itself is set the way a figure is, with its number on a line of its own, its caption under it, and its apa-note below that. Written into each format block, because Quarto drops latex-env from an extension's shared options."
            )
          ),
          numericInput(
            "toc-depth",
            label = tooltip(
              trigger = list("Contents depth", bs_icon("info-circle")),
              "How many levels of heading the table of contents lists."
            ),
            value = 3,
            min = 1,
            max = 6,
            width = "200px"
          )
        ),
        ## fonts and colours ----
        panel(
          heading = "Fonts and Font Families",
          radioButtons(
            "fontsize",
            label = "Font Size",
            inline = TRUE,
            choices = c(`10` = "10pt", `11` = "11pt", `12` = "12pt"),
            selected = "12pt",
            width = "100%"
          ),
          fluidRow(
            column(
              width = 4,
              textInput(
                "mainfont",
                "Main font",
                width = "100%",
                placeholder = "Example: Times New Roman"
              )
            ),
            column(
              width = 4,
              textInput(
                "monofont",
                "Monospace font",
                width = "100%",
                placeholder = "Example: Consolas"
              )
            ),
            column(
              width = 4,
              textInput(
                "linenumber-font",
                tooltip(
                  trigger = list("Line number font", bs_icon("info-circle")),
                  "The font of the numbers that numbered-lines puts in the margin, in apaquarto-typst only."
                ),
                width = "100%",
                placeholder = "Default: DejaVu Sans Mono"
              )
            )
          )
        ),
        panel(
          heading = "Link Colors",
          p(
            "Name a colour the way LaTeX names it \u2014 one of ",
            tags$a(
              tags$code("xcolor"),
              href = "https://www.overleaf.com/learn/latex/Using_colors_in_LaTeX",
              target = "_blank",
              rel = "noopener noreferrer"
            ),
            "'s own, such as ",
            tags$code("teal"),
            ", or an HTML code such as ",
            tags$code("#cc0000"),
            ". Left blank, a link takes apaquarto's ",
            tags$code("#0074D9"),
            "."
          ),
          fluidRow(
            column(
              2,
              textInput(
                "linkcolor",
                placeholder = "#0074D9",
                tooltip(
                  trigger = list("Links", bs_icon("info-circle")),
                  "A link inside the document: a cross reference, or a link to a heading."
                ),
                width = "100%"
                
              )
            ),
            column(
              2,
              textInput(
                "urlcolor",
                placeholder = "#0074D9",
                tooltip(
                  trigger = list("URLs", bs_icon("info-circle")),
                  "A link that leaves the document, an email address included."
                ),
                width = "100%"
              )
            ),
            column(
              2,
              textInput(
                "citecolor",
                placeholder = "#0074D9",
                tooltip(
                  trigger = list("Citations", bs_icon("info-circle")),
                  "A citation, which points at the reference list."
                ),
                width = "100%"
              )
            ),
            column(
              2,
              textInput(
                "filecolor",
                placeholder = "#0074D9",
                tooltip(trigger = list("Files", bs_icon("info-circle")), "A link to a file."),
                width = "100%"
              )
            ),
            column(
              2,
              textInput(
                "toccolor",
                placeholder = "#0074D9",
                tooltip(
                  trigger = list("Table of Contents", bs_icon("info-circle")),
                  "The entries of the lists of contents, figures and tables. Body-text black by default, so that a list reads as a list rather than as a page of links."
                ),
                width = "100%"
              )
            )
          )
        )
      ),
      panel(
        heading = "Format-Specific Options",
        status = "primary",
        tags$div(
          width = "100%",
          class = "container p-0 m-0",
          tags$div(
            class = "row align-items-center border-bottom py-1, px-0",
            tags$div(tags$strong("Option"), class = "col-5"),
            tags$div(class = "col-3"),
            tags$div(tags$strong("Word"), class = "col-1 text-center p-0"),
            tags$div(tags$strong("Web"), class = "col-1 text-center p-0"),
            tags$div(tags$strong("LaTeX"), class = "text-center", class = "col-1 text-center p-0"),
            tags$div(tags$strong("Typst"), class = "col-1 text-center p-0")
          ),
          tags$div(
            class = "row align-items-center border-bottom p-1",
            tags$div(
              tooltip(
                trigger = list("First page number", bs_icon("info-circle")),
                "The number the first page carries, and the number the pages count on from. Useful for a chapter or an article that begins partway into a volume."
              ),
              class = "col-5"
            ),
            tags$div(
              numericInput(
                "first-page",
                label = NULL,
                value = 1,
                min = 1,
                width = "75px"
              ),
              class = "col-3"
            ),
            tags$div("", class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center"),
            tags$div(icon("check"), class = "col-1 text-center"),
            tags$div(icon("check"), class = "col-1 text-center")
          ),
          tags$div(
            class = "row align-items-center border-bottom p-1",
            tags$div("Number of blank lines above title", class = "col-5"),
            tags$div(
              numericInput(
                "blank-lines-above-title",
                label = NULL,
                value = 2,
                min = 0,
                width = "75px"
              ),
              class = "col-3"
            ),
            tags$div(icon("check"), class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center"),
            tags$div(icon("check"), class = "col-1 text-center")
          ),
          tags$div(
            class = "row align-items-center border-bottom p-1",
            tags$div("Lines between Author Names and Notes", class = "col-5"),
            tags$div(
              numericInput(
                "blank-lines-above-author-note",
                label = NULL,
                value = 2,
                min = 0,
                width = "75px"
              ),
              class = "col-3"
            ),
            tags$div(icon("check"), class = "col-1 border-primary text-center"),
            tags$div("", class = "col-1 border-primary text-center"),
            tags$div("", class = "col-1 border-primary text-center"),
            tags$div(icon("check"), class = "col-1 border-primary text-center")
          ),
          tags$div(
            class = "row align-items-center border-bottom p-1",
            tags$div(
              tooltip(
                trigger = list("Leading", bs_icon("info-circle")),
                "The space between the lines of a paragraph, and between one paragraph and the next, as Typst measures it: from the bottom of one line to the top of the next. The 16pt of manuscript mode is 24pt on the page, double spacing for 12pt type. Any Typst length works."
              ),
              class = "col-5"
            ),
            tags$div(
              textInput(
                "leading",
                label = NULL,
                placeholder = "Default: 16pt (man, stu), 18pt (thesis)",
                width = "100%"
              ),
              class = "col-3"
            ),
            tags$div("", class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center"),
            tags$div(icon("check"), class = "col-1 text-center")
          ),
          tags$div(
            class = "row align-items-center border-bottom p-1",
            tags$div(
              tooltip(
                trigger = list("Block spacing", bs_icon("info-circle")),
                "The space above and below a block quotation, a list, a figure, a table or a code block. Left empty while Leading is set, it takes the Leading."
              ),
              class = "col-5"
            ),
            tags$div(
              textInput(
                "spacing",
                label = NULL,
                placeholder = "Default: the leading",
                width = "100%"
              ),
              class = "col-3"
            ),
            tags$div("", class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center"),
            tags$div(icon("check"), class = "col-1 text-center")
          ),
          tags$div(
            class = "row align-items-center border-bottom p-1",
            tags$div(
              tooltip(
                trigger = list("Columns in the body", bs_icon("info-circle")),
                "How many columns the body is set in. Journal mode sets two; 1 puts a journal article in a single column. The masthead and the title block span the page either way."
              ),
              class = "col-5"
            ),
            tags$div(
              selectInput(
                "cols",
                label = NULL,
                choices = c(`The mode's own` = "", `1` = "1", `2` = "2"),
                selected = "",
                width = "100%"
              ),
              class = "col-3"
            ),
            tags$div("", class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center"),
            tags$div(icon("check"), class = "col-1 text-center")
          ),
          tags$div(
            class = "row align-items-center border-bottom p-1",
            tags$div(
              tooltip(
                trigger = list("PDF accessibility", bs_icon("info-circle")),
                "The .pdf is built with lualatex, so a screen-reader standard can be asked for. flextable tables are not yet ua-2 compliant and will stop the build."
              ),
              class = "col-5"
            ),
            tags$div(
              class = "col-3",
              selectInput(
                "pdf-standard",
                label = NULL,
                choices = c(
                  None = "",
                  `ua-2` = "ua-2",
                  `a-2b` = "a-2b"
                ),
                selected = "",
                width = "100%"
              )
            ),
            tags$div("", class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center"),
            tags$div(icon("check"), class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center")
          ),
          tags$div(
            class = "row align-items-center p-1",
            tags$div(
              tooltip(
                trigger = list("Notebook view", bs_icon("info-circle")),
                "The apaquarto-html no longer builds a standalone preview page for a document pulled in with an embed. Tick this to get the Source: link and its preview page back."
              ),
              class = "col-5"
            ),
            tags$div(class = "col-3", checkboxInput("notebook-view", label = NULL)),
            tags$div("", class = "col-1 text-center"),
            tags$div(icon("check"), class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center"),
            tags$div("", class = "col-1 text-center")
          )
        )
      ),
      ## Suppress ----
      panel(
        heading = "Suppress Document Elements",
        status = "primary",
        tags$div(
          align = 'left',
          class = "multicol",
          checkboxGroupInput(
            inputId = "suppress",
            label = NULL,
            inline = FALSE,
            choices = c(
              `Title Page` = "suppress-title-page",
              `Title Page Number` = "suppress-title-page-number",
              Title = "suppress-title",
              `Short Title` = "suppress-short-title",
              `Title in Introduction` = "suppress-title-introduction",
              Author = "suppress-author",
              Affiliation = "suppress-affiliation",
              `Author Note` = "suppress-author-note",
              `ORCID` = "suppress-orcid",
              `Status Change Paragraph` = "suppress-status-change-paragraph",
              `Disclosures Paragraph` = "suppress-disclosures-paragraph",
              `CRediT Statement` = "suppress-credit-statement",
              `Corresponding Paragraph` = "suppress-corresponding-paragraph",
              `Corresponding Group` = "suppress-corresponding-group",
              `Corresponding Department` = "suppress-corresponding-department",
              `Corresponding Affiliation` = "suppress-corresponding-affiliation-name",
              `Corresponding Address` = "suppress-corresponding-address",
              `Corresponding City` = "suppress-corresponding-city",
              `Corresponding Region` = "suppress-corresponding-region",
              `Corresponding Postal Code` = "suppress-corresponding-postal-code",
              `Corresponding Country` = "suppress-corresponding-country",
              `Corresponding Email` = "suppress-corresponding-email",
              `Abstract` = "suppress-abstract",
              `Impact Statement` = "suppress-impact-statement",
              `Keywords` = "suppress-keywords",
              `Supplemental Materials` = "suppress-supplemental-materials"
            )
          )
        )
      )
  ),
  ### Mode ----
  nav_panel(
    title = "Mode/Output",
    panel(
      heading = "Document Mode and Output Format",
      status = "primary",
      checkboxGroupInput(
        "formattype",
        label = "Output Formats",
        inline = TRUE,
        width = "100%",
        choices = c(
          `Word (.docx)` = "apaquarto-docx",
          `Web (.html)` = "apaquarto-html",
          `Typst (.pdf)` = "apaquarto-typst",
          `LaTeX (.pdf)` = "apaquarto-pdf"
        ),
        selected = c(
          "apaquarto-docx",
          "apaquarto-html",
          "apaquarto-typst",
          "apaquarto-pdf"
        )
      ),
      radioButtons(
        inline = TRUE,
        "documentmode",
        label = "Document mode",
        choices = c(
          Manuscript = "manuscript",
          Journal = "journal",
          `LaTeX Style Document` = "document",
          Student = "student",
          `Thesis/Dissertation` = "thesis"
        ),
        selected = "manuscript"
      ),
      tabsetPanel(
        id = "modeoptions", 
        selected = "tb-journal",
        ### Journal ----
        tabPanel(
          title = "Journal",
          value = "tb-journal",
          p(
            "Journal and LaTeX Style Document work in apaquarto-typst and apaquarto-pdf. Other document modes work in all output formats. A LaTeX Style Document is one continuous column with no title page or running head: the title, an inset abstract and the author note (as a footnote) on the first page, and the page number at the foot."
          ),
          panel(
            heading = "Journal Mode Options (apaquarto-pdf and apaquarto-typst)",
            textInput(
              "journal-title",
              "Journal Title",
              width = "100%",
              placeholder = "Example: Journal of Educational Psychology"
            ),
            fluidRow(
              column(
                4,
                textInput(
                  "journal-volume",
                  "Journal Volume",
                  width = "100%",
                  placeholder = "Example: 10"
                )
              ),
              column(
                4,
                textInput(
                  "journal-issue",
                  "Journal Issue Number",
                  width = "100%",
                  placeholder = "Example: 2"
                )
              ),
              column(
                4,
                textInput(
                  "journal-pages",
                  "Journal Pages",
                  width = "100%",
                  placeholder = "Example: 10--60"
                )
              )
            ),
            fluidRow(
              column(4,textInput(
                "journal-year",
                "Publication Year",
                width = "100%",
                placeholder = paste0("Example: ", current_year)
              )),
              column(4,textInput(
                "journal-url",
                "url/doi",
                width = "100%",
                placeholder = "Example: https://doi.org/10.32614/CRAN.package.apa7"
              )),
              column(4,textInput(
                "journal-logo",
                "Journal Logo",
                width = "100%",
                placeholder = "Examples: default or file name (e.g., logo.png)"
              ))
            ),
            fluidRow(
              column(
                4,
                textInput(
                  "journal-copyrightnotice",
                  "Copyright Year",
                  width = "100%",
                  placeholder = paste0("Example: ", current_year)
                )
              ),
              column(
                4,
                textInput(
                  "journal-copyrighttext",
                  "Copyright Text",
                  width = "100%",
                  placeholder = "Example: The Author(s). All rights reserved."
                )
              ),
              column(
                4,
                textInput(
                  "journal-issn",
                  "ISSN",
                  width = "100%",
                  placeholder = "Example: 0022-0663"
                )
              )
            ))
        ),
        ### Student ----
        tabPanel(
          value = "tb-student", 
          title = "Student",
          panel(
            heading = "Student Paper Options",
            fluidRow(
              column(
                3,
                textInput("course", "Course", width = "100%", placeholder = "Example: Introduction to Statistics (EDUC 5101)")
              ),
              column(
                3,
                textInput(
                  "professor",
                  "Professor",
                  width = "100%",
                  placeholder = "Example: W. Joel Schneider"
                )
              ),
              column(
                3,
                textInput(
                  "student-note",
                  "Student Paper Note",
                  width = "100%",
                  placeholder = "Example: Student ID: 12345"
                )
              ),
              column(
                3,
                dateInput("duedate", "Due Date", width = "100%", format = "yyyy-mm-dd")
              )
            ),
            checkboxInput("includeduedate", "Include due date"),
            # Since apaquarto 7.1.0 a student paper has no author note
            # unless the document asks for one with
            # `suppress-author-note: false`, since APA's student papers
            # leave it out. This box writes that false; ticking Author Note
            # under Suppress Document Elements still takes it away.
            checkboxInput(
              "student-author-note",
              "Include an author note (a student paper leaves it out unless the instructor asks for one)"
            )
          )
                 ),
        ### Dissertation ----
        tabPanel(
          value = "tb-dissertation",
          title = "Dissertation",
          panel(
            heading = "Dissertation/Thesis Options",
            p(
              "Set ",
              tags$strong("Document Mode"),
              " to Thesis/Dissertation on the ",
              tags$strong("Format Options"),
              " tab, then fill in what belongs on the title page. Every field is optional: a field left out leaves its part of the page out. ",
              tags$a(
                "(More information)",
                href = "https://wjschne.github.io/apaquarto/options.html#dissertations-and-theses",
                rel = "noopener noreferrer",
                target = "_blank"
              )
            ),
            p(
              "apaquarto follows the Temple University Graduate School's 2024\u20132025 handbook. Confirm the current requirements with the Graduate School before submitting."
            ),
            radioButtons(
              inline = TRUE,
              "thesis-type",
              label = tooltip(
                trigger = list("Type of work", bs_icon("info-circle")),
                "The title page reads \"A Dissertation\" or \"A Thesis\"."
              ),
              choices = c(
                Dissertation = "Dissertation",
                Thesis = "Thesis",
                `Dissertation Proposal` = "Dissertation Proposal",
                `Thesis Proposal` = "Thesis Proposal"
              ),
              selected = "Dissertation"
            ),
            textInput(
              "thesis-submitted-to",
              "Submitted to",
              width = "100%",
              placeholder = "Default: the Temple University Graduate Board"
            ),
            textInput(
              "thesis-degree",
              tooltip(
                trigger = list("Degree", bs_icon("info-circle")),
                "The degree the work answers to, as Student Services Banner names it."
              ),
              width = "100%",
              placeholder = "Example: Doctor of Philosophy"
            ),
            textInput(
              "thesis-date",
              tooltip(
                trigger = list("Date", bs_icon("info-circle")),
                "The diploma date, not the date of the defence."
              ),
              width = "100%",
              placeholder = "Example: May 2027"
            ),
            textInput(
              "thesis-copyright",
              tooltip(
                trigger = list("Copyright year", bs_icon("info-circle")),
                "Taken from the year in the date above when left blank."
              ),
              width = "100%",
              placeholder = "Example: 2027"
            ),
            checkboxInput(
              "thesis-copyright-suppress",
              "Leave the copyright page out",
              value = FALSE,
              width = "100%"
            ),
            tags$h5("Title page margins", style = "margin-top: 12px"),
            p(
              "The title page alone. A side left empty keeps its inch, and the",
              " other pages take the document's margins from the ",
              tags$strong("Format Options"),
              " tab."
            ),
            fluidRow(
              column(
                3,
                textInput(
                  "thesis-title-margin",
                  tooltip(
                    trigger = list("All sides", bs_icon("info-circle")),
                    "Filled in, this is written on its own and the boxes beside it are left out."
                  ),
                  width = "100%",
                  placeholder = "Default: 1in"
                )
              ),
              column(3, textInput("thesis-title-margin-x", "Left and right", width = "100%")),
              column(3, textInput("thesis-title-margin-y", "Top and bottom", width = "100%"))
            ),
            fluidRow(
              column(3, textInput("thesis-title-margin-left", "Left", width = "100%")),
              column(3, textInput("thesis-title-margin-right", "Right", width = "100%")),
              column(3, textInput("thesis-title-margin-top", "Top", width = "100%")),
              column(3, textInput("thesis-title-margin-bottom", "Bottom", width = "100%"))
            )
          ),
          panel(
            heading = "Examining Committee",
            p(
              "In the order they are to be listed. Each member is set as one line, with commas between the name, the role and the affiliation."
            ),
            fluidRow(column(
              width = 12, datagridOutput2("gd_committee", height = "auto")
            )),
            actionButton(inputId = "addCommittee", label = "Add Committee Member", class = "btn-primary"),
            p(
              "Before clicking outside the table, be sure to finish editing a cell by clicking Enter on the keyboard or by clicking another cell within the table."
            )
          ),
          panel(
            heading = "Dedication and Acknowledgments",
            textAreaInput(
              "dedication",
              label = tooltip(
                trigger = list("Dedication", bs_icon("info-circle")),
                "Centred on a page of its own, with no heading."
              ),
              width = "100%",
              rows = 4,
              resize = "vertical"
            ),
            textAreaInput(
              "acknowledgments",
              label = tooltip(
                trigger = list("Acknowledgments", bs_icon("info-circle")),
                "Set under a heading of its own."
              ),
              width = "100%",
              rows = 6,
              resize = "vertical"
            )
          )
          
                 )
        
                  ),





   
      
    )
  ),
  ## Abstract ----
  nav_panel(
    title = "Abstract",
    panel(
      status = "primary",
      heading = "Abstract Page",
      textAreaInput(
        "abstract",
        label = "Abstract",
        width = "100%",
        rows = 6,
        resize = "vertical"
      ),
      textAreaInput(
        "impact-statement",
        label = "Impact Statement",
        width = "100%",
        rows = 6,
        resize = "vertical"
      ),
      selectizeInput(
        inputId = "keywords",
        label = "Keywords. Enter each word or phrase.",
        width = "100%",
        multiple = TRUE,
        choices = character(0),
        selected = NULL,
        options = list(
          'plugins' = list('remove_button'),
          'create' = TRUE,
          'persist' = TRUE
        )
      ),
      textInput(
        "supplemental-materials",
        width = "100%",
        label = tooltip(
          trigger = list("Supplemental Materials", bs_icon("info-circle")),
          "Usually a URL link to a file or webpage with a additional information."
        )
      ),
      checkboxInput(
        "word-count",
        label = tooltip(
          trigger = list("Word Count", bs_icon("info-circle")),
          "This option is available as a convenience. Strict APA style does not include a word count."
        )
      )
    )
  ),
  ## language ----
  nav_panel(
    title = "Language",
    panel(
      status = "primary",
      heading = "Language Options",
      selectInput(
        inputId = "lang",
        label = span(
          "Primary Language ",
          tags$a(
            "(More information)",
            href = "https://quarto.org/docs/authoring/language.html",
            rel = "noopener noreferrer",
            target = "_blank"
          )
        ),
        choices = c(
          Chinese = 'zh',
          Czech = 'cs',
          Dutch = 'nl',
          English = 'en',
          Finnish = 'fi',
          French = 'fr',
          German = 'de',
          Italian = 'it',
          Japanese = 'ja',
          Korean = 'ko',
          Polish = 'pl',
          Portuguese = 'pt',
          Russian = 'ru',
          Spanish = 'es'
        ),
        selected = "en"
      ),
      h3("Options Specific to apaquarto"),
      p(
        a(
          "More information",
          href = "https://wjschne.github.io/apaquarto/options.html#language-options",
          rel = "noopener noreferrer",
          target = "_blank"
        )
      ),
      textInput(
        "citation-last-author-separator",
        "Separator for the last author in narrative citations. For example, Smith, Davis, and Jones (2025)",
        placeholder = "Default: and",
        width = "100%"
      ),
      textInput(
        "citation-masked-author",
        "Replacement phrase for masked citations",
        placeholder = "Default:  Masked Citation",
        width = "100%"
      ),
      textInput(
        "citation-masked-date",
        "Replacement phrase for date in masked citations",
        placeholder = "Default: n.d.",
        width = "100%"
      ),
      textInput(
        "citation-masked-title",
        "Replacement phrase for the title in masked citations",
        placeholder = "Default: Masked Title",
        width = "100%"
      ),
      textInput(
        "masked-text",
        tooltip(
          trigger = list("Replacement for masked words in the text", bs_icon("info-circle")),
          "Printed in place of words marked as [Temple University]{.masked} when Mask authors is checked. Needs apaquarto 7.2.0."
        ),
        placeholder = "Default: [masked]",
        width = "100%"
      ),
      textInput(
        "title-block-author-note",
        "The heading of the author note",
        placeholder = "Default: Author Note",
        width = "100%"
      ),
      textInput(
        "title-block-correspondence-note",
        "Correspondence introduction",
        placeholder = "Default: Correspondence concerning this article should be addressed to",
        width = "100%"
      ),
      textInput(
        "email",
        tooltip(
          trigger = list("The word for an email address", bs_icon("info-circle")),
          "The label before the corresponding author's address in the correspondence note."
        ),
        placeholder = "Default: Email",
        width = "100%"
      ),
      textInput(
        "title-block-role-introduction",
        "The phrase introducing the author roles",
        placeholder = "Default: Author roles were classified using the Contributor Role Taxonomy (CRediT; https://credit.niso.org/) as follows:",
        width = "100%"
      ),
      textInput(
        "title-impact-statement",
        "Impact statement heading",
        placeholder = "Default: Impact Statement",
        width = "100%"
      ),
      textInput(
        "title-supplemental-materials",
        "Supplemental materials heading",
        placeholder = "Default: Supplemental Matterials",
        width = "100%"
      ),
      textInput(
        "title-word-count",
        span(
          "The phrase before the word count when",
          tags$code("word-count: true")
        ),
        placeholder = "Default: Word Count",
        width = "100%"
      ),
      textInput(
        "references-meta-analysis",
        "Explanation for meta-analytic explanations",
        placeholder = "Default: References marked with an asterisk indicate studies included in the meta-analysis.",
        width = "100%"
      ),
      textInput(
        "section-title-introduction",
        tooltip(
          trigger = list(
            "The heading apaquarto takes out of the body",
            bs_icon("info-circle")
          ),
          "A level-one heading of this name at the start of the body is removed, because APA does not label the introduction. Name it in your language so that the heading is matched."
        ),
        placeholder = "Default: Introduction",
        width = "100%"
      ),
      textInput(
        "figure-panel",
        tooltip(
          trigger = list("The word for a figure panel", bs_icon("info-circle")),
          "The panels of a multipanel figure are labelled Panel A, Panel B, and so on."
        ),
        placeholder = "Default: Panel",
        width = "100%"
      ),
      textInput(
        "language-journal-volume",
        tooltip(
          trigger = list("The word for a volume", bs_icon("info-circle")),
          "The word before the volume number in the journal masthead."
        ),
        placeholder = "Default: Vol.",
        width = "100%"
      ),
      textInput(
        "language-journal-issue",
        tooltip(
          trigger = list("The word for an issue", bs_icon("info-circle")),
          "The word before the issue number in the journal masthead."
        ),
        placeholder = "Default: No.",
        width = "100%"
      ),
      textInput(
        "figure-table-note",
        tooltip(
          trigger = list("The word introducing a note", bs_icon("info-circle")),
          "The word before the full stop in the note under a figure, a table or an illustration."
        ),
        placeholder = "Default: Note",
        width = "100%"
      ),
      textInput(
        "table-continued",
        tooltip(
          trigger = list("The wording of a continued table", bs_icon("info-circle")),
          "What follows a table's number at the top of a page the table runs on to, as in Table 1 (continued)."
        ),
        placeholder = "Default: (continued)",
        width = "100%"
      ),
      checkboxInput(
        "translate-wording",
        label = tooltip(
          trigger = list(
            "Translate the rest of the wording",
            bs_icon("info-circle")
          ),
          "Quarto's own headings and prefixes, and the lines of a dissertation's front matter. Quarto already translates most of these for the primary language above, so these boxes are for a word it has got wrong or has not got at all. A box left empty changes nothing."
        ),
        value = FALSE,
        width = "100%"
      ),
      conditionalPanel(
        condition = "input['translate-wording'] == true",
        accordion(
          open = FALSE,
          accordion_panel(
            "Quarto's Headings and Prefixes",
            language_word_inputs(quarto_words)
          ),
          accordion_panel(
            "A Dissertation's Front Matter",
            p(
              "Used in Thesis/Dissertation mode only.",
              " A line left empty is set in English."
            ),
            language_word_inputs(thesis_words)
          )
        )
      )
    )
  ),
  ## body ----
  nav_panel(
    title = "Document Body",
    panel(
      heading = "Everything Below the Options",
      status = "primary",
      p(
        "Importing a .qmd puts the whole of the document below its YAML in here \u2014 the prose, the headings, the code chunks, the reference div and the appendices \u2014 and it is written back out underneath the options unchanged. So a document can be brought in, its options changed here, and the result pasted back over the original."
      ),
      p(
        "Left empty, the app writes a skeleton of APA headings instead, as it always has."
      ),
      textAreaInput(
        "body",
        label = NULL,
        width = "100%",
        rows = 24,
        resize = "vertical",
        placeholder = "# Method\n\n## Participants\n\nImport a .qmd above, or write here, or leave this empty for a skeleton."
      ),
      actionButton("clearbody", label = "Clear", class = "btn-primary mb-2"),
      p("Clearing this brings the skeleton back.")
    )
  ),
  ## make yaml----
  nav_panel(
    title = "Make Document",
    panel(
      heading = "Make Document",
      status = "primary",
      tags$ol(
        tags$li(
          tags$span("In your project folder, install apaquarto "),
          tags$a(
            "(Instructions here).",
            href = "https://wjschne.github.io/apaquarto/installation.html",
            rel = "noopener noreferrer",
            target = "_blank"
          )
        ),
        tags$li("Create an empty .qmd file."),
        tags$li("Click Update button below."),
        tags$li("Paste resulting code into your .qmd file."),
        tags$li("Write a great paper!")
      ),
      actionButton("btnmakedocument", label = "Update", class = "mb-2"),
      tags$br(),
      uiOutput("makedocument")
    ),
    ## the .docx path, for people who will not use Quarto ----
    panel(
      heading = "Or Work in Word Instead",
      status = "primary",
      p(
        "A .docx in APA style, built from what you have entered on the",
        " other tabs: the title page for the mode you chose, the abstract,",
        " and a skeleton of APA headings. Every apaquarto style is defined",
        " in it — Title, Author, Abstract, the headings, Block Text,",
        " Bibliography and the rest — so you can keep writing in Word",
        " and pick any of them from the Styles gallery. Quarto is not",
        " needed, and nothing has to be installed."
      ),
      p(
        tags$strong("What it cannot do."),
        " Everything apaquarto builds while it renders stays behind:",
        " citations and the reference list from a .bib, figures, tables,",
        " cross references, and the options that are applied at render",
        " time. How you handle references is up to you. I recommend using a Zotero word processor plugin (for MS Word,  LibreOffice, or Google Docs)."
      ),
      downloadButton("downloaddocx", "Download .docx", class = "mb-2"),
      uiOutput("docxmessage")
    )
  )
)
)
# server ----
server <- function(input, output, session) {
  d_author <- read_csv("author.csv", col_types = "icccllcccccccccccccc")
  
  d_affiliation <- read_csv("affiliation.csv", col_types = "iiccccccccc")
  
  # The examining committee of a dissertation. Held the way
  # the affiliations are, so that a member can be added and deleted in the
  # grid, and written out in the order the rows are in.
  d_committee <- tibble(
    committee_id = 1L,
    committee_name = NA_character_,
    committee_role = NA_character_,
    committee_affiliation = NA_character_
  )
  
  cnames <- colnames(d_author) |>
    str_remove_all("^author_") |>
    str_remove_all("^role_") |>
    to_title_case()
  cnames[cnames == "Orcid"] <- "ORCID"
  cnames[cnames == "Id"] <- "Delete"
  
  anames <- colnames(d_affiliation) |>
    str_remove_all("^affiliation_") |>
    str_remove_all("^role_") |>
    to_title_case()
  
  anames[anames == "Url"] <- "URL"
  anames[anames == "Id"] <- "Delete"
  
  author_select <- reactiveVal(1)
  r_committee <- reactiveVal(d_committee)
  # The document mode the four list checkboxes were last set for. An import
  # writes the mode it read straight in here, so that the observer below sees
  # no change and leaves the lists the imported file asked for alone.
  r_listmode <- reactiveVal(NULL)
  r_affiliation_current <- reactiveVal(d_affiliation)
  r_affiliation <- reactiveVal(d_affiliation)
  r_yaml <- reactiveVal("")
  # The front matter of the last file imported, kept whole so that the
  # fields the app has no box for can be written back out with the rest.
  r_frontmatter <- reactiveVal(NULL)
  # What is left to do by hand in the Word paper last converted, or NULL when
  # the document did not come from one.
  r_word <- reactiveVal(NULL)
  
  # gd_author ----
  output$gd_author <- renderDatagrid2({
    datagrid(
      d_author,
      colnames = cnames,
      data_as_input = TRUE,
      sortable = FALSE,
      colwidths = "auto",
      bodyHeight = "auto",
      editingEvent = "click"
    ) %>%
      grid_columns(
        column = c("author_name", "author_orcid", "author_email"),
        width = c(300, 200, 200)
      ) |>
      grid_columns(
        column = c("author_corresponding", "author_deceased"),
        width = 120
      ) |>
      grid_columns(column = c("author_id"), width = 80) |>
      grid_columns(
        column = c(
          "role_conceptualization",
          "role_data_curation",
          "role_formal_analysis",
          "role_funding_acquisition",
          "role_investigation",
          "role_methodology",
          "role_project_administration",
          "role_resources",
          "role_software",
          "role_supervision",
          "role_validation",
          "role_visualization",
          "role_writing",
          "role_editing"
        ),
        width = c(140, 100, 140, 160, 100, 100, 160, rep(100, 7)),
        align = "center"
      ) |>
      grid_col_button(
        "author_id",
        inputId = "author_delete",
        label = "Delete",
        icon = icon("trash")
      ) |>
      grid_editor(column = "author_name", type = "text") %>%
      grid_col_checkbox(column = "author_corresponding") %>%
      grid_editor(column = "author_email", type = "text") %>%
      grid_editor(column = "author_orcid", type = "text") %>%
      grid_col_checkbox(column = "author_deceased") %>%
      grid_editor(
        column = c(
          "role_conceptualization",
          "role_data_curation",
          "role_formal_analysis",
          "role_funding_acquisition",
          "role_investigation",
          "role_methodology",
          "role_project_administration",
          "role_resources",
          "role_software",
          "role_supervision",
          "role_validation",
          "role_visualization",
          "role_writing",
          "role_editing"
        ),
        type = "radio",
        choices = c("No", "Yes", "Lead", "Supporting", "Equal")
      ) |>
      # grid_editor_opts(editingEvent = "click") |>
      grid_click(inputId = "author_click") |>
      grid_complex_header(
        "Roles" = c(
          "role_conceptualization",
          "role_data_curation",
          "role_formal_analysis",
          "role_funding_acquisition",
          "role_investigation",
          "role_methodology",
          "role_project_administration",
          "role_resources",
          "role_software",
          "role_supervision",
          "role_validation",
          "role_visualization",
          "role_writing",
          "role_editing"
        )
      )
  })
  
  # gd_affiliation ----
  output$gd_affiliation <- renderDatagrid2(
    datagrid(
      r_affiliation_current(),
      colwidths = "guess",
      colnames = anames,
      bodyHeight = "auto",
      editingEvent = "click",
      sortable = FALSE
    ) |>
      grid_col_button(
        "affiliation_id",
        inputId = "affiliation_delete",
        label = "Delete",
        icon = icon("trash")
      ) |>
      grid_columns(columns = c("author_id"), hidden = TRUE) |>
      grid_editor(column = "affiliation_name", type = "text") |>
      grid_editor(column = "affiliation_department", type = "text") |>
      grid_editor(column = "affiliation_group", type = "text") |>
      grid_editor(column = "affiliation_address", type = "text") |>
      grid_editor(column = "affiliation_city", type = "text") |>
      grid_editor(column = "affiliation_region", type = "text") |>
      grid_editor(column = "affiliation_country", type = "text") |>
      grid_editor(column = "affiliation_postal_code", type = "text") |>
      grid_editor(column = "affiliation_url", type = "text") |>
      grid_click("affiliation_click")
  )
  
  # gd_committee ----
  output$gd_committee <- renderDatagrid2(
    datagrid(
      r_committee(),
      colwidths = "guess",
      colnames = c("Delete", "Name", "Role", "Affiliation"),
      bodyHeight = "auto",
      editingEvent = "click",
      sortable = FALSE
    ) |>
      grid_col_button(
        "committee_id",
        inputId = "committee_delete",
        label = "Delete",
        icon = icon("trash")
      ) |>
      grid_columns(
        column = c("committee_name", "committee_role"),
        width = c(300, 250)
      ) |>
      grid_columns(column = c("committee_id"), width = 80) |>
      grid_editor(column = "committee_name", type = "text") |>
      grid_editor(column = "committee_role", type = "text") |>
      grid_editor(column = "committee_affiliation", type = "text") |>
      grid_click("committee_click")
  )
  
  # the lists a mode carries by default----
  #
  # A dissertation carries a table of contents and a list for each kind of
  # float unless it says otherwise, which is the other way round from every
  # other mode. The boxes are set to match whenever the mode changes, so that
  # what they show is what the document will do; the YAML then records only
  # the departures from it. Nothing is touched on the first pass, or when an
  # import has already said what the lists are to be.
  observeEvent(input$documentmode, {
    previous <- r_listmode()
    r_listmode(input$documentmode)
    if (is.null(previous) ||
        identical(previous, input$documentmode)) {
      return()
    }
    thesis_mode <- identical(input$documentmode, "thesis")
    for (fd in c(
      "list-of-contents",
      "list-of-figures",
      "list-of-tables",
      "list-of-illustrations"
    )) {
      updateCheckboxInput(session = session,
                          inputId = fd,
                          value = thesis_mode)
    }
  })

  # the mode's own tab ----
  #
  # Three of the five modes have a tab of options to themselves, and the tab
  # a reader wants next is the one for the mode they have just picked.
  # Manuscript and the LaTeX style document have no tab of their own, so for
  # those the tabset is left where it is. The abbreviations are here as well
  # because an imported document may be written with them.
  observeEvent(input$documentmode, {
    tab <- c(
      journal = "tb-journal",
      jou = "tb-journal",
      student = "tb-student",
      stu = "tb-student",
      thesis = "tb-dissertation"
    )[input$documentmode]
    if (!is.na(tab)) {
      updateTabsetPanel(session = session,
                        inputId = "modeoptions",
                        selected = unname(tab))
    }
  })

  # add committee member----
  observeEvent(input$addCommittee, {
    current <- input$gd_committee_data
    if (is.data.frame(current) && nrow(current) > 0) {
      current$rowKey <- NULL
      r_committee(as_tibble(current))
    }
    new_id <- ifelse(nrow(r_committee()) == 0, 1L, as.integer(max(r_committee()$committee_id)) + 1L)
    new_row <- bind_rows(d_committee |> filter(FALSE), tibble(committee_id = new_id))
    r_committee(bind_rows(r_committee(), new_row))
    grid_proxy_add_row("gd_committee", new_row)
  })
  
  # delete committee member----
  observeEvent(input$committee_delete, {
    delete_id <- as.numeric(input$committee_delete)
    r_committee(r_committee() |>
                  filter(committee_id != delete_id))
    data <- input$gd_committee_data
    rowKey <- data$rowKey[data$committee_id == delete_id]
    grid_proxy_delete_row(proxy = "gd_committee", rowKey)
  })
  
  author_row <- function(i) {
    current_author_id = NA
    d_author_current <- input$gd_author_data
    if (length(d_author_current) == 0) {
      return(NULL)
    }
    if (is.null(d_author_current)) {
      d_author_current <- d_author
    }
    
    if (!is.null(i)) {
      if (i > 0 & nrow(d_author_current) > 0) {
        new_author_id <- d_author_current[i, "author_id", drop = TRUE]
        
        if (!all(i == author_select())) {
          d_affiliation_current <- input$gd_affiliation_data
          if (is.data.frame(d_affiliation_current)) {
            d_affiliation_current <- d_affiliation_current |>
              select(-rowKey) |>
              mutate(across(affiliation_name:affiliation_url, as.character))
            current_author_id <- input$gd_author_data[author_select(), "author_id", drop = TRUE]
          }
          
          if (!is.na(current_author_id) &
              is.data.frame(d_affiliation_current)) {
            if (nrow(d_affiliation_current) > 0) {
              r_affiliation(
                r_affiliation() |>
                  unique() |>
                  filter(author_id != current_author_id) |>
                  bind_rows(unique(d_affiliation_current))
              )
            }
          }
        }
        r_affiliation_current(r_affiliation() |>
                                filter(author_id == new_author_id) |>
                                unique())
      }
      author_select(i)
    }
  }
  
  # author row ----
  observeEvent(input$author_click, {
    i <- input$author_click$row
    if (!is.null(i)) {
      author_row(i)
    }
  })
  
  author_n <- reactiveVal(nrow(d_author))
  
  # add author----
  observeEvent(input$addAuthor, {
    if (!adding_author) {
      new_author_id <- author_n() + 1
      
      new_affiliation_id <- ifelse(nrow(r_affiliation()) == 0,
                                   1,
                                   max(r_affiliation()$affiliation_id) + 1)
      new_author <- tibble(
        author_id = new_author_id,
        author_corresponding = FALSE,
        author_deceased = FALSE
      ) |>
        bind_rows(d_author |> filter(FALSE)) |>
        mutate(across(starts_with("role_"), \(x) "No"))
      
      d_author <- bind_rows(unique(d_author), unique(new_author))
      
      r_affiliation(bind_rows(
        r_affiliation() |>
          filter(affiliation_id != new_affiliation_id) |>
          unique(),
        tibble(affiliation_id = new_affiliation_id, author_id = new_author_id) |>
          unique()
      ))
      
      grid_proxy_add_row(proxy = "gd_author", new_author)
      author_n(author_n() + 1)
    }
  })
  
  # delete author----
  observeEvent(input$author_delete, {
    d_author <- d_author |>
      filter(author_id != input$author_delete)
    data = input$gd_author_data
    rowKey <- data$rowKey[data$author_id == input$author_delete]
    grid_proxy_delete_row(proxy = "gd_author", rowKey)
    aff <- r_affiliation() |>
      filter(author_id != input$author_delete)
    aff$rowKey <- NULL
    r_affiliation(aff)
    r_affiliation_current(r_affiliation() |> filter(FALSE))
  })
  
  # add affiliation----
  observeEvent(input$addAffiliation, {
    d_author_current <- input$gd_author_data
    
    if (is.numeric(author_select()) &&
        !is.na(author_select()) &&
        author_select() <= nrow(d_author_current)) {
      current_author_id <- d_author_current |>
        slice(author_select()) |>
        pull(author_id)
      
      if (nrow(r_affiliation()) == 0) {
        new_id <- 1
      } else {
        new_id <- max(pull(r_affiliation(), affiliation_id)) + 1L
      }
      
      new_affiliation_row <- bind_rows(
        d_affiliation |> filter(FALSE),
        data.frame(affiliation_id = new_id, author_id = current_author_id)
      )
      
      r_affiliation(bind_rows(r_affiliation(), new_affiliation_row))
      grid_proxy_add_row("gd_affiliation", new_affiliation_row)
    }
  })
  
  # delete affiliation----
  observeEvent(input$affiliation_delete, {
    delete_id <- as.numeric(input$affiliation_delete)
    r_affiliation(r_affiliation() |>
                    filter(affiliation_id != delete_id))
    
    data = input$gd_affiliation_data
    rowKey <- data$rowKey[data$affiliation_id == delete_id]
    grid_proxy_delete_row(proxy = "gd_affiliation", rowKey)
  })
  
  # clear the body----
  observeEvent(input$clearbody, {
    updateTextAreaInput(session = session,
                        inputId = "body",
                        value = "")
    r_word(NULL)
  })
  
  # a paper from Word ----
  observeEvent(input$wordpaper, {
    paper <- input$wordpaper
    found <- jsonlite::fromJSON(paper$found)
    sources <- as.integer(ornull(paper$sources, 0L))
    
    # Only what was found is put in a box, so that nothing typed is lost to
    # a blank. What the paper before this one put there is another matter: it
    # is taken out again, unless it has been changed since.
    before <- r_word()
    if (!is.null(before)) {
      if (identical(input$title, before$title)) {
        updateTextInput(session, "title", value = "")
      }
      if (identical(input$abstract, before$abstract)) {
        updateTextAreaInput(session, "abstract", value = "")
      }
      if (length(before$keywords) > 0 &&
          setequal(input$keywords, before$keywords)) {
        updateSelectizeInput(session, "keywords",
                             choices = character(0), selected = character(0))
      }
      if (before$sources > 0 && sources == 0) {
        files <- setdiff(input$bibliography, "references.bib")
        updateSelectizeInput(session, "bibliography",
                             choices = files, selected = files)
      }
    }
    title <- ifempty(found$title)
    if (length(title) > 0) {
      updateTextInput(session, "title", value = title)
    }
    if (length(ifempty(found$abstract)) > 0) {
      updateTextAreaInput(session, "abstract", value = found$abstract)
    }
    if (length(found$keywords) > 0) {
      updateSelectizeInput(session, "keywords",
                           choices = found$keywords,
                           selected = found$keywords)
    }
    if (sources > 0) {
      files <- union(input$bibliography, "references.bib")
      updateSelectizeInput(session, "bibliography",
                           choices = files, selected = files)
    }
    updateTextAreaInput(session, "body", value = paper$body)
    r_word(list(
      name = paper$name,
      title = title,
      abstract = found$abstract,
      keywords = found$keywords,
      sources = sources,
      pictures = as.integer(ornull(paper$pictures, 0L)),
      matched = as.integer(ornull(found$typed$matched, 0L)),
      given = isTRUE(found$typed$sources > 0),
      todo = word_todo(found, sources)
    ))
  })
  
  # Another document takes the place of the one from Word.
  observeEvent(input$importqmd, r_word(NULL))
  
  output$wordresult <- renderUI({
    word <- req(r_word())
    count <- function(n, one) paste0(n, " ", one, if (n != 1) "s")
    tags$div(
      class = "alert alert-success mt-2",
      tags$strong(paste0("Converted ", word$name, ".")),
      tags$p(paste0(
        if (word$matched > 0)
          paste0("Matched ", count(word$matched, "typed citation"),
                 " with the .bib file. "),
        "Found ", count(word$sources, "source"),
        if (word$given) " in all" else " cited with Zotero", " and ",
        count(word$pictures, "picture"), ".",
        if (length(word$title) > 0)
          " Please check the title and abstract, which were taken from the paper."
      )),
      tags$p(
        "When you are ready, go to the Make Document tab, click Update, and",
        " then Download .zip."
      ),
      tags$strong("Left to do by hand"),
      tags$ul(lapply(word$todo, tags$li)),
      tags$a(
        "How to do each of these",
        href = "https://wjschne.github.io/apaquarto/convert.html",
        rel = "noopener noreferrer",
        target = "_blank"
      )
    )
  })
  
  # One affiliation, as the fields quarto reads. Anything the row does not
  # carry is left out rather than written as an empty value, and the column
  # name is given the spelling quarto uses: postal_code is postal-code there,
  # and a column is a column name only because R would not take the hyphen.
  affiliation_fields <- function(row) {
    out <- list()
    for (column in colnames(row)) {
      if (column %in% c("affiliation_id", "author_id", "rowKey")) {
        next
      }
      value <- row[[column]]
      if (length(value) == 0 ||
          all(is.na(value)) || all(trimws(value) == "")) {
        next
      }
      field <- column |>
        str_remove("^affiliation_") |>
        str_replace_all("_", "-")
      out[[field]] <- as.character(value)[1]
    }
    out
  }
  
  # make document ----
  build_document <- function() {
    author_row(1)
    
    d_author_current <- input$gd_author_data
    if (is.null(d_author_current)) {
      d_author_current <- d_author
    }
    author_yaml <- NA
    
    if (!is.null(d_author_current) & length(d_author_current) > 0) {
      if (nrow(d_author_current) > 0) {
        d_author_current$rowKey <- NULL
        author_yaml <- d_author_current |>
          mutate(author_name = ifelse(
            is.na(author_name),
            "Firstname Middlename Lastname",
            author_name
          )) |>
          pivot_longer(starts_with("role"), names_to = "role") |>
          mutate(role = str_replace_all(str_remove(role, "role_"), "_", " ")) |>
          nest(.by = -c(role, value), .key = "role") |>
          mutate(role = map(role, \(d) {
            d <- d |>
              filter(value != "No")
            if (nrow(d) == 0) {
              return(NA)
            }
            role_level <- d |>
              filter(value != "Yes") |>
              deframe() |>
              as.list()
            role <- d |>
              filter(value == "Yes") |>
              pull(role) |>
              as.list()
            
            if (length(role_level) > 0) {
              ll <- map2(names(role_level), role_level, \(n, v) {
                l <- list(v)
                names(l) <- n
                l
              })
              role <- append(role, ll)
            }
            role
          })) |>
          rename_with(.fn = \(x) str_remove(x, "^author_")) |>
          nest(.by = c(id), .key = "author") |>
          mutate(author = map2(author, id, \(d, i) {
            d <- d[, d |> apply(MARGIN = 2, \(x) ! all(is.na(x)))]
            if (all(!d$deceased)) {
              d$deceased <- NULL
            }
            if (all(!d$corresponding)) {
              d$corresponding <- NULL
            }
            x <- as.list(d)
            if ("role" %in% colnames(d)) {
              if (!all(is.na(d$role))) {
                x$role <- d$role[[1]]
              }
            }
            
            if (nrow(r_affiliation()) > 0) {
              r_affiliation(
                rows_update(
                  r_affiliation(),
                  as_tibble(input$gd_affiliation_data) %>%
                    select(-rowKey) %>%
                    mutate(across(
                      c(affiliation_id, author_id), as.integer
                    ), across(
                      -c(affiliation_id, author_id), as.character
                    )),
                  by = "affiliation_id"
                )
              )
              
              d_aff <- r_affiliation() |>
                filter(author_id == i)
              
              if (nrow(d_aff) > 0) {
                l_affiliation <- d_aff |>
                  rowwise() |>
                  group_split() |>
                  lapply(affiliation_fields) |>
                  Filter(f = \(a) length(a) > 0)
                if (length(l_affiliation) > 0) {
                  x$affiliation <- l_affiliation
                }
              }
            }
            
            x
          })) |>
          select(-id)
      }
    }
    
    nocite <- NULL
    if (length(input$nocite) > 0) {
      nocite <- lapply(input$nocite, \(x) {
        if (!str_detect(x, "^\\@")) {
          x <- paste0("@", x)
        }
        x
      }) |>
        paste(collapse = ", ")
      nocite <- paste0("nocitestart\n", nocite, "\nnociteend")
    }
    
    doc_list <- list(
      title = ifempty(input$title),
      shorttitle = ifempty(input$shorttitle),
      bibliography = ifempty(input$bibliography),
      floatsintext = input$floatsintext,
      # Left as the mode's own, the field is not written and apaquarto takes
      # the body's spacing (single in journal and document modes).
      `table-spacing` = ifempty(input$`table-spacing`),
      # Left as the mode's own, not written: on in a dissertation, off in
      # the other modes.
      `continued-titles` = switch(input$`continued-titles`,
                                  true = TRUE,
                                  false = FALSE,
                                  NULL),
      `numbered-lines` = input$`numbered-lines`,
      mask = input$mask,
      `no-ampersand-parenthetical` = input$`no-ampersand-parenthetical`,
      `meta-analysis` = input$`meta-analysis`,
      `nocite` = nocite
    )
    
    if (length(doc_list$title) == 0) {
      doc_list$title <- "My Title"
    }
    
    if (!all(is.na(author_yaml))) {
      l_author <- list(author = author_yaml[[1]])
      doc_list <- append(doc_list, l_author, after = 2)
    }
    
    if (length(input$suppress) > 0) {
      l_suppress <- rep(TRUE, length(input$suppress))
      names(l_suppress) <- input$suppress
      doc_list <- append(doc_list, l_suppress)
    }

    # A student paper keeps its author note only when asked to.
    if (input$documentmode %in% c("student", "stu") &&
        isTRUE(input$`student-author-note`) &&
        !("suppress-author-note" %in% input$suppress)) {
      doc_list$`suppress-author-note` <- FALSE
    }

    author_note <- list(
      `status-changes` = list(
        `affiliation-change` = ifempty(input$`affiliation-change`),
        deceased = ifempty(input$`deceased-note`)
      ),
      disclosures = list(
        `study-registration` = ifempty(input$`study-registration`),
        `data-sharing` = ifempty(input$`data-sharing`),
        `related-report` = ifempty(input$`related-report`),
        `conflict-of-interest` = ifempty(input$`conflict-of-interest`),
        `financial-support` = ifempty(input$`financial-support`),
        `gratitude` = ifempty(input$`gratitude`),
        `authorship-agreements` = ifempty(input$`author-agreements`)
      ),
      `correspondence-note` = ifempty(input$`correspondence-note`),
      `author-note-columns` = input$`author-note-columns`
    )
    
    author_note <- lapply(author_note, \(x) {
      x[lapply(x, length) == 0] <- NULL
      x
    })
    
    author_note[lapply(author_note, length) == 0] <- NULL
    
    doc_list <- append(doc_list, list(`author-note` = author_note), after = 3)
    
    doc_list <- append(
      doc_list,
      list(
        abstract = ifempty(input$abstract),
        `impact-statement` = ifempty(input$`impact-statement`),
        keywords = input$keywords,
        `supplemental-materials` = ifempty(input$`supplemental-materials`),
        `word-count` = input$`word-count`
      ),
      after = 4
    )
    
    # Options that belong to the document rather than to one format. Quarto
    # hands a top-level field to every format, and a format that has no use
    # for one ignores it, so the document mode, the fonts, the paper and the
    # link colours are written here rather than repeated per format.
    doc_list$documentmode <- input$documentmode
    doc_list$fontsize <- ifempty(input$fontsize)
    doc_list$`first-page` <- whole(input$`first-page`, unless = 1)
    doc_list$mainfont <- ifempty(input$mainfont)
    doc_list$monofont <- ifempty(input$monofont)
    doc_list$`linenumber-font` <- ifempty(input$`linenumber-font`)

    # The margins, which every format reads, and the geometry options, which
    # the .pdf alone reads and which are written after them so that where
    # both name a side the geometry option wins.
    doc_list$margin <- margin_value(
      input$margin,
      list(
        x = input$`margin-x`,
        y = input$`margin-y`,
        top = input$`margin-top`,
        bottom = input$`margin-bottom`,
        left = input$`margin-left`,
        right = input$`margin-right`
      )
    )
    doc_list$geometry <- ifempty(input$geometry)

    # A date under the author's name, for marking a draft. Ticked with the
    # box beside it left empty, apaquarto writes the date of the render.
    if (isTRUE(input$`draft-date-show`)) {
      doc_list$`draft-date` <- ornull(ifempty(input$`draft-date`), TRUE)
    }

    # typst's own spacing, which the other three formats ignore.
    doc_list$leading <- ifempty(input$leading)
    doc_list$spacing <- ifempty(input$spacing)
    doc_list$cols <- whole(ifempty(input$cols))

    if (isTRUE(input$`keep-introduction-heading`)) {
      doc_list$`keep-introduction-heading` <- TRUE
    }
    doc_list$`toc-depth` <- whole(input$`toc-depth`, unless = 3)
    
    
    for (cl in c("linkcolor",
                 "urlcolor",
                 "citecolor",
                 "filecolor",
                 "toccolor")) {
      doc_list[[cl]] <- ifempty(input[[cl]])
    }
    
    doc_list$`masked-citations` <- input$`masked-citations`
    
    # The student-paper fields, which since 6.0.1 are read in all four
    # formats rather than in the two pdf ones alone. The radio button gives
    # "student"; "stu" is how an imported document may spell it.
    if (input$documentmode %in% c("student", "stu")) {
      doc_list$course <- ifempty(input$course)
      doc_list$professor <- ifempty(input$professor)
      if (isTRUE(input$includeduedate)) {
        doc_list$duedate <- as.character(as.Date(input$duedate))
      }
      doc_list$note <- ifempty(input$`student-note`)
    }
    
    # The journal masthead. Quarto reserves `journal` as an object, so the
    # name goes under `title` rather than on `journal` itself, and version 6
    # assembles the issue line out of the year, the volume, the issue and the
    # pages rather than leaving it to be written by hand.
    if (input$documentmode == "journal" ||
        input$documentmode == "jou") {
      journal <- list(
        title = ifempty(input$`journal-title`),
        logo = ifempty(input$`journal-logo`),
        year = ifempty(input$`journal-year`),
        volume = ifempty(input$`journal-volume`),
        issue = ifempty(input$`journal-issue`),
        pages = ifempty(input$`journal-pages`),
        url = ifempty(input$`journal-url`),
        issn = ifempty(input$`journal-issn`),
        copyrightnotice = ifempty(input$`journal-copyrightnotice`),
        copyrighttext = ifempty(input$`journal-copyrighttext`)
      )
      journal[lapply(journal, length) == 0] <- NULL
      if (length(journal) > 0) {
        doc_list$journal <- journal
      }
    }
    
    # A dissertation or thesis, Every field is optional:
    # a field left out leaves its part of the title page out.
    if (input$documentmode == "thesis") {
      committee <- input$gd_committee_data
      if (!is.data.frame(committee) || nrow(committee) == 0) {
        committee <- r_committee()
      }
      l_committee <- NULL
      if (is.data.frame(committee) && nrow(committee) > 0) {
        committee$rowKey <- NULL
        l_committee <- committee |>
          rowwise() |>
          group_split() |>
          lapply(\(d) {
            member <- list(
              name = ifempty(d$committee_name),
              role = ifempty(d$committee_role),
              affiliation = ifempty(d$committee_affiliation)
            )
            member[lapply(member, length) == 0] <- NULL
            member
          })
        l_committee[lapply(l_committee, length) == 0] <- NULL
        if (length(l_committee) == 0) {
          l_committee <- NULL
        }
      }
      
      thesis <- list(
        type = ifempty(input$`thesis-type`),
        `submitted-to` = ifempty(input$`thesis-submitted-to`),
        degree = ifempty(input$`thesis-degree`),
        date = ifempty(input$`thesis-date`),
        copyright = ifempty(input$`thesis-copyright`),
        committee = l_committee,
        `title-margin` = margin_value(
          input$`thesis-title-margin`,
          list(
            x = input$`thesis-title-margin-x`,
            y = input$`thesis-title-margin-y`,
            top = input$`thesis-title-margin-top`,
            bottom = input$`thesis-title-margin-bottom`,
            left = input$`thesis-title-margin-left`,
            right = input$`thesis-title-margin-right`
          )
        )
      )
      if (isTRUE(input$`thesis-copyright-suppress`)) {
        thesis$copyright <- FALSE
      }
      thesis[lapply(thesis, length) == 0] <- NULL
      if (length(thesis) > 0) {
        doc_list$thesis <- thesis
      }
      doc_list$dedication <- ifempty(input$dedication)
      doc_list$acknowledgments <- ifempty(input$acknowledgments)
    }
    
    doc_list$lang <- input$lang
    language <- list()
    language$`citation-last-author-separator` <- ifempty(input$`citation-last-author-separator`)
    language$`citation-masked-author` <- ifempty(input$`citation-masked-author`)
    language$`citation-masked-date` <- ifempty(input$`citation-masked-date`)
    
    language$`title-block-author-note` <- ifempty(input$`title-block-author-note`)
    language$`title-block-correspondence-note` <- ifempty(input$`title-block-correspondence-note`)
    language$`title-block-role-introduction` <- ifempty(input$`title-block-role-introduction`)
    language$`title-impact-statement` <- ifempty(input$`title-impact-statement`)
    language$`title-supplemental-materials` <- ifempty(input$`title-supplemental-materials`)
    language$`title-word-count` <- ifempty(input$`title-word-count`)
    language$`references-meta-analysis` <- ifempty(input$`references-meta-analysis`)
    # Added in apaquarto 6
    language$`section-title-introduction` <- ifempty(input$`section-title-introduction`)
    language$`figure-panel` <- ifempty(input$`figure-panel`)
    language$`figure-table-note` <- ifempty(input$`figure-table-note`)
    language$`table-continued` <- ifempty(input$`table-continued`)
    language$`journal-volume` <- ifempty(input$`language-journal-volume`)
    language$`journal-issue` <- ifempty(input$`language-journal-issue`)
    # Added in apaquarto 7
    language$email <- ifempty(input$email)
    language$`citation-masked-title` <- ifempty(input$`citation-masked-title`)
    language$`masked-text` <- ifempty(input$`masked-text`)

    # Quarto's own words and a dissertation's front matter, from the tables
    # the Language tab builds its boxes out of. A box left empty is left out,
    # so the wording stays apaquarto's.
    for (key in c(quarto_words$key, thesis_words$key)) {
      language[[key]] <- ifempty(input[[language_word_input_id(key)]])
    }

    language[lapply(language, length) == 0] <- NULL
    if (length(language) > 0) {
      doc_list$language <- language
    }
    
    # The paper, which typst names differently from the other three: it wants
    # us-letter where .docx and LaTeX want letter, and iso-b5 where they want
    # b5. So the size is written into each format block in the spelling that
    # format understands rather than once at the top. Letter is what every
    # format takes when nothing says otherwise, so it is left unwritten.
    typst_paper <- c(
      letter = "us-letter",
      legal = "us-legal",
      tabloid = "us-tabloid",
      executive = "us-executive",
      b5 = "iso-b5"
    )
    papersize_for <- function(typst = FALSE) {
      size <- ifempty(input$papersize)
      if (is.null(size) || identical(size, "letter")) {
        return(NULL)
      }
      if (typst && size %in% names(typst_paper)) {
        return(unname(typst_paper[size]))
      }
      size
    }
    
    # A float a document declares for itself, Written
    # into each format block rather than once for all of them: quarto drops
    # latex-env on the way through an extension's shared options, and its own
    # LaTeX code then stops on the missing field.
    illustration_float <- NULL
    if (isTRUE(input$`illustration-float`)) {
      illustration_float <- list(custom = list(
        list(
          kind = "float",
          `reference-prefix` = "Illustration",
          key = "ill",
          `latex-env` = "illustration"
        )
      ))
    }
    
    # The lists each format can build. .html has no pages to find, so it takes
    # the contents alone; the other three take all four.
    lists_for <- function(html = FALSE) {
      l <- list(`list-of-contents` = isTRUE(input$`list-of-contents`))
      if (!html) {
        l$`list-of-figures` <- isTRUE(input$`list-of-figures`)
        l$`list-of-tables` <- isTRUE(input$`list-of-tables`)
        l$`list-of-illustrations` <- isTRUE(input$`list-of-illustrations`)
      }
      # In thesis mode all four are true unless the document says otherwise,
      # so only a false is worth writing; in every other mode only a true is.
      keep <- if (input$documentmode == "thesis")
        ! unlist(l)
      else
        unlist(l)
      l[!keep] <- NULL
      l
    }
    
    # ---- what the imported document carried and the app does not write ----
    #
    # Added before the formats so that they stay at the foot of the block,
    # which is where a reader looks for them.
    fm_kept <- r_frontmatter()
    for (field in names(unowned_fields(fm_kept, owned_fields))) {
      doc_list[[field]] <- fm_kept[[field]]
    }
    
    if (length(input$formattype) == 0) {
      doc_list$format <- list(`apaquarto-html` = list(toc = TRUE))
    } else {
      apaformats <- list()
      if ("apaquarto-html" %in% input$formattype) {
        # Quarto's own contents sits in the margin of a web page, which is
        # where a reader looks, and apaquarto adds none of its own while that
        # one is there. So asking for a contents in the body turns it off.
        html_format <- list(toc = !isTRUE(input$`list-of-contents`))
        html_format <- append(html_format, lists_for(html = TRUE))
        if (isTRUE(input$`notebook-view`)) {
          html_format$`notebook-view` <- TRUE
        }
        html_format$crossref <- illustration_float
        apaformats$`apaquarto-html` <- html_format
      }
      if ("apaquarto-docx" %in% input$formattype) {
        doc_list$`blank-lines-above-title` <- whole(input$`blank-lines-above-title`)
        doc_list$`blank-lines-above-author-note` <- whole(input$`blank-lines-above-author-note`)
        docx_format <- list(toc = FALSE)
        docx_format <- append(docx_format, lists_for())
        docx_format$papersize <- papersize_for(typst = FALSE)
        docx_format$crossref <- illustration_float
        apaformats$`apaquarto-docx` <- docx_format
      }
      if ("apaquarto-typst" %in% input$formattype) {
        doc_list$`blank-lines-above-title` <- whole(input$`blank-lines-above-title`)
        doc_list$`blank-lines-above-author-note` <- whole(input$`blank-lines-above-author-note`)
        typst_format <- list(toc = FALSE)
        typst_format <- append(typst_format, lists_for())
        typst_format$papersize <- papersize_for(typst = TRUE)
        typst_format$crossref <- illustration_float
        apaformats$`apaquarto-typst` <- typst_format
      }
      
      if ("apaquarto-pdf" %in% input$formattype) {
        pdf_format <- lists_for()
        pdf_format$papersize <- papersize_for()
        pdf_format$`pdf-standard` <- ifempty(input$`pdf-standard`)
        pdf_format$crossref <- illustration_float
        pdf_format$`keep-tex` <- FALSE
        apaformats$`apaquarto-pdf` <- pdf_format
      }
      doc_list$format <- apaformats
    }
    
    # The same for what sat inside a format block --- an include-in-header, a
    # theme, execute options --- and for a format the app does not write at
    # all, such as a revealjs or a plain docx alongside the apaquarto ones.
    imported_formats <- purrr::pluck(fm_kept, "format")
    if (is.list(imported_formats)) {
      for (fmt in names(doc_list$format)) {
        theirs <- imported_formats[[fmt]]
        for (field in names(unowned_fields(theirs, owned_format_fields))) {
          doc_list$format[[fmt]][[field]] <- theirs[[field]]
        }
        doc_list$format[[fmt]]$crossref <- merge_crossref(purrr::pluck(theirs, "crossref"),
                                                          doc_list$format[[fmt]]$crossref)
      }
      for (fmt in names(imported_formats)) {
        # An apaquarto format the writer left out is one the user unticked,
        # so it stays out; any other format is the document's own business.
        if (!(fmt %in% apa_formats) &&
            !(fmt %in% names(doc_list$format))) {
          doc_list$format[[fmt]] <- imported_formats[[fmt]]
        }
      }
    }
    
    doc_list[lapply(doc_list, length) == 0] <- NULL
    
    doc_yaml <- doc_list |>
      as.yaml(indent.mapping.sequence = T,
              handlers = list(
                logical = function(x) {
                  result <- ifelse(x, "true", "false")
                  class(result) <- "verbatim"
                  return(result)
                }
              )) |>
      gsub(pattern = "'false'", replacement = "false") |>
      gsub(pattern = "'true'", replacement = "true") |>
      gsub(pattern = "nocitestart\n", replacement = "") |>
      gsub(pattern = "\\s{2,}nociteend", replacement = "") |>
      gsub(pattern = "\\|\\-", replacement = "|")
    
    # The document's own body, when one was imported or written on the
    # Document Body tab. It is written back exactly as it came in: the point
    # of bringing a document in is to change its options and paste the result
    # back over the original, and anything rewritten here would be lost work.
    kept_body <- NULL
    if (length(input$body) > 0) {
      kept_body <- ifempty(trimws(input$body))
    }
    
    # A dissertation is written in chapters, and its level-one headings are
    # set in capitals with CHAPTER and a number above them, so the skeleton
    # under the YAML follows the mode.
    if (input$documentmode == "thesis") {
      body_skeleton <- paste0(
        "# Introduction\n\n",
        "<!-- Each level-1 heading begins a chapter of its own, on a page of",
        " its own, with CHAPTER and its number above it. -->\n\n",
        "## Background\n\n",
        "## Statement of the Problem\n\n",
        "# Review of the Literature\n\n",
        "# Method\n\n",
        "## Participants\n\n",
        "## Measures\n\n",
        "## Procedure\n\n",
        "# Results\n\n",
        "# Discussion\n\n",
        "## Limitations and Future Directions\n\n",
        "## Conclusion\n\n"
      )
    } else {
      body_skeleton <- paste0(
        "<!-- The introduction should not have a level-1 heading such as",
        " Introduction. If one is written here, apaquarto takes it out",
        " for you; set keep-introduction-heading: true to keep it. -->\n\n",
        "## Section in Introduction\n\n",
        "## Another Section in Introduction\n\n",
        "# Method\n\n",
        "## Participants\n\n",
        "## Measures\n\n",
        "## Procedure\n\n",
        "# Results\n\n",
        "# Discussion\n\n",
        "## Limitations and Future Directions\n\n",
        "## Conclusion\n\n"
      )
    }
    
    # Since apaquarto 6 the abstract and the impact statement may be written
    # as sections instead of in the YAML, which is easier on a long abstract:
    # it is spell checked and counted with the rest of the prose, and an
    # apostrophe in it stops nothing. The section is shown when the field has
    # been left empty.
    abstract_skeleton <- ""
    if (length(ifempty(input$abstract)) == 0) {
      abstract_skeleton <- paste0(
        "<!-- The abstract may be written here as a",
        " section rather than in the YAML above. Delete this if you would",
        " rather write it there. -->\n\n",
        "# Abstract\n\n",
        "Write the abstract here.\n\n"
      )
    }
    
    illustration_skeleton <- ""
    if (isTRUE(input$`illustration-float`)) {
      # Shown as a comment rather than as live markup, so that the document
      # the app hands back renders as it stands: a picture named here would
      # be one the writer has yet to put in the folder.
      illustration_skeleton <- paste0(
        "<!-- An Illustration is a float of its own, numbered apart from the\n",
        "figures. Its apa-note works as a figure's does. Uncomment this and\n",
        "point it at a picture of your own:\n\n",
        "::: {#ill-example apa-note=\"The note below the illustration.\"}\n",
        "![](your-image.png)\n\n",
        "The illustration caption.\n",
        ":::\n",
        "-->\n\n"
      )
    }
    
    if (is.null(kept_body)) {
      document_text <- paste0(
        abstract_skeleton,
        body_skeleton,
        illustration_skeleton,
        "# References\n\n",
        "<!-- References will auto-populate in the refs div below -->\n\n",
        "::: {#refs}\n",
        ":::\n\n",
        "# This Section Is an Appendix {#apx-a}\n\n",
        "# Another Appendix {#apx-b}\n"
      )
    } else {
      document_text <- paste0(kept_body, "\n")
    }
    
    doc_yaml <- paste0("---\n", trimws(doc_yaml), "\n---\n\n", document_text)
    
    # A paper from Word has pictures and references to go with it, which the
    # page is holding, so it is offered as one .zip.
    word <- r_word()
    if (!is.null(word)) {
      session$sendCustomMessage("worddocument", list(
        qmd = doc_yaml,
        todo = paste0(
          "# Left to do by hand\n\n",
          "How to do each of these: <https://wjschne.github.io/apaquarto/convert.html>\n\n",
          paste0("- [ ] ", word$todo, "\n", collapse = "")
        )
      ))
    }
    
    output$makedocument <- renderUI(
      tags$div(
        if (!is.null(word)) {
          tagList(
            # www/word-import.js answers this one
            tags$button(
              id = "downloadword",
              type = "button",
              class = "btn btn-primary mb-2",
              icon("download"),
              "Download .zip"
            ),
            p(
              "The .zip has paper.qmd, its references and pictures if it has",
              " any, and a list of what is left to do. Unzip it into your",
              " project folder, and keep the files together."
            )
          )
        },
        style = "border: 1px solid #ccc; border-radius: 8px; padding: 10px; background-color: #f9f9f9;",
        rclipButton(
          inputId = "copythis",
          label = "Copy to clipboard",
          clipText = doc_yaml,
          icon = icon("clipboard"),
          class = "mb-2"
        ),
        verbatimTextOutput("yaml_output", placeholder = TRUE)
      )
    )
    r_yaml(doc_yaml)
    output$yaml_output <- renderText(doc_yaml)
  }
  
  # download .docx ----
  #
  # What build_apa_docx() needs, gathered off the tabs. The same grids and
  # fields build_document() reads, read the same way, so that the .docx and
  # the .qmd say the same thing.
  docx_meta <- function() {
    mode <- c(manuscript = "manuscript", man = "manuscript",
              student = "student", stu = "student",
              thesis = "thesis", journal = "manuscript", jou = "manuscript",
              document = "manuscript", doc = "manuscript")[input$documentmode]
    mode <- ornull(unname(mode), "manuscript")

    ## the authors, and the affiliations they name
    d_author_current <- input$gd_author_data
    if (is.null(d_author_current)) {
      d_author_current <- d_author
    }
    aff <- r_affiliation()
    if (is.data.frame(input$gd_affiliation_data) &&
        nrow(input$gd_affiliation_data) > 0 && nrow(aff) > 0) {
      aff <- rows_update(
        aff,
        as_tibble(input$gd_affiliation_data) |>
          select(-any_of("rowKey")) |>
          mutate(across(c(affiliation_id, author_id), as.integer),
                 across(-c(affiliation_id, author_id), as.character)),
        by = "affiliation_id"
      )
    }

    # One line per affiliation, "Department, Institution", which is how
    # apaquarto sets it. A line nobody filled in is left out.
    aff_line <- function(row) {
      parts <- c(row$affiliation_department, row$affiliation_group,
                 row$affiliation_name)
      parts <- parts[!is.na(parts) & trimws(parts) != ""]
      if (length(parts) == 0) {
        parts <- c(row$affiliation_city, row$affiliation_region,
                   row$affiliation_country)
        parts <- parts[!is.na(parts) & trimws(parts) != ""]
      }
      if (length(parts) == 0) NA_character_ else paste(parts, collapse = ", ")
    }

    lines <- character(0)
    authors <- list()
    if (is.data.frame(d_author_current) && nrow(d_author_current) > 0) {
      for (i in seq_len(nrow(d_author_current))) {
        id <- d_author_current$author_id[i]
        mine <- if (nrow(aff) > 0) aff[aff$author_id == id, , drop = FALSE] else aff[0, ]
        idx <- integer(0)
        for (j in seq_len(nrow(mine))) {
          one <- aff_line(mine[j, ])
          if (is.na(one)) next
          hit <- match(one, lines)
          if (is.na(hit)) {
            lines <- c(lines, one)
            hit <- length(lines)
          }
          idx <- c(idx, hit)
        }
        authors[[length(authors) + 1]] <- list(
          name = ornull(ifempty(d_author_current$author_name[i]),
                        "Firstname Middlename Lastname"),
          affiliation = unique(idx),
          orcid = ifempty(d_author_current$author_orcid[i])
        )
      }
    }
    if (length(authors) == 0) {
      authors <- list(list(name = "Firstname Middlename Lastname",
                           affiliation = integer(0)))
    }

    suppressed <- ornull(input$suppress, character(0))

    ## the author note, as the paragraphs it is set in
    note <- ifempty(c(
      input$`affiliation-change`, input$`deceased-note`,
      input$`study-registration`, input$`data-sharing`,
      input$`related-report`, input$`conflict-of-interest`,
      input$`financial-support`, input$gratitude,
      input$`author-agreements`, input$`correspondence-note`
    ))

    ## the examining committee, one line each
    committee <- NULL
    cm <- input$gd_committee_data
    if (!is.data.frame(cm) || nrow(cm) == 0) {
      cm <- r_committee()
    }
    if (is.data.frame(cm) && nrow(cm) > 0) {
      committee <- vapply(seq_len(nrow(cm)), function(i) {
        parts <- c(cm$committee_name[i], cm$committee_role[i],
                   cm$committee_affiliation[i])
        parts <- parts[!is.na(parts) & trimws(parts) != ""]
        if (length(parts) == 0) NA_character_ else paste(parts, collapse = ", ")
      }, character(1))
      committee <- committee[!is.na(committee)]
    }

    ## the wording, apaquarto's English unless the Language tab gave its own
    ##
    ## The two families are read from different inputs, and they must not be
    ## mixed up: the Language tab's words are `language-<key>`, while
    ## `thesis-submitted-to` and `thesis-copyright` are the Dissertation
    ## tab's fields for who the work goes to and what year it was written.
    ## Reading the wording off a bare key would put the year where the word
    ## "Copyright" belongs.
    words <- c(
      stats::setNames(quarto_words$default, quarto_words$key),
      stats::setNames(thesis_words$default, thesis_words$key)
    )
    for (key in names(words)) {
      given <- ifempty(input[[language_word_input_id(key)]])
      if (!is.null(given)) {
        words[[key]] <- given
      }
    }
    # These two the Language tab offers under their own names.
    plain <- c(`title-block-author-note` = "Author Note",
               `section-title-introduction` = "Introduction")
    for (key in names(plain)) {
      words[[key]] <- ornull(ifempty(input[[key]]), plain[[key]])
    }

    list(
      mode = mode,
      title = ornull(ifempty(input$title), "My Title"),
      shorttitle = ifempty(input$shorttitle),
      authors = authors,
      affiliations = lines,
      author_note = note,
      mask = isTRUE(input$mask),
      # As apaquarto decides it: a student paper leaves the note out unless
      # asked to keep it.
      suppress_author_note = "suppress-author-note" %in% suppressed ||
        (identical(mode, "student") && !isTRUE(input$`student-author-note`)),
      suppress_orcid = "suppress-orcid" %in% suppressed,
      abstract = ifempty(input$abstract),
      keywords = ifempty(input$keywords),
      course = ifempty(input$course),
      professor = ifempty(input$professor),
      duedate = if (isTRUE(input$includeduedate))
        as.character(as.Date(input$duedate)) else NULL,
      note = ifempty(input$`student-note`),
      dedication = ifempty(input$dedication),
      acknowledgments = ifempty(input$acknowledgments),
      thesis = list(
        type = ifempty(input$`thesis-type`),
        submitted_to = ifempty(input$`thesis-submitted-to`),
        degree = ifempty(input$`thesis-degree`),
        date = ifempty(input$`thesis-date`),
        copyright = ifempty(input$`thesis-copyright`),
        copyright_suppressed = isTRUE(input$`thesis-copyright-suppress`),
        committee = committee
      ),
      words = words
    )
  }

  # A file name from the short title, or the title, or nothing much.
  docx_filename <- function() {
    stem <- ornull(ifempty(input$shorttitle), ifempty(input$title), "apa-paper")
    stem <- gsub("[^A-Za-z0-9]+", "-", stem[1])
    stem <- gsub("(^-|-$)", "", stem)
    paste0(if (nzchar(stem)) tolower(stem) else "apa-paper", ".docx")
  }

  output$downloaddocx <- downloadHandler(
    filename = docx_filename,
    content = function(file) {
      # officer is only wanted by this button, and in the browser it is a
      # download of its own, so it is asked for when the button is pressed
      # rather than at startup.
      if (!requireNamespace("officer", quietly = TRUE)) {
        stop("The officer package is needed to build a .docx.")
      }
      output$docxmessage <- renderUI(NULL)
      tryCatch(
        build_apa_docx(file, docx_meta()),
        error = function(e) {
          message("apa7maker could not build the .docx: ", conditionMessage(e))
          output$docxmessage <- renderUI(tags$div(
            class = "alert alert-danger mt-2",
            tags$strong("The .docx could not be built."),
            tags$p(conditionMessage(e)),
            tags$p(
              "Nothing has been lost. Please report this at ",
              tags$a(
                "the apa7maker issue tracker",
                href = "https://github.com/wjschne/apa7maker/issues",
                rel = "noopener noreferrer",
                target = "_blank"
              ),
              "."
            )
          ))
          # A download has to produce a file, so an empty one goes back.
          file.create(file)
        }
      )
    }
  )

  # The button sits on a tab that is not the one the app opens on, and a
  # download link stays disabled until its url has been sent. Shiny holds
  # an output on a hidden tab back, so the link would arrive greyed out and
  # stay that way.
  outputOptions(output, "downloaddocx", suspendWhenHidden = FALSE)

  observeEvent(input$btnmakedocument, {
    # Shiny leaves an output spinning for ever when the observer feeding it
    # stops on an error, and the render says nothing, so what a person sees
    # is a button that hangs. Saying what went wrong instead turns that into
    # something they can report or work around.
    tryCatch(
      build_document(),
      error = function(e) {
        message("apa7maker could not build the document: ",
                conditionMessage(e))
        output$makedocument <- renderUI(tags$div(
          class = "alert alert-danger",
          tags$strong("The document could not be built."),
          tags$p(conditionMessage(e)),
          tags$p(
            "Nothing has been lost: the Document Body tab still holds what",
            " was imported. Please report this, with the .qmd that caused",
            " it, at ",
            tags$a(
              "the apa7maker issue tracker",
              href = "https://github.com/wjschne/apa7maker/issues",
              rel = "noopener noreferrer",
              target = "_blank"
            ),
            "."
          )
        ))
      }
    )
  })
  
  # import doc ----
  observe({
    req(input$importqmd)
    fm <- rmarkdown::yaml_front_matter(input$importqmd$datapath)
    r_frontmatter(fm)
    
    
    
    # The fields that are written under `language`, as against the ones that
    # share a name with something else.
    language_fields <- c(
      "citation-last-author-separator",
      "citation-masked-author",
      "citation-masked-date",
      "citation-masked-title",
      "title-block-author-note",
      "title-block-correspondence-note",
      "title-block-role-introduction",
      "title-impact-statement",
      "title-supplemental-materials",
      "title-word-count",
      "references-meta-analysis"
    )
    
    ## text inputs
    for (fd in c(
      "title",
      "shorttitle",
      "journal-title",
      "journal-logo",
      "journal-year",
      "journal-volume",
      "journal-issue",
      "journal-pages",
      "journal-url",
      "journal-issn",
      "journal-copyrightnotice",
      "journal-copyrighttext",
      "course",
      "professor",
      "student-note",
      "affiliation-change",
      "deceased-note",
      "study-registration",
      "data-sharing",
      "related-report",
      "conflict-of-interest",
      "financial-support",
      "gratitude",
      "author-agreements",
      "correspondence-note",
      "citation-last-author-separator",
      "citation-masked-author",
      "citation-masked-date",
      "title-block-author-note",
      "title-block-correspondence-note",
      "title-block-role-introduction",
      "title-impact-statement",
      "title-supplemental-materials",
      "title-word-count",
      "references-meta-analysis"
    )) {
      for (fmt in fm[["format"]]) {
        if (!is.character(fmt)) {
          updateTextInput(session = session,
                          inputId = fd,
                          value = fmt[[fd]])
        }
        updateTextInput(
          session = session,
          inputId = fd,
          value = purrr::pluck(fm, "journal", str_remove(fd, "journal\\-"))
        )
      }
      
      updateTextInput(
        session = session,
        inputId = fd,
        value = purrr::pluck(fm, "author-note", fd)
      )
      
      updateTextInput(
        session = session,
        inputId = fd,
        value = purrr::pluck(fm, "journal", str_remove(fd, "journal\\-"))
      )
      
      updateTextInput(
        session = session,
        inputId = fd,
        value = purrr::pluck(fm, "author-note", "status-changes", fd)
      )
      
      updateTextInput(
        session = session,
        inputId = fd,
        value = purrr::pluck(fm, "author-note", "disclosures", fd)
      )
      
      # Only where the field really is a language key. Version 6 added
      # journal-volume and journal-issue to that block, and looking every
      # field up there put the word "Vol." into the masthead's volume box.
      if (fd %in% language_fields) {
        updateTextInput(
          session = session,
          inputId = fd,
          value = purrr::pluck(fm, "language", fd)
        )
      }
      
      updateTextInput(session = session,
                      inputId = fd,
                      value = fm[[fd]])
    }
    
    ## the body, which is everything the front matter is not
    updateTextAreaInput(
      session = session,
      inputId = "body",
      value = document_body(input$importqmd$datapath)
    )
    
    ## text area inputs
    for (fd in c("abstract", "impact-statement", "supplemental-materials")) {
      for (fmt in fm[["format"]]) {
        if (!is.character(fmt)) {
          updateTextAreaInput(session = session,
                              inputId = fd,
                              value = fmt[[fd]])
        }
      }
      
      updateTextAreaInput(session = session,
                          inputId = fd,
                          value = fm[[fd]])
    }
    
    ## date inputs
    for (fd in c("duedate")) {
      for (fmt in fm[["format"]]) {
        if (!is.character(fmt)) {
          updateDateInput(session = session,
                          inputId = fd,
                          value = fmt[[fd]])
        }
      }
      
      updateDateInput(session = session,
                      inputId = fd,
                      value = fm[[fd]])
    }
    
    ## list imputs
    for (fd in c("bibliography", "masked-citations", "nocite", "keywords")) {
      updateSelectizeInput(
        session = session,
        inputId = fd,
        selected = fm[[fd]],
        choices = fm[[fd]]
      )
    }
    
    for (fd in c("lang")) {
      updateSelectInput(session = session,
                        inputId = fd,
                        selected = fm[[fd]])
    }
    
    ## checkbox inputs
    for (fd in c(
      "floatsintext",
      "numbered-lines",
      "no-ampersand-parenthetical",
      "mask",
      "meta-analysis",
      "list-of-figures",
      "list-of-tables",
      "list-of-illustrations",
      "includeduedate",
      "word-count"
    )) {
      for (fmt in fm[["format"]]) {
        if (!is.character(fmt)) {
          updateCheckboxInput(session = session,
                              inputId = fd,
                              value = fmt[[fd]])
        }
      }
      
      updateCheckboxInput(session = session,
                          inputId = fd,
                          value = fm[[fd]])
    }
    
    ## checkboxgroup
    #
    # Only the ones the document actually turns on. A suppress field written
    # as false asks for the element to be kept, and ticking it because it was
    # mentioned took the title page away from every document that had said,
    # in so many words, to keep it. Written every time, so that importing a
    # second document clears what the first one ticked.
    suppress_fields <- names(fm)[str_starts(names(fm), "suppress\\-")]
    updateCheckboxGroupInput(session = session,
                             inputId = "suppress",
                             selected = suppress_fields[vapply(suppress_fields, \(nm) is_yes(fm[[nm]]), logical(1))])
    # `suppress-author-note: false`, written out, is a student paper asking
    # to keep its author note.
    keep_note <- fm[["suppress-author-note"]]
    updateCheckboxInput(session = session,
                        inputId = "student-author-note",
                        value = !is.null(keep_note) && !is_yes(keep_note))
    
    updateCheckboxGroupInput(session = session,
                             inputId = "formattype",
                             selected = names(fm[["format"]]))
    
    ## radio button
    for (fd in c("fontsize",
                 "a4paper",
                 "documentmode",
                 "author-note-columns")) {
      for (fmt in fm[["format"]]) {
        if (!is.character(fmt)) {
          updateNumericInput(session = session,
                             inputId = fd,
                             value = fmt[[fd]])
        }
      }
      
      updateRadioButtons(session = session,
                         inputId = fd,
                         selected = fm[[fd]])
    }
    
    ## numeric input
    
    for (fd in c("blank-lines-above-title",
                 "blank-lines-above-author-note")) {
      for (fmt in fm[["format"]]) {
        if (!is.character(fmt)) {
          updateNumericInput(session = session,
                             inputId = fd,
                             value = fmt[[fd]])
        }
      }
      
      updateNumericInput(session = session,
                         inputId = fd,
                         value = fm[[fd]])
    }
    
    # ---- the options version 6 and 7 added ----
    #
    # Several of these may be written at the top level or inside a format
    # block, and a file written by hand may put them in either place, so both
    # are looked at. The first value found wins, which is also how quarto
    # reads them.
    from_anywhere <- function(field) {
      v <- fm[[field]]
      if (!is.null(v)) {
        return(v)
      }
      for (fmt in fm[["format"]]) {
        if (is.list(fmt) && !is.null(fmt[[field]])) {
          return(fmt[[field]])
        }
      }
      NULL
    }
    
    ## the document mode, which since version 6 belongs to every format
    mode <- from_anywhere("documentmode")
    if (!is.null(mode)) {
      # Version 6 accepts each mode spelled out in full.
      mode <- c(
        manuscript = "manuscript",
        journal = "journal",
        document = "document",
        student = "student",
        dissertation = "thesis",
        man = "manuscript",
        jou = "journal",
        doc = "document",
        stu = "student",
        thesis = "thesis"
      )[mode] |>
        unname() |>
        coalesce(mode)
      updateRadioButtons(session = session,
                         inputId = "documentmode",
                         selected = mode)
      # Told to the observer that keeps the list checkboxes in step with the
      # mode, so that it leaves the values read below alone.
      r_listmode(mode)
    }
    
    ## text fields written at the top level or in a format block
    for (fd in c(
      "mainfont",
      "monofont",
      "linenumber-font",
      "linkcolor",
      "urlcolor",
      "citecolor",
      "filecolor",
      "toccolor",
      "supplemental-materials"
    )) {
      updateTextInput(session = session,
                      inputId = fd,
                      value = from_anywhere(fd))
    }
    
    ## the journal masthead, which may be written at the top level or inside
    ## a format block. Version 6 assembles the issue line out of the year, the
    ## volume, the issue and the pages, so each is read separately.
    journal_block <- from_anywhere("journal")
    if (is.list(journal_block)) {
      for (fd in c(
        "title",
        "logo",
        "year",
        "volume",
        "issue",
        "pages",
        "url",
        "issn",
        "copyrightnotice",
        "copyrighttext"
      )) {
        if (!is.null(journal_block[[fd]])) {
          updateTextInput(
            session = session,
            inputId = paste0("journal-", fd),
            value = as.character(journal_block[[fd]])
          )
        }
      }
    }
    
    ## the student note, which apaquarto calls `note`
    updateTextInput(session = session,
                    inputId = "student-note",
                    value = from_anywhere("note"))
    
    ## the language words version 6 added
    for (fd in c("section-title-introduction",
                 "figure-panel",
                 "figure-table-note",
                 "table-continued")) {
      updateTextInput(
        session = session,
        inputId = fd,
        value = purrr::pluck(fm, "language", fd)
      )
    }
    updateTextInput(
      session = session,
      inputId = "language-journal-volume",
      value = purrr::pluck(fm, "language", "journal-volume")
    )
    updateTextInput(
      session = session,
      inputId = "language-journal-issue",
      value = purrr::pluck(fm, "language", "journal-issue")
    )
    
    ## a dissertation or thesis
    for (fd in c("type", "submitted-to", "degree", "date")) {
      v <- purrr::pluck(fm, "thesis", fd)
      if (fd == "type") {
        if (!is.null(v)) {
          updateRadioButtons(session = session,
                             inputId = "thesis-type",
                             selected = v)
        }
      } else {
        updateTextInput(
          session = session,
          inputId = paste0("thesis-", fd),
          value = v
        )
      }
    }
    copyright <- purrr::pluck(fm, "thesis", "copyright")
    if (!is.null(copyright)) {
      if (isFALSE(copyright)) {
        updateCheckboxInput(session = session,
                            inputId = "thesis-copyright-suppress",
                            value = TRUE)
      } else {
        updateTextInput(
          session = session,
          inputId = "thesis-copyright",
          value = as.character(copyright)
        )
      }
    }
    
    ## the dedication and the acknowledgments, which may be written at the top
    ## level or under thesis, and which apaquarto also reads spelled the
    ## British way
    for (fd in c("dedication", "acknowledgments")) {
      v <- ornull(fm[[fd]], purrr::pluck(fm, "thesis", fd))
      if (fd == "acknowledgments") {
        v <- ornull(v, fm[["acknowledgements"]], purrr::pluck(fm, "thesis", "acknowledgements"))
      }
      updateTextAreaInput(session = session,
                          inputId = fd,
                          value = v)
    }
    
    committee <- purrr::pluck(fm, "thesis", "committee")
    if (length(committee) > 0) {
      r_committee(
        tibble(
          committee_id = seq_along(committee),
          committee_name = map_chr(committee, \(x) ornull(x$name, NA_character_)),
          committee_role = map_chr(committee, \(x) ornull(x$role, NA_character_)),
          committee_affiliation = map_chr(committee, \(x) ornull(x$affiliation, NA_character_))
        )
      )
    }
    
    ## the lists
    #
    # A dissertation carries a contents and a list for each kind of float
    # unless it says otherwise, so a field the document does not mention is
    # on in that mode and off in every other. Read this way round, a
    # dissertation that named none of them comes back with all four.
    thesis_mode <- identical(mode, "thesis")
    for (fd in c(
      "list-of-contents",
      "list-of-figures",
      "list-of-tables",
      "list-of-illustrations"
    )) {
      v <- from_anywhere(fd)
      updateCheckboxInput(
        session = session,
        inputId = fd,
        value = if (is.null(v))
          thesis_mode
        else
          isTRUE(v)
      )
    }
    
    ## the rest of the checkboxes version 6 and 7 added
    for (fd in c("keep-introduction-heading", "notebook-view")) {
      v <- from_anywhere(fd)
      if (!is.null(v)) {
        updateCheckboxInput(session = session,
                            inputId = fd,
                            value = isTRUE(v))
      }
    }
    
    ## a float the document declares for itself
    has_illustration <- FALSE
    for (fmt in fm[["format"]]) {
      if (is.list(fmt)) {
        custom <- ornull(purrr::pluck(fmt, "crossref", "custom"), list())
        for (entry in custom) {
          if (identical(entry[["key"]], "ill")) {
            has_illustration <- TRUE
          }
        }
      }
    }
    updateCheckboxInput(session = session,
                        inputId = "illustration-float",
                        value = has_illustration)
    
    ## counts and choices
    for (fd in c("toc-depth", "first-page")) {
      v <- from_anywhere(fd)
      if (!is.null(v)) {
        updateNumericInput(session = session,
                           inputId = fd,
                           value = v)
      }
    }
    for (fd in c("papersize", "pdf-standard", "table-spacing")) {
      v <- from_anywhere(fd)
      if (!is.null(v)) {
        updateSelectInput(session = session,
                          inputId = fd,
                          selected = v)
      }
    }
    ## yes, no, or the mode's own when the document does not say
    v <- from_anywhere("continued-titles")
    if (!is.null(v)) {
      updateSelectInput(session = session,
                        inputId = "continued-titles",
                        selected = tolower(as.character(v)))
    }

    ## the margins, which margin_boxes turns back into the boxes the Margins
    ## panel shows
    fill_margin <- function(value, prefix) {
      if (is.null(value)) {
        return(invisible(NULL))
      }
      boxes <- margin_boxes(value)
      for (side in names(boxes)) {
        updateTextInput(
          session = session,
          inputId = if (side == "all")
            prefix
          else
            paste0(prefix, "-", side),
          value = boxes[[side]]
        )
      }
    }
    fill_margin(from_anywhere("margin"), "margin")
    fill_margin(purrr::pluck(fm, "thesis", "title-margin"), "thesis-title-margin")

    ## the geometry options, which may be one option or a list of them
    geometry <- from_anywhere("geometry")
    if (!is.null(geometry)) {
      geometry <- as.character(unlist(geometry))
      updateSelectizeInput(
        session = session,
        inputId = "geometry",
        choices = geometry,
        selected = geometry
      )
    }

    ## the draft date, which is either a date of its own or a bare true
    draft_date <- from_anywhere("draft-date")
    if (!is.null(draft_date)) {
      updateCheckboxInput(session = session,
                          inputId = "draft-date-show",
                          value = is_yes(draft_date) || !is.logical(draft_date))
      updateTextInput(
        session = session,
        inputId = "draft-date",
        value = if (is.logical(draft_date))
          ""
        else
          as.character(draft_date)
      )
    }

    ## typst's own spacing
    for (fd in c("leading", "spacing")) {
      updateTextInput(session = session,
                      inputId = fd,
                      value = from_anywhere(fd))
    }
    cols <- from_anywhere("cols")
    if (!is.null(cols)) {
      updateSelectInput(session = session,
                        inputId = "cols",
                        selected = as.character(cols))
    }

    ## the words of the language block, read straight from it rather than
    ## from the top level: `email` and several of the thesis lines share a
    ## name with a field that means something else elsewhere in the document.
    for (fd in c("email", "citation-masked-title", "masked-text")) {
      updateTextInput(
        session = session,
        inputId = fd,
        value = ornull(as.character(purrr::pluck(fm, "language", fd)), "")
      )
    }
    translated <- FALSE
    for (key in c(quarto_words$key, thesis_words$key)) {
      v <- purrr::pluck(fm, "language", key)
      updateTextInput(
        session = session,
        inputId = language_word_input_id(key),
        value = ornull(as.character(v), "")
      )
      if (!is.null(v)) {
        translated <- TRUE
      }
    }
    # The panel these sit in is shut unless the document has something in it.
    updateCheckboxInput(session = session,
                        inputId = "translate-wording",
                        value = translated)

    # The authors, as a list of them with a name each, however they are
    # written: a list, one author on its own, or a bare name. A paper that
    # lists none, as a masked or unfinished one may not, gets the blank row
    # the app opens with. Read with [[ because $ takes part of a name, and
    # gave the author-note of such a paper for its author.
    authors <- fm[["author"]]
    if (is.list(authors) && !is.null(names(authors))) {
      authors <- list(authors)
    }
    if (length(authors) == 0) {
      authors <- list(list(corresponding = TRUE))
    }
    fm[["author"]] <- lapply(authors, \(a) if (is.list(a)) a else list(name = a))

    d_author <<- tibble(
      author_name = map(fm$author, "name") |>
        map_chr(\(x) {
          ifelse(is.null(x), NA_character_, ifelse(is.list(x), paste(unlist(x), collapse = " "), x))
        }),
      author_orcid = map(fm$author, "orcid") |>
        map_chr(\(x) ifelse(is.null(x), NA_character_, x)),
      author_email = map(fm$author, "email") |>
        map_chr(\(x) ifelse(is.null(x), NA_character_, x)),
      author_corresponding = map(fm$author, "corresponding") |>
        map_lgl(\(x) ifelse(is.null(x), FALSE, x)),
      author_deceased = map(fm$author, "deceased") |>
        map_lgl(\(x) ifelse(is.null(x), FALSE, x)),
      affiliations = map(fm$author, "affiliations"),
      role = map(fm$author, \(a) {
        if (is.list(a) && "roles" %in% names(a)) {
          print(a)
          ornull(a[["roles"]], a[["role"]])
        } else {
          NULL  # Or whatever default value you want
        }
      }) |>
        map_df(\(x) {
          d <- tibble::tibble(
            role_conceptualization = "No",
            role_data_curation = "No",
            role_formal_analysis = "No",
            role_funding_acquisition = "No",
            role_investigation = "No",
            role_methodology = "No",
            role_project_administration = "No",
            role_resources = "No",
            role_software = "No",
            role_supervision = "No",
            role_validation = "No",
            role_visualization = "No",
            role_writing = "No",
            role_editing = "No"
          )
          for (entry in as.list(x)) {
            label <- names(entry)
            if (is.null(label) ||
                length(label) == 0 || label[1] == "") {
              # The role on its own, which is a yes and nothing more.
              label <- as.character(unlist(entry))[1]
              degree <- "Yes"
            } else {
              label <- label[1]
              degree <- str_to_title(as.character(unlist(entry))[1])
            }
            if (is.na(label) || label == "") {
              next
            }
            column <- paste0("role_", to_snake_case(label))
            if (column %in% colnames(d)) {
              d[1, column] <- degree
            }
          }
          
          d
        })
    ) |>
      unnest(role) |>
      mutate(author_id = seq(length(fm$author)))
    
    # imported affiliations----
    #
    # An affiliation may be written three ways, and all three are read:
    # inline under the author as an object, inline as a plain name, or held
    # once in a top-level `affiliations` block and named there by its id.
    # Quarto takes `affiliations` and `affiliation` alike as the key.
    affiliation_columns <- setdiff(colnames(d_affiliation),
                                   c("affiliation_id", "author_id"))
    # The column each of quarto's affiliation fields is held in. region and
    # state are the same column, and postal-code is read with either spelling.
    affiliation_column <- c(
      name = "affiliation_name",
      department = "affiliation_department",
      group = "affiliation_group",
      address = "affiliation_address",
      city = "affiliation_city",
      region = "affiliation_region",
      state = "affiliation_region",
      country = "affiliation_country",
      `postal-code` = "affiliation_postal_code",
      postal_code = "affiliation_postal_code",
      url = "affiliation_url"
    )
    
    # The affiliations an author carries, as a list of entries whichever way
    # they were written: under `affiliations` or under `affiliation`, as a
    # list of them or as a single one, as objects or as plain names.
    affiliation_entries <- function(author) {
      aff <- NULL
      if (is.list(author) && "affiliations" %in% names(author)) {
        aff <- author[["affiliations"]]
      } else if (is.list(author) && "affiliation" %in% names(author)) {
        aff <- author[["affiliation"]]
      } else {
        NULL  # Or whatever default value you want
      }
      entries <- ornull(aff)
      if (is.list(entries) && !is.null(names(entries))) {
        entries <- list(entries)
      }
      if (is.character(entries)) {
        entries <- as.list(entries)
      }
      entries
    }
    
    # Every affiliation that carries an id, from wherever it is written: a
    # top-level `affiliations` block, or --- as example.qmd writes it ---
    # inline under the first author to use it, for the authors after them to
    # point at.
    shared_affiliations <- list()
    if (!is.null(fm[["affiliations"]])) {
      for (entries in c(list(fm[["affiliations"]]), lapply(fm$author, affiliation_entries))) {
        for (a in entries) {
          if (is.list(a) && !is.null(a[["id"]])) {
            shared_affiliations[[as.character(a[["id"]])[1]]] <- a
          }
        }
      }
    }
    
    
    as_affiliation_row <- function(entry) {
      # An author may point at an affiliation someone else spelled out,
      # written either as `ref: id1` or as the id on its own. The app holds
      # one row per author and has no notion of an affiliation shared between
      # them, so the whole of the one referred to is copied here. Its id is
      # not a column, so it is dropped along the way.
      reference <- NULL
      if (is.character(entry) && length(entry) == 1) {
        reference <- entry
      } else if (is.list(entry) && !is.null(entry[["ref"]])) {
        reference <- as.character(entry[["ref"]])[1]
      }
      if (!is.null(reference)) {
        shared <- shared_affiliations[[reference]]
        # A name on its own that matches no id is a name, not a reference.
        # A `ref` that matches none is a fault in the document, and putting
        # what it said in the name column says so rather than losing it.
        entry <- if (is.null(shared))
          list(name = reference)
        else
          shared
      }
      if (!is.list(entry)) {
        return(NULL)
      }
      row <- as.list(rep(NA_character_, length(affiliation_columns)))
      names(row) <- affiliation_columns
      for (nm in names(entry)) {
        column <- unname(affiliation_column[nm])
        value <- entry[[nm]]
        if (!is.na(column) && length(value) > 0) {
          row[[column]] <- as.character(unlist(value))[1]
        }
      }
      as_tibble(row)
    }
    
    imported_affiliations <- list()
    next_affiliation_id <- 0L
    for (i in seq_along(fm$author)) {
      entries <- affiliation_entries(fm$author[[i]])
      for (entry in entries) {
        row <- as_affiliation_row(entry)
        if (is.null(row)) {
          next
        }
        next_affiliation_id <- next_affiliation_id + 1L
        imported_affiliations[[length(imported_affiliations) + 1]] <- bind_cols(tibble(affiliation_id = next_affiliation_id, author_id = i),
                                                                                row)
      }
      # An author with none still gets an empty row, so that the grid has
      # something to show and to edit when that author is selected.
      if (is.null(entries) || length(entries) == 0) {
        next_affiliation_id <- next_affiliation_id + 1L
        imported_affiliations[[length(imported_affiliations) + 1]] <- bind_rows(
          filter(d_affiliation, FALSE),
          tibble(affiliation_id = next_affiliation_id, author_id = i)
        )
      }
    }
    
    if (length(imported_affiliations) > 0) {
      d_affiliation_imported <- bind_rows(imported_affiliations)
    } else {
      d_affiliation_imported <- d_affiliation |> filter(FALSE)
    }
    
    r_affiliation(d_affiliation_imported)
    author_select(1)
    r_affiliation_current(d_affiliation_imported |>
                            filter(author_id == 1))
    
    # The grid has no column for the affiliations, which are held apart.
    d_author$affiliations <- NULL
    
    # add imported authors----
    if (!adding_author) {
      adding_author <- TRUE
      
      for (i in seq(author_n())) {
        grid_proxy_delete_row("gd_author", i - 1)
      }
      
      author_n(nrow(d_author))
      if (author_n() > 0) {
        grid_proxy_add_row("gd_author", d_author)
      }
      
      adding_author <- FALSE
    }
  })
}

shinyApp(ui, server)
