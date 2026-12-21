# Session-local import and preparation. Also sourced by the standalone replay.
# Only read_local_data() and the preview use records. prepare_local() returns
# aggregate data, an ordered key and settings, with no path or data frame of cases.
import_error <- function(...) stop(..., call. = FALSE)

parse_missing <- function(text) {
  codes <- trimws(unlist(strsplit(text, "[\r\n]+"), use.names = FALSE))
  unique(codes[nzchar(codes)])
}

local_file <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) ||
      !file.exists(path) || dir.exists(path) || !isTRUE(file.size(path) > 0))
    import_error("Select a nonempty local CSV or SPSS file.")
  tryCatch(normalizePath(path, mustWork = TRUE),
           error = function(e) import_error("Select the local file again."))
}

# Check the encoding before parsing. A file may end without a final newline,
# but must not be silently truncated at a null byte or an invalid character.
csv_text <- function(path) {
  bytes <- tryCatch(readBin(path, "raw", n = file.size(path)),
                    warning = function(w) NULL, error = function(e) NULL)
  if (!length(bytes) || any(bytes == as.raw(0)))
    import_error("Choose a readable UTF-8 CSV file without null bytes.")
  text <- rawToChar(bytes)
  if (!validUTF8(text)) import_error("Save the CSV with UTF-8 encoding and try again.")
  Encoding(text) <- "UTF-8"
  gsub("\r\n?", "\n", sub("^\ufeff", "", text))
}

# Treat the header as a record. This preserves literal names, including
# duplicate or empty fields, and never treats the first score as row names.
csv_records <- function(text, sep, nrows = -1L) {
  tryCatch({
    tab <- utils::read.table(text = text, header = FALSE, row.names = NULL,
      colClasses = "character", na.strings = character(), check.names = FALSE,
      sep = sep, quote = '"', comment.char = "", fill = FALSE,
      nrows = nrows)
    if (nrow(tab) < 2L || ncol(tab) < 2L) return(NULL)
    tab
  }, warning = function(w) NULL, error = function(e) NULL)
}

# Score both candidate separators using the header and a short sample.
# A file of integer scores may have no decimal evidence. Show the default
# convention for its separator and let the user revise either setting.
detect_csv <- function(path) {
  text <- csv_text(local_file(path))
  seps <- c(",", ";")
  records <- lapply(seps, function(s) csv_records(text, s, 101L))
  quality <- vapply(records, function(x) if (is.null(x)) 0 else ncol(x), numeric(1))
  index <- which.max(quality)
  sep <- seps[index]
  dec <- if (sep == ";") "," else "."
  if (quality[index] > 0) {
    sample <- trimws(unlist(records[[index]][-1, , drop = FALSE], use.names = FALSE))
    marks <- vapply(c(".", ","), function(mark) {
      sum(grepl(paste0("^[+-]?[0-9]*[", mark, "][0-9]+([Ee][+-]?[0-9]+)?$"), sample))
    }, numeric(1))
    if (marks[1] != marks[2]) dec <- c(".", ",")[which.max(marks)]
  }
  list(sep = sep, dec = dec)
}

csv_score <- function(x, dec, missing) {
  x <- trimws(x)
  x[x %in% c("", "NA", missing)] <- NA_character_
  observed <- x[!is.na(x)]
  pattern <- paste0("^[+-]?([0-9]+([", dec, "][0-9]*)?|[", dec,
                    "][0-9]+)([Ee][+-]?[0-9]+)?$")
  numeric_tokens <- grepl(pattern, observed) |
    grepl("^[+-]?(Inf(inity)?|NaN)$", observed, ignore.case = TRUE)
  if (length(observed) && all(numeric_tokens)) {
    if (dec == ",") x <- chartr(",", ".", x)
    return(as.numeric(x))
  }
  x
}

likely_identifier <- function(name, label, values) {
  pattern <- paste0("(^|[^a-z0-9])(id|pid|sid|uid|mrn|identifier|participant|subject|case|record|",
                    "respondent|person|student|patient|serial|proband|responseid|studyid|userid)",
                    "([ _.-]*(id|number|code|no|nr))?([^a-z0-9]|$)")
  if (any(grepl(pattern, c(name, label), ignore.case = TRUE))) return(TRUE)
  x <- values[!is.na(values)]
  is.numeric(x) && length(x) >= 5L && all(is.finite(x)) &&
    all(x == trunc(x)) && !anyDuplicated(x) &&
    (all(diff(x) > 0) || all(diff(x) < 0) || all(abs(x) >= 10000))
}

read_local_data <- function(path, format = "csv", sep = ",", dec = ".", missing = character()) {
  path <- local_file(path)
  if (identical(format, "csv")) {
    if (length(sep) != 1L || !sep %in% c(",", ";") ||
        length(dec) != 1L || !dec %in% c(".", ","))
      import_error("Choose a comma or semicolon separator and a decimal point or comma.")
    missing <- unique(trimws(as.character(missing)))
    missing <- missing[!is.na(missing) & nzchar(missing)]
    tab <- csv_records(csv_text(path), sep)
    if (is.null(tab)) import_error(paste(
      "Check the CSV separator, UTF-8 encoding and quotes.",
      "Use a header and at least two columns with the same field count on every row."))
    original <- unname(unlist(tab[1L, , drop = FALSE], use.names = FALSE))
    label <- rep("", ncol(tab))
    cols <- lapply(tab, function(x) csv_score(x[-1L], dec, missing))
    types <- vapply(cols, function(x) {
      if (is.numeric(x)) "Numeric" else if (all(is.na(x))) "All missing" else "Text or mixed"
    }, character(1))
  } else if (identical(format, "sav")) {
    if (!requireNamespace("haven", quietly = TRUE))
      import_error('For SPSS files, open R in the Explorer folder. Run options(netRel.explorer.cran = TRUE, netRel.explorer.spss = TRUE), then source("install.R"). Restart the Explorer. CSV and examples work without haven.')
    # user_na = FALSE converts system missings, individual user codes and
    # user-defined ranges. Value labels never determine numeric scores.
    tab <- tryCatch(haven::read_sav(path, user_na = FALSE, .name_repair = "minimal"),
                    warning = function(w) NULL, error = function(e) NULL)
    if (is.null(tab) || nrow(tab) < 1L || ncol(tab) < 2L)
      import_error("Choose a readable SPSS .sav file with participant rows and at least two columns.")
    original <- names(tab)
    label <- vapply(tab, function(x) {
      s <- attr(x, "label", exact = TRUE)
      if (is.null(s) || is.na(s)) "" else as.character(s)
    }, character(1), USE.NAMES = FALSE)
    types <- vapply(tab, function(x) {
      if (inherits(x, c("Date", "POSIXt", "difftime"))) return("Date or time")
      if (!is.numeric(x)) return("Text")
      if (!is.null(attr(x, "labels", exact = TRUE))) "Numeric (labeled)" else "Numeric"
    }, character(1))
    cols <- lapply(seq_along(tab), function(i) {
      x <- tab[[i]]
      if (startsWith(types[i], "Numeric")) as.numeric(x) else as.character(x)
    })
    sep <- dec <- NULL
    missing <- character()
  } else import_error("Choose a CSV or SPSS .sav file.")

  id <- sprintf("V%03d", seq_along(cols))
  names(cols) <- id
  data <- as.data.frame(cols, stringsAsFactors = FALSE, check.names = FALSE)
  key <- data.frame(id = id, position = seq_along(cols), original = original,
    label = label, type = unname(types),
    missing = vapply(cols, function(x) sum(is.na(x) & !is.nan(x)), integer(1)),
    numeric = vapply(cols, is.numeric, logical(1)),
    identifier = mapply(likely_identifier, original, label, cols, USE.NAMES = FALSE),
    stringsAsFactors = FALSE, row.names = NULL)
  list(data = data, key = key, settings = list(format = format, sep = sep, dec = dec,
                                              missing = missing))
}

local_counts <- function(raw, ids) {
  if (!length(ids)) import_error("Select the scores to include, in analysis order.")
  if (!is.character(ids) || anyDuplicated(ids) || !all(ids %in% raw$key$id))
    import_error("Select each score once from the current file.")
  bad <- ids[!raw$key$numeric[match(ids, raw$key$id)]]
  if (length(bad)) import_error("Choose recorded numeric scores. Check the decimal mark, missing codes or type of ",
                                paste(bad, collapse = ", "), ".")
  x <- raw$data[ids]
  invalid <- vapply(x, function(y) any(is.infinite(y) | is.nan(y)), logical(1))
  if (any(invalid)) import_error("Only finite scores are supported. Check ",
                                 paste(ids[invalid], collapse = ", "), " for infinity or NaN.")
  excluded <- sum(!stats::complete.cases(x))
  list(original_n = nrow(x), excluded = excluded, n = nrow(x) - excluded)
}

local_display <- function(key, display = NULL) {
  original <- trimws(gsub("[[:cntrl:]]+", " ", key$original))
  ambiguous <- !nzchar(original) | duplicated(original) | duplicated(original, fromLast = TRUE)
  defaults <- original
  defaults[ambiguous] <- trimws(paste0(original[ambiguous], " [", key$id[ambiguous], "]"))
  defaults <- make.unique(defaults, sep = " ")
  if (is.null(display)) return(defaults)
  if (!is.character(display) || length(display) != nrow(key) || anyNA(display) ||
      any(grepl("[[:cntrl:]]", display)))
    import_error("Use one display name per selected score, without tabs or line breaks.")
  display <- trimws(unname(display))
  display[!nzchar(display)] <- defaults[!nzchar(display)]
  if (anyDuplicated(display)) import_error("Use a unique display name for each selected score.")
  display
}

local_tsv <- function(key) {
  # Literal control characters and quotes cannot change the pasted table.
  # Prefix spreadsheet formulas before the text is copied to the clipboard.
  escaped <- lapply(key, function(x) {
    x <- encodeString(as.character(x), quote = "")
    x <- gsub('"', '""', x, fixed = TRUE)
    x <- sub("^([[:space:]]*[=+@-])", "'\\1", x)
    paste0('"', x, '"')
  })
  paste(c(paste(names(key), collapse = "\t"), do.call(paste, c(escaped, sep = "\t"))),
        collapse = "\n")
}

prepare_local <- function(raw, ids, display = NULL, complete = FALSE) {
  ids <- unname(ids)
  counts <- local_counts(raw, ids)
  if (length(ids) < 2L) import_error("Select at least two numeric scores.")
  key <- raw$key[match(ids, raw$key$id), , drop = FALSE]
  rownames(key) <- NULL
  key$display <- local_display(key, display)
  if (counts$excluded && !isTRUE(complete))
    import_error("Choose complete cases to exclude incomplete rows or revise the selection.")
  if (counts$n < 4L || counts$n <= length(ids))
    import_error("Use at least four complete cases and more cases than scores. Otherwise the network has too few observations for direct inversion.")
  values <- raw$data[ids]
  if (counts$excluded) values <- values[stats::complete.cases(values), , drop = FALSE]
  constant <- vapply(values, function(x) all(x == x[1L]), logical(1))
  if (any(constant)) import_error("Constant scores have no defined correlation. Remove ",
                                  paste(ids[constant], collapse = ", "), ".")
  duplicate <- duplicated(as.list(values))
  if (any(duplicate)) import_error("Duplicate scores make the observed matrix singular. Remove ",
                                   paste(ids[duplicate], collapse = ", "), ".")
  # With row selection complete, use the same Pearson routine and defaults
  # as the package. Other 'use' choices can differ in the last bits in R 4.6.
  R <- suppressWarnings(stats::cor(values, method = "pearson"))
  if (any(!is.finite(R))) import_error("The observed correlations are not finite. Check the scale and variation of the scores.")
  attr(R, "n") <- counts$n
  observed <- netRel::netrel_ranges(R, default = c(1, 1))
  limits <- tryCatch(netRel::netrel_limits(list(R = R, n = counts$n), ranges = observed),
                     error = function(e) NULL)
  if (!isTRUE(limits$range_check$admissible))
    import_error(paste("The observed matrix is singular or too close to singular for safe direct inversion.",
                       "Check for linear dependencies and remove redundant scores."))
  settings <- c(raw$settings, list(ids = ids, complete = isTRUE(complete), method = "Pearson"))
  c(list(R = R), counts, list(key = key, settings = settings))
}

# A trusted R session can supply the result of netrel_import(). Serialized
# objects from file uploads are never read. Keep only the verified original
# correlation matrix, effective sample size and a separate protected name key.
prepare_network <- function(z) {
  if (inherits(z,c("qgraph","bootnetResult"))) z <- netRel::netrel_import(z)
  if (!inherits(z,"nr_input") || !isTRUE(z$import_provenance$source_kind %in% c("qgraph","bootnetResult")))
    stop("Supply a qgraph or bootnet network checked with netrel_import().")
  if (!isTRUE(z$import_check$reproduced))
    stop("netrel_import() could not verify the original network. ",z$import_check$reason)
  if (!identical(z$method,"pearson") || isTRUE(z$import_provenance$pairwise))
    stop("The Explorer uses a Pearson matrix from one common sample. Check the original method in R.")
  p <- ncol(z$R)
  if (!isTRUE(is.finite(z$n) && z$n==floor(z$n) && z$n>=4 && z$n>p))
    stop("Provide the original sample size in netrel_import(). Use more cases than scores.")
  ids <- paste0("V",seq_len(p))
  labels <- colnames(z$R)
  R <- matrix(as.double(z$R),p,p,dimnames=list(ids,ids))
  n <- as.integer(z$n)
  attr(R,"n") <- n
  key <- data.frame(id=ids,position=seq_len(p),original=labels,label=labels,display=labels)
  lim <- netRel::netrel_limits(list(R=R,n=n),ranges=netRel::netrel_ranges(ids,default=1))
  if(!isTRUE(lim$range_check$admissible)) stop("The original correlation matrix fails the inversion check.")
  list(R=R,n=n,original_n=n,excluded=0L,key=key,settings=list(format="network",
    source_kind=z$import_provenance$source_kind,ids=ids,complete=TRUE,method="Pearson"))
}
