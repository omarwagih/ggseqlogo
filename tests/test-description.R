desc_path <- if (file.exists("DESCRIPTION")) {
  "DESCRIPTION"
} else if (file.exists("../DESCRIPTION")) {
  "../DESCRIPTION"
} else {
  system.file("DESCRIPTION", package = "ggseqlogo")
}

stopifnot(nzchar(desc_path), file.exists(desc_path))

dcf <- read.dcf(desc_path)
stopifnot("Authors@R" %in% colnames(dcf))

aar_text <- dcf[1L, "Authors@R"]
stopifnot(!is.na(aar_text), nzchar(trimws(aar_text)))

authors <- eval(
  parse(text = aar_text),
  envir = list(person = utils::person, c = base::c)
)
stopifnot(inherits(authors, "person"))

is_cre <- vapply(authors, function(p) "cre" %in% p$role, logical(1L))
is_aut <- vapply(authors, function(p) "aut" %in% p$role, logical(1L))
stopifnot(any(is_cre), any(is_aut))

maintainer <- authors[is_cre]
stopifnot(
  identical(maintainer$given, "Omar"),
  identical(maintainer$family, "Wagih"),
  identical(maintainer$email, "omarwagih@gmail.com")
)
