# Stops the website build when a page links to another page, or to a section
# of a page, that the site does not have. Links to other sites are not checked.
#
# Usage, after building the site:
#   Rscript data-raw/check-site-links.R docs
check_site_links <- function(site) {
  site <- normalizePath(site, winslash = "/", mustWork = TRUE)
  home <- read.dcf("DESCRIPTION", fields = "URL")[1, 1]
  home <- sub("/?$", "/", trimws(strsplit(home, ",")[[1]][[1]]))

  files <- list.files(site, "[.]html$", recursive = TRUE)
  pages <- lapply(file.path(site, files), xml2::read_html)
  names(pages) <- files
  attribute <- function(page, xpath) {
    xml2::xml_text(xml2::xml_find_all(page, xpath))
  }
  anchors <- lapply(pages, attribute, "//@id | //a/@name")

  problems <- character()
  for (file in files) {
    links <- unique(attribute(pages[[file]], "//@href | //@src"))
    # A full address on this site is checked like a relative one.
    own <- startsWith(links, home)
    links[own] <- paste0("/", substring(links[own], nchar(home) + 1L))
    links <- links[!grepl("^([a-z][a-z0-9+.-]*:|//|$)", links, TRUE)]

    path <- utils::URLdecode(sub("[?#].*$", "", links))
    fragment <- ifelse(grepl("#", links), sub("^[^#]*#", "", links), "")
    base <- if (dirname(file) == ".") "" else paste0(dirname(file), "/")
    target <- ifelse(
      path == "",
      file,
      ifelse(startsWith(path, "/"), sub("^/+", "", path), paste0(base, path))
    )
    full <- normalizePath(
      file.path(site, target),
      winslash = "/",
      mustWork = FALSE
    )
    folder <- dir.exists(full)
    full[folder] <- file.path(full[folder], "index.html")
    key <- substring(full, nchar(site) + 2L)

    missing <- !file.exists(full)
    no_section <- !missing &
      fragment != "" &
      key %in% files &
      !mapply(
        function(id, page) id %in% anchors[[page]],
        utils::URLdecode(fragment),
        key
      )
    bad <- missing | no_section
    problems <- c(problems, sprintf("%s links to %s", file, links[bad]))
  }

  if (length(problems) > 0L) {
    stop("Broken links:\n", paste(problems, collapse = "\n"), call. = FALSE)
  }
  message("Checked the links on ", length(files), " pages.")
}

args <- commandArgs(trailingOnly = TRUE)
check_site_links(if (length(args)) args[[1]] else "docs")
