# Require the package root before preparing generated website assets.
if (!file.exists("DESCRIPTION") || !file.exists("LICENSE"))
  stop("Run Rscript tools/build-site.R from the package root.", call. = FALSE)

# Locate the survey files supplied by form.model.
example_directory <- system.file("examples", "survey", package = "form.model")
example_files <- file.path(example_directory, c("form-model.yaml", "form.xlsx", "form-empty.xlsx"))
if (!nzchar(example_directory) || !all(file.exists(example_files)))
  stop("Install form.model with its survey example files.", call. = FALSE)

# Replace generated assets so removed files cannot remain in the site input.
website_assets <- "pkgdown/assets"
unlink(website_assets, recursive = TRUE)
website_examples <- file.path(website_assets, "examples", "survey")
dir.create(website_examples, recursive = TRUE, showWarnings = FALSE)

# Publish the schema used by the validation specification.
if (!file.copy("inst/schema", website_assets, recursive = TRUE, overwrite = TRUE))
  stop("Could not prepare the validation schema download.", call. = FALSE)

# Copy the example files without modifying the installed resources.
if (!all(file.copy(example_files, website_examples, overwrite = TRUE)))
  stop("Could not prepare example downloads.", call. = FALSE)

# Copy this package's validation files alongside the survey form files.
validation_examples <- list.files("inst/examples/survey", full.names = TRUE)
if (!length(validation_examples) || !all(file.copy(validation_examples, website_examples,
    recursive = TRUE, overwrite = TRUE))) stop("Could not prepare validation downloads.", call. = FALSE)

# Copy the licence used by the website footer and maintainer guide.
if (!file.copy("LICENSE", file.path(website_assets, "LICENSE"), overwrite = TRUE))
  stop("Could not prepare the website licence.", call. = FALSE)

# Include the generated callbacks in the reference alongside the public API.
site <- pkgdown::as_pkgdown()
generated_rules <- grepl("^rule_(structure|content)_", site$topics$name)
site$topics <- site$topics[!site$topics$internal | generated_rules, ]

local({
  # Let pkgdown render the shipped Markdown through its native home pages.
  pages <- list.files("inst/doc", pattern = "[.]md$", full.names = TRUE, recursive = TRUE)
  page_names <- basename(pages)
  indexes <- page_names == "index.md"
  page_names[indexes] <- paste0(basename(dirname(pages[indexes])), ".md")
  copies <- file.path(".github", page_names)
  if (anyDuplicated(copies) || any(file.exists(copies))) {
    stop("A Markdown page name is duplicated or already exists in .github.", call. = FALSE)
  }
  copied <- file.copy(pages, copies)
  on.exit(unlink(copies[copied]))
  if (!all(copied)) stop("Could not prepare the Markdown pages.", call. = FALSE)

  pkgdown::clean_site(site)
  pkgdown::build_site(site, new_process = FALSE, preview = FALSE,
    install = getOption("pkgdown.install", TRUE))

  # Point each source link at the installed document rather than its build copy.
  outputs <- file.path(site$dst_path, sub("[.]md$", ".html", page_names))
  for (i in seq_along(outputs)) {
    page <- readLines(outputs[[i]], warn = FALSE, encoding = "UTF-8")
    page <- gsub(copies[[i]], pages[[i]], page, fixed = TRUE)
    writeLines(page, outputs[[i]], useBytes = TRUE)
  }
})
