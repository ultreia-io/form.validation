source("tools/prepare-site-assets.R")

# Keep private topics in the installed R help and exclude them from the website.
site <- pkgdown::as_pkgdown()
site$topics <- site$topics[!site$topics$internal, ]

pkgdown::clean_site(site, force = TRUE)
pkgdown::build_site(site, new_process = FALSE, preview = FALSE)
