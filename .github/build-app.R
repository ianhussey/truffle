# Builds the app of run_app() as a website that runs in the browser, with no server. It uses shinylive, i.e., R compiled
# to WebAssembly. Run by the pkgdown workflow, after installing truffle:
#   Rscript .github/build-app.R <output folder>

output <- commandArgs(trailingOnly = TRUE)[1]
stopifnot(!is.na(output))

# truffle is not in the repository of packages for the browser, so shinylive warns that it cannot find it
withCallingHandlers(
  shinylive::export(system.file("apps", "truffle", package = "truffle", mustWork = TRUE), output,
                    template_params = list(title = "truffle: messy data for teaching data wrangling")),
  warning = function(w) if (grepl("truffle", conditionMessage(w))) invokeRestart("muffleWarning"))

# Packages without compiled code also work in the browser as they are installed here. Add them next to the others.
packages <- file.path(output, "shinylive", "webr", "packages")
metadata <- readRDS(file.path(packages, "metadata.rds"))
add_installed <- function(metadata, package) {
  if (!identical(utils::packageDescription(package)$NeedsCompilation, "no")) stop(package, " has compiled code")
  file <- paste0(package, "_", utils::packageVersion(package), ".tgz")
  unlink(file.path(packages, package), recursive = TRUE)
  dir.create(file.path(packages, package))
  target <- file.path(normalizePath(file.path(packages, package)), file)
  old <- setwd(dirname(system.file(package = package)))
  on.exit(setwd(old))
  utils::tar(target, package, compression = "gzip", tar = "internal")
  metadata[[package]]$path <- paste0("packages/", package, "/", file)
  metadata[[package]]$cached <- TRUE
  metadata[[package]]$assets <- list(list(filename = file, url = ""))
  metadata
}
metadata <- add_installed(metadata, "truffle")

# The repository for the browser can have older versions than truffle needs. R in the browser does not check this, and the
# app only fails once it uses something that is missing. Replace these too.
imports <- trimws(strsplit(utils::packageDescription("truffle")$Imports, ",")[[1]])
for (needed in regmatches(imports, regexec("^(\\S+)\\s*\\(>=\\s*(\\S+)\\)$", imports))) {
  if (length(needed) == 0) next
  version <- metadata[[needed[2]]]$assets[[1]]$version
  if (is.null(version)) stop("Not known which version the browser gets: ", needed[2])
  if (utils::compareVersion(version, needed[3]) < 0) metadata <- add_installed(metadata, needed[2])
}
saveRDS(metadata, file.path(packages, "metadata.rds"))

absent <- names(metadata)[vapply(metadata, function(package) is.null(package$path), logical(1))]
if (length(absent) > 0) stop("Not available for the browser: ", paste(absent, collapse = ", "))
