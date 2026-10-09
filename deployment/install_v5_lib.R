# =============================================================================
# VPS: private package library for the side-by-side v5 deployment
# =============================================================================
# Installs prioritizr (CRAN current, expected 9.0.1) into /opt/R/lpt-v5-lib,
# plus any dependency whose installed version is too old for it. Everything
# else (sf, terra, shiny, gurobi, ...) keeps using the global library, and the
# live v4 app keeps prioritizr 8.0.3.
#
# Run as root:  Rscript /root/install_v5_lib.R
# Safe to re-run. Compiles from source, so allow 5-15 minutes.
# =============================================================================

LIB   <- "/opt/R/lpt-v5-lib"
REPOS <- "https://cloud.r-project.org"

dir.create(LIB, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(LIB, .libPaths()))
options(Ncpus = 4)

ap <- available.packages(repos = REPOS)
cat(sprintf("CRAN prioritizr: %s | global: %s\n", ap["prioritizr", "Version"],
            tryCatch(as.character(packageVersion("prioritizr", lib.loc = .libPaths()[-1])),
                     error = function(e) "none")))

# Hard dependencies of an installed package, with any minimum version
hard_deps <- function(pkg) {
  d   <- packageDescription(pkg, lib.loc = .libPaths(),
                            fields = c("Depends", "Imports", "LinkingTo"))
  txt <- paste(na.omit(unlist(d)), collapse = ",")
  parts <- trimws(strsplit(gsub("\n", " ", txt), ",")[[1]])
  parts <- parts[nzchar(parts)]
  name  <- trimws(sub("\\(.*", "", parts))
  ver   <- ifelse(grepl(">=", parts),
                  trimws(sub(".*>=\\s*([^)]+)\\).*", "\\1", parts)), NA)
  out <- data.frame(name = name, ver = ver, stringsAsFactors = FALSE)
  out[out$name != "R", ]
}

install.packages("prioritizr", lib = LIB, repos = REPOS)

# Walk the dependency tree; upgrade (into LIB only) anything below the minimum
todo <- "prioritizr"; seen <- character()
while (length(todo)) {
  p <- todo[1]; todo <- todo[-1]; seen <- c(seen, p)
  deps <- hard_deps(p)
  for (i in seq_len(nrow(deps))) {
    n <- deps$name[i]; v <- deps$ver[i]
    have <- tryCatch(packageVersion(n), error = function(e) NULL)
    if (is.null(have) || (!is.na(v) && have < v)) {
      cat(sprintf("  %s needs %s >= %s (have %s): installing into LIB\n",
                  p, n, v, if (is.null(have)) "none" else as.character(have)))
      install.packages(n, lib = LIB, repos = REPOS)
      if (!n %in% c(seen, todo)) todo <- c(todo, n)
    }
  }
}

cat("\nPackages in", LIB, ":\n")
ip <- installed.packages(lib.loc = LIB)[, "Version"]
print(ip)
cat(sprintf("\nprioritizr loaded from LIB: %s\n", as.character(packageVersion("prioritizr"))))
