# VPS test: does ensure_daemons() (app.R v5) replace a killed solver process?
# Run as the shiny user:
#   sudo -u shiny Rscript /root/test_mirai_relaunch.R
# Takes about 15 seconds. Does not touch the running apps or Gurobi.

L <- "/opt/R/lpt-v5-lib"
.libPaths(c(L, .libPaths())); Sys.setenv(R_LIBS = L)
library(mirai)

# Same function as in app.R
ensure_daemons <- function(n, compute = "default") {
  have <- tryCatch(mirai::status(.compute = compute)$connections,
                   error = function(e) NA_integer_)
  if (!isTRUE(have == 0)) return(invisible(FALSE))
  cat(sprintf("  ensure_daemons: none connected, starting %d\n", n))
  tryCatch(mirai::launch_local(n, .compute = compute),
           error = function(e) {
             mirai::daemons(0, .compute = compute)
             mirai::daemons(n, .compute = compute)
           })
  invisible(TRUE)
}

daemons(1); Sys.sleep(2)
cat("1. connections at start:", status()$connections, "\n")
cat("   ensure_daemons with one connected (should do nothing):",
    ensure_daemons(1), "\n")

pid <- mirai(Sys.getpid())[]
m <- mirai({ Sys.sleep(60); "should not finish" })
Sys.sleep(1)
tools::pskill(pid, tools::SIGKILL)          # simulate the OOM killer
res <- m[]
cat("2. killed task returned:", as.character(res), "\n")
Sys.sleep(1)
cat("3. connections after kill:", status()$connections, "\n")

ensure_daemons(1); Sys.sleep(3)
cat("4. connections after ensure_daemons:", status()$connections, "\n")
new_pid <- mirai(Sys.getpid())[]
cat("5. new task ran in pid", new_pid, "(killed pid was", pid, ")\n")
cat(if (is.numeric(new_pid) && new_pid != pid) "PASS\n" else "FAIL\n")
daemons(0)
