# CDC Wonder Workbench — Shiny launcher
# Run from project root: Rscript scripts/run_shiny.R [port] [host]
args <- commandArgs(trailingOnly = TRUE)
port   <- if (length(args) >= 1) as.integer(args[[1]])   else 3848
host   <- if (length(args) >= 2) args[[2]]                 else "127.0.0.1"
launch <- if (length(args) >= 3) as.logical(args[[3]])     else TRUE

message(sprintf("Starting CDC Wonder Workbench on %s:%d", host, port))
shiny::runApp("app.R", port = port, host = host, launch.browser = launch)
