## Tests of the "fork" setting (unix only)
##
##   Rscript run.R [path/to/Rserve]
##
## Starts the server with and without "fork disable" and checks which
## process serves consecutive connections, that SIGINT reaches R during a
## connection, and that it still stops the server between connections.
## Uses only base R; the server must be found with an installed Rserve
## package next to it (its library is put on R_LIBS).

args <- commandArgs(TRUE)
exe <- if (length(args)) args[1L] else system.file("libs", "Rserve", package = "Rserve")
stopifnot(file.exists(exe))
exe <- normalizePath(exe)
Sys.setenv(R_HOME = R.home(), R_LIBS = dirname(dirname(dirname(exe))))

failed <- 0L
check <- function(what, ok) {
    cat(if (isTRUE(ok)) "ok    " else "FAILED", what, "\n")
    if (!isTRUE(ok)) failed <<- failed + 1L
}
alive <- function(pid) tools::pskill(pid, 0L)
wait_for <- function(cond, secs = 10) {
    end <- Sys.time() + secs
    while (!(ok <- isTRUE(cond())) && Sys.time() < end) Sys.sleep(0.05)
    ok
}

run <- function(setting, port) {
    d <- tempfile("fork-test"); dir.create(d)
    on.exit(unlink(d, recursive = TRUE))
    f <- function(x) file.path(d, x)
    ## each connection evaluates oc.init(): it notes its process, then is
    ## busy for as long as the file "busy" exists
    writeLines(sprintf('
      oc.init <- function() {
        cat(Sys.getpid(), "\\n", file = "%s", append = TRUE)
        if (file.exists("%s"))
          tryCatch(repeat Sys.sleep(0.05),
                   interrupt = function(e) cat("yes", file = "%s"))
        Rserve:::ocap(function() 1)
      }', f("pids"), f("busy"), f("interrupted")), f("init.R"))
    writeLines(c(paste("port", port), "qap.oc enable", "daemon disable", setting,
                 paste("pid.file", f("pid")), paste("source", f("init.R"))), f("conf"))
    system2(exe, c("--RS-conf", f("conf"), "--no-save"),
            stdout = f("log"), stderr = f("log"), wait = FALSE)
    ready <- wait_for(function() file.exists(f("pid")) && length(readLines(f("pid"))) > 0L)
    if (!ready) stop("the server did not start: ", paste(readLines(f("log")), collapse = "\n"))
    server <- as.integer(readLines(f("pid"))[1L])
    on.exit(if (alive(server)) tools::pskill(server, tools::SIGKILL), add = TRUE, after = FALSE)
    connect <- function() {
        con <- NULL
        wait_for(function() !is.null(con <<- tryCatch(
            suppressWarnings(socketConnection(port = port, open = "r+b", blocking = TRUE, timeout = 10)),
            error = function(e) NULL)))
        con
    }
    pids <- function() if (file.exists(f("pids"))) scan(f("pids"), 0L, quiet = TRUE) else integer()

    for (i in 1:2) {
        con <- connect()
        hdr <- readBin(con, "raw", 16L) # the start of the OCinit message
        check(paste0(setting, ": connection ", i, " is served"), length(hdr) == 16L)
        close(con)
    }
    p <- pids()

    ## clients that are gone before the server answers (fewer at a time than
    ## the server's queue of connections holds)
    served <- 0L
    for (round in 1:10) {
        for (i in 1:10) close(connect())
        con <- connect()
        served <- served + (length(readBin(con, "raw", 16L)) == 16L)
        close(con)
        if (!alive(server)) break
    }
    check(paste0(setting, ": connections are served after clients that left at once"),
          served == 10L)
    unlink(f("pids"))

    file.create(f("busy"))
    con <- connect()
    wait_for(function() length(pids()) == 1L)
    Sys.sleep(0.3)
    tools::pskill(pids()[1L], tools::SIGINT)
    check(paste0(setting, ": SIGINT interrupts R during a connection"),
          wait_for(function() file.exists(f("interrupted"))))
    check(paste0(setting, ": the server is still running"), alive(server))
    close(con)
    unlink(f("busy"))
    Sys.sleep(1)
    tools::pskill(server, tools::SIGINT)
    check(paste0(setting, ": SIGINT stops the idle server"),
          wait_for(function() !alive(server)))
    list(server = server, pids = p)
}

port <- 40000L + Sys.getpid() %% 20000L
x <- run("fork enable", port)
check("fork enable: each connection has its own process",
      length(unique(x$pids)) == 2L && !(x$server %in% x$pids))
x <- run("fork disable", port + 1L)
check("fork disable: the server serves every connection", all(x$pids == x$server) && length(x$pids) == 2L)
if (failed) { cat(failed, "FAILED\n"); quit("no", 1L) }
cat("all passed\n")
