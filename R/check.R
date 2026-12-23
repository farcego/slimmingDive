##' Check dive data
##'
##' Identifies structural, temporal and physical inconsistencies
##' in standardised dive records. No records are modified or
##' removed.
##'
##' @param Data A data.frame returned by formatDives().
##' @param ip Integer. Number of inflection points.
##' @param tol Numeric. Absolute tolerance for comparisons.
##' @return An object of class checkDives containing:
##' \describe{
##'   \item{valid}{Logical vector identifying valid dives.}
##'   \item{flags}{Logical matrix of detected problems.}
##'   \item{counts}{Number of dives affected by each problem.}
##'   \item{n}{Total number of dives.}
##' }
##' @seealso formatDives
##' @export
checkDives <- function(Data, ip = 4L, tol = 1e-6) {

    if (!is.data.frame(Data))
        stop("Data must be a data.frame.")

    if (!is.numeric(ip) || length(ip) != 1L ||
        !is.finite(ip) || ip < 1 || ip != floor(ip))
        stop("ip must be a positive integer.")

    if (!is.numeric(tol) || length(tol) != 1L ||
        !is.finite(tol) || tol < 0)
        stop("tol must be a non-negative number.")

    ## Required variables
    idx <- seq_len(ip)

    dn <- paste0("D", idx)
    tn <- paste0("t", idx)
    Tn <- paste0("T", idx)

    req <- c("ref", "Date", "DIVE_DUR",
             "MAX_DEP", dn, tn, Tn)

    miss <- setdiff(req, names(Data))

    if (length(miss))
        stop("Missing columns: ",
             paste(miss, collapse = ", "))

    if (!inherits(Data$Date, "POSIXct"))
        stop("Date must be POSIXct.")

    vars <- c("DIVE_DUR", "MAX_DEP", dn, tn, Tn)

    if (!all(vapply(Data[vars], is.numeric, logical(1))))
        stop("Dive variables must be numeric.")

    ## Extract variables
    n <- nrow(Data)

    D <- as.matrix(Data[, dn, drop = FALSE])
    T <- as.matrix(Data[, Tn, drop = FALSE])
    t <- as.matrix(Data[, tn, drop = FALSE])

    dur <- Data$DIVE_DUR
    dep <- Data$MAX_DEP

    ## Initialise diagnostic matrix
    nm <- c("ref", "date", "dur", "maxDep",
            "timeNA", "timeLim", "timeOrd",
            "depNA", "depNeg", "depMax",
            "timeRel", "dup")

    flags <- matrix(
        FALSE,
        nrow = n,
        ncol = length(nm),
        dimnames = list(NULL, nm)
    )

    ## Identification
    flags[, "ref"] <- is.na(Data$ref) |
        !nzchar(trimws(as.character(Data$ref)))

    flags[, "date"] <- !is.finite(as.numeric(Data$Date))

    ## Dive duration and maximum depth
    flags[, "dur"] <- !is.finite(dur) | dur <= 0

    flags[, "maxDep"] <- !is.finite(dep) | dep <= 0

    ## Missing or non-finite times
    flags[, "timeNA"] <-
        rowSums(!is.finite(T) | !is.finite(t)) > 0

    ## Temporal boundaries
    flags[, "timeLim"] <- rowSums(
        T <= 0 | T >= dur |
        t <= 0 | t >= 100,
        na.rm = TRUE
    ) > 0

    ## Temporal ordering
    if (ip > 1L) {

        dt <- T[, -1L, drop = FALSE] -
            T[, -ip, drop = FALSE]

        flags[, "timeOrd"] <-
            rowSums(dt <= 0, na.rm = TRUE) > 0
    }

    ## Missing or non-finite depths
    flags[, "depNA"] <-
        rowSums(!is.finite(D)) > 0

    ## Negative depths
    flags[, "depNeg"] <-
        rowSums(D < -tol, na.rm = TRUE) > 0

    ## Depths exceeding maximum dive depth
    flags[, "depMax"] <-
        rowSums(D > dep + tol, na.rm = TRUE) > 0

    ## Relative and elapsed time consistency
    flags[, "timeRel"] <- rowSums(
        abs(T - t * dur / 100) > tol,
        na.rm = TRUE
    ) > 0

    ## Repeated tag and date combinations
    key <- Data[, c("ref", "Date"), drop = FALSE]

    flags[, "dup"] <- (
        duplicated(key) |
        duplicated(key, fromLast = TRUE)
    ) & !flags[, "ref"] & !flags[, "date"]

    ## Construct output
    out <- list(
        valid = rowSums(flags) == 0L,
        flags = flags,
        counts = colSums(flags),
        n = n
    )

    class(out) <- "checkDives"

    return(out)
}


##' Print dive quality diagnostics
##'
##' @param x An object of class checkDives.
##' @param ... Additional arguments.
##' @return The original object, invisibly.
##' @export
print.checkDives <- function(x, ...) {

    nv <- sum(x$valid)
    ni <- x$n - nv

    cat("Dive quality diagnostics\n")
    cat("------------------------\n")
    cat("Total dives:   ", x$n, "\n")
    cat("Valid dives:   ", nv, "\n")
    cat("Flagged dives: ", ni, "\n")

    if (x$n > 0L)
        cat("Valid (%):     ",
            round(100 * nv / x$n, 2), "\n")

    invisible(x)
}


##' Summarise dive quality diagnostics
##'
##' @param object An object of class checkDives.
##' @param ... Additional arguments.
##' @return A data.frame with diagnostic counts and percentages.
##' @export
summary.checkDives <- function(object, ...) {

    pct <- if (object$n > 0L)
        100 * object$counts / object$n
    else
        rep(NA_real_, length(object$counts))

    data.frame(
        Problem = names(object$counts),
        Count = as.integer(object$counts),
        Percent = round(pct, 3),
        row.names = NULL
    )
}
