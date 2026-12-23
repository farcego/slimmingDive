##' Select candidate dives
##'
##' Selects dives according to minimum duration and maximum
##' depth requirements. Invalid dive records can optionally
##' be excluded using checkDives().
##'
##' @param Data A data.frame returned by formatDives().
##' @param min.dur Numeric. Minimum dive duration in seconds.
##' @param min.dep Numeric. Minimum maximum depth in metres.
##' @param check Logical. Exclude invalid dive records?
##' @param ip Integer. Number of inflection points.
##' @return A data.frame containing the selected dives.
##' @seealso formatDives, checkDives, driftFilter
##' @export
selDives <- function(Data, min.dur = 500,
                     min.dep = 100, check = TRUE,
                     ip = 4L) {

    if (!is.data.frame(Data))
        stop("Data must be a data.frame.")

    if (!all(c("DIVE_DUR", "MAX_DEP") %in% names(Data)))
        stop("Missing dive duration or depth columns.")

    if (!is.numeric(min.dur) || length(min.dur) != 1L ||
        !is.finite(min.dur) || min.dur < 0)
        stop("Invalid minimum dive duration.")

    if (!is.numeric(min.dep) || length(min.dep) != 1L ||
        !is.finite(min.dep) || min.dep < 0)
        stop("Invalid minimum dive depth.")

    if (!is.logical(check) || length(check) != 1L ||
        is.na(check))
        stop("check must be TRUE or FALSE.")

    ## Select candidate dives
    keep <- is.finite(Data$DIVE_DUR) &
        is.finite(Data$MAX_DEP) &
        Data$DIVE_DUR >= min.dur &
        Data$MAX_DEP >= min.dep

    ## Exclude invalid dives
    if (check)
        keep <- keep & checkDives(Data, ip = ip)$valid

    ## Return selected records
    Data <- Data[keep, , drop = FALSE]

    rownames(Data) <- NULL

    return(Data)
}
