##' Format dive data
##'
##' Standardises compressed dive profiles represented by a fixed
##' number of inflection points. Relative times are expressed as
##' percentages of dive duration and elapsed times in seconds.
##'
##' Dives are sorted by tag identifier and date. Additional
##' variables are preserved. No biological filtering or removal
##' of duplicated or invalid dives is performed.
##'
##' @param Data A data.frame containing dive records.
##' @param ip Integer. Number of inflection points.
##' @param tz Character. Time zone used to interpret dates.
##' @param dateFormat Character. Format of input dates when
##'     supplied as character or factor.
##' @return A standardised data.frame.
##' @seealso checkDives, selDives
##' @examples
##' data(ele)
##' d <- formatDives(ele)
##' head(d)
##' @export
formatDives <- function(Data, ip = 4L, tz = "UTC",
                        dateFormat = "%d/%m/%y %H:%M:%S") {

    ## Check input arguments
    if (!is.data.frame(Data))
        stop("Data must be a data.frame.")

    if (!is.numeric(ip) || length(ip) != 1L ||
        !is.finite(ip) || ip < 1 || ip != floor(ip))
        stop("ip must be a positive integer.")

    ip <- as.integer(ip)

    ## Inflection point names
    idx <- seq_len(ip)
    dn <- paste0("D", idx)
    tn <- paste0("t", idx)
    Tn <- paste0("T", idx)

    ## Standardise column names
    nm <- tolower(names(Data))

    if (anyDuplicated(nm))
        stop("Duplicated column names after case conversion.")

    ## Required input variables
    req <- c("ref", "dive_dur", "max_dep",
             tolower(dn), tn)

    miss <- setdiff(req, nm)

    if (length(miss))
        stop("Missing columns: ",
             paste(miss, collapse = ", "))

    ## Identify date column
    dateCol <- match("de_date", nm)

    if (is.na(dateCol))
        dateCol <- match("date", nm)

    if (is.na(dateCol))
        stop("Missing date column: DE_DATE or Date.")

    ## Convert dates
    dt <- Data[[dateCol]]

    if (inherits(dt, "POSIXt")) {
        dt <- as.POSIXct(dt)
    } else {
        dt <- as.POSIXct(
            as.character(dt),
            format = dateFormat,
            tz = tz
        )
    }

    ## Standardise required column names
    std <- c("ref", "DIVE_DUR", "MAX_DEP", dn, tn)

    names(Data)[match(req, nm)] <- std
    names(Data)[dateCol] <- "Date"

    Data$Date <- dt
    Data$ref <- as.character(Data$ref)

    ## Standardise optional variables
    opt <- c("SURF_DUR", "lat", "lon")
    pos <- match(tolower(opt), nm)
    keep <- !is.na(pos)

    names(Data)[pos[keep]] <- opt[keep]

    ## Convert numeric variables
    vars <- c("DIVE_DUR", "MAX_DEP", dn, tn,
              intersect(opt, names(Data)))

    for (v in vars)
        Data[[v]] <- .numDive(Data[[v]], v)

    ## Calculate elapsed times in seconds
    for (i in idx)
        Data[[Tn[i]]] <- Data[[tn[i]]] *
            Data$DIVE_DUR / 100

    ## Arrange columns
    first <- c("ref", "Date", "SURF_DUR",
               "DIVE_DUR", "MAX_DEP",
               dn, Tn, tn, "lat", "lon")

    first <- intersect(first, names(Data))

    Data <- Data[, first, drop = FALSE]

    Data <- unique(Data)

    ## Sort dive records
    Data <- Data[order(Data$ref, Data$Date),
                 , drop = FALSE]

    rownames(Data) <- NULL

    return(Data)
}


##' Convert dive variables to numeric
##'
##' Converts numeric, character or factor vectors to numeric
##' values, warning when conversion introduces missing values.
##'
##' @param x Vector to be converted.
##' @param nm Character. Variable name.
##' @return A numeric vector.
##' @keywords internal
.numDive <- function(x, nm) {

    if (is.numeric(x))
        return(as.numeric(x))

    y <- suppressWarnings(
        as.numeric(as.character(x))
    )

    if (any(is.na(y) & !is.na(x)))
        warning("Non-numeric values in ", nm,
                call. = FALSE)

    return(y)
}
