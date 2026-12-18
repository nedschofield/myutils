#' SPOT auto-download data to data.table
#'
#' @description
#' Helper function for converting SPOT GPS data from the automated feed download (e.g. spot_history.xlsx) into data.tables. Unlike the manual website downloads handled by [spot_multi_to_dt()], the auto-download files hold all individuals on a single sheet, in no guaranteed order, with the individual identified by the `messengerName` column. Timestamps are ISO 8601 in UTC and are converted to `tz`. Rows are ordered by time within each individual and exact duplicate fixes are removed.
#'
#' @param paths vector of file paths to auto-downloaded .xlsx files. The same individual may appear in several files; their data are combined.
#' @param names optional named character vector used to rename individuals, in the form c(old_name = "new_name"). Names not in the vector are kept as is.
#' @param tz timezone to display POSIXct timestamps in. Default is ACST.
#' @param drop_hidden logical. Drop rows where `hidden` is 1? Default TRUE.
#' @returns a list of data.table objects (columns: timestamp, lat, long, ID), one per individual, sorted alphabetically by name.
#' @export
spot_auto_to_dt <- function(paths,
                            names = NULL,
                            tz = "Australia/Darwin",
                            drop_hidden = TRUE) {

  ### checks ###
  if (any(!file.exists(paths))) {
    bad <- paths[!file.exists(paths)]
    stop("These paths do not exist:\n", paste(bad, collapse = "\n"))
  }
  if (!is.null(names) && is.null(base::names(names))) {
    stop("`names` must be a named vector of the form c(old_name = \"new_name\").")
  }

  required <- c("messengerName", "dateTime", "latitude", "longitude")

  ### read and combine all files ###
  all_data <- lapply(paths, function(path) {
    int <- readxl::read_xlsx(path, sheet = 1)
    data.table::setDT(int)

    missing_cols <- setdiff(required, base::names(int))
    if (length(missing_cols) > 0) {
      stop(sprintf(
        "File '%s' is missing required column(s): %s",
        path, paste(missing_cols, collapse = ", ")
      ))
    }

    if (drop_hidden && "hidden" %in% base::names(int)) {
      int <- int[is.na(hidden) | hidden != 1]
    }

    int[, .(ID = as.character(messengerName),
            dateTime = as.character(dateTime),
            lat = as.numeric(latitude),
            long = as.numeric(longitude))]
  })
  dt <- data.table::rbindlist(all_data)

  ### timestamps: ISO 8601 UTC -> local tz ###
  dt[, timestamp := as.POSIXct(dateTime, format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC")]
  if (anyNA(dt$timestamp)) {
    warning(sum(is.na(dt$timestamp)), " row(s) had unparseable dateTime and were dropped.")
    dt <- dt[!is.na(timestamp)]
  }
  attr(dt$timestamp, "tzone") <- tz

  ### rename, dedupe, order ###
  if (!is.null(names)) {
    hit <- dt$ID %in% base::names(names)
    dt[hit, ID := unname(names[ID])]
  }
  dt <- unique(dt[, .(timestamp, lat, long, ID)])
  data.table::setorder(dt, ID, timestamp)

  ### split by individual ###
  gps.data <- split(dt, by = "ID", keep.by = TRUE, sorted = TRUE)

  return(gps.data)

}
