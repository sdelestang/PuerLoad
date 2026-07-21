#' Download and Process Puerulus Settlement Data
#'
#' Connects to the DPIRD SQL Server puerulus settlement database, downloads
#' raw settlement counts, applies fibre-type and seasonal adjustments, and
#' checks that all expected monitoring sites have been entered for each new
#' moon date (from 2023 onwards).
#'
#' @details
#' ## Processing steps
#'
#' 1. **Download** -- Queries `[datamart].[vwPuerulusSettlementDatamart]` from
#'    the `BiologicalInvertRLPuerulusMobile` database on `vmsqlcubeprd01`.
#' 2. **Rename & derive** -- Renames columns to legacy format (`MONTH`, `YEAR`,
#'    `LOCATION`), recodes `WAR -> WBK` and `MAR -> MBK`, and filters to the
#'    eight standard monitoring sites.
#' 3. **Validate** -- For every new moon date from 2023 onwards, checks that
#'    all eight sites are present. If any are missing the function issues a
#'    **warning** (rather than stopping) listing which site-dates need to be
#'    entered in the PowerApp (with a "Did not sample" comment if the site
#'    genuinely was not sampled), and continues processing. The missing-sites
#'    table is attached to the returned data frame as the `"missing_sites"`
#'    attribute for inspection.
#' 4. **Monthly average** -- Computes the mean of the six adjusted frame counts
#'    per site-month.
#' 5. **BK fibre correction** -- Divides averages for `Fibre == "bk"` rows by
#'    0.85.
#' 6. **Seasonal adjustment** -- Fits a log-linear model
#'    (`log(Monthav + 0.1) ~ Year + Month`) per site via [emmeans::emmeans()],
#'    derives monthly proportions, and pro-rates incomplete seasons so that
#'    missing months are filled with the expected proportion of the adjusted
#'    seasonal total.
#' 7. **Aggregate** -- Sums across duplicate moon-site records.
#'
#' @param server Character. SQL Server instance name.
#'   Default `"vmsqlcubeprd01"`.
#' @param database Character. Database name.
#'   Default `"BiologicalInvertRLPuerulusMobile"`.
#' @param validate_from Date or character coercible to Date. Start date for the
#'   missing-site validation window. Default `"2023-01-01"`.
#' @param bk_correction Numeric. Divisor applied to BK-fibre monthly averages.
#'   Default `0.85`.
#'
#' @return A data frame (class `grouped_df`) of aggregated processed settlement
#'   data with columns `MONTH`, `YEAR`, `LOCATION`, `season`, `dMonth`,
#'   `Monthav`, `AdjMonthAv`, and `adj.pmean`. If missing sites are detected a
#'   warning is issued (not an error), and the missing-sites table is attached
#'   as `attr(dat, "missing_sites")` for inspection, e.g.
#'   \code{attr(dat, "missing_sites")}.
#'
#' @examples
#' \dontrun{
#' # Standard download and process
#' dat <- DownloadPuerulus()
#'
#' # Adjust the validation window or BK correction factor
#' dat <- DownloadPuerulus(validate_from = "2024-01-01", bk_correction = 0.80)
#' }
#'
#' @importFrom RODBC odbcDriverConnect sqlQuery
#' @importFrom dplyr %>% filter mutate rename group_by summarise distinct pull
#' @importFrom magrittr %<>%
#' @importFrom emmeans emmeans
#' @export
DownloadPuerulus <- function(
    server        = "vmsqlcubeprd01",
    database      = "BiologicalInvertRLPuerulusMobile",
    validate_from = "2023-01-01",
    bk_correction = 0.85
) {

  # ---- 1. Download from SQL Server ----
  message("Connecting to ", server, "/", database, " ...")
  con_string <- paste0(
    "Driver={SQL Server};Server=", server,
    ";Database=", database,
    ";Trusted_Connection=Yes;"
  )
  con <- RODBC::odbcDriverConnect(con_string)
  on.exit(close(con), add = TRUE)

  # NOTE: [datamart].[vwPuerulusSettlementDatamart] currently throws a
  # "Subquery returned more than 1 value" (error 512) error whenever the
  # query includes a WHERE or ORDER BY clause -- likely a duplicate key in
  # a table the view's internal logic joins against, since a plain,
  # unfiltered SELECT * still works. Sorting in R afterwards works around
  # this. Remove this workaround (and restore the ORDER BY in SQL) once the
  # view itself is fixed server-side.
  query <- "SELECT * FROM [datamart].[vwPuerulusSettlementDatamart]"
  dat <- RODBC::sqlQuery(con, query)
  message("Downloaded ", nrow(dat), " rows.")

  dat <- dat[order(dat$NewMoonDate, dat$SiteCode), ]

  # ---- 2. Rename, derive, recode ----
  dat <- dat %>%
    dplyr::rename(
      MONTH    = NewMoonMonth,
      YEAR     = NewMoonYear,
      LOCATION = SiteCode,
      fibre    = Fibre
    ) %>%
    dplyr::mutate(
      MONTH = as.integer(MONTH),
      YEAR  = as.integer(YEAR)
    )

  # Overwrite FRAME columns with the adjusted counts (as character, legacy format)
  for (j in 1:6) {
    dat[[paste0("FRAME", j)]] <- as.character(dat[[paste0("PuerulusAdjustedCount", j)]])
  }

  # Recode legacy site codes
  dat$LOCATION[dat$LOCATION == "WAR"] <- "WBK"
  dat$LOCATION[dat$LOCATION == "MAR"] <- "MBK"

  # Standard 8 sites
  expected_sites <- c("ABK", "ABR", "DON", "JUR", "LAN", "MBK", "PBK", "WBK")
  dat %<>% dplyr::filter(LOCATION %in% expected_sites)

  # ---- 3. Validate site completeness ----
  validate_from <- as.Date(validate_from)
  val <- dat %>% dplyr::filter(as.Date(NewMoonDate) >= validate_from)

  # Coerce NewMoonDate
  if (inherits(val$NewMoonDate, "POSIXt")) {
    val$NewMoonDate <- as.Date(val$NewMoonDate)
  } else {
    val$NewMoonDate <- as.Date(as.character(val$NewMoonDate))
  }

  missing_sites <- do.call(rbind, lapply(unique(val$NewMoonDate), function(dt) {
    sampled <- val %>%
      dplyr::filter(NewMoonDate == dt) %>%
      dplyr::pull(LOCATION) %>%
      unique()

    miss <- setdiff(expected_sites, sampled)

    data.frame(
      NewMoonDate  = dt,
      MissingSites = if (length(miss) > 0) paste(miss, collapse = ", ") else "",
      HasMissing   = length(miss) > 0,
      stringsAsFactors = FALSE
    )
  }))

  if (any(missing_sites$HasMissing)) {
    problem_rows <- missing_sites[missing_sites$HasMissing, ]
    msgs <- paste0("  ", problem_rows$NewMoonDate, ": ", problem_rows$MissingSites)
    warning(
      "Missing sites detected. Please enter headers in the PowerApp ",
      "(comment 'Did not sample' if not sampled):\n",
      paste(msgs, collapse = "\n"),
      call. = FALSE
    )
  } else {
    message("All sites present for every new moon date since ", validate_from, ".")
  }


  # ---- 4. Monthly average across frames ----
  adj_cols <- grep("PuerulusAdjustedCount", colnames(dat), value = TRUE)
  funcsum <- function(x) {
    vals <- as.numeric(x[!is.na(x) & x != ""])
    if (length(vals) == 0) return(NA_real_)
    sum(vals) / length(vals)
  }
  dat$Monthav <- apply(as.matrix(dat[, adj_cols]), 1, funcsum)

  # ---- 5. BK fibre correction ----
  bk_rows <- which(dat$Fibre == "bk")
  if (length(bk_rows) > 0) {
    dat$Monthav[bk_rows] <- dat$Monthav[bk_rows] / bk_correction
  }

  # ---- 6. Seasonal adjustment via emmeans ----
  locs <- sort(unique(dat$LOCATION))
  dat %<>% dplyr::mutate(
    AdjMonthAv = NA_real_,
    season     = ifelse(MONTH >= 5, YEAR, YEAR - 1),
    dMonth     = ifelse(MONTH >= 5, MONTH - 4, MONTH + 8)
  )

  for (loc in locs) {
    idx <- dat$LOCATION == loc
    tmp <- dat[idx, ]

    lm1   <- stats::lm(log(Monthav + 0.1) ~ as.factor(YEAR) + as.factor(MONTH), data = tmp)
    mmean <- summary(emmeans::emmeans(lm1, ~MONTH), type = "response")
    mmean$prop <- mmean$response / sum(mmean$response)

    tmp$prop <- mmean$prop[match(tmp$MONTH, mmean$MONTH)]

    tmp2 <- tmp %>%
      dplyr::group_by(season) %>%
      dplyr::summarise(
        num     = sum(!is.na(Monthav)),
        tot     = sum(Monthav, na.rm = TRUE),
        PropTot = sum(prop[!is.na(Monthav)]),
        .groups = "drop"
      ) %>%
      dplyr::mutate(AdjTot = tot / PropTot)

    tmp$AdjTot <- tmp2$AdjTot[match(tmp$season, tmp2$season)]
    tmp$AdjMonthAv <- ifelse(is.na(tmp$Monthav), tmp$prop * tmp$AdjTot, tmp$Monthav)

    dat$AdjMonthAv[idx] <- tmp$AdjMonthAv
  }

  # ---- 7. Aggregate duplicate moon-site records ----
  dat %<>%
    dplyr::group_by(MONTH, YEAR, LOCATION, season, dMonth) %>%
    dplyr::summarise(
      Monthav    = sum(Monthav),
      AdjMonthAv = sum(AdjMonthAv),
      adj.pmean  = sum(AdjMonthAv),
      .groups    = "drop"
    )

  message("Processed ", nrow(dat), " aggregated rows across ", length(locs), " sites.")

  attr(dat, "missing_sites") <- missing_sites[missing_sites$HasMissing, ]

  return(dat)
}
