#' Upload Processed Puerulus Settlement Data to Google Sheets
#'
#' Connects to the DPIRD SQL Server puerulus settlement database, downloads
#' raw settlement counts, applies fibre-type and seasonal adjustments, checks
#' that all expected monitoring sites have been entered for each new moon date
#' (from 2023 onwards), and uploads the processed data to a Google Sheet used
#' by the puerulus Shiny app.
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
#'    entered in the PowerApp (with a "Did not sample" header if the site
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
#' 8. **Upload** -- Writes the final data frame to Sheet 1 of the target Google
#'    Sheet. If missing sites were detected in step 3, prompts interactively
#'    for confirmation before uploading (since this writes to a live sheet
#'    used by the Shiny app). If run non-interactively (e.g. a scheduled task)
#'    and sites are missing, `readline()` will not receive input as expected --
#'    avoid scheduling this function unattended while a season is in progress,
#'    or check `attr(dat, "missing_sites")` via `upload = FALSE` first.
#'
#' ## Google authentication
#'
#' Uses the cached OAuth token in `auth_cache` (default `.secrets`). On first
#' use you will be prompted to authenticate interactively in a browser.
#'
#' @param server Character. SQL Server instance name.
#'   Default `"vmsqlcubeprd01"`.
#' @param database Character. Database name.
#'   Default `"BiologicalInvertRLPuerulusMobile"`.
#' @param sheet_url Character. Full URL of the target Google Sheet.
#' @param sheet_name Character or integer. Which sheet (tab) to write to.
#'   Default `"1"`.
#' @param google_email Character. Google account email for authentication.
#'   Default `"s.delestang@gmail.com"`.
#' @param auth_cache Character. Path to the gargle OAuth token cache directory.
#'   Default `".secrets"`.
#' @param validate_from Date or character coercible to Date. Start date for the
#'   missing-site validation window. Default `"2023-01-01"`.
#' @param upload Logical. If `FALSE`, process and validate the data but skip the
#'   Google Sheets upload. Useful for dry-run checking. Default `TRUE`.
#' @param bk_correction Numeric. Divisor applied to BK-fibre monthly averages.
#'   Default `0.85`.
#'
#' @return Invisibly returns the final processed data frame (class
#'   `grouped_df`). If missing sites are detected a warning is issued (not an
#'   error), the upload still proceeds (if `upload = TRUE`), and the
#'   missing-sites table is attached as `attr(dat, "missing_sites")` for
#'   inspection.
#'
#' @examples
#' \dontrun{
#' # Standard run
#' UploadPuerulus()
#'
#' # Dry run -- validate and process but don't upload
#' dat <- UploadPuerulus(upload = FALSE)
#'
#' # Use a different Google Sheet target
#' UploadPuerulus(sheet_url = "https://docs.google.com/spreadsheets/d/XXXXX/edit")
#' }
#'
#' @importFrom RODBC odbcDriverConnect sqlQuery
#' @importFrom dplyr %>% filter mutate rename group_by summarise distinct pull
#' @importFrom magrittr %<>%
#' @importFrom emmeans emmeans
#' @importFrom googledrive drive_auth drive_token
#' @importFrom googlesheets4 gs4_auth sheet_write
#' @export
UploadPuerulus <- function(
    server        = "vmsqlcubeprd01",
    database      = "BiologicalInvertRLPuerulusMobile",
    sheet_url     = "https://docs.google.com/spreadsheets/d/1NBS5Bwy3C6SUrLXO7vXBDi1I8ZrEjq_p8QKqJe2i7RA/edit?usp=sharing",
    sheet_name    = "1",
    google_email  = "s.delestang@gmail.com",
    auth_cache    = ".secrets",
    validate_from = "2023-01-01",
    upload        = TRUE,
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
  # this. Remove this workaround (and restore an ORDER BY in SQL if desired)
  # once the view itself is fixed server-side.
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

  # ---- 8. Upload to Google Sheets ----
  if (upload) {

    if (any(missing_sites$HasMissing)) {
      message(
        "\nMissing sites were detected (see warning above). Uploading now will ",
        "write incomplete data to the live Google Sheet used by the Shiny app."
      )
      ans <- readline("Continue with upload anyway? [y/N]: ")
      if (!tolower(trimws(ans)) %in% c("y", "yes")) {
        message("Upload cancelled by user. Returning processed data without uploading.")
        return(invisible(dat))
      }
    }

    message("Authenticating with Google ...")
    options(gargle_oauth_email = google_email)
    options(gargle_oauth_cache = auth_cache)
    googledrive::drive_auth(cache = auth_cache, email = google_email)
    googlesheets4::gs4_auth(token = googledrive::drive_token())

    message("Writing to Google Sheet ...")
    googlesheets4::sheet_write(dat, ss = sheet_url, sheet = sheet_name)
    message("Upload complete.")
  } else {
    message("Skipping upload (upload = FALSE).")
  }

  invisible(dat)
}
