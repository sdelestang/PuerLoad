# PuerLoad

R package to download, validate, process, and upload Western Rock Lobster puerulus settlement data from the DPIRD SQL Server database to Google Sheets for the puerulus Shiny app.

## Installation

```r
# install.packages("remotes")
remotes::install_github("sdelestang/PuerLoad")
```

## Usage

```r
library(PuerLoad)

# Full run: download, validate, process, upload
UploadPuerulus()

# Dry run: process and validate without uploading
dat <- UploadPuerulus(upload = FALSE)
```

## What it does

1. Connects to `vmsqlcubeprd01/BiologicalInvertRLPuerulusMobile` and downloads the puerulus settlement datamart.
2. Recodes legacy site names (`WAR` → `WBK`, `MAR` → `MBK`) and filters to the 8 standard monitoring sites.
3. **Validates** that all 8 sites are present for every new moon date from 2023 onwards. If any are missing the function **stops with an informative error** listing the missing site–date combinations so they can be entered in the PowerApp.
4. Computes monthly average settlement per collector across the 6 frames, with a correction factor (÷ 0.85) for BK fibre collectors.
5. Fits a log-linear year + month model per site and uses `emmeans` to derive monthly proportions for seasonal adjustment of incomplete seasons.
6. Aggregates across duplicate moon–site records.
7. Uploads the processed table to Sheet 1 of the target Google Sheet.

## Google authentication

On first use you'll be prompted to authenticate in a browser. The OAuth token is cached in `.secrets/` (configurable via `auth_cache`).
