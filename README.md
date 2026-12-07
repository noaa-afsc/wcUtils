
<!-- README.md is generated from README.Rmd. Please edit that file -->

# wcUtils - an R package for Wildlife Computers data

Access the Wildlife Computers Data Portal API and read/tidy portal and
DAP spreadsheet products (locations, FastGPS, behavior,
histograms/timelines, ECD histograms, PDTs, haulout, status, SST, and
Argos/Kineis messages). All times are UTC.

## Install

``` r
remotes::install_github("noaa-afsc/wcUtils")
```

## API keys

Create keys in the Portal (Account Settings \> Web Services Security)
and add them to `~/.Renviron`. Do not commit them:

    WCACCESSKEY=...
    WCSECRETKEY=...

## Example

``` r
library(wcUtils)
deps <- wc_post()                                  # get_deployments
ids <- wc_get_ptt_id(deps, 264697)                 # lookup by PTT
dat <- wc_get_download(ids$ids[1])                 # list of tibbles
names(dat)
```

See `?wc_glossary` for identifiers (`id`, `deployid`, `ptt`), time
conventions, and histogram/timeline coding. See `NEWS.md` for changes.

##### Disclaimer

<small>This repository is a scientific product and is not official
communication of the Alaska Fisheries Science Center, the National
Oceanic and Atmospheric Administration, or the United States Department
of Commerce. All AFSC Marine Mammal Laboratory (AFSC-MML) GitHub project
code is provided on an ‘as is’ basis and the user assumes responsibility
for its use. AFSC-MML has relinquished control of the information and no
longer has responsibility to protect the integrity, confidentiality, or
availability of the information. Any claims against the Department of
Commerce or Department of Commerce bureaus stemming from the use of this
GitHub project will be governed by all applicable Federal law. Any
reference to specific commercial products, processes, or services by
service mark, trademark, manufacturer, or otherwise, does not constitute
or imply their endorsement, recommendation or favoring by the Department
of Commerce. The Department of Commerce seal and logo, or the seal and
logo of a DOC bureau, shall not be used in any manner to imply
endorsement of any commercial product or activity by DOC or the United
States Government.</small>
