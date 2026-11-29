# econdatar
<!-- badges: start -->
[![R-CMD-check](https://github.com/coderaanalytics/econdatar/actions/workflows/check-standard.yaml/badge.svg)](https://github.com/coderaanalytics/econdatar/actions/workflows/check-standard.yaml)
<!-- badges: end -->

## Quick start

```r
install.packages(c("remotes", "tcltk"), repos = "https://cran.mirror.ac.za")
library("remotes")
install_github("coderaanalytics/econdatar", ref = "4.2.4")
```

Install from disk

```r
install.packages("path/to/econdatar", repos = NULL , type = "source")
```

Re-install (upgrade when new versions are available) - **start a new session after running**

```r
library("remotes")
remove.packages("econdatar")
install_github("coderaanalytics/econdatar")
```

Or if selecting a particular release **(recommended)**, [see](https://github.com/coderaanalytics/econdatar/tags)

```r
library("remotes")
remove.packages("econdatar")
install_github("coderaanalytics/econdatar", ref = "4.2.4")
```

## Connecting to econdata.co.za

In most cases reading and writing data from econdata.co.za requires you to authenticate yourself with an API key. To get your API key, log in to the web application and click on the *API key* button on the top left of the page.

When you call a function such as `read_dataset` a dialogue box will ask for your API key (if `tcltk` is unavailable you will be prompted in the R console instead). Paste your key and click *Submit*. The key is remembered for the rest of the R session.

Alternatively, you can set the `ECONDATA_APIKEY` environment variable to skip the prompt, e.g. by adding the following line to your `~/.Renviron` file

```
ECONDATA_APIKEY=your_api_key
```

or for the current session only

```r
Sys.setenv(ECONDATA_APIKEY = "your_api_key")
```

**Upgrading from 4.0.x:** the JWT API token from the *Account* page and service account credentials (`ECONDATA_CREDENTIALS=client_id;client_secret`) are no longer supported and the `ECONDATA_AUTH_URL` environment variable is no longer used. If `ECONDATA_CREDENTIALS` is still set and `ECONDATA_APIKEY` is not, econdatar will stop with an error - replace it with `ECONDATA_APIKEY`.

If you are connecting to econdata.co.za through a portal other than the main site (someportal.econdata.co.za rather than www.econdata.co.za) you will need to set the `ECONDATA_URL` environment variable, please contact econdata@codera.co.za for further details.

Please see the [EconData user guide](https://www.econdata.co.za/user-guide) for in depth tutorials

## License

Copyright © 2026 Codera Pty Ltd

Available under the terms of the MIT License, see `LICENSE`.
