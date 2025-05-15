Welcome to sooty! This is an in-development [R package](https://www.r-project.org/) by the Integrated Digital East Antarctica (IDEA) project at the Australian Antarctic Division (AAD). 

[sooty](https://mdsumner.github.io/sooty/) provides access to time series data of ocean surface properties: temperature (SST), altimetry, sea ice, currents, chlorophyll-a, and winds. 

We intend this to improve some of our [data science software](https://australianantarcticdivision.github.io/raadtools/) for working with remote-sensing / model-output / environmental  data sets. 

## Caveats first

In code below we create a function called `getdata()` to read raster data, it handles choice of dataset and date, and then finds the relevant url and opens it with the R [terra package](https://rspatial.github.io/terra/index.html) which uses [GDAL](https://gdal.org/) to read geospatial data. 

To achieve this it leverages sooty, which when asked for a named dataset will return the set of files that comprise it. See section [What is sooty doing?](#what-is-sooty-doing) to learn more about that. 

The form and availability of datasets may change (but we hope to make this as smooth and reliable as possible!). 

The R package sooty should **work anywhere** (you will need internet connection). 

sooty must be installed from Github, and there may be limitations depending on R and package installs, let us know of your experiences.  


sooty requires CRAN packages `remotes`, `arrow`, `curl`, `dplyr`, `S7`, and `terra`.  (Note that while an early version sooty is on CRAN, it must be the Github version, for now). 

The code below will do everything needed.

## Show me the code!

Install packages and define the `getdata()` function.   



```R
##  (If R says "do you wish to  install from sources ..." click No, contact us if any problems). 
#install.packages("remotes") ## install this first to run remote::install_* s in the next lines
remotes::install_cran(c("arrow", "curl", "dplyr", "S7", "terra"))
remotes::install_github("mdsumner/sooty")

#' Get data, a throwaway example function to test sooty
#'
#' This function will retrieve raster data for a single date, for a given 'dataset', and 'date'. 
#' 
#' If 'dataset' is not supplied a message will print out the ones that are available to choose from. 
#' 
#' If 'date' is not supplied, the latest available will be returned.  Use a format like '2015-05-01',
#' or supply an actual R date/datetime format 'Date' or 'POSIXct'. 
#' 
#' @param dataset character string, name of an available dataset (see Details)
#' @param date date, date-time, or date string (see Details)
#' @param latest logical, `TRUE` by default to return most recent availalbe data, if `FALSE` return earliest available
#'
#' @returns a 'SpatRaster' as supported by the terra package
#' @importFrom terra rast time 
#' @export
#'
#' @examples
#' x <- getdata("oisst-tif", "2010-01-01")
#' library(terra)
#' plot(x)
getdata <- function(dataset, date, latest = TRUE) {
  suppressPackageStartupMessages(library(terra)) 
  avds <- sooty:::dataset()@available_datasets
  ord <- order(tolower(avds))
  avds <- avds[ord] ## user normal person sort
  if (missing(dataset)) dataset <- NULL
  if (!is.null(dataset)) {
    if (!dataset %in% avds) {
      msg <- sprintf("dataset '%s' not available, pick one from:\n\n%s",  dataset, paste0(avds, collapse = "\n"))
      stop(msg)
    }
  } else {
    msg <- sprintf("\nno dataset specified, pick one with ', dataset = \"<datasetname>\"' \n\navailable datasets:\n\n%s", paste0(avds, collapse = "\n"))
    stop(msg)
  }

  ds <- sooty::dataset(dataset)
  files <- ds@source
  if (missing(date)) {
    date <- if (latest) max(files$date) else min(files$date)
  } else {
    if (length(date) > 1) message("length of parameter 'date' > 1, ignoring and only returning first available")
    date <- as.POSIXct(date[1L], tz = "UTC")
    if (is.null(date) || is.na(date)) stop("cannot determine value of 'date' parameter")
  }
  ## dangerous
  idx <- findInterval(as.Date(date), as.Date(files$date))
  if (is.na(idx) || length(idx) < 1) stop(sprintf("cannot find matching data in %s from  'date' parameter", dataset))
  
  dsn <- files$source[idx]
  out <- try(terra::rast(dsn), silent = TRUE)
  if (inherits(out, "try-error")) stop(sprintf("unable to read %s from %s", dsn, dataset))
  if (terra::nlyr(out) == 1L) terra::time(out) <- files$date[idx]
  out
}

```

## What dataset names can we use? 

First, we can find out from sooty what datasets it knows about, with helpful feedback. Run `getdata()` to find out. 

```r
## no arguments, or an invalid dataset name we get a list of available datasets

getdata()  ## error! but will list dataset names to use

getdata(dataset = "I-don't-exist")

#> Error in getdata(dataset = "I-don't-exist") : 
#>   dataset 'I-don't-exist' not available, pick one from:

#> antarctica-amsr2-asi-s3125-tif
#> BREMEN-SEAICE-SMOS-north
#> BREMEN-SEAICE-SMOS-south
#> ccmp-wind-product-v2
#> esacci-tif
#> ghrsst-tif
#> NSIDC_SEAICE_PS_N25km
#> NSIDC_SEAICE_PS_S25km
#> oisst-avhrr-v02r01
#> oisst-tif
#> SEALEVEL_GLO_PHY_L4
```

Now some real examples, those named datasets have access to time series raster data of ocean properties. 


### Sea ice southern hemisphere at 3.125 km resolution. 




```r
getdata("antarctica-amsr2-asi-s3125-tif")
#> class       : SpatRaster 
#> dimensions  : 2656, 2528, 1  (nrow, ncol, nlyr)
#> resolution  : 3125, 3125  (x, y)
#> extent      : -3950000, 3950000, -3950000, 4350000  (xmin, xmax, ymin, ymax)
#> coord. ref. : WGS 84 / NSIDC Sea Ice Polar Stereographic South (EPSG:3976) 
#> source      : asi-AMSR2-s3125-20250513-v5.4.tif 
#> color table : 1 
#> name        : asi-AMSR2-s3125-20250513-v5.4 
#> time        : 2025-05-13 UTC
```

This is a [`SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html) object as defined by the terra package. The data is a rectangular array of floating point values of sea ice concentration. The object reports the size of the data in pixels (`dimension`), the size of the pixels (`resolution`, width and height in x,y directions), the geographic `extent`, and the `coord.ref` (or CRS, the map projection), some other details and the date. See the [terra package](https://rspatial.github.io/terra/index.html) for details of working with these objects. 

### Global sea surface temperature (SST), high resolution.  

```r
getdata("ghrsst-tif")
#> class       : SpatRaster 
#> dimensions  : 17999, 36000, 1  (nrow, ncol, nlyr)
#> resolution  : 0.01, 0.01  (x, y)
#> extent      : -179.995, 180.005, -89.995, 89.995  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (EPSG:4326) 
#> source      : 20250513090000-JPL-L4_GHRSST-SSTfnd-MUR-GLOB-v02.0-fv04.1_analysed_sst.tif 
#> name        : 20250513090000-JPL-L4_GHRSST-S~GLOB-v02.0-fv04.1_analysed_sst 
#> time        : 2025-05-13 UTC
```

### Global sea surface temperature (SST), low resolution.  

```r
getdata("oisst-tif")  ## warning this one will change from 0,360 longitudes to -180,180 sometime soon
#> class       : SpatRaster 
#> dimensions  : 720, 1440, 1  (nrow, ncol, nlyr)
#> resolution  : 0.25, 0.25  (x, y)
#> extent      : 0, 360, -90, 90  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (EPSG:4326) 
#> source      : oisst-avhrr-v02r01.20250512_preliminary_sst.tif 
#> name        : oisst-avhrr-v02r01.20250512_preliminary_sst 
#> time        : 2025-05-12 UTC 
```

### Global winds at 6hourly time step. 

``` r

getdata("ccmp-wind-product-v2")
#> class       : SpatRaster 
#> dimensions  : 720, 1440, 16  (nrow, ncol, nlyr)
#> resolution  : 0.25, 0.2179416  (x, y)
#> extent      : 0, 360, -78.45897, 78.45897  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (CRS84) (OGC:CRS84) 
#> sources     : CCMP_Wind_Analysis_20240831_V03.1_L4.nc:uwnd  (4 layers) 
#>               CCMP_Wind_Analysis_20240831_V03.1_L4.nc:vwnd  (4 layers) 
#>               CCMP_Wind_Analysis_20240831_V03.1_L4.nc:ws  (4 layers) 
#>               CCMP_Wind_Analysis_20240831_V03.1_L4.nc:nobs  (4 layers) 
#> varnames    : uwnd (u-wind vector component at 10 meters) 
#>               vwnd (v-wind vector component at 10 meters) 
#>               ws (wind speed at 10 meters) 
#>               ...
#> names       : uwnd_1, uwnd_2, uwnd_3, uwnd_4, vwnd_1, vwnd_2, ... 
#> unit        :  m s-1,  m s-1,  m s-1,  m s-1,  m s-1,  m s-1, ... 
#> time        : 2024-08-31 to 2024-08-31 18:00:00 (2 steps) UTC
```

### Southern hemisphere sea ice at 25km resolution, since 1978. 

``` r
## this product may have multiple variables (same data, different sensor/platform)
getdata("NSIDC_SEAICE_PS_S25km")
#> class       : SpatRaster 
#> dimensions  : 332, 316, 3  (nrow, ncol, nlyr)
#> resolution  : 25000, 25000  (x, y)
#> extent      : -3950000, 3950000, -3950000, 4350000  (xmin, xmax, ymin, ymax)
#> coord. ref. : NSIDC Sea Ice Polar Stereographic South (EPSG:3412) 
#> sources     : NSIDC0081_SEAICE_PS_S25km_20250513_v2.0.nc:F16_ICECON  
#>               NSIDC0081_SEAICE_PS_S25km_20250513_v2.0.nc:F17_ICECON  
#>               NSIDC0081_SEAICE_PS_S25km_20250513_v2.0.nc:F18_ICECON  
#> varnames    : F16_ICECON (Sea Ice Concentration) 
#>               F17_ICECON (Sea Ice Concentration) 
#>               F18_ICECON (Sea Ice Concentration) 
#> names       :                 F16_ICECON,                 F17_ICECON,                 F18_ICECON 
#> unit        : Fraction between 0.0 - 1.0, Fraction between 0.0 - 1.0, Fraction between 0.0 - 1.0 
#> time (days) : 2025-05-13
```

## Specify a particular date(-time)

Above we ran `getdata()` without specifying the date so we got the latest available. Now we can give a specific date. 

``` r
## specify a given date
getdata("antarctica-amsr2-asi-s3125-tif", as.Date("2024-10-10"))
#> class       : SpatRaster 
#> dimensions  : 2656, 2528, 1  (nrow, ncol, nlyr)
#> resolution  : 3125, 3125  (x, y)
#> extent      : -3950000, 3950000, -3950000, 4350000  (xmin, xmax, ymin, ymax)
#> coord. ref. : WGS 84 / NSIDC Sea Ice Polar Stereographic South (EPSG:3976) 
#> source      : asi-AMSR2-s3125-20241010-v5.4.tif 
#> color table : 1 
#> name        : asi-AMSR2-s3125-20241010-v5.4 
#> time        : 2024-10-10 UTC
```


``` r

## this product has multiple time steps
getdata("ccmp-wind-product-v2", as.Date("2024-01-10"))
#> class       : SpatRaster 
#> dimensions  : 720, 1440, 16  (nrow, ncol, nlyr)
#> resolution  : 0.25, 0.2179416  (x, y)
#> extent      : 0, 360, -78.45897, 78.45897  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (CRS84) (OGC:CRS84) 
#> sources     : CCMP_Wind_Analysis_20240110_V03.1_L4.nc:uwnd  (4 layers) 
#>               CCMP_Wind_Analysis_20240110_V03.1_L4.nc:vwnd  (4 layers) 
#>               CCMP_Wind_Analysis_20240110_V03.1_L4.nc:ws  (4 layers) 
#>               CCMP_Wind_Analysis_20240110_V03.1_L4.nc:nobs  (4 layers) 
#> varnames    : uwnd (u-wind vector component at 10 meters) 
#>               vwnd (v-wind vector component at 10 meters) 
#>               ws (wind speed at 10 meters) 
#>               ...
#> names       : uwnd_1, uwnd_2, uwnd_3, uwnd_4, vwnd_1, vwnd_2, ... 
#> unit        :  m s-1,  m s-1,  m s-1,  m s-1,  m s-1,  m s-1, ... 
#> time        : 2024-01-10 to 2024-01-10 18:00:00 (2 steps) UTC
```

``` r

        
getdata("NSIDC_SEAICE_PS_S25km", as.Date("2024-01-10"))
#> class       : SpatRaster 
#> dimensions  : 332, 316, 1  (nrow, ncol, nlyr)
#> resolution  : 25000, 25000  (x, y)
#> extent      : -3950000, 3950000, -3950000, 4350000  (xmin, xmax, ymin, ymax)
#> coord. ref. : NSIDC Sea Ice Polar Stereographic South (EPSG:3412) 
#> source      : NSIDC0051_SEAICE_PS_S25km_20240110_v2.0.nc 
#> varname     : F17_ICECON (Sea Ice Concentration) 
#> name        :                 F17_ICECON 
#> unit        : Fraction between 0.0 - 1.0 
#> time        : 2024-01-10 UTC
```



## What is sooty doing? 

There's no spatial-data functionality in sooty itself, it just knows about some datasets that we are interested in for Southern Ocean research. These are files on the internet that spatial packages in R can read directly, and we can 

- get a huge file listing of every *curated* file we have access to (run `sooty_files()`)
- ask sooty for just the files for a particular dataset (i.e. an entire time series) (run `dataset(<name>)@source`)

Here *curated* means not just all the files provided by the publisher of the data, but all the files that comprise a nice clean time series in order (real datasets contain preliminary or staged files in near-real-time that are later updated and made official). We clean up this set and arrange sooty to access the set that we authorize as being *unique* and *ordered in time*, and so this presents as a table with the following columns: 

- **date** this is the date(-time) of the data in the file 
- **source** this is the data file, a spatial package should be able to read this directly

(there will be other columns but we're not committed to those, we keep things like internal details of where the data live so that we can easily change that in future, but this is all WIP). 

sooty relies heavily on the [bowerbird](https://docs.ropensci.org/bowerbird/) and [blueant](https://australianantarcticdivision.github.io/blueant/) packages maintained by [Ben Raymond](https://github.com/raymondben) in the IDEA project at the AAD. 


The full curated set is available in sooty by running 

```r
library(sooty)
sooty_files()
```

That can be explored for time ranges, and available datasets. This enables us to quickly see what kind of data we have on hand, and any problems that might not have an obvious cause when we start reading data. 

```r
library(sooty)
sooty_files() |> 
     dplyr::mutate(date = as.Date(date)) |>  dplyr::group_by(Dataset) |> 
     dplyr::summarize(earliest = min(date), latest = max(date), n = dplyr::n()) |> 
     dplyr::arrange(earliest, Dataset)
```

```
# A tibble: 11 × 4
   Dataset                        earliest   latest         n
   <chr>                          <date>     <date>     <int>
 1 NSIDC_SEAICE_PS_N25km          1978-10-26 2025-05-13 16996
 2 NSIDC_SEAICE_PS_S25km          1978-10-26 2025-05-13 16996
 3 oisst-avhrr-v02r01             1981-09-01 2025-05-13 15961
 4 oisst-tif                      1981-09-01 2025-05-13 15961
 5 SEALEVEL_GLO_PHY_L4            1993-01-01 2025-05-14 11708
 6 ccmp-wind-product-v2           1993-01-02 2024-08-31 11552
 7 esacci-tif                     1997-09-01 2025-03-01   331
 8 ghrsst-tif                     2002-06-01 2025-05-13  8383
 9 BREMEN-SEAICE-SMOS-north       2010-05-01 2025-05-13  5467
10 BREMEN-SEAICE-SMOS-south       2010-10-01 2016-05-03    12
11 antarctica-amsr2-asi-s3125-tif 2012-07-02 2025-05-13  4688
```

There is also a `dataset()` object, we can create one like this: 

```r
library(sooty)

ds <- dataset("esacci-tif")

ds@source

```

`ds@source` is the table of files for this dataset, with columns 'date', and 'source' 


```
# A tibble: 331 × 7
   date                source                                                                                                                                                         Dataset Bucket Key   Protocol Host 
   <dttm>              <chr>                                                                                                                                                          <chr>   <chr>  <chr> <chr>    <chr>
 1 1997-09-01 00:00:00 /vsicurl/https://projects.pawsey.org.au/idea-esacci/www.oceancolour.org/thredds/fileServer/cci/v6.0-release/geographic/monthly/chlor_a/1997/ESACCI-OC-L3S-CHL… esacci… idea-… www.… /vsicurl http…
 2 1997-10-01 00:00:00 /vsicurl/https://projects.pawsey.org.au/idea-esacci/www.oceancolour.org/thredds/fileServer/cci/v6.0-release/geographic/monthly/chlor_a/1997/ESACCI-OC-L3S-CHL… esacci… idea-… www.… /vsicurl http…
 3 1997-11-01 00:00:00 /vsicurl/https://projects.pawsey.org.au/idea-esacci/www.oceancolour.org/thredds/fileServer/cci/v6.0-release/geographic/monthly/chlor_a/1997/ESACCI-OC-L3S-CHL… esacci… idea-… www.… /vsicurl http…
 4 1997-12-01 00:00:00 /vsicurl/https://projects.pawsey.org.au/idea-esacci/www.oceancolour.org/thredds/fileServer/cci/v6.0-release/geographic/monthly/chlor_a/1997/ESACCI-OC-L3S-CHL… esacci… idea-… www.… /vsicurl http…
 5 1998-01-01 00:00:00 /vsicurl/https://projects.pawsey.org.au/idea-esacci/www.oceancolour.org/thredds/fileServer/cci/v6.0-release/geographic/monthly/chlor_a/1998/ESACCI-OC-L3S-CHL… esacci… idea-… www.… /vsicurl http…
 6 1998-02-01 00:00:00 /vsicurl/https://projects.pawsey.org.au/idea-esacci/www.oceancolour.org/thredds/fileServer/cci/v6.0-release/geographic/monthly/chlor_a/1998/ESACCI-OC-L3S-CHL… esacci… idea-… www.… /vsicurl http…
 7 1998-03-01 00:00:00 /vsicurl/https://projects.pawsey.org.au/idea-esacci/www.oceancolour.org/thredds/fileServer/cci/v6.0-release/geographic/monthly/chlor_a/1998/ESACCI-OC-L3S-CHL… esacci… idea-… www.… /vsicurl http…
 8 1998-04-01 00:00:00 /vsicurl/https://projects.pawsey.org.au/idea-esacci/www.oceancolour.org/thredds/fileServer/cci/v6.0-release/geographic/monthly/chlor_a/1998/ESACCI-OC-L3S-CHL… esacci… idea-… www.… /vsicurl http…
 9 1998-05-01 00:00:00 /vsicurl/https://projects.pawsey.org.au/idea-esacci/www.oceancolour.org/thredds/fileServer/cci/v6.0-release/geographic/monthly/chlor_a/1998/ESACCI-OC-L3S-CHL… esacci… idea-… www.… /vsicurl http…
10 1998-06-01 00:00:00 /vsicurl/https://projects.pawsey.org.au/idea-esacci/www.oceancolour.org/thredds/fileServer/cci/v6.0-release/geographic/monthly/chlor_a/1998/ESACCI-OC-L3S-CHL… esacci… idea-… www.… /vsicurl http…
# ℹ 321 more rows
# ℹ Use `print(n = ...)` to see more rows
```


The great thing about the `ds` object is is that the `@properties` are *always live*. Accessing a property with `@` actually triggers a function call, and this always calls out to the internet store where the sooty files are kept, so we are now a lot more reliable with getting the very latest data (all going well). 


Above we wrote a function to actually load and read the data with the terra package, but we don't have to use terra:  other packages such as [gdalraster](https://usdaforestservice.github.io/gdalraster/) and [stars](https://r-spatial.github.io/stars/) are powered by GDAL and can stream data from these urls. The GIS software [QGIS](https://qgis.org/) and  Python packages [xarray](https://xarray.dev/), [rasterio](https://rasterio.readthedocs.io/en/stable/), and [osgeo.gdal](https://gdal.org/en/stable/api/python/osgeo.gdal.html) work as well to open and read these urls. These packages are all rather different, it's the underlying abstraction logic of GDAL that we use to ensure commonality across different systems.   


## Frequently asked questions

### How can I find out the provenance or source of these data? 

This is a good question, without a great answer yet. 

1)  the files themselves can be interrogated for metadata and that is all we can help with for the moment. Try the terra package `metags()` function for now on the `SpatRaster` object.  
2) sometimes the url includes the full path to where they existed on the internet, remove the "/vsicurl/https://host.org/Dataset/" part and replace with "https://" to find the source file. 
3) We will build catalogs of the provenance metadata at some point and work to make this easily findable. 

### Will sooty replace raadtools? 

We're not sure yet, at the moment sooty represents a core part of [raadtools](https://australianantarcticdivision.github.io/raadtools/): the file catalogue and indexing of datasets but with various improvements. 

1) the catalog is readable by anyone using R 
2) the catalog is just a list of files and can be used by various software packages and different languages 
3) the catalog is independent of our deployment of data science tools and computing systems
4) the catalog of files is maintained and hosted on a more powerful and flexible system than raadtools has had. As an improved core part we can experiment with different ways of deploying and improving it without disrupting the existing raadtools system. 

### How is this data licensed? 

We can't provide specific licensing for now without digging into the source urls themselves, but all data are from freely available public sources that allow onshare and republication. 

### Why can't I open this data source? 

There are a huge range of software builds for these tools and it can be due to any of these. We can only advise to make sure your R and packages are up to date, and if it's still a problem please let us know. 

* operating system (linux, windows, macos) sometimes the system doesn't have sufficient versions installed, and sometimes CRAN doesn't support the right library version
* some capabilities may not be enabled or allowed (network access, streaming data, or computing speed and memory capacity can affect)
* a mix of R versions and R package versions (best we can do is update everything and try again)

Feel free to contact us for specific questions, we might not be able to help but we can make this list of questions more informative and hopefully use the information to improve the software support where we can. 

### Why do I get the error `...userfaultd...GDAL_SKIP` ?

This can affect reading a NetCDF file over the internet on Windows. Unfortunately we can only offer options 1) download the file, and 2) in future we may reformat these data to avoid this problem. 


