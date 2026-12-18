## 1\. Run it on your computer first

In R, from this folder:
install.packages(c("shiny", "colourpicker", "terra", "sf", "png", "maptiles", "leaflet", "rsconnect"))
shiny::runApp()
Upload a layer, press Preview map, then Download.

Tips

* For `Shiroro\_LULC\_2025.tif`, set "no data" to 0.
* Shapefiles must be uploaded as one .zip containing the .shp, .dbf, .shx and .prj.
* The write-up is required for the full-quality download only: Download stays locked until "About this map" has text. Preview works without it.
* Preview is a quick, lower-resolution draw (class percentages are approximate). The download is full quality and exact.

## 2\. Publish to Posit Connect Cloud 

Option A, from GitHub (the repository must be PUBLIC on the free plan):

1. In R, in this folder:  `rsconnect::writeManifest()`   (creates manifest.json)
2. Commit app.R, manifest.json, R/ and www/ and push to GitHub. Do not commit data.
3. On connect.posit.cloud click Publish, choose Shiny, pick the repository and app.R.

Option B, without GitHub: use `rsconnect::deployApp()` from R after linking your Connect Cloud account.

Re-run `rsconnect::writeManifest()` whenever you change packages.

## Privacy

On the free plan the app link is public, and anyone with it can open the app and upload files. Do not upload client or project data to the published app. For anything sensitive, run the app on your own computer (section 1) or move it to a hosting option that restricts who can open it (check the current Posit Connect Cloud plans). The app shows a notice about this under the map.

## Limits to expect on the free plan

* One R process: while someone renders, others wait.
* 4 GB memory: very large rasters may fail; the full-quality export draws at about 1.5 million cells.

## Locator map (top right)

The locator is automatic by default (Layout, Locator map, "Automatic"). When the map is previewed or downloaded, the app works out the study area (the AOI, or otherwise the layer's footprint). If at least 90% of it lies inside one LGA, that LGA is shown. If it is bigger than an LGA or spans several, the state(s) holding at least 5% of it are shown. Nothing needs to be chosen. To change it, pick "State(s)" or "LGA(s)": the dropdowns start with the detected choice. "Nothing" leaves the locator out. The thresholds are `lga_cover` and `state_min` in `citibim_detect_locator()` in `R/citibim_map.R`. A raster whose background is not set as no data counts as covering its whole rectangle, so set no data in Style for a better result.

## Hosted Nigeria elevation

Relief shading always comes from the elevation at the URL in `DEM\_URL` (users cannot upload their own). Set `DEM\_CREDIT` at the top of `app.R` to the DEM source so it is added to the Credits line. Test the link from R first:

&#x20;   library(terra)
    dem <- rast("/vsicurl/https://pub-4b78ab5a5e414713b955eb52f6a440c1.r2.dev/DEM/nigeria\_dem.vrt")
    dem                                   # check extent, resolution and CRS
    aoi <- vect("data/AOI.shp")
    system.time(x <- crop(dem, ext(aoi)))  # should take seconds, not minutes
    plot(x)


## Credits to set at the top of app.R

* `DEM\_CREDIT`: must name the real source of the elevation file you host. It is currently set to SRTM (NASA/USGS) as an assumption.
* `AFRICA\_CREDIT`: the source of Africa.json. It is empty, so the Africa inset has no source line, and the app prints a reminder at start-up.

