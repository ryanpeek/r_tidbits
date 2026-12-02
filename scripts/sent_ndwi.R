# sentinel

library(rsi)
library(terra)
library(tigris)
library(sf)
library(dplyr)

# Get a State and County --------------------------------------------------

ca <- states() |> filter(STUSPS=="CA")
ca_co <- counties(state="CA")

co_sel <- ca_co |> filter(NAME=="Santa Cruz")
co_sel <- st_transform(co_sel, 4326) # convert to WGS84


# Set Bands ---------------------------------------------------------------

spectral_indices() |> View()

# Get Sentinel-2 mapping
s2_mapping <- rsi::sentinel2_band_mapping$planetary_computer_v1

# Select Green (B03) and NIR (B08)
bands <- s2_mapping[c("B03", "B08")]

# Add the SCL band for cloud masking
bands <- c(bands, "scl")

(stac_source <- rstac::stac(
  "https://planetarycomputer.microsoft.com/api/stac/v1"
))

stac_source |>
  rstac::collections() |>
  rstac::get_request()

rstac::stac_search(
  q = stac_source,
  collections = "usgs-lcmap-conus-v13",
  datetime = "2021-01-01/2021-12-31",
  limit = 999
) |>
  rstac::get_request()


# Get Sentinel Data -------------------------------------------------------

ss2_file <- rsi::get_stac_data(
  aoi = co_sel,
  start_date = "2025-06-01",
  end_date = "2025-06-30",
  pixel_x_size = 10,
  pixel_y_size = 10,
  asset_names = bands,
  stac_source = attr(s2_mapping, "stac_source"),
  collection = attr(s2_mapping, "collection_name"),
  query_function = attr(s2_mapping, "query_function"),
  download_function = attr(s2_mapping, "download_function"),
  sign_function = attr(s2_mapping, "sign_function"),
  mask_band = "SCL",
  mask_function = rsi::sentinel2_mask_function,
  rescale_bands = FALSE,
  output_filename = "sentinel2_download.tif",
  composite_function = "median"
)


# Inspect -----------------------------------------------------------------

# Load geoTIFF
s2 <- rast("sentinel2_june2025.tif")

# Inspect the raster
s2

# Check band names
names(s2)

# find spectral band names
sentinel2_band_mapping$planetary_computer_v1


# Get NDWI ----------------------------------------------------------------

# NDWI, you only need B03 and B08.
# Extract bands
green <- s2[["green"]]
nir <- s2[["nir08"]]
green <- s2[["B03"]]
nir <- s2[["B08"]]
# Calculate NDWI
ndwi <- (green - nir) / (green + nir)

# Rename output
names(ndwi) <- "NDWI"


# or use terra approach
ndwi <- lapp(
  c(green, nir),
  fun = function(g, n) {
    (g - n) / (g + n)
  }
)


# Visualize ---------------------------------------------------------------

plot(
  ndwi,
  main = "Normalized Difference Water Index",
  col = hcl.colors(100, "Blue-Red 3")
)

# Identify potential water pixels
water <- ndwi > 0

plot(
  water,
  main = "Water Classification",
  col = c("grey85", "blue")
)
