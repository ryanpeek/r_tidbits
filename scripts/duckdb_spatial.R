# duckdbspatial
# https://cidree.github.io/duckspatial/

# pak::pak("duckspatial")

library(duckdb)
library(duckspatial)
library(dplyr)
library(sf)


# SPATIAL TO DUCKDB -------------------------------------------------------

# read in
countries_ddbs <- ddbs_open_dataset(
  system.file(
    "spatial/countries.geojson",
    package = "duckspatial"
  )
)

#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmpzB6PkK/duckdb
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.

print(countries_ddbs)

# Use ddbs_collect() or st_as_sf() to materialize to sf
df_sf <- ddbs_collect(countries_ddbs)
dim(df_sf)
st_crs(df_sf)


## Process Data ------------------------------------------------------------

countries_ddbs |>
  ddbs_is_valid() |>
  filter(!is_valid)

world_ddbs <- countries_ddbs |>
  ddbs_make_valid() |>
  ddbs_union()

print(world_ddbs)

# Option A
world_sf <- ddbs_collect(world_ddbs)

# Option B
world_sf <- collect(world_ddbs)

# Option C
world_sf <- st_as_sf(world_ddbs)

print(world_sf)
plot(world_sf)

# SF to DUCKDB ------------------------------------------------------------

## push into DuckDB from SF
#countries_ddbs <- as_duckspatial_df(countries_sf)
#class(countries_ddbs)
