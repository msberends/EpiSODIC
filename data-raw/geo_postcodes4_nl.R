# ===================================================================== #
#  This open-source project is publicly available at:                   #
#  https://github.com/msberends/EpiSODIC                                #
#                                                                       #
#  Licensed as GPL-v2.0.                                                #
#                                                                       #
#  Developed at the University Medical Center Groningen, and non-profit #
#  organisation Certe Medical Diagnostics & Advice, in the Netherlands. #
#                                                                       #
#  This R package is free software; you can freely use and distribute   #
#  it for both personal and commercial purposes under the terms of the  #
#  GNU General Public License version 2.0 (GNU GPL-2), as published by  #
#  the Free Software Foundation.                                        #
#                                                                       #
#  We created this package for both routine data analysis and academic  #
#  research and it was publicly released in the hope that it will be    #
#  useful, but it comes WITHOUT ANY WARRANTY OR LIABILITY.              #
# ===================================================================== #

# Provenance script for inst/extdata/geo_postcodes4_nl.rds - not run at
# install or check time (data-raw/ is .Rbuildignore'd), kept only so the
# shipped default can be regenerated or audited.
#
# Source: certe-medical-epidemiology/certegis's `geo_postcodes4` dataset
# (data/geo_postcodes4.rda), GPL-2 licensed, same licence as this package.
# certegis itself is not a dependency of EpiSODIC: the geography
# panel's data requirements (R/geo_data.R) is deliberately generic - an sf
# object with `pc`/`geometry` columns - so any operator, anywhere, can
# point EPISODIC_GEO_DATA at their own equivalent file. `pc` matches
# `episodic_case.pc`'s own generic values (postcodes, zip codes,
# municipality codes, anything); it is not itself Dutch-postcode-specific
# despite the shipped default being Dutch four-digit postcodes.
# This script only produces that shipped Netherlands default, trimmed to
# the two columns the requirements actually need (certegis's own copy also
# carries population and area, which this package has no use for and
# should not redistribute beyond what the choropleth needs).
#
# Regenerate by cloning certe-medical-epidemiology/certegis and running:
#
#
# Clipped to the postcodes 7000-9999, the northern and eastern
# Netherlands the synthetic data and the demo cover, and its coordinates
# (RD New, EPSG:28992, in metres) rounded to whole metres, which no map
# of postcode areas can show and which keeps shared borders shared: 0.4
# MB instead of 3.2 MB, so the package tarball stays under 5 MB.
geo <- certegis::geo_postcodes4
geo <- geo[, c("postcode", "geometry"), drop = FALSE]
names(geo)[names(geo) == "postcode"] <- "pc"
geo$pc <- as.character(geo$pc)
geo <- geo[as.integer(geo$pc) >= 7000, , drop = FALSE]
sf::st_geometry(geo) <- sf::st_as_sfc(
  sf::st_as_binary(sf::st_geometry(geo), precision = 1),
  crs = sf::st_crs(geo)
)
# Rounding folds a few narrow polygons onto themselves; repaired, and
# kept one geometry type, as the source has.
geo <- sf::st_cast(sf::st_make_valid(geo), "MULTIPOLYGON")
rownames(geo) <- NULL
saveRDS(geo, "inst/extdata/geo_postcodes4_nl.rds", compress = "xz")
