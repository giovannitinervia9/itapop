# Draw the hex sticker of the package: Italy made of hexagonal tiles, coloured
# as the Italian flag and shaded by the resident population of their cities.
#
# Run from the package root: Rscript data-raw/logo/logo.R
# Writes data-raw/logo/logo-text.svg, where the wordmark is still live text.
# See data-raw/logo/README.md for the export steps and the licences.

suppressMessages({
  library(sf)
  library(maps)
})
pkgload::load_all(".", quiet = TRUE)

# Colours ---------------------------------------------------------------------

col_background <- "#0B2545"
col_border <- "#F2C14E"
col_text <- "#FFFFFF"
# One column per band of the map, west to east; brighter tiles have more residents
col_tiles <- cbind(c("#218A56", "#2FB36B", "#86E8AC"),
                   c("#A9B8C9", "#DCE4EC", "#FFFFFF"),
                   c("#A92C3B", "#E8414B", "#FF9489"))
class_breaks <- c(0, .45, .80, 1) # shares of tiles in a band, low to high population

# Map -------------------------------------------------------------------------

# Natural Earth 1:50m outline; the mainland, Sicily and Sardinia are kept
outline <- map("world", "Italy", plot = FALSE, fill = TRUE)
outline <- st_transform(st_make_valid(st_as_sf(outline)), 3035)
outline <- st_cast(st_union(st_geometry(outline)), "POLYGON")
outline <- st_union(outline[order(-as.numeric(st_area(outline)))][1:3])

tile_width <- 47000 # metres
grid <- st_make_grid(st_buffer(st_as_sfc(st_bbox(outline)), 60000),
                     cellsize = tile_width, square = FALSE)
grid <- grid[lengths(st_intersects(grid, outline)) > 0]
share <- vapply(seq_along(grid), function(i) {
  sum(as.numeric(st_area(st_intersection(grid[i], outline))))
}, numeric(1)) / as.numeric(st_area(grid[1]))
tiles <- grid[share > .36]

# Population ------------------------------------------------------------------

# Coordinates from maps::world.cities, population on 1 January 2026 from ISTAT
cities <- subset(world.cities, country.etc == "Italy")
italian <- c(Rome = "Roma", Milan = "Milano", Naples = "Napoli", Turin = "Torino",
             Genoa = "Genova", Florence = "Firenze", Venice = "Venezia",
             Padua = "Padova", Syracuse = "Siracusa", Mantua = "Mantova",
             Leghorn = "Livorno", Alexandria = "Alessandria",
             Guidonia = "Guidonia Montecelio",
             "Corigliano Calabro" = "Corigliano-Rossano")
renamed <- cities$name %in% names(italian)
cities$name[renamed] <- italian[cities$name[renamed]]
key <- function(x) gsub("[^a-z]", "", tolower(iconv(x, "UTF-8", "ASCII//TRANSLIT")))
residents <- get_itapop(istat_population(), years = 2026, download = TRUE)
stopifnot(nrow(residents) > 0)
cities$residents <- residents$population_jan_1[
  match(key(cities$name), key(residents$municipality_name))]
cities <- cities[!is.na(cities$residents), ]

city_xy <- st_coordinates(st_transform(
  st_as_sf(cities, coords = c("long", "lat"), crs = 4326), 3035))
tile_xy <- st_coordinates(st_centroid(tiles))
bandwidth <- .42 * tile_width
density <- apply(tile_xy, 1, function(p) {
  d2 <- (city_xy[, 1] - p[1])^2 + (city_xy[, 2] - p[2])^2
  sum(cities$residents * exp(-d2 / (2 * bandwidth^2)))
})
# Bands of equal width, as in the flag
band <- cut(tile_xy[, 1], 3, labels = FALSE)
class <- cut(ave(density, band, FUN = function(x) rank(x) / length(x)),
             class_breaks, labels = FALSE)

# SVG -------------------------------------------------------------------------

width <- 1732
height <- 2000
map_height <- 1100
map_centre <- c(width / 2 + 15, 805)

num <- function(x) formatC(x, format = "f", digits = 1, drop0trailing = TRUE)
path <- function(xy, fill) {
  sprintf('<path d="M%sZ" fill="%s"/>',
          paste(num(xy[, 1]), num(xy[, 2]), sep = ",", collapse = "L"), fill)
}
hexagon <- function(radius, fill) {
  a <- (0:5) * pi / 3 + pi / 2
  path(cbind(width / 2 + radius * cos(a), height / 2 + radius * sin(a)), fill)
}

box <- st_bbox(outline)
scale <- map_height / (box[["ymax"]] - box[["ymin"]])
middle <- c(box[["xmin"]] + box[["xmax"]], box[["ymin"]] + box[["ymax"]]) / 2
shrink <- 1 - 2 * 2.8 / (tile_width * scale) # gap between tiles
tile_path <- function(i) {
  xy <- st_coordinates(tiles[i])[1:6, 1:2]
  centre <- tile_xy[i, ]
  xy <- sweep(sweep(xy, 2, centre) * shrink, 2, centre, "+")
  path(cbind((xy[, 1] - middle[1]) * scale + map_centre[1],
             (middle[2] - xy[, 2]) * scale + map_centre[2]), col_tiles[class[i], band[i]])
}

writeLines(c(
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" width="%d" height="%d">',
          width, height, width, height),
  "<title>itapop</title>",
  hexagon(1000, col_border),
  hexagon(952, col_background),
  vapply(seq_along(tiles), tile_path, character(1)),
  # The outline thickens the regular weight so the name stays legible when small
  sprintf(paste0('<text x="%s" y="1630" text-anchor="middle" font-family="JetBrains Mono" ',
                 'font-size="259" fill="%s" stroke="%s" stroke-width="14" ',
                 'stroke-linejoin="round">itapop</text>'),
          width / 2, col_text, col_text),
  "</svg>"
), "data-raw/logo/logo-text.svg")
