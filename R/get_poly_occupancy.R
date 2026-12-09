#' Attach the occupancy outputs to the grid
#'
#' @param grid a `terra::SpatVector` object with the grid
#' @param sp_list List of species directories to read data from
#' @param digits integer indicating the number of decimal places to be kept.
#' @param verbose Print messages?
#' @param years_mean Years vector on which to compute the mean occumancy: mean
#' occupancy will be computed on the subset of these years 
#'
#' @returns A `terra::SpatVector` with occupancy summarized per species
#'
#' @export
#'
get_poly_occupancy <- function(grid, sp_list, years_mean = NULL, 
                               digits = 5, verbose = TRUE) {
  # Checking the inputs ------------
  stopifnot("`grid` must be a `SpatVector`." = {
    "SpatVector" %in% class(grid)
  })
  stopifnot("`grid` must contains 'polygons`." = {
    terra::is.polygons(grid)
  })
  stopifnot("`grid_id` must be in `grid`." = {
    "grid_id" %in% names(grid)
  })
  
  # transform projection if not in EPSG:4326
  if (terra::crs(grid, proj = TRUE) != "+proj=longlat +datum=WGS84 +no_defs") {
    grid <- terra::project(grid, "EPSG:4326")
  }
  
  # output
  gdout <- data.frame("grid_id" = grid$grid_id)

  for (dir_i in sp_list) {
    i <- basename(dir_i)
    
    if (verbose) {
      message("species ", i)
    }
    # load psi data
    psi_file <- file.path(dir_i, paste0("psi_", i, ".qs"))
    df <- qs2::qs_read(psi_file)
    # rapid check
    msg <- paste0(
      psi_file,
      " must have columns `median`, `grid_id`, `year`."
    )
    stopifnot(msg = {
      all(c("median", "grid_id", "year") %in% names(df))
    })
    
    # transform to wide
    wide <- tapply(df$median, list(df$grid_id, df$year), mean)
    
    if (is.null(years_mean)) {
      years_mean <- colnames(wide)
    } else {
      stopifnot(all(as.character(years_mean) %in% colnames(wide)))
    }
    
    # replace NA by 0
    wide[is.na(wide)] <- 0
    # match with gdout
    wide <- wide[match(gdout$grid_id, row.names(wide)), ]
    # get characteristics
    average <- apply(wide[, as.character(years_mean)], 1, mean)
    years <- as.numeric(colnames(wide))
    slope <- apply(wide, 1, function(w) get_slope(y = w, x = years, varx = stats::var(years)))
    slope <- slope*100 # Get slope in percent
    

    outi <- data.frame(average, slope)
    names(outi) <- paste(
      i,
      c("average", "slope"),
      sep = "."
    )
    
    # round values to make dataset smaller
    outi <- apply(outi, 2, round, digits = digits)
    # attach with grid
    gdout <- cbind(gdout, outi[match(gdout$grid_id, row.names(outi)), ])
  }

  # attach to the original grid
  gd <- terra::merge(grid, gdout, by = "grid_id")
  # keep only relevant columns
  gd <- gd[, names(gdout)]
  return(gd)
}
