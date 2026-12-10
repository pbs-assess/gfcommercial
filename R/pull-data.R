# Pulling data from the Groundfish data servers requires authorization
# If already authorized, and it's set up on your computer, you should be good to go
# If not, you can set your user-password in the .Rprofile file: see ?gfdata::run_sql()

# Function to pull updated data on each species from server --------------------

pull_data <- function (update_data = NULL,
                       species,
                       filenames,
                       ...) {

  if (update_data){
    for (i in seq_along(species$species_common_name)) {
      .s <- species$species_common_name[i]
      cat(.s, "\n")
      d <- list()
      d[["commercial_samples"]] <- # pull commercial specimen data
        gfdata::get_commercial_samples(
          species = .s,
          unsorted_only = FALSE,
          return_all_lengths = TRUE
        )
      d[["catch"]] <- gfdata::get_catch(.s) # pull commercial catch data
      saveRDS(d, file = filenames[i])
    }
  } else {
    stop("Data cache not updated. Set update_data = TRUE, if you want to update the data cache.")
  }
}

# Function to pull all fishing event data from server --------------------------

get_FE_dat <- function(update_data = TRUE,
                       years = NULL,
                       path_save = here::here("data"),
                       ...) {

  if (update_data){
    .q <- read_sql("get-FE-data.sql") # read SQL script, needs empty line at end
    .d <- gfdata::run_sql("GFBioSQL", .q) # run SQL script to pull data from server
    .d <- .d |> dplyr::filter(YEAR %in% years)
    write.csv(.d, paste0(path_save, "/", "fishing_event.csv"), row.names = FALSE)
  } else {
    stop("Fishing event data not updated. Set update_data = TRUE, if you want to update the fishing event data.")
  }
}

# Function to pull Sablefish head data from server -----------------------------
# For Sablefish predicted length data from head measurements (interorbital length)

get_sablefish_heads <- function(update_data = TRUE,
                                path_save = here::here("data"),
                                ...) {

  if (update_data){
    .q <- read_sql("Sablefish_head.sql") # read SQL script, needs empty line at end
    .d <- gfdata::run_sql("master", .q) # run SQL script to pull data from multiple databases in the server

    # Edit data data table to be able to join with commercial specimens table
    names(.d) <- tolower(names(.d))
    #names(sablefish)[names(sablefish) == "lengthpred"] <- "length"
    names(.d)[names(.d) == "specimen"] <- "specimen_id"
    .d <- .d |> dplyr::select(-interorbital)
    .d <- .d |>
      dplyr::mutate(trip_start_date = as.POSIXct(trip_start_date, format = "%m/%d/%Y"),
                    species_common_name = tolower(species_common_name),
                    age = as.numeric(age),
                    weight = as.numeric(weight),
                    maturity_code = as.numeric(maturity_code),
                    major_stat_area_code = as.character(major_stat_area_code),
                    length = round_any(length, accuracy = 10)*0.1,
                    length_type = "fork_length")
    write.csv(.d, paste0(path_save, "/", "sablefish_heads.csv"), row.names = FALSE)
  } else {
    stop("Sablefish head data not updated. Set update_data = TRUE, if you want to update the Sablefish head data.")
  }
}

