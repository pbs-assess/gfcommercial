# An R script to arrange and sitch together plots for page 3

plot_layout_pg_2 <- function(spp,
                             years,
                             fl_path_data = here::here("data-cache"),
                             fl_path_store,
                             fl_type,
                             units,
                             dpi,
                             width = 250,
                             height = 300,
                             debug = FALSE,
                             ...
) {

  # Read in data ---------------------------------------------------------------

  data <- readr::read_rds(paste0(fl_path_data, "/", spp, ".rds"))

  comm_catch <- data$catch

  comm_samples <- data$commercial_samples |>
    dplyr::filter(trip_sub_type_desc != "RECREATIONAL") |>
    dplyr::filter(gear_desc != "RECREATIONAL ROD & REEL")

  # [Sablefish] Get Sablefish lengths from head measurements
  if (spp == "sablefish") {
    sablefish <- read.csv(here::here("data", "sablefish_heads.csv"))

    comm_samples <- comm_samples |>
      dplyr::mutate(major_stat_area_code = as.integer(major_stat_area_code))

    comm_samples <- dplyr::bind_rows(comm_samples, sablefish)
  }

  # [Halibut] Change discarded bottom trawl specimens to unsorted
  if (spp == "pacific-halibut") {
    comm_samples <- comm_samples |>
      dplyr::mutate(sampling_desc = ifelse(sampling_desc == "UNKNOWN", "DISCARDS", sampling_desc),
                    sampling_desc = ifelse(sampling_desc == "DISCARDS" & gear_desc == "BOTTOM TRAWL", "UNSORTED", sampling_desc))
  }

  FE_dat <- read.csv(paste0(here::here("data"), "/", "fishing_event.csv"))

  # Representativeness plot ----------------------------------------------------

  comm_samples_unsort <- dplyr::filter(comm_samples, sampling_desc == "UNSORTED")

  cumulative_props <- tidy_cumulative_props(comm_catch,
                                            comm_samples_unsort,
                                            FE_dat,
                                            years = years
  )

  p_rep <- plot_representativeness(cumulative_props)

  # Age and Length frequency plots ---------------------------------------------

  # Filter outliers and determine bin width
  lengths_no_outliers <- comm_samples |>
    dplyr::filter(!length %in% find_length_outliers(length))

  if (spp %in% c("redstripe-rockfish", "walleye-pollock", "yellowmouth-rockfish", "yelloweye-rockfish")) {
    bin_width <- 2
  } else if (spp == "pacific-cod") {
    bin_width <- 4
  } else {
    bin_width <- round_down_even((diff(quantile(lengths_no_outliers$length, na.rm = TRUE, probs = c(0, 1))) / 20)*0.85, base = 1)
  }

  if (spp %in% c("longspine-thornyhead", "pacific-spiny-dogfish", "shortspine-thornyhead")) {

    fork_l <- lengths_no_outliers |>
      dplyr::filter(length_type == "fork_length")

    total_l <- lengths_no_outliers |>
      dplyr::filter(length_type == "total_length")

    # Length frequency plot (FORK) ---------------------------------------------

    fork_l_sex <- tidy_lengths(fork_l,
                               years = years,
                               total = FALSE,
                               sorted = FALSE,
                               bin_size = bin_width
    )

    fork_l_total <- tidy_lengths(fork_l,
                                 years = years,
                                 total = TRUE,
                                 sorted = FALSE,
                                 bin_size = bin_width
    )

    fork_l_total <- fork_l_total |>
      dplyr::mutate(sex = "Total")

    fork_l_sorted <- tidy_lengths(fork_l,
                                  years = years,
                                  total = TRUE,
                                  sorted = TRUE,
                                  bin_size = bin_width
    )

    p_fork_l <- plot_commercial_lengths(fork_l_sex, fork_l_total, fork_l_sorted,
                                  year_range = c(min(years), max(years)),
                                  bin_size = bin_width
    )

    # Length frequency plot (TOTAL) --------------------------------------------

    total_l_sex <- tidy_lengths(total_l,
                                years = years,
                                total = FALSE,
                                sorted = FALSE,
                                bin_size = bin_width
    )

    total_l_total <- tidy_lengths(total_l,
                                  years = years,
                                  total = TRUE,
                                  sorted = FALSE,
                                  bin_size = bin_width
    )

    total_l_total <- total_l_total |>
      dplyr::mutate(sex = "Total")

    total_l_sorted <- tidy_lengths(total_l,
                                   years = years,
                                   total = TRUE,
                                   sorted = TRUE,
                                   bin_size = bin_width
    )

    p_total_l <- plot_commercial_lengths(total_l_sex, total_l_total, total_l_sorted,
                                  year_range = c(min(years), max(years)),
                                  bin_size = bin_width
    )

    # Join all plots -------------------------------------------------------------

    plot_pg_2 <- cowplot::plot_grid(p_rep, p_total_l, p_fork_l,
                                    ncol = 1, nrow = 3)

  } else {

    # Age frequency plots ------------------------------------------------------

    ages_unsorted <- tidy_ages(comm_samples,
                               years = years,
                               sorted = FALSE
    )

    ages_sorted <- tidy_ages(comm_samples,
                             years = years,
                             sorted = TRUE
    )

    p_ages_m <- plot_commercial_ages(ages_unsorted,
                               ages_sorted,
                               sex = "M",
                               year_range = c(min(years), max(years))
    )

    p_ages_f <- plot_commercial_ages(ages_unsorted,
                               ages_sorted,
                               sex = "F",
                               year_range = c(min(years), max(years))
    )


    # Length frequency plot ----------------------------------------------------

    lengths_sex <- tidy_lengths(lengths_no_outliers,
                                years = years,
                                total = FALSE,
                                sorted = FALSE,
                                bin_size = bin_width
    )

    lengths_total <- tidy_lengths(lengths_no_outliers,
                                  years = years,
                                  total = TRUE,
                                  sorted = FALSE,
                                  bin_size = bin_width
    )

    lengths_total <- lengths_total |>
      dplyr::mutate(sex = "Total")

    lengths_sorted <- tidy_lengths(lengths_no_outliers,
                                   years = years,
                                   total = TRUE,
                                   sorted = TRUE,
                                   bin_size = bin_width
    )

    #lengths <- dplyr::bind_rows(lengths_sex, lengths_total)

    p_lengths <- plot_commercial_lengths(lengths_sex, lengths_total, lengths_sorted,
                                  year_range = c(min(years), max(years)),
                                  bin_size = bin_width
    )

    # Join all plots -------------------------------------------------------------

    plot_pg_2 <- cowplot::plot_grid(p_rep, p_ages_m, p_ages_f, p_lengths,
                                    ncol = 1, nrow = 4)

  }

  # Save plot ------------------------------------------------------------------

  # Plot name
  plot_name <- paste0(spp, "-pg-2")

  # Save ggplot
  ggplot2::ggsave(
    paste0(fl_path_store,"/", plot_name, fl_type),
    plot = plot_pg_2,
    width = width,
    height = height,
    units = units,
    dpi = dpi
  )

}
