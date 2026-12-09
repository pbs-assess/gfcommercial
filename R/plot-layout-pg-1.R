# An R script to arrange and sitch together plots for page 1

plot_layout_pg_1 <- function(spp,
                             years = NULL,
                             fl_path_data = here::here("data-cache"),
                             fl_path_store,
                             fl_type,
                             units,
                             dpi,
                             width = 350,
                             height = 300,
                             debug = FALSE,
                             ...
) {

  # Read in data ---------------------------------------------------------------

  data <- readr::read_rds(paste0(fl_path_data, "/", spp, ".rds"))

  comm_catch <- data$catch

  comm_samples <- data$commercial_samples

  # Commercial catch plot ------------------------------------------------------

  catch <- catch_total(comm_catch,
                       years = years)

  p1 <- plot_catches(catch, years = years, legend = FALSE)

  legend_source <- plot_catches(catch, years = years, legend = TRUE)

  # Commercial samples by gear type plot ----------------------------------------

  samples <- samples_total(comm_samples,
                           years = years)

  if (sum(samples$value) == 0){
    p2 <- plot_samples(samples, years = years, blank_plot = TRUE)
  } else {
    p2 <- plot_samples(samples, years = years)
  }

  # Join catch and samples plots -----------------------------------------------
  shared_legend <- cowplot::get_legend(legend_source)

  p_row <- cowplot::plot_grid(p1, p2,
                              ncol = 2, nrow = 1, align = "h", axis = "tb")

  p_catch <- cowplot::plot_grid(p_row, shared_legend,
                                ncol = 1, rel_heights = c(1, 0.1), align = "v", axis = "tblr")

  # Commercial counts plot -----------------------------------------------------

  # [Sablefish] Get Sablefish lengths from head measurements
  if (spp == "sablefish") {
    sablefish <- read.csv(here::here("data", "sablefish_heads.csv"))

    comm_samples <- comm_samples |>
      dplyr::mutate(major_stat_area_code = as.integer(major_stat_area_code))

    comm_samples <- dplyr::bind_rows(comm_samples, sablefish)
  }

  # [Halibut] Change unknown specimens to discards
  if (spp == "pacific-halibut") {
    comm_samples <- comm_samples |>
      dplyr::mutate(sampling_desc = ifelse(sampling_desc == "UNKNOWN", "DISCARDS", sampling_desc))
  }

  comm_samples_sort <- subset(comm_samples,
                              comm_samples$sampling_desc == "DISCARDS" | comm_samples$sampling_desc == "KEEPERS")
  comm_samples_unsort <- subset(comm_samples,
                                comm_samples$sampling_desc == "UNSORTED")

  counts_sort <- tidy_commercial_counts(comm_samples_sort,
                                        years = years)

  counts_unsort <- tidy_commercial_counts(comm_samples_unsort,
                                          years = years)

  p3_sort <- plot_commercial_counts(counts_sort,
                                    years = years,
                                    sorted = TRUE)

  p3_unsort <- plot_commercial_counts(counts_unsort,
                                      years = years,
                                      sorted = FALSE)

  # Join counts plots ----------------------------------------------------------

  p_counts <- cowplot::plot_grid(p3_unsort, p3_sort,
                                 ncol = 2, nrow = 1, align = "h", axis = "tb",
                                 rel_widths = c(1.14, 1))

  # Join all plots -------------------------------------------------------------

  plot_pg_1 <- cowplot::plot_grid(p_catch, p_counts, ncol = 2, nrow = 1)

  # Save plot ------------------------------------------------------------------

  # Plot name
  plot_name <- paste0(spp, "-pg-1")

  # Save ggplot
  ggplot2::ggsave(
    paste0(fl_path_store,"/", plot_name, fl_type),
    plot = plot_pg_1,
    width = width,
    height = height,
    units = units,
    dpi = dpi
  )

}

