# Modified from GF synopsis

plot_catches <- function(dat, blank_plot = FALSE, years = NULL, legend = FALSE,
                         french = FALSE, ...) {

  # Define years ---------------------------------------------------------------

  if (is.null(years)) {
    years <- seq(min(dat$year, na.rm = TRUE), max(dat$year, na.rm = TRUE), 1L)
  }

  year_range = c(min(years), max(years))

  # Plot catches ---------------------------------------------------------------

  xlim <- year_range
  ylab <- rosettafish::en2fr("Catch", french)
  unreliable <- c(1995, 2005.5)
  units <- NULL

  if (is.null(units)) {
    units <- c(
      `1000 t` = 1000000,
      `t` = 1000, `kg` = 1
    )
  }

  gears <- c(
    "Bottom trawl",
    "Midwater trawl",
    "Hook and line",
    "Trap",
    "Unknown/trawl",
    "Discarded"
  )

  pal <- c(RColorBrewer::brewer.pal(n = length(gears) - 2, "Paired"), "grey60", "grey30")[c(2, 1, 4, 3, 5, 6)]
  names(pal) <- gears

  dat$gear <- factor(dat$gear, levels = gears)

  scale_val <- units[[1]]
  ylab_gg <- paste0(ylab, " (", names(units)[1], ")")

  for (i in seq_along(units)) {
    if (max(dat$value) < (1000 * units[[i]])) {
      scale_val <- units[[i]]
      ylab_gg <- paste0(ylab, " (", names(units)[i], ")")
    }
  }

  if (!blank_plot) {
    dat <- dplyr::left_join(
      expand.grid(
        year = seq(min(xlim), max(xlim)),
        area = levels(as.factor(dat$area)), gear = levels(dat$gear)
      ), dat,
      by = c("year", "area", "gear")
    )
    dat$value[is.na(dat$value)] <- 0
  }

  yrs <- year_range

  g <- ggplot2::ggplot(data = dat)

  g <- g +
    ggplot2::geom_vline(xintercept = seq(yrs[1]+0.5, yrs[2]+0.5),
                        col = "grey98") +
    ggplot2::geom_vline(xintercept = seq(mround(yrs[1], 5)+0.5, yrs[2]+0.5, 5),
                        col = "grey95"
    )

  stacked_data <- dplyr::group_by(dat, area, year) |>
    dplyr::summarise(catch = sum(value / scale_val, na.rm = FALSE))

  if (!is.na(unreliable[[1]])) {
    for (i in seq_along(unreliable)) {
      g <- g + ggplot2::geom_rect(
        data = data.frame(x = NA), # fake
        xmin = xlim[1] - 1,
        xmax = unreliable[[i]],
        ymin = 0,
        ymax = max(stacked_data$catch, na.rm = TRUE) * 1.07,
        fill = "#00000010", inherit.aes = FALSE
      )
    }
  }

  if (!blank_plot) {
    g <- g + ggplot2::geom_col(data = dat,
                               ggplot2::aes(year,
                                            value/scale_val,
                                            colour = gear,
                                            fill = gear)
    ) +
      ggplot2::ylim(0, max(stacked_data$catch, na.rm = TRUE) * 1.05)
  }

  if (blank_plot) {
    g <- g + ggplot2::ylim(0, 1)
  }

  g <- g +
    gfplot::theme_pbs() +
    ggplot2::scale_fill_manual(values = pal,
                               drop = FALSE,
                               breaks = gears,
                               labels = gears
    ) +
    ggplot2::scale_colour_manual(values = pal,
                                 drop = FALSE,
                                 breaks = gears,
                                 labels = gears
    ) +
    ggplot2::coord_cartesian(xlim = xlim + c(-0.5, 0.5), expand = FALSE) +
    ggplot2::xlab("") +
    ggplot2::ylab(ylab_gg) +
    ggplot2::labs(fill = "", colour = "") +
    ggplot2::labs(title = rosettafish::en2fr("Commercial catch", french))


  if (!all(dat$area == "Coastwide") && !all(dat$area == rosettafish::en2fr("Coastwide"))) {
    g <- g + ggplot2::facet_wrap(~area, ncol = 1)
  }

  g <- g +
    ggplot2::theme(strip.background = ggplot2::element_blank(),
                   strip.text.x = ggplot2::element_blank()
                   ) +
  ggplot2::scale_x_continuous(breaks = seq(min(year_range), max(year_range), 2))

  max_val <- if (!blank_plot) max(stacked_data$catch, na.rm = TRUE) else 1

  labs <- unique(dplyr::select(dat, area))

  .mult <- 0.91 # vertical area label

  g <- g + ggplot2::geom_text(data = labs,
                              x = year_range[1] - 0.2,
                              y = max_val * .mult,
                              ggplot2::aes(label = area),
                              inherit.aes = FALSE,
                              colour = "grey30",
                              size = 4.5,
                              hjust = 0
                              )

  if (legend) {
    g <- g + ggplot2::theme(plot.title = ggplot2::element_text(size = 17),
                            legend.justification = "center",
                            legend.position = "bottom",
                            legend.text = ggplot2::element_text(size = 10),
                            legend.background = ggplot2::element_blank(),
                            legend.direction = "horizontal",
                            legend.box.just = "bottom",
                            legend.box.margin = ggplot2::margin(0, 0, 0, 0),
                            axis.title.y = ggplot2::element_text(size = 14,
                                                                 margin = ggplot2::margin(r = 8)),
                            axis.text.x = ggplot2::element_text(size = 12),
                            axis.text.y.left = ggplot2::element_text(size = 12),
                            panel.spacing = ggplot2::unit(0.6, "lines"),
                            plot.margin = ggplot2::unit(c(0.1, 0.2, -0.5, 0.1), "cm")
    ) +
      ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2)) +
      ggplot2::ggtitle("Commercial catch")
  } else {
    g <- g + ggplot2::theme(plot.title = ggplot2::element_text(size = 17),
                            legend.position = "none",
                            axis.title.y = ggplot2::element_text(size = 14,
                                                                 margin = ggplot2::margin(r = 8)),
                            axis.text.x = ggplot2::element_text(size = 12),
                            axis.text.y.left = ggplot2::element_text(size = 12),
                            panel.spacing = ggplot2::unit(0.6, "lines"),
                            plot.margin = ggplot2::unit(c(0.1, 0.2, -0.5, 0.1), "cm")
    )
      ggplot2::ggtitle("Commercial catch")
  }

  g

}
