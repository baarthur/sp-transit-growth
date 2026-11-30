# did matrioshkas

plot_anticipation <- function(models, outcome, group = "All", outcome_label = NULL, 
                              ranges = NULL, combine = TRUE, font = "serif", ...) {
  if(is.null(outcome_label)) {
    outcome_label <- name(outcome)
  }
  
  plots <- models |>
    dplyr::filter(
      .data$outcome == !!outcome,
      .data$group == !!group
    ) |>
    dplyr::arrange(ant) |>
    dplyr::mutate(
      agg = purrr::map(
        model,
        \(x) aggte(x, type = "dynamic", ...)
      ),
      plot = purrr::map2(
        agg, ant,
        \(x, ant) {
          p <- ggdid(x) +
            labs(
              title = paste("Anticipation =", ant),
              x = "Years relative to station opening",
              y = outcome_label
            ) +
            theme(
              strip.text = element_blank(),
              text = element_text(family = font),
              panel.grid.major.y = element_line(linetype = "dashed", linewidth = 0.5, 
                                                color = "gray85"),
              axis.title = element_text(
                face = "plain",
                color = "black"
              ),
              plot.title = element_text(
                face = "plain",
                color = "black"
              )
            )
          
          p$layers[[2]]$geom_params$width <- 0.25
          p$layers[[2]]$aes_params$linewidth <- 0.6
          p$layers <- p$layers[c(3, 2, 1)]
          
          return(p)
        }
      )
    ) |>
    dplyr::pull(plot)
  
  if (is.null(ranges)) {
    ranges <- plots |>
      purrr::map(
        \(x)
        x$data |>
          dplyr::summarise(
            lo = min(att - c * att.se),
            hi = max(att + c * att.se)
          )
      ) |>
      dplyr::bind_rows() |>
      dplyr::summarise(
        lo = min(lo),
        hi = max(hi)
      ) |>
      unlist()
  }
  
  plots <- purrr::map(
    plots,
    \(x) x + 
      scale_x_continuous(
        limits = c(-11, 11),
        breaks = seq(-10, 10, by = 2)
      ) +
      ylim(ranges)
  )
  
  if (!combine) {
    return(plots)
  }
  
  patchwork::wrap_plots(
    plots,
    guides = "collect",
    axis_titles = "collect"
  ) &
    theme(
      legend.position = "bottom",
      text = element_text(
        family = font,
        face = "plain",
        color = "black"
      )
    )
}

# plot_anticipation(did_hex, "Line 04", "dynamic", "mass_firms_log", "Number of firms")
