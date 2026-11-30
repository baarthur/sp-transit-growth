get_aggte_summary <- function(model, round = 3,
                              cluster_var = NULL,
                              cluster_label = NULL) {
  
  est <- get_estimates(model)
  
  gof <- get_gof(model) |>
    dplyr::mutate(
      N = as.character(nobs),
      `SE Clusters` = vcov.type,
      .keep = "none"
    )
  
  if (!is.null(cluster_var)) {
    gof <- gof |>
      dplyr::mutate(
        `SE Clusters` = stringr::str_replace(
          `SE Clusters`,
          cluster_var,
          cluster_label
        )
      )
  }
  
  gof <- gof |>
    tidyr::pivot_longer(
      cols = everything(),
      names_to = "term"
    ) |>
    dplyr::mutate(type = "gof")
  
  est |>
    dplyr::select(term, estimate, conf.low, conf.high) |>
    dplyr::mutate(
      dplyr::across(
        c(estimate, tidyselect::starts_with("conf")),
        \(x) round(x, round)
      )
    ) |>
    dplyr::mutate(
      estimate = ifelse(
        conf.high < 0 | conf.low > 0,
        paste0(estimate, "*"),
        as.character(estimate)
      ),
      conf_int = paste0("[", conf.low, ", ", conf.high, "]"),
      .keep = "unused"
    ) |>
    tidyr::pivot_longer(
      cols = c(estimate, conf_int),
      names_to = "type"
    ) |>
    dplyr::bind_rows(gof)
}


get_aggte_overall <- function(model, round = 3) {
  
  crit <- stats::qnorm(0.975)
  
  tibble::tibble(
    estimate = model$overall.att,
    std.error = model$overall.se,
    conf.low = model$overall.att - crit * model$overall.se,
    conf.high = model$overall.att + crit * model$overall.se
  ) |>
    dplyr::mutate(
      significant = conf.low > 0 | conf.high < 0,
      estimate_fmt = paste0(
        round(estimate, round),
        ifelse(significant, "*", "")
      ),
      conf_int = paste0(
        "[",
        round(conf.low, round),
        ", ",
        round(conf.high, round),
        "]"
      )
    )
}


summary_aggte <- function(models,
                          names_from = group,
                          round = 3,
                          cluster_var = NULL,
                          cluster_label = NULL,
                          ...) {
  
  summ <- models |>
    dplyr::transmute(
      name = {{ names_from }},
      summary = purrr::map(
        agg,
        \(x) get_aggte_summary(
          x,
          round = round,
          cluster_var = cluster_var,
          cluster_label = cluster_label
        )
      )
    ) |>
    tidyr::unnest(summary) |>
    dplyr::select(name, term, type, value) |>
    tidyr::pivot_wider(
      names_from = name,
      values_from = value
    )
  
  tt <- summ |>
    dplyr::mutate(
      order = ifelse(
        stringr::str_detect(term, "Average"),
        1,
        2
      )
    ) |>
    dplyr::arrange(
      order,
      term,
      dplyr::desc(type)
    ) |>
    dplyr::mutate(
      term = stringr::str_extract(
        term,
        "Average|\\d+|N|SE Clusters"
      ),
      Cohort = ifelse(
        is.na(dplyr::lag(term)),
        term,
        ifelse(
          dplyr::lag(term) == term,
          "",
          term
        )
      ),
      .keep = "unused",
      .before = everything()
    ) |>
    dplyr::select(-c(type, order)) |>
    dplyr::mutate(
      dplyr::across(
        everything(),
        ~tidyr::replace_na(.x, "")
      )
    ) |>
    tinytable::tt(...)
  
  tinytable::style_tt(
    tt,
    i = nrow(tt) - 1,
    line = "t"
  )
}

summary_aggte_rings <- function(models,
                                round = 3,
                                outcome_labels = NULL,
                                ...) {
  
  ring_order <- unique(models$ring_name)
  
  tt <- models |>
    dplyr::transmute(
      ring_name,
      outcome,
      summary = purrr::map(
        agg,
        \(x) get_aggte_overall(x, round = round)
      )
    ) |>
    tidyr::unnest(summary) |>
    dplyr::select(
      ring_name,
      outcome,
      estimate_fmt,
      conf_int
    ) |>
    tidyr::pivot_longer(
      cols = c(estimate_fmt, conf_int),
      names_to = "type",
      values_to = "value"
    ) |>
    dplyr::mutate(
      ring_name = factor(ring_name, levels = ring_order),
      type = factor(
        type,
        levels = c("estimate_fmt", "conf_int")
      )
    ) |>
    tidyr::pivot_wider(
      id_cols = c(ring_name, type),
      names_from = outcome,
      values_from = value
    ) |>
    dplyr::arrange(ring_name, type) |>
    dplyr::mutate(
      Specification = dplyr::if_else(
        type == "estimate_fmt",
        as.character(ring_name),
        ""
      ),
      .before = 1
    ) |>
    dplyr::select(-ring_name, -type)
  
  if (!is.null(outcome_labels)) {
    tt <- tt |>
      dplyr::rename(!!!outcome_labels)
  }
  
  tt |>
    dplyr::mutate(
      dplyr::across(
        everything(),
        ~ tidyr::replace_na(.x, "")
      )
    ) |>
    tinytable::tt(...)
}
