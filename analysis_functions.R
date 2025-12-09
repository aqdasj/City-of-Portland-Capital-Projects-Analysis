library(tidyverse)
library(pander)
library(GGally)
theme_set(theme_bw())
options(ggplot2.continuous.colour = "viridis")
options(ggplot2.continuous.fill = "viridis")
options(ggplot2.discrete.colour = scale_colour_viridis_d)
options(ggplot2.discrete.fill = scale_colour_viridis_d)

# read and cast data
load_data <- function() {
  #' Returns df with inner join between lookup, FY data for Q1.
  #'
  #' Reads lookup_with_anomalous.xlsx and fy_with_anomalous.csv
  #' in the same folder.
  #' Filters out rows exempt from analysis.
  #' Selects necessary columns for SAP question 1.
  #' Casts fields as data types.
  #' Adds amount_c field (int): amount in cents.
  df_l <- readxl::read_xlsx("lookup_with_anomalous.xlsx", sheet = "Lookup", ) |>
    filter(
      (!(!!as.symbol("omit_project_number")))
    ) |>
    select(
      c(
        "project_number",
        "project_name",
        "main_portfolio",
        "primary_facility_type",
        "overall_project_start",
        "construction_start",
        "startup_closeout_start",
        "excl_design_phase",
        "excl_constr_phase",
        "program_group", "primary_number", "project_manager", "project_type",
        "overall_project_start_source", "construction_start_source",
        "startup_closeout_start_source"
      )
    )
  df_l$overall_project_start <- as.Date(df_l$overall_project_start)
  df_l$construction_start <- as.Date(df_l$construction_start)
  df_l$startup_closeout_start <- as.Date(df_l$startup_closeout_start)
  df_l$project_number <- as.factor(df_l$project_number)
  df_l$main_portfolio <- as.factor(df_l$main_portfolio)
  df_l$primary_facility_type <- as.factor(df_l$primary_facility_type)
  df_l$program_group <- as.factor(df_l$program_group)
  df_l$primary_number <- as.factor(df_l$primary_number)
  df_l$project_manager <- as.factor(df_l$project_manager)
  df_l$project_type <- as.factor(df_l$project_type)
  df_l$overall_project_start_source <- as.factor(
    df_l$overall_project_start_source
  )
  df_l$construction_start_source <- as.factor(
    df_l$construction_start_source
  )
  df_l$startup_closeout_start_source <- as.factor(
    df_l$startup_closeout_start_source
  )

  df_fy <- read_csv("fy_with_anomalous.csv",
    col_select = c("project", "posting_date", "amount", "omit", "fiscal_year"),
    show_col_types = FALSE
  ) |>
    filter(!(!!as.symbol("omit")))
  df_fy$project <- as.factor(df_fy$project)
  # NOTE: this is the amount in cents; no fixed decimal in R maybe
  df_fy$amount_c <- as.integer(round(df_fy$amount * 100), 0)
  df <- inner_join(
    df_l, df_fy,
    by = join_by(!!as.symbol("project_number") == !!as.symbol("project"))
  ) |> select(-all_of("omit"))
  df
}


get_cumulative <- function(df_input) {
  #' Returns df with cumulative and total exp by project_number.
  #'
  #' Parameters:
  #' df_input: data loaded from load_data()
  #'
  #' Output:
  #' df with additional fields:
  #' amount_c_total (int): total project exp (cents) over phase
  #' amount_c_cumsum (int): cumulative project exp (cents) over phase

  # order df for later windowing functions
  df <- df_input |>
    arrange(!!as.symbol("project_number"), !!as.symbol("posting_date"))

  # df containing total expenditure per project_number
  df_total <- df |>
    select(all_of(c("project_number", "amount_c"))) |>
    group_by(!!as.symbol("project_number")) |>
    summarize(amount_c_total = sum(!!as.symbol("amount_c")))

  # get cumulative expenditures by project_number
  df <- df |>
    group_by(across(c(-"amount_c"))) |>
    # first sum to get 1 row per project and posting_date
    summarize(amount_c = sum(!!as.symbol("amount_c")), .groups = "drop_last") |>
    # then calculate cumulative amount over the phase
    mutate(
      amount_c_cumsum = cumsum(!!as.symbol("amount_c"))
    ) |>
    # join to get total exp over the phase
    left_join(
      df_total,
      by = join_by(!!as.symbol("project_number")),
      relationship = "many-to-one"
    ) |>
    ungroup()
  df
}


get_features <- function(df_cumulative, phase_start_date, phase_end_date) {
  #' Returns df with calculated fields.
  #'
  #' Parameters:
  #' df_cumulative: data from get_cumulative()
  #' phase_start_date (str): name of date field used for phase start
  #' phase_end_date (str): name of date field used for phase end
  #'
  #' Output:
  #' df with additional fields:
  #' duration_phase (int): duration of phase in days
  #' days_pd_phase_start (int): days between posting_date and phase start
  #' pct_duration (float): days_pd_phase_start as a pct of duration_phase
  #' pct_exp (float): cumulative exp as pct of total exp at end of phase
  #' project_size (factor): L/S as specified in meeting
  #' start_month (numeric): month of phase_start_date

  df <- df_cumulative |> mutate(
    # duration (in days) of the phase
    duration_phase = as.numeric(difftime(
      (.data[[phase_end_date]]),
      (.data[[phase_start_date]]),
      units = "days"
    ), units = "days"),
    # days between posting date and start of phase
    days_pd_phase_start = as.numeric(difftime(
      .data[["posting_date"]],
      (.data[[phase_start_date]]),
      units = "days"
    ), units = "days"),

    # pct of phase duration at current posting_date
    pct_duration = (
      100 *
        .data[["days_pd_phase_start"]] /
        .data[["duration_phase"]]
    ),
    pct_exp = (
      100 *
        .data[["amount_c_cumsum"]] /
        .data[["amount_c_total"]]
    ),
    project_size =
    # from 2025-05-27 meeting:
      case_when(
        # for design phase, threshold of $250k; amount_c is in cents
        (phase_end_date == "construction_start") &
          (.data[["amount_c_total"]] >= 10^6 / 4 * 100) ~ "Large",
        (phase_end_date == "construction_start") &
          (.data[["amount_c_total"]] < 10^6 / 4 * 100) ~ "Small",
        # for construction or overall phases, threshold of $1M
        (phase_end_date != "construction_start") &
          (.data[["amount_c_total"]] >= 10^6 * 100) ~ "Large",
        (phase_end_date != "construction_start") &
          (.data[["amount_c_total"]] < 10^6 * 100) ~ "Small"
      ),
    start_month = month(.data[[phase_start_date]])
  )
  df$project_size <- as.factor(df$project_size)
  df
}

write_plot <- function(
    df,
    df_deciles,
    title_prefix,
    title_desc,
    subtitle_desc) {
  #' Plots %exp vs %duration for projects with title and subtitle
  #'
  #' Parameters:
  #' df: df of expenditure data (plotted as line)
  #' df_deciles: df of nearest deciles (plotted as points)
  #' title_prefix: str to be included before title, i.e. Figure...
  #' title_desc: str to be included in plot title
  #' subtitle_desc: str of full plot subtitle

  # include legend if there are few projects; o.w. hard to read
  if (n_distinct(df$project_number) > 10) {
    var_legend_position <- "none"
  } else {
    var_legend_position <- "bottom"
  }

  ggplot(
    df,
    aes(
      x = .data[["pct_duration"]],
      y = .data[["pct_exp"]],
      color = .data[["project_number"]]
    )
  ) +
    # plot cumulative data
    geom_step() +
    scale_x_continuous(breaks = seq(0, 100, 20)) +
    scale_y_continuous(breaks = seq(0, 100, 20)) +
    # plot deciles
    geom_point(
      data = df_deciles,
      aes(
        x = !!as.symbol("pct_duration"),
        y = !!as.symbol("pct_exp"),
        color = !!as.symbol("project_number")
      )
    ) +
    guides(col = guide_legend(ncol = 7, theme = theme(legend.byrow = TRUE))) +
    theme(
      legend.position = var_legend_position,
      legend.title = element_blank()
    ) +
    labs(
      title = paste(
        title_prefix,
        "Cost curve(s) for ",
        title_desc,
        ", ",
        n_distinct(df$project_number),
        " project(s)",
        sep = ""
      ),
      subtitle = paste(subtitle_desc),
      x = "Percentage of Phase Duration",
      y = "Percentage of Phase Expenditure",
      caption = paste(
        "Lines: cumulative expenditure for each project;",
        "Points: last expenditure within project duration decile",
        sep = "\n"
      )
    )
}

get_summary <- function(df, col1, col2) {
  cbind(
    quantiles = c("20%", "50%", "80%"),
    rbind(
      summarise(df, across((!!as.symbol(col1)):(!!as.symbol(col2)), ~ round(quantile(.x, 0.2, type = 1), 1))),
      summarise(df, across((!!as.symbol(col1)):(!!as.symbol(col2)), ~ round(quantile(.x, 0.5, type = 1), 1))),
      summarise(df, across((!!as.symbol(col1)):(!!as.symbol(col2)), ~ round(quantile(.x, 0.8, type = 1), 1)))
    )
  )
}

write_plots_mp_ps_ft <- function(df, df_deciles, df_delt, title_prefix_num, title_desc) {
  #' write pct_exp vs pct_duration plots and quantile tables for:
  #' entire phase -> main_portfolio -> project_size -> primary_facility_type
  #'
  #' Parameters:
  #' df: df of expenditure data (plotted as line)
  #' df_deciles: df of nearest deciles (plotted as points)
  #' df_delt: df of deciles and deltas
  #' title_prefix_num: appendix section, ie. B.2
  #' title_desc: str to be included in plot title

  # table captions
  c1 <- "Quantiles of percent expenditures at deciles (d1 10%, ..., d9 90%) of duration."
  # plot of all projects in the phase
  fig_num <- 1
  print(
    write_plot(
      df,
      df_deciles,
      paste("Figure B.", title_prefix_num, ".", fig_num, ": ", sep = ""),
      title_desc, ""
    )
  )
  cat("\n")
  get_summary(df_delt, "d1", "d9") |>
    pander(caption = c1)
  for (
    mp in df$main_portfolio |>
      unique() |>
      sort()
  ) {
    df_mp <- df |> filter(.data[["main_portfolio"]] == mp)
    dfd_mp <- df_deciles |> filter(.data[["main_portfolio"]] == mp)
    dfdl_mp <- df_delt |> filter(.data[["main_portfolio"]] == mp)
    fig_num <- fig_num + 1
    # plot of main_portfolio
    print(
      write_plot(
        df_mp,
        dfd_mp,
        paste("Figure B.", title_prefix_num, ".", fig_num, ": ", sep = ""),
        title_desc,
        paste("Portfolio: ", mp, sep = "")
      )
    )
    cat("\n")
    get_summary(dfdl_mp, "d1", "d9") |>
      pander(caption = c1)
    for (
      ps in df_mp$project_size |>
        unique() |>
        sort()
    ) {
      df_mpps <- df_mp |> filter(.data[["project_size"]] == ps)
      dfd_mpps <- dfd_mp |> filter(.data[["project_size"]] == ps)
      dfdl_mpps <- dfdl_mp |> filter(.data[["project_size"]] == ps)
      # plot of main_portfolio + project_size
      fig_num <- fig_num + 1
      print(
        write_plot(
          df_mpps,
          dfd_mpps,
          paste("Figure B.", title_prefix_num, ".", fig_num, ": ", sep = ""),
          title_desc,
          paste("Portfolio: ", mp, "; Size: ", ps, sep = "")
        )
      )
      cat("\n")
      get_summary(dfdl_mpps, "d1", "d9") |>
        pander(caption = c1)
      for (
        ft in df_mpps$primary_facility_type |>
          unique() |>
          sort()
      ) {
        df_mppsft <- df_mpps |> filter(.data[["primary_facility_type"]] == ft)
        dfd_mppsft <- dfd_mpps |> filter(.data[["primary_facility_type"]] == ft)
        dfdl_mppsft <- dfdl_mpps |> filter(.data[["primary_facility_type"]] == ft)
        # plot of main_portfolio + project_size + primary_facility_type
        fig_num <- fig_num + 1
        print(
          write_plot(
            df_mppsft,
            dfd_mppsft,
            paste("Figure B.", title_prefix_num, ".", fig_num, ": ", sep = ""),
            title_desc,
            paste(
              "Portfolio: ", mp, "; Size: ", ps, "; Facility: ", ft,
              sep = ""
            )
          )
        )
        cat("\n")
        get_summary(dfdl_mppsft, "d1", "d9") |>
          pander(caption = c1)
      }
    }
  }
}


get_nearest_deciles <- function(df_input) {
  #' Get df with last %exp before each duration decile
  #'
  #' Parameters
  #' df_input: df, output from get_features()
  decile_df <- df_input |>
    mutate(
      decile = ceiling(!!as.symbol("pct_duration") / 10)
    )
  decile_df <- decile_df |>
    group_by(
      !!as.symbol("project_number"),
      !!as.symbol("main_portfolio"),
      !!as.symbol("primary_facility_type"),
      !!as.symbol("overall_project_start"),
      !!as.symbol("construction_start"),
      !!as.symbol("startup_closeout_start"),
      !!as.symbol("duration_phase"),
      !!as.symbol("start_month"),
      !!as.symbol("decile")
    ) |>
    slice(tail(row_number(), 1)) |>
    ungroup()
  decile_df
}

get_nearest_quartiles <- function(df_input) {
  #' Get df with last %exp before each duration quartile
  #'
  #' Parameters
  #' df_input: df, output from get_features()
  quartile_df <- df_input |>
    mutate(
      quartile = ceiling(!!as.symbol("pct_duration") / 4)
    )
  quartile_df <- quartile_df |>
    group_by(
      !!as.symbol("project_number"),
      !!as.symbol("main_portfolio"),
      !!as.symbol("primary_facility_type"),
      !!as.symbol("overall_project_start"),
      !!as.symbol("construction_start"),
      !!as.symbol("startup_closeout_start"),
      !!as.symbol("duration_phase"),
      !!as.symbol("start_month"),
      !!as.symbol("quartile")
    ) |>
    slice(tail(row_number(), 1)) |>
    ungroup()
  quartile_df
}


get_deltas <- function(decile_df) {
  #' Get df with deciles/deltas from decile df
  #'
  #' Parameters
  #' decile_df: df, output from get_nearest_deciles()
  delta_df <- decile_df |>
    pivot_wider(
      id_cols = c(
        !!as.symbol("project_number"),
        !!as.symbol("project_name"),
        !!as.symbol("main_portfolio"),
        !!as.symbol("primary_facility_type"),
        !!as.symbol("project_size"),
        !!as.symbol("project_type"),
        !!as.symbol("program_group"),
        !!as.symbol("overall_project_start"),
        !!as.symbol("construction_start"),
        !!as.symbol("startup_closeout_start"),
        !!as.symbol("start_month"),
        !!as.symbol("overall_project_start_source"),
        !!as.symbol("construction_start_source"),
        !!as.symbol("startup_closeout_start_source")
      ),
      names_from = !!as.symbol("decile"),
      names_prefix = "d",
      values_from = !!as.symbol("pct_exp"),
    ) |>
    mutate(
      d0 = coalesce(.data[["d0"]], 0),
      d1 = coalesce(.data[["d1"]], .data[["d0"]]),
      d2 = coalesce(.data[["d2"]], .data[["d1"]]),
      d3 = coalesce(.data[["d3"]], .data[["d2"]]),
      d4 = coalesce(.data[["d4"]], .data[["d3"]]),
      d5 = coalesce(.data[["d5"]], .data[["d4"]]),
      d6 = coalesce(.data[["d6"]], .data[["d5"]]),
      d7 = coalesce(.data[["d7"]], .data[["d6"]]),
      d8 = coalesce(.data[["d8"]], .data[["d7"]]),
      d9 = coalesce(.data[["d9"]], .data[["d8"]]),
      d10 = coalesce(.data[["d10"]], .data[["d9"]]),
      delta2 = .data[["d2"]] - .data[["d1"]],
      delta3 = .data[["d3"]] - .data[["d2"]],
      delta4 = .data[["d4"]] - .data[["d3"]],
      delta5 = .data[["d5"]] - .data[["d4"]],
      delta6 = .data[["d6"]] - .data[["d5"]],
      delta7 = .data[["d7"]] - .data[["d6"]],
      delta8 = .data[["d8"]] - .data[["d7"]],
      delta9 = .data[["d9"]] - .data[["d8"]]
    )
  delta_df
}

get_qdeltas <- function(quartile_df) {
  #' Get df with deciles/deltas from quartile df
  #'
  #' Parameters
  #' quartile_df: df, output from get_nearest_quartiles()
  delta_df <- quartile_df |>
    pivot_wider(
      id_cols = c(
        !!as.symbol("project_number"),
        !!as.symbol("project_name"),
        !!as.symbol("main_portfolio"),
        !!as.symbol("primary_facility_type"),
        !!as.symbol("project_size"),
        !!as.symbol("project_type"),
        !!as.symbol("program_group"),
        !!as.symbol("overall_project_start"),
        !!as.symbol("construction_start"),
        !!as.symbol("startup_closeout_start"),
        !!as.symbol("start_month"),
        !!as.symbol("overall_project_start_source"),
        !!as.symbol("construction_start_source"),
        !!as.symbol("startup_closeout_start_source")
      ),
      names_from = !!as.symbol("quartile"),
      names_prefix = "q",
      values_from = !!as.symbol("pct_exp"),
    ) |>
    mutate(
      q0 = coalesce(.data[["q0"]], 0),
      q1 = coalesce(.data[["q1"]], .data[["q0"]]),
      q2 = coalesce(.data[["q2"]], .data[["q1"]]),
      q3 = coalesce(.data[["q3"]], .data[["q2"]]),
      q4 = coalesce(.data[["q4"]], .data[["q3"]]),
      delta2 = .data[["q2"]] - .data[["q1"]],
      delta3 = .data[["q3"]] - .data[["q2"]],
      delta4 = .data[["q4"]] - .data[["q3"]]
    )
  delta_df
}

plot_a_list <- function(master_list_with_plots, no_of_rows, no_of_cols = 2) {
  #' combines list of plots as 1 figure with no_of_rows x no_of_cols
  #' from https://stackoverflow.com/questions/66688668/automatically-assemble-plots-for-patchwork-from-a-list-of-ggplots
  patchwork::wrap_plots(master_list_with_plots,
    nrow = no_of_rows, ncol = no_of_cols
  )
}

get_qr_df <- function(df_delt) {
  #' get df used for quantile plots for a given df_delt
  #'
  df1 <- get_spend_type_df(df_delt, df_delt) |>
    select(
      d1, d2, d3, d4, d5, d6, d7, d8, d9,
      project_number,
      main_portfolio,
      primary_facility_type,
      spend_type,
      project_size,
      start_month,
      construction_start_source,
      startup_closeout_start_source,
      project_type,
      program_group
    ) |>
    pivot_longer(cols = c(d1, d2, d3, d4, d5, d6, d7, d8, d9)) |>
    mutate(
      decile = as.integer(substring(name, 2)) * 10
    ) |>
    rename(pct_exp = value)
  df1
}

write_qr_plot <- function(
    df_delt_modified,
    subtitle_desc) {
  #' Plots %exp vs %duration for projects in df with quantiles
  #'
  #' Parameters:
  #' df_delt_modified: from get_qr_df()
  #' subtitle_desc: str of full plot subtitle
  df_ribbon <- df_delt_modified |>
    group_by(decile) |>
    summarise(
      med = quantile(pct_exp, 0.5, type = 1),
      low = quantile(pct_exp, 0.2, type = 1),
      high = quantile(pct_exp, 0.8, type = 1),
    )
  ggplot(
    df_delt_modified,
    aes(x = .data[["decile"]], y = .data[["pct_exp"]])
  ) +
    # plot deciles
    geom_point(alpha = 0.1) +
    # plot median line
    geom_line(df_ribbon,
      mapping = aes(x = decile, y = med),
      inherit.aes = FALSE,
      color = "black"
    ) +
    theme(legend.position = "none") +
    scale_x_continuous(breaks = seq(0, 100, 20)) +
    scale_y_continuous(breaks = seq(0, 100, 20)) +
    # plot 20/80% quantiles
    geom_ribbon(
      data = df_ribbon,
      mapping = aes(x = decile, ymin = low, ymax = high),
      inherit.aes = FALSE,
      alpha = 0.15,
      fill = "#21918c"
    ) +
    labs(
      subtitle = paste(subtitle_desc,
        n_distinct(df_delt_modified$project_number),
        " project(s)",
        sep = ""
      ),
      x = "% Duration",
      y = "% Expenditure",
    )
}


get_design_df <- function(df) {
  #' filters df of all of Lookup+FY data for design phase only

  phase_start_date <- "overall_project_start"
  phase_end_date <- "construction_start"
  # not considering phase of these projects
  df <- df |>
    filter(
      (!.data[["excl_design_phase"]])
    ) |>
    select(-all_of(c("excl_constr_phase", "excl_design_phase")))
  # only considering expenditures within the phase
  df <- df |>
    filter(
      (.data[["posting_date"]] >= (!!as.symbol(phase_start_date))) &
        (.data[["posting_date"]] < (!!as.symbol(phase_end_date)))
    )
  df
}

get_constr_df <- function(df) {
  #' filters df of all of Lookup+FY data for construction phase only

  phase_start_date <- "construction_start"
  phase_end_date <- "startup_closeout_start"
  # not considering phase of these projects
  df <- df |>
    filter(
      (!.data[["excl_constr_phase"]])
    ) |>
    select(-all_of(c("excl_constr_phase", "excl_design_phase")))
  # only considering expenditures within the phase
  df <- df |>
    filter(
      (.data[["posting_date"]] >= (!!as.symbol(phase_start_date))) &
        (.data[["posting_date"]] < (!!as.symbol(phase_end_date)))
    )
  df
}

get_overall_df <- function(df) {
  #' filters df of all of Lookup+FY data for overall phase only

  projects_with_design_curve <- get_design_df(df) |>
    distinct(.data[["project_number"]]) |>
    pull()
  projects_with_constr_curve <- get_constr_df(df) |>
    distinct(.data[["project_number"]]) |>
    pull()

  proj_to_keep <- intersect(
    projects_with_design_curve,
    projects_with_constr_curve
  )

  # projects with 'overall' curve have both design/constr curves
  df <- df |> filter(.data[["project_number"]] %in% proj_to_keep)

  phase_start_date <- "overall_project_start"
  phase_end_date <- "startup_closeout_start"
  df <- df |>
    select(-all_of(c("excl_constr_phase", "excl_design_phase")))

  df <- df |>
    filter(
      (.data[["posting_date"]] >= (!!as.symbol(phase_start_date))) &
        (.data[["posting_date"]] < (!!as.symbol(phase_end_date)))
    )
  df
}

get_spend_type <- function(df_delt) {
  #' returns project_number:spend_type, determined by delta df

  df_spend_type <- df_delt |>
    mutate(
      spend_type =
        case_when(
          (d3 >= 50) | (d5 >= 90) ~ "Early",
          (d7 <= 50) | (d5 <= 10) ~ "Late",
          .default = "Consistent"
        )
    ) |>
    select(
      project_number,
      spend_type
    )
  df_spend_type$spend_type <- as.factor(df_spend_type$spend_type)
  df_spend_type
}

get_spend_type_df <- function(df_delt, df) {
  #' determines project_number's spend type based on df_delt
  #' returns left join with df m:1 relationship on project_number
  df |>
    left_join(
      get_spend_type(df_delt),
      by = join_by(project_number),
      relationship = "many-to-one"
    )
}
