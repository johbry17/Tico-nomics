# 08_visualizations.R
# Publication-quality figures for the Tico-nomics project.
# Saves paired PNG + SVG variants to figures/. Uses theme_tico() and
# theme_tico_dark() through tico_theme() from functions.R.

source(here::here("R", "00_setup.R"))

cat("\n========== VISUALIZATIONS ==========\n\n")

# ---------------------------------------------------------------------------
# 0.  Load data
# ---------------------------------------------------------------------------

ibrd_annual <- read_csv(
  file.path(DER, "ibrd_annual.csv"),
  show_col_types = FALSE
)
ibrd_period <- read_csv(
  file.path(DER, "ibrd_by_period.csv"),
  show_col_types = FALSE
)
ibrd_proj <- read_csv(
  file.path(PROC, "ibrd_projects.csv"),
  show_col_types = FALSE
)
sec_period <- read_csv(
  file.path(DER, "sector_by_period.csv"),
  show_col_types = FALSE
)
instr_period <- read_csv(
  file.path(DER, "instrument_by_period.csv"),
  show_col_types = FALSE
)
theme_pres <- read_csv(
  file.path(DER, "abstract_themes.csv"),
  show_col_types = FALSE
)
ifc_projects <- read_csv(
  file.path(PROC, "ifc_projects.csv"),
  show_col_types = FALSE
)
miga_projects <- read_csv(
  file.path(PROC, "miga_projects.csv"),
  show_col_types = FALSE
)
wdi <- read_csv(file.path(DER, "wdi_scope.csv"), show_col_types = FALSE)
top10 <- read_csv(file.path(DER, "ibrd_top10.csv"), show_col_types = FALSE)
word_counts <- read_csv(
  file.path(DER, "word_counts.csv"),
  show_col_types = FALSE
)

period_levels <- c(
  "1980–1989",
  "1990–1999",
  "2000–2009",
  "2010–2019",
  "2020–2025"
)
ibrd_proj_scope <- ibrd_proj |>
  filter(!is.na(approval_year), approval_year >= 1980, approval_year <= 2025) |>
  mutate(period = factor(period, levels = period_levels))

instr_period <- instr_period |>
  filter(period %in% period_levels) |>
  mutate(period = factor(period, levels = period_levels))

sec_period <- sec_period |>
  filter(period %in% period_levels) |>
  mutate(period = factor(period, levels = period_levels))

theme_pres <- theme_pres |>
  filter(period %in% period_levels) |>
  mutate(period = factor(period, levels = period_levels))

for (render_mode in c("light", "dark")) {
  P <- tico_palette(render_mode)

  # ---------------------------------------------------------------------------
  # FIG 1 — IBRD lending timeline: nominal and real commitments
  # ---------------------------------------------------------------------------

  cat("Rendering Fig 1 — IBRD timeline...\n")

  fig1 <- ggplot(ibrd_annual, aes(x = approval_year)) +
    # 2025 USD (inflation-adjusted) (lighter fill)
    geom_col(
      aes(y = real_principal / 1e6, fill = "2025 USD (inflation-adjusted)"),
      width = 0.85,
      alpha = 0.4
    ) +
    # Nominal (solid bars in front)
    geom_col(
      aes(y = total_principal / 1e6, fill = "Nominal USD"),
      width = 0.85,
      alpha = 0.9
    ) +
    scale_fill_manual(
      values = c("Nominal USD" = P$teal, "2025 USD (inflation-adjusted)" = P$tan),
      breaks = c("Nominal USD", "2025 USD (inflation-adjusted)"),
      name = "Amount",
      guide = guide_legend(override.aes = list(alpha = c(0.9, 0.4)))
    ) +
    scale_x_continuous(
      breaks = seq(1980, 2025, 5),
      expand = expansion(add = 0.5)
    ) +
    scale_y_continuous(
      labels = function(x) paste0("$", x, "M"),
      expand = expansion(mult = c(0, 0.05))
    ) +
    labs(
      title = "IBRD Lending to Costa Rica, 1980–2025",
      subtitle = "Annual approved original principal — the relationship was episodic, not steady",
      x = "Year of board approval",
      y = "Commitments (US$ millions)",
      caption = caption_wb(
        "Nominal = original principal at approval. Inflation-adjusted = expressed in 2025 USD using the US GDP deflator (NY.GDP.DEFL.ZS, base 2020=100)."
      )
    ) +
    tico_theme(render_mode) +
    theme(legend.position = "top", legend.justification = "left")

  save_fig(fig1, "fig1_ibrd_timeline", width = 11, height = 6.5, mode = render_mode)
  cat("  Saved fig1_ibrd_timeline\n")

  # ---------------------------------------------------------------------------
  # FIG 1 PERIOD VIEWS — recurring cropped/highlighted timeline panels
  # ---------------------------------------------------------------------------

  make_timeline_period <- function(
    period_start,
    period_end,
    highlight_years,
    title,
    subtitle,
    annotations = NULL,
    filename,
    annotation_size = 5
  ) {
    timeline <- ibrd_annual |>
      mutate(
        highlighted = approval_year %in% highlight_years,
        nominal_m = total_principal / 1e6,
        real_m = real_principal / 1e6
      )

    p <- ggplot(timeline, aes(x = approval_year)) +
      annotate(
        "rect",
        xmin = period_start - 0.5,
        xmax = period_end + 0.5,
        ymin = 0,
        ymax = 800,
        fill = if (render_mode == "dark") "#243029" else "#e8e5e0",
        alpha = 0.55
      ) +
      geom_col(
        aes(y = real_m, fill = "2025 USD (inflation-adjusted)"),
        width = 0.85,
        alpha = 0.4
      ) +
      geom_col(
        aes(
          y = nominal_m,
          fill = if_else(highlighted, "Nominal USD", "Other nominal")
        ),
        width = 0.85,
        alpha = 0.9
      ) +
      scale_fill_manual(
        values = c(
          "Nominal USD" = P$teal,
          "Other nominal" = if (render_mode == "dark") "#A8B09F" else "#c8c6c1",
          "2025 USD (inflation-adjusted)" = P$tan
        ),
        breaks = c("Nominal USD", "2025 USD (inflation-adjusted)"),
        name = "Amount",
        guide = guide_legend(
          override.aes = list(alpha = c(0.9, 0.4))
        )
      ) +
      scale_x_continuous(
        breaks = seq(1980, 2025, 5),
        expand = expansion(add = 0.5)
      ) +
      scale_y_continuous(
        labels = function(x) paste0("$", x, "M"),
        expand = expansion(mult = c(0, 0.02))
      ) +
      coord_cartesian(
        xlim = c(1979, 2026),
        ylim = c(0, 800),
        expand = FALSE
      ) +
      labs(
        title = title,
        subtitle = subtitle,
        x = "Year of board approval",
        y = "Approved original principal (US$ millions)",
        caption = caption_wb(
          "Nominal = original principal at approval. Inflation-adjusted = expressed in 2025 USD using the US GDP deflator. Highlighted years are discussed in the narrative."
        )
      ) +
      tico_theme(render_mode) +
      theme(
        legend.position = "top",
        legend.justification = "left"
      )

    if (!is.null(annotations)) {
      # Find the actual top of each year's overlaid bars
      anchors <- timeline |>
        transmute(
          year = approval_year,
          anchor_m = pmax(nominal_m, real_m, na.rm = TRUE)
        )

      annotations <- annotations |>
        left_join(anchors, by = "year")

      if (anyNA(annotations$anchor_m)) {
        stop("At least one annotation year has no matching annual lending data.")
      }

      p <- p +
        # Leader lines: from the annual bar to the chosen label position
        geom_segment(
          data = annotations,
          aes(
            x = year,
            y = anchor_m + start_offset,
            xend = leader_x,
            yend = leader_y
          ),
          inherit.aes = FALSE,
          colour = P$grey_dark,
          linewidth = 0.45
        ) +
        # Labels
        geom_text(
          data = annotations,
          aes(
            x = label_x,
            y = label_y,
            label = label,
            hjust = hjust
          ),
          inherit.aes = FALSE,
          vjust = 0,
          size = annotation_size,
          lineheight = 1.05,
          colour = P$grey_dark
        )
    }

    save_fig(p, filename, width = 11, height = 6.5, mode = render_mode)
    p
  }

  timeline_1980s <- tibble(
    year = c(1983, 1985, 1988),
    label_x = c(1980, 1985, 1993),
    label_y = c(670, 425, 470),
    leader_x = c(1981, 1985, 1992.5),
    leader_y = c(650, 415, 465),
    start_offset = c(8, 8, 8),
    hjust = c(0, 0.5, 0),
    label = c("Export Development\n1983 · $25.2M", "Structural\nAdjustment\nLoan I\n1985 · $80M", "Structural\nAdjustment\nLoan II\n1988 · $100M")
  )
  make_timeline_period(
    1980,
    1989,
    c(1983, 1985, 1988),
    "1980s: Crisis and structural adjustment",
    "Three policy-based loans provided about 70 percent of the decade's approved principal.",
    timeline_1980s,
    "fig1_timeline_1980s"
  )

  timeline_1990s <- tibble(
    year = 1993,
    label_x = 1995.5,
    label_y = 470,
    leader_x = 1995.5,
    leader_y = 465,
    start_offset = 8,
    hjust = 0,
    label = "Structural Adjustment Loan III\nApproved 1993 · $100M\nCancelled in 1995"
  )
  make_timeline_period(
    1990,
    1999,
    1993,
    "1990s: The loan that never happened",
    "SAL III was approved, opposed, negotiated — and cancelled before disbursing a dollar.",
    timeline_1990s,
    "fig1_timeline_1990s"
  )

  timeline_2000s <- tibble(
    year = c(2000, 2008, 2009),
    label_x = c(2000, 2004, 2006),
    label_y = c(200, 400, 675),
    leader_x = c(2000, 2004, 2006.3),
    leader_y = c(190, 390, 750),
    start_offset = c(8, 8, 8),
    hjust = c(0.5, 0.5, 1),
    label = c(
      "Ecomarkets\n2000 · $32.6M",
      "Cat DDO\n2008 · $65M",
      "Public Finance and \nCompetitiveness DPL\n2009 · $500M"
    )
  )
  make_timeline_period(
    2000,
    2009,
    c(2000, 2008, 2009),
    "2000s: New purposes, new instruments",
    "Conservation finance, standby disaster credit, and a large crisis-era policy loan.",
    timeline_2000s,
    "fig1_timeline_2000s"
  )

  timeline_2010s <- tibble(
    year = c(2012, 2016),
    label_x = c(2012, 2016),
    label_y = c(390, 660),
    leader_x = c(2012, 2016),
    leader_y = c(385, 650),
    start_offset = c(8, 8),
    hjust = c(0.5, 0.5),
    label = c(
      "Higher Education\nImprovement\n2012 · $200M",
      "Strengthening\nUniversal Health Insurance\n2016 · $420M"
    )
  )
  make_timeline_period(
    2010,
    2019,
    c(2012, 2016),
    "2010s: Investing in the public sector",
    "Two large investments supported Costa Rica's public university and health systems.",
    timeline_2010s,
    "fig1_timeline_2010s"
  )

  timeline_2020s <- tibble(
    year = 2020,
    label_x = 2017,
    label_y = 675,
    leader_x = 2018,
    leader_y = 725,
    start_offset = 8,
    hjust = 1,
    label = "Fiscal and Decarbonization Management DPL's\n2020 · $300M | 2021 · $300M | 2023 · $500M",
  )
  make_timeline_period(
    2020,
    2025,
    c(2020, 2021, 2023),
    "2020s: Fiscal consolidation and climate commitment",
    "The most concentrated lending in the 45-year record, combining fiscal support with Costa Rica's decarbonization agenda.",
    timeline_2020s,
    "fig1_timeline_2020s"
  )

  # ---------------------------------------------------------------------------
  # FIG 2 — Instrument mix by period
  # ---------------------------------------------------------------------------

  cat("Rendering Fig 2 — Instrument mix...\n")

  instr_plot <- instr_period |>
    filter(instrument_group != "Other / Unknown") |>
    group_by(period) |>
    mutate(pct = round(100 * total_principal / sum(total_principal), 0)) |>
    ungroup()

  fig2 <- ggplot(
    instr_plot,
    aes(x = period, y = total_principal / 1e6, fill = instrument_group)
  ) +
    geom_col(width = 0.72, colour = P$white, linewidth = 0.25) +
    scale_fill_manual(
      values = c(
        "Development Policy Loan" = P$amber,
        "Investment Project Financing" = P$teal
      ),
      name = "Instrument type"
    ) +
    scale_y_continuous(
      labels = function(x) paste0("$", x, "M"),
      expand = expansion(mult = c(0, 0.05))
    ) +
    labs(
      title = "Instrument Mix: Investment Loans vs Policy-Based Loans",
      subtitle = "IBRD commitments by period and instrument type (nominal USD)",
      x = "Period",
      y = "Commitments (US$ millions, nominal)",
      caption = caption_wb(
        "IPF finances specific investment or programmatic activities. DPLs provide budget support tied to policy conditions. Earlier policy-based loans are grouped with DPLs for comparison."
      )
    ) +
    tico_theme(render_mode) +
    theme(legend.position = "bottom")

  save_fig(fig2, "fig2_instrument_mix", width = 10, height = 6.5, mode = render_mode)
  cat("  Saved fig2_instrument_mix\n")

  # ---------------------------------------------------------------------------
  # FIG 3 — Sectoral composition by period
  # ---------------------------------------------------------------------------

  cat("Rendering Fig 3 — Sector composition...\n")

  TOP_SECTORS <- c(
    "Transportation",
    "Public Administration",
    "Energy and Extractives",
    "Finance",
    "Education",
    "Health",
    "Water, Sanitation and Waste",
    "Agriculture, Fishing & Forestry",
    "Social Protection"
  )

  sec_plot <- sec_period |>
    filter(alloc_principal > 0) |>
    mutate(
      sg = if_else(sector_group %in% TOP_SECTORS, sector_group, "Other"),
      sg = factor(sg, levels = c(TOP_SECTORS, "Other", "ICT / Trade"))
    ) |>
    group_by(period, sg) |>
    summarise(alloc_principal = sum(alloc_principal), .groups = "drop") |>
    group_by(period) |>
    mutate(pct = alloc_principal / sum(alloc_principal) * 100) |>
    ungroup()

  sector_pal <- c(
    "Transportation" = "1a6b72",
    "Public Administration" = "3d5166",
    "Energy and Extractives" = "c87d2f",
    "Finance" = "c9a96e",
    "Education" = "5a8a6a",
    "Health" = "b05060",
    "Water, Sanitation and Waste" = "4e7fa0",
    "Agriculture, Fishing & Forestry" = "7a9e5e",
    "Social Protection" = "8b5c8c",
    "ICT / Trade" = "7a6244",
    "Other" = "c0bbb5"
  )
  sector_pal <- paste0("#", sector_pal)
  names(sector_pal) <- names(c(
    "Transportation",
    "Public Administration",
    "Energy and Extractives",
    "Finance",
    "Education",
    "Health",
    "Water, Sanitation and Waste",
    "Agriculture, Fishing & Forestry",
    "Social Protection",
    "ICT / Trade",
    "Other"
  ))

  fig3 <- ggplot(sec_plot, aes(x = period, y = pct, fill = sg)) +
    geom_col(width = 0.72, colour = P$white, linewidth = 0.3) +
    scale_fill_manual(
      values = tico_sector_colours(render_mode),
      name = "Sector",
      guide = guide_legend(ncol = 1)
    ) +
    scale_y_continuous(
      labels = label_percent(scale = 1),
      expand = expansion(mult = c(0, 0.02))
    ) +
    labs(
      title = "Where the Money Went: Sectoral Composition of IBRD Lending",
      subtitle = "Share of allocated commitments by sector group and approval period",
      x = "Period",
      y = "Share of period commitments (%)",
      caption = caption_wb(
        "Based on sector percentages from Projects API. Projects without sector data excluded from allocation."
      )
    ) +
    tico_theme(render_mode) +
    theme(legend.position = "right")

  save_fig(fig3, "fig3_sector_composition", width = 11, height = 7, mode = render_mode)
  cat("  Saved fig3_sector_composition\n")

  # ---------------------------------------------------------------------------
  # FIG 4 — Top 10 projects
  # ---------------------------------------------------------------------------

  cat("Rendering Fig 4 — Top projects...\n")

  top10_plot <- top10 |>
    mutate(
      label = str_trunc(project_name, 42),
      label = str_replace_all(
        label,
        c("Costa Rica " = "", "Strengthening " = "Strengthng ")
      ),
      total_principal_m = total_principal / 1e6,
      real_principal_m = real_principal_2025 / 1e6,
      period = factor(
        dplyr::case_when(
          approval_year <= 1989 ~ "1980–1989",
          approval_year <= 1999 ~ "1990–1999",
          approval_year <= 2009 ~ "2000–2009",
          approval_year <= 2019 ~ "2010–2019",
          TRUE ~ "2020–2025"
        ),
        levels = period_levels
      )
    ) |>
    arrange(total_principal_m) |>
    mutate(label = forcats::fct_inorder(label))

  fig4 <- ggplot(
    top10_plot,
    aes(x = total_principal_m, y = label, fill = period)
  ) +
    geom_col(width = 0.7, alpha = 0.9) +
    geom_text(
      aes(label = paste0("$", round(total_principal_m), "M  ", approval_year)),
      hjust = -0.05,
      size = 3,
      colour = P$grey_dark
    ) +
    scale_fill_manual(values = tico_period_colours(render_mode), name = "Period") +
    scale_x_continuous(
      labels = function(x) paste0("$", x, "M"),
      expand = expansion(mult = c(0, 0.22))
    ) +
    labs(
      title = "The Ten Largest IBRD Projects in Costa Rica, 1980–2025",
      subtitle = "By original principal amount at board approval (nominal USD)",
      x = "IBRD original principal (US$ millions, nominal)",
      y = NULL,
      caption = caption_wb()
    ) +
    tico_theme(render_mode) +
    theme(
      legend.position = "bottom",
      panel.grid.major.y = element_blank(),
      axis.ticks.y = element_blank()
    )

  save_fig(fig4, "fig4_top_projects", width = 11, height = 7, mode = render_mode)
  cat("  Saved fig4_top_projects\n")

  # ---------------------------------------------------------------------------
  # FIG 5 — Abstract themes over time
  # ---------------------------------------------------------------------------

  cat("Rendering Fig 5 — Abstract themes...\n")

  theme_labels <- c(
    "Infrastructure" = "Infrastructure",
    "Environment_Climate" = "Environment & Climate",
    "Social_Development" = "Social Development",
    "Governance_Fiscal" = "Governance & Fiscal",
    "Competitiveness_Trade" = "Competitiveness",
    "Disaster_Risk" = "Disaster Risk"
  )
  theme_colours <- c(
    "Infrastructure" = P$teal,
    "Environment_Climate" = "#5a8a6a",
    "Social_Development" = P$rose,
    "Governance_Fiscal" = P$slate,
    "Competitiveness_Trade" = P$amber,
    "Disaster_Risk" = "#7a4488"
  )

  # theme_plot <- theme_pres |>
  #   mutate(
  #     theme_label = theme_labels[theme],
  #     # Convert period factor to numeric for x-axis so annotate("rect") works
  #     period_num = as.numeric(factor(period, levels = period_levels))
  #   )

  # # Period labels for x-axis
  # period_breaks <- seq_along(period_levels)

  # fig5 <- ggplot(
  #   theme_plot,
  #   aes(x = period_num, y = pct, colour = theme, group = theme)
  # ) +
  #   # Shaded "no data" band for 1990s (integer position 2 of 5)
  #   annotate(
  #     "rect",
  #     xmin = 1.5,
  #     xmax = 2.5,
  #     ymin = -Inf,
  #     ymax = Inf,
  #     fill = PALETTE$grey_light,
  #     alpha = 0.35
  #   ) +
  #   annotate(
  #     "text",
  #     x = 2,
  #     y = 55,
  #     label = "No abstracts\navailable",
  #     size = 2.8,
  #     colour = PALETTE$grey_mid,
  #     hjust = 0.5,
  #     lineheight = 1.1
  #   ) +
  #   geom_line(linewidth = 1.1, alpha = 0.9, na.rm = TRUE) +
  #   geom_point(aes(size = n_with_abstract), alpha = 0.9, na.rm = TRUE) +
  #   scale_x_continuous(
  #     breaks = period_breaks,
  #     labels = period_levels,
  #     expand = expansion(add = 0.4)
  #   ) +
  #   scale_colour_manual(
  #     values = theme_colours,
  #     labels = theme_labels,
  #     name = "Thematic area",
  #     guide = guide_legend(
  #       ncol = 2,
  #       override.aes = list(size = 3, linewidth = 1.5)
  #     )
  #   ) +
  #   scale_size_continuous(range = c(3, 7), guide = "none") +
  #   scale_y_continuous(
  #     labels = label_percent(scale = 1),
  #     limits = c(0, 105),
  #     expand = expansion(mult = c(0, 0))
  #   ) +
  #   labs(
  #     title = "Development Priorities in the Bank's Own Words",
  #     subtitle = paste0(
  #       "% of projects with available abstracts mentioning each theme, by period\n",
  #       "Shaded column: 1990\u20131999 has no project abstracts in the API extract \u2014 not analysed."
  #     ),
  #     x = "Period",
  #     y = "Projects mentioning theme (% of those with abstracts)",
  #     caption = caption_wb(
  #       "Keyword search on project abstracts (WB Projects API). Point size = projects with abstracts in that period. Lines do not cross the 1990s gap."
  #     )
  #   ) +
  #   theme_tico() +
  #   theme(legend.position = "bottom")

  # save_fig(fig5, "fig5_abstract_themes", width = 11, height = 7)
  # cat("  Saved fig5_abstract_themes\n")

  # Abstract coverage by period
  abstract_coverage <- theme_pres |>
    distinct(
      period = as.character(period),
      n_abstracts = n_with_abstract
    )

  # Complete theme-period grid, retaining missing periods
  theme_plot <- theme_pres |>
    mutate(period = as.character(period)) |>
    select(period, theme, pct) |>
    tidyr::complete(
      period = period_levels,
      theme = names(theme_labels)
    ) |>
    left_join(abstract_coverage, by = "period") |>
    mutate(
      period = factor(period, levels = period_levels),
      theme = factor(theme, levels = rev(names(theme_labels))),
      cell_label = if_else(
        is.na(pct),
        "",
        paste0(round(pct), "%")
      ),
      text_colour = if_else(
        !is.na(pct) & pct >= 55,
        "white",
        "dark"
      )
    )

  period_labels <- c(
    "1980–1989\nn = 2 of 8",
    "1990–1999\nNo abstracts (of 6)",
    "2000–2009\nn = 7 of 7",
    "2010–2019\nn = 1 of 2",
    "2020–2025\nn = 9 of 12"
  )
  names(period_labels) <- period_levels

  fig5 <- ggplot(
    theme_plot,
    aes(x = period, y = theme, fill = pct)
  ) +
    geom_tile(
      colour = if (render_mode == "dark") P$grey_bg else "white",
      linewidth = 1
    ) +
    geom_text(
      aes(label = cell_label, colour = text_colour),
      size = 3.5,
      fontface = "bold"
    ) +
    scale_fill_gradient(
      low = if (render_mode == "dark") "#243029" else "#edf3f3",
      high = if (render_mode == "dark") "#67AEB3" else "#176b73",
      limits = c(0, 100),
      breaks = c(0, 25, 50, 75, 100),
      labels = scales::label_percent(scale = 1),
      na.value = if (render_mode == "dark") "#243029" else PALETTE$grey_light,
      name = "% of abstracts"
    ) +
    scale_colour_manual(
      values = c(dark = if (render_mode == "dark") "#F2EDE2" else "#263238", white = P$white),
      guide = "none"
    ) +
    scale_x_discrete(
      labels = period_labels,
      drop = FALSE
    ) +
    scale_y_discrete(
      labels = theme_labels
    ) +
    labs(
      title = "Development Priorities in the Bank's Own Words",
      subtitle = paste(
        "Share of available project abstracts mentioning each theme.",
        "Sample sizes vary substantially across periods."
      ),
      x = NULL,
      y = NULL,
      caption = caption_wb(
        "Keyword search of WB Projects API abstracts. Grey indicates no abstracts available. Percentages use only projects with available abstracts; they do not measure project expenditure or outcomes."
      )
    ) +
    tico_theme(render_mode) +
    theme(
      legend.position = "right",
      axis.text.x = element_text(size = 9),
      axis.text.y = element_text(size = 10),
      panel.grid = element_blank()
    )

  save_fig(fig5, "fig5_abstract_themes", width = 11, height = 6.5, mode = render_mode)


  # ---------------------------------------------------------------------------
  # FIG 6 — Costa Rica development trajectory
  # ---------------------------------------------------------------------------

  cat("Rendering Fig 6 — Development trajectory...\n")

  p6a <- ggplot(
    wdi |> filter(!is.na(gdp_per_capita_usd)),
    aes(x = year, y = gdp_per_capita_usd)
  ) +
    geom_area(fill = P$teal, alpha = 0.15) +
    geom_line(colour = P$teal, linewidth = 0.9) +
    scale_x_continuous(
      breaks = seq(1980, 2025, 5),
      expand = expansion(add = 0.5)
    ) +
    scale_y_continuous(
      labels = label_dollar(scale_cut = cut_short_scale()),
      expand = expansion(mult = c(0, 0.08))
    ) +
    labs(
      subtitle = "GDP per capita (constant 2015 US$)",
      x = NULL,
      y = NULL
    ) +
    tico_theme(render_mode)

  p6b <- ggplot(
    wdi |> filter(!is.na(life_expectancy_years)),
    aes(x = year, y = life_expectancy_years)
  ) +
    geom_line(colour = P$slate, linewidth = 0.9) +
    geom_point(colour = P$slate, size = 1.5, shape = 16) +
    scale_x_continuous(
      breaks = seq(1980, 2025, 5),
      expand = expansion(add = 0.5)
    ) +
    scale_y_continuous(
      labels = function(x) paste0(x, " yrs"),
      limits = c(73, 83),
      expand = expansion(mult = c(0.02, 0.05))
    ) +
    labs(subtitle = "Life expectancy at birth (years)", x = NULL, y = NULL) +
    tico_theme(render_mode)

  p6c <- ggplot(wdi |> filter(!is.na(gini)), aes(x = year, y = gini)) +
    geom_point(colour = P$amber, size = 3, shape = 18) +
    geom_line(colour = P$amber, linewidth = 0.5, alpha = 0.5) +
    scale_x_continuous(
      breaks = seq(1980, 2025, 5),
      expand = expansion(add = 0.5)
    ) +
    scale_y_continuous(
      limits = c(42, 58),
      expand = expansion(mult = c(0, 0.08))
    ) +
    labs(subtitle = "Gini index (income inequality)", x = "Year", y = NULL) +
    tico_theme(render_mode)

  p6d <- ggplot(
    wdi |> filter(!is.na(fdi_pct_gdp)),
    aes(x = year, y = fdi_pct_gdp)
  ) +
    geom_line(colour = P$teal, linewidth = 0.7, alpha = 0.6) +
    geom_point(colour = P$teal, size = 2, shape = 16) +
    scale_x_continuous(
      breaks = seq(1980, 2025, 5),
      expand = expansion(add = 0.5)
    ) +
    scale_y_continuous(
      labels = function(x) paste0(x, "%"),
      expand = expansion(mult = c(0.02, 0.08))
    ) +
    labs(
      subtitle = "Foreign Direct Investment, Net Inflows (share of GDP)",
      x = "Year",
      y = NULL,
    ) +
    tico_theme(render_mode)

  fig6 <- (p6a / p6d / p6b / p6c) +
    plot_annotation(
      title = "Costa Rica's Development Trajectory, 1980–2025",
      subtitle = "Four indicators across a 45-year transformation — context for the lending relationship, not evidence of its impact.",
      caption = caption_wdi(),
      theme = tico_theme(render_mode)
    )

  save_fig(fig6, "fig6_development_trajectory", width = 10, height = 13, mode = render_mode)
  cat("  Saved fig6_development_trajectory\n")

  # ---------------------------------------------------------------------------
  # FIG 7 — IFC investments by sector (companion)
  # ---------------------------------------------------------------------------

  cat("Rendering Fig 7 — IFC investments...\n")

  ifc_scope <- ifc_projects |>
    filter(is_investment, in_scope, !is_pipeline, !is.na(ifc_invest_usd_m)) |>
    arrange(best_year)

  fig7 <- ggplot(
    ifc_scope,
    aes(x = best_year, y = ifc_invest_usd_m, colour = sector_group)
  ) +
    geom_segment(aes(xend = best_year, yend = 0), linewidth = 0.6, alpha = 0.7) +
    geom_point(size = 4, shape = 16, alpha = 0.9) +
    scale_colour_manual(
      values = c(
        "Financial Services" = P$slate,
        "Energy" = P$amber,
        "Tourism / Hospitality" = P$teal,
        "Agriculture / Food" = "#5a8a6a",
        "Retail" = P$tan,
        "Transportation" = "#4e7fa0",
        "Health" = P$rose,
        "Other" = P$grey_mid,
        "Unclassified" = P$grey_light
      ),
      name = "Sector"
    ) +
    scale_x_continuous(
      breaks = seq(2000, 2025, 5),
      expand = expansion(add = 0.5)
    ) +
    scale_y_continuous(
      labels = function(x) paste0("$", x, "M"),
      expand = expansion(mult = c(0, 0.08))
    ) +
    labs(
      title = "IFC Investment Portfolio in Costa Rica",
      subtitle = "IFC own-account investment by sector and indicative board date (amounts in nominal USD millions)\nNot comparable to IBRD sovereign loan principal.",
      x = "Indicative board approval year",
      y = "IFC own-account investment (US$ millions)",
      caption = caption_ifc(
        "Projected board dates used as approximate year indicator; actual approval years may differ. Excludes pipeline project Insulet CR (2026)."
      )
    ) +
    tico_theme(render_mode) +
    theme(legend.position = "right")

  save_fig(fig7, "fig7_ifc_investments", width = 11, height = 6.5, mode = render_mode)
  cat("  Saved fig7_ifc_investments\n")

  # ---------------------------------------------------------------------------
  # FIG 8 — IBRD nominal vs real commitments by period (bar comparison)
  # ---------------------------------------------------------------------------

  cat("Rendering Fig 8 — Nominal vs real by period...\n")

  period_plot <- ibrd_period |>
    filter(period %in% period_levels) |>
    mutate(period = factor(period, levels = period_levels)) |>
    select(period, nominal = total_principal, real = real_principal) |>
    pivot_longer(
      c(nominal, real),
      names_to = "value_type",
      values_to = "amount_m"
    ) |>
    mutate(
      amount_m = amount_m / 1e6,
      value_type = if_else(
        value_type == "nominal",
        "Nominal USD",
        "Real 2025 USD"
      )
    )

  fig8 <- ggplot(period_plot, aes(x = period, y = amount_m, fill = value_type)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.65, alpha = 0.9) +
    scale_fill_manual(
      values = c("Nominal USD" = P$teal, "Real 2025 USD" = P$amber),
      name = NULL
    ) +
    scale_y_continuous(
      labels = function(x) paste0("$", x, "M"),
      expand = expansion(mult = c(0, 0.06))
    ) +
    labs(
      title = "IBRD Commitments by Period: Nominal vs Real (2025 USD)",
      subtitle = "Inflation adjustment increases the apparent scale of earlier lending periods; 2020–2025 remains the largest period by real commitments.",
      x = "Period",
      y = "Total original principal (US$ millions)",
      caption = caption_wb(
        "Real 2025 USD uses US GDP deflator NY.GDP.DEFL.ZS (base 2020=100). 2025 deflator is preliminary."
      )
    ) +
    tico_theme(render_mode) +
    theme(legend.position = "top", legend.justification = "left")

  save_fig(fig8, "fig8_nominal_vs_real", width = 10, height = 6.5, mode = render_mode)
  cat("  Saved fig8_nominal_vs_real\n")

  cat("\nAll figures saved to figures/\n")
  cat("Visualizations complete.\n")
}
