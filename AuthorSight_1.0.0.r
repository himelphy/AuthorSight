# ==============================================================================
# AuthorSight v1.0.0: Author Bibliometrics, Leadership, Evidence Pyramid,
# Word Cloud & PDF Report
# Prepared by Dr. Himel Mondal, MBBS, MD, PGDHE, PDGET,
# Associate Professor, Physiology, AIIMS Deoghar, India.
# Email: himel.physiology@aiimsdeoghar.edu.in
# License: MIT
# ==============================================================================

# 1. Automatic Package Installation & Loading ----------------------------------
required_pkgs <- c(
  "shiny", "bslib", "dplyr", "tidyr", "ggplot2", "DT",
  "readxl", "openxlsx", "wordcloud2", "wordcloud", "RColorBrewer", "tm",
  "rmarkdown", "knitr", "png"
)

missing_pkgs <- required_pkgs[!required_pkgs %in% rownames(installed.packages())]
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs, dependencies = TRUE)
}

invisible(lapply(required_pkgs, library, character.only = TRUE))

# 2. Evidence Pyramid Tier Definitions (Top to Bottom) -----------------------
pyramid_levels_top_to_bottom <- c(
  "Systematic reviews and meta-analyses",
  "Randomized controlled trials",
  "Cohort studies",
  "Case-controlled studies",
  "Case series and reports",
  "Background information and expert opinion"
)

# 3. Single-Row Example Dataset Generator --------------------------------------
get_example_data <- function() {
  data.frame(
    Year = 2025L,
    Title = "Effect of contralateral limb exercise on peripheral perfusion index in a resting limb",
    Journal = "The Indian Journal of Medical Research",
    `Article category` = "Case series and reports",
    `Total authors` = 2L,
    `Position of author` = 1L,
    `Corresponding?` = "yes",
    `Total citation` = 5,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# 4. Normalization & Calculation Helpers ---------------------------------------
normalize_pyramid_category <- function(cat_vec) {
  x <- tolower(trimws(as.character(cat_vec)))
  dplyr::case_when(
    grepl("systematic|meta-analy|meta analy|umbrella", x) ~ "Systematic reviews and meta-analyses",
    grepl("randomized|randomised|\\brct\\b|clinical trial", x) ~ "Randomized controlled trials",
    grepl("cohort|longitudinal|prospective", x) ~ "Cohort studies",
    grepl("case-control|case control", x) ~ "Case-controlled studies",
    grepl("case series|case report|case reports", x) ~ "Case series and reports",
    grepl("background|expert|opinion|narrative|editorial|commentary|perspective|protocol", x) ~
      "Background information and expert opinion",
    TRUE ~ "Background information and expert opinion"
  )
}

parse_numeric_position <- function(pos_vec, tot_authors_vec) {
  raw_chr <- trimws(as.character(pos_vec))
  low_chr <- tolower(raw_chr)
  tot_num <- suppressWarnings(as.numeric(tot_authors_vec))

  out <- suppressWarnings(as.numeric(raw_chr))
  for (i in seq_along(low_chr)) {
    if (!is.na(out[i])) next
    if (low_chr[i] %in% c("first", "1st", "solo", "single", "sole", "only")) {
      out[i] <- 1
    } else if (low_chr[i] %in% c("second", "2nd")) {
      out[i] <- 2
    } else if (low_chr[i] %in% c("third", "3rd")) {
      out[i] <- 3
    } else if (low_chr[i] %in% c("fourth", "4th")) {
      out[i] <- 4
    } else if (low_chr[i] %in% c("last", "senior", "final", "anchor")) {
      out[i] <- if (!is.na(tot_num[i]) && tot_num[i] >= 1) tot_num[i] else NA_real_
    }
  }
  out
}

# Four authorship position categories: First Author (includes single author),
# Second Author, Last / Senior Author, and Middle Order (Others)
classify_position_role <- function(pos_num, tot_num) {
  dplyr::case_when(
    is.na(pos_num) ~ "Middle Order (Others)",
    pos_num == 1 ~ "First Author",
    !is.na(tot_num) & tot_num > 1 & pos_num == tot_num ~ "Last / Senior Author",
    pos_num == 2 ~ "Second Author",
    TRUE ~ "Middle Order (Others)"
  )
}

classify_corresponding <- function(corr_vec) {
  x <- tolower(trimws(as.character(corr_vec)))
  dplyr::case_when(
    x %in% c("yes", "y", "true", "1", "corresponding", "corr") ~ "Yes",
    x %in% c("no", "n", "false", "0") ~ "No",
    TRUE ~ "Unknown"
  )
}

clean_column_names <- function(df) {
  nms <- tolower(trimws(names(df)))
  map_col <- function(patterns, required = TRUE) {
    idx <- which(nms %in% patterns)
    if (length(idx) > 0) return(idx[1])
    idx <- grep(paste(patterns, collapse = "|"), nms)
    if (length(idx) > 0) return(idx[1])
    if (required) stop(paste("Missing required column matching:", paste(patterns, collapse = " / ")))
    NA_integer_
  }

  i_yr  <- map_col(c("year", "pub_year", "publication year"))
  i_tit <- map_col(c("title", "article title", "paper title"))
  i_jrn <- map_col(c("journal", "source", "venue", "publication"))
  i_cat <- map_col(c("article category", "category", "evidence level", "study design", "pyramid"), required = FALSE)
  i_tot <- map_col(c("total authors", "total author", "number of authors", "author count", "authors count"), required = FALSE)
  i_pos <- map_col(c("position of author", "author position", "position", "authorship"))
  i_cor <- map_col(c("corresponding?", "corresponding", "corresponding author", "corr"))
  i_cit <- map_col(c("total citation", "total citations", "citations", "citation", "cited by"))

  out <- data.frame(
    Year = suppressWarnings(as.integer(df[[i_yr]])),
    Title = as.character(df[[i_tit]]),
    Journal = as.character(df[[i_jrn]]),
    `Article category` = if (!is.na(i_cat)) {
      normalize_pyramid_category(df[[i_cat]])
    } else {
      rep("Background information and expert opinion", nrow(df))
    },
    `Total authors` = if (!is.na(i_tot)) {
      suppressWarnings(as.integer(df[[i_tot]]))
    } else {
      rep(NA_integer_, nrow(df))
    },
    `Position of author` = rep(NA_integer_, nrow(df)),
    `Corresponding?` = as.character(df[[i_cor]]),
    `Total citation` = suppressWarnings(as.numeric(df[[i_cit]])),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  parsed_pos <- parse_numeric_position(df[[i_pos]], out$`Total authors`)
  missing_tot <- is.na(out$`Total authors`) & !is.na(parsed_pos)
  out$`Total authors`[missing_tot] <- as.integer(parsed_pos[missing_tot])
  both_ok <- !is.na(out$`Total authors`) & !is.na(parsed_pos) & (out$`Total authors` < parsed_pos)
  out$`Total authors`[both_ok] <- as.integer(parsed_pos[both_ok])

  out$`Position of author` <- as.integer(parsed_pos)
  out$`Total citation`[is.na(out$`Total citation`) | !is.finite(out$`Total citation`)] <- 0
  out
}

calc_bibliometrics <- function(df, ref_year = as.integer(format(Sys.Date(), "%Y"))) {
  cites_raw <- suppressWarnings(as.numeric(df$`Total citation`))
  cites_raw[is.na(cites_raw) | !is.finite(cites_raw)] <- 0
  cites <- sort(cites_raw, decreasing = TRUE)
  n_pubs <- length(cites)
  tot_cites <- sum(cites)

  h_idx <- if (n_pubs == 0 || max(cites) <= 0) 0L else max(which(cites >= seq_len(n_pubs)), 0L)
  cum_cites <- cumsum(cites)
  g_idx <- if (n_pubs == 0 || max(cites) <= 0) 0L else max(which(cum_cites >= (seq_len(n_pubs)^2)), 0L)
  e_idx <- if (h_idx == 0) 0 else sqrt(max(0, sum(cites[seq_len(h_idx)]) - h_idx^2))
  i10_idx <- sum(cites >= 10)

  ref_y <- suppressWarnings(as.integer(ref_year))
  if (is.na(ref_y) || !is.finite(ref_y)) ref_y <- as.integer(format(Sys.Date(), "%Y"))

  yrs <- suppressWarnings(as.numeric(df$Year))
  yrs <- yrs[!is.na(yrs) & is.finite(yrs)]
  first_yr <- if (length(yrs) > 0) min(yrs) else ref_y
  last_yr <- if (length(yrs) > 0) max(yrs) else ref_y
  active_span <- max(1, last_yr - first_yr + 1)
  career_age <- max(1, ref_y - first_yr + 1)
  m_idx <- h_idx / career_age

  mean_cites <- if (n_pubs > 0) tot_cites / n_pubs else 0
  med_cites <- if (n_pubs > 0) median(cites) else 0
  iqr_cites <- if (n_pubs > 0) IQR(cites) else 0
  q25 <- if (n_pubs > 0) as.numeric(quantile(cites, 0.25)) else 0
  q75 <- if (n_pubs > 0) as.numeric(quantile(cites, 0.75)) else 0
  zero_cites <- sum(cites == 0)
  zero_pct <- if (n_pubs > 0) (zero_cites / n_pubs) * 100 else 0
  max_cites <- if (n_pubs > 0) max(cites) else 0
  top1_share <- if (tot_cites > 0) (max_cites / tot_cites) * 100 else 0
  unique_journals <- length(unique(trimws(as.character(df$Journal))))

  list(
    n_pubs = n_pubs,
    tot_cites = tot_cites,
    h_idx = h_idx,
    g_idx = g_idx,
    e_idx = round(e_idx, 2),
    i10_idx = i10_idx,
    m_idx = round(m_idx, 2),
    mean_cites = round(mean_cites, 2),
    med_cites = round(med_cites, 2),
    iqr_cites = round(iqr_cites, 2),
    q25 = round(q25, 1),
    q75 = round(q75, 1),
    zero_cites = zero_cites,
    zero_pct = round(zero_pct, 1),
    max_cites = max_cites,
    top1_share = round(top1_share, 1),
    first_yr = first_yr,
    last_yr = last_yr,
    active_span = active_span,
    career_age = career_age,
    unique_journals = unique_journals,
    sorted_cites = cites
  )
}

save_gg_png <- function(plot_obj, file, width_px = 2600, height_px = 1750, res_dpi = 300) {
  png(file, width = width_px, height = height_px, res = res_dpi, bg = "white")
  print(plot_obj)
  dev.off()
}

save_wordcloud_png <- function(wf_sub, file, width_px = 2600, height_px = 1800, res_dpi = 300) {
  png(file, width = width_px, height = height_px, res = res_dpi, bg = "white")
  par(mar = c(1, 1, 3.5, 1))
  pal <- rev(RColorBrewer::brewer.pal(8, "Dark2"))
  wordcloud::wordcloud(
    words = wf_sub$word,
    freq = wf_sub$freq,
    min.freq = 1,
    max.words = nrow(wf_sub),
    random.order = FALSE,
    rot.per = 0.25,
    scale = c(4.2, 0.75),
    colors = pal
  )
  title(main = "Title Keyword Cloud", col.main = "#1B4F72", cex.main = 1.6, font.main = 2)
  dev.off()
}

# 5. Plot Builders -------------------------------------------------------------
build_plot_h_core <- function(s) {
  cites <- s$sorted_cites
  n_c <- length(cites)
  validate(need(n_c > 0, "No citation data available."))
  y_top <- max(cites, 1) * 1.15

  df_plot <- data.frame(
    Rank = seq_along(cites),
    Citations = cites,
    In_Core = ifelse(seq_along(cites) <= s$h_idx, "h-core (Included)", "Outside h-core")
  )

  annot_x <- min(max(1.2, s$h_idx + 1.2), max(1.2, n_c * 0.55))

  ggplot(df_plot, aes(x = Rank, y = Citations, fill = In_Core)) +
    geom_col(width = 0.72, alpha = 0.92) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#C0392B", linewidth = 1.1) +
    annotate(
      "label",
      x = annot_x,
      y = y_top * 0.88,
      label = paste0("h = ", s$h_idx, "  |  g = ", s$g_idx, "  |  e = ", s$e_idx),
      fontface = "bold", color = "#1B4F72", fill = "#F8F9F9", hjust = 0, size = 4.2
    ) +
    scale_fill_manual(values = c("h-core (Included)" = "#1B4F72", "Outside h-core" = "#B2BABB")) +
    coord_cartesian(xlim = c(0.4, max(n_c + 0.6, 2)), ylim = c(0, y_top), clip = "on") +
    labs(
      title = "Citation Rank Distribution & h-Core Threshold",
      x = "Publication Rank (Sorted Descending by Citations)",
      y = "Total Citations",
      fill = NULL,
      caption = "Dashed red line: Citations = Rank; h-index is largest rank meeting or exceeding line"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", color = "#1B4F72"),
      plot.title.position = "plot",
      plot.caption = element_text(color = "#566573", hjust = 0),
      legend.position = "top",
      panel.grid.minor = element_blank(),
      plot.margin = margin(16, 24, 16, 18)
    )
}

build_plot_annual <- function(df) {
  ann <- df %>%
    filter(!is.na(Year)) %>%
    group_by(Year) %>%
    summarise(
      Publications = n(),
      Citations = sum(`Total citation`, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(Year)

  validate(need(nrow(ann) > 0, "No valid publication years available for annual trends."))

  max_pubs <- max(ann$Publications, na.rm = TRUE)
  max_cites <- max(ann$Citations, na.rm = TRUE)
  scale_factor <- if (is.finite(max_pubs) && max_pubs > 0 && is.finite(max_cites) && max_cites > 0) {
    max_cites / max_pubs
  } else {
    1
  }

  ggplot(ann, aes(x = factor(Year))) +
    geom_col(aes(y = Publications), fill = "#2E86C1", alpha = 0.88, width = 0.58) +
    geom_line(aes(y = Citations / scale_factor, group = 1), color = "#D35400", linewidth = 1.3) +
    geom_point(aes(y = Citations / scale_factor), color = "#D35400", size = 3.2) +
    scale_y_continuous(
      name = "Publications (Bars)",
      expand = expansion(mult = c(0, 0.12)),
      sec.axis = sec_axis(~ . * scale_factor, name = "Citations Accrued (Line)")
    ) +
    coord_cartesian(clip = "on") +
    labs(
      title = "Annual Publications & Citation Trajectory",
      x = "Publication Year",
      caption = "Blue bars = annual article count; orange line = citations summed by publication year"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", color = "#1B4F72"),
      plot.title.position = "plot",
      plot.caption = element_text(color = "#566573", hjust = 0),
      axis.text.x = element_text(angle = 35, hjust = 1),
      panel.grid.minor = element_blank(),
      plot.margin = margin(16, 26, 16, 18)
    )
}

build_plot_leadership_pos <- function(df_sub) {
  four_roles <- c("First Author", "Second Author", "Last / Senior Author", "Middle Order (Others)")
  rt_multi <- df_sub %>%
    filter(!is.na(`Total authors`) & `Total authors` > 1) %>%
    count(Role = Role_Category, name = "Articles")

  validate(need(nrow(rt_multi) > 0, "No multi-author records in the selected data."))

  tot_m <- sum(rt_multi$Articles)
  rt_full <- data.frame(Role = four_roles, stringsAsFactors = FALSE) %>%
    left_join(rt_multi, by = "Role") %>%
    mutate(
      Articles = ifelse(is.na(Articles), 0L, Articles),
      `Share (%)` = round((Articles / max(tot_m, 1)) * 100, 1),
      Role_Factor = factor(Role, levels = rev(four_roles))
    )

  ggplot(rt_full, aes(x = Role_Factor, y = Articles, fill = Role)) +
    geom_col(width = 0.62, show.legend = FALSE) +
    geom_text(
      aes(label = paste0(Articles, " (", `Share (%)`, "%)")),
      hjust = -0.1, fontface = "bold", size = 4, color = "#1C2833"
    ) +
    coord_flip(ylim = c(0, max(rt_full$Articles, 1) * 1.45), clip = "on") +
    scale_fill_manual(values = c(
      "First Author" = "#1B4F72",
      "Second Author" = "#2E86C1",
      "Last / Senior Author" = "#1E8449",
      "Middle Order (Others)" = "#D35400"
    )) +
    labs(
      title = "Authorship Position (Multi-Author Papers)",
      x = NULL,
      y = "Number of Publications"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", color = "#1B4F72"),
      plot.title.position = "plot",
      panel.grid.minor = element_blank(),
      plot.margin = margin(16, 28, 16, 18)
    )
}

build_plot_authors_per_article <- function(df_sub) {
  pie_df <- df_sub %>%
    filter(!is.na(`Total authors`)) %>%
    mutate(Author_Count_Label = ifelse(`Total authors` == 1, "1 author", paste0(`Total authors`, " authors"))) %>%
    count(Author_Count_Label, `Total authors`, name = "Articles") %>%
    arrange(`Total authors`) %>%
    mutate(
      Pct = round((Articles / sum(Articles)) * 100, 1),
      Legend_Label = paste0(Author_Count_Label, ": ", Articles, " (", Pct, "%)"),
      ymax = cumsum(Articles),
      ymin = dplyr::lag(ymax, default = 0),
      ymid = (ymin + ymax) / 2
    )

  validate(need(nrow(pie_df) > 0, "No author count data available in the selected records."))

  non_white_pal <- c("#1B4F72", "#2E86C1", "#1E8449", "#D35400", "#7D3C98", "#117A65", "#B7950B", "#922B21")
  slice_cols <- rep(non_white_pal, length.out = nrow(pie_df))

  pie_df <- pie_df %>%
    mutate(Legend_Label = factor(Legend_Label, levels = Legend_Label))

  ggplot(pie_df, aes(ymax = ymax, ymin = ymin, xmax = 4, xmin = 1.6, fill = Legend_Label)) +
    geom_rect(color = "#1C2833", linewidth = 0.8) +
    geom_text(
      aes(x = 2.8, y = ymid, label = Articles),
      color = "#1C2833", fontface = "bold", size = 4
    ) +
    coord_polar(theta = "y", clip = "on") +
    xlim(c(0.5, 4.4)) +
    scale_fill_manual(values = slice_cols, name = "Authors per Article") +
    labs(
      title = "Number of Authors per Article",
      subtitle = "Distribution of co-author team sizes across articles"
    ) +
    theme_void(base_size = 13) +
    theme(
      plot.background = element_rect(fill = "#FFFFFF", color = NA),
      panel.background = element_rect(fill = "#FFFFFF", color = NA),
      legend.background = element_rect(fill = "#FFFFFF", color = NA),
      plot.title = element_text(face = "bold", color = "#1B4F72", hjust = 0.5),
      plot.subtitle = element_text(color = "#566573", size = 10, hjust = 0.5),
      legend.position = "right",
      legend.title = element_text(face = "bold", size = 10.5),
      legend.text = element_text(size = 9.5),
      plot.margin = margin(14, 18, 14, 14)
    )
}

build_plot_pyramid_bubble <- function(pyr_df) {
  max_c <- max(pyr_df$Count, 1)

  df_b <- pyr_df %>%
    mutate(
      Tier_Factor = factor(Tier, levels = rev(pyramid_levels_top_to_bottom)),
      Info_Group = ifelse(
        Tier == "Systematic reviews and meta-analyses",
        "Filtered information",
        "Unfiltered information"
      ),
      x_label = Count + ifelse(Count > 0, 0.32 + 0.08 * Count, 0.25),
      Bubble_Label = ifelse(
        Count > 0,
        paste0("n = ", Count, " (", Share, "%) | ", Citations, " cites"),
        "n = 0 (0%)"
      )
    )

  x_right_limit <- max(df_b$x_label) + max(1.8, max_c * 0.45)

  ggplot(df_b, aes(x = Count, y = Tier_Factor)) +
    geom_segment(
      aes(x = 0, xend = Count, y = Tier_Factor, yend = Tier_Factor),
      color = "#BDC3C7", linewidth = 1.2
    ) +
    geom_point(
      aes(size = pmax(Count, 0.35), fill = Info_Group),
      shape = 21, color = "#1B2631", stroke = 1.1, alpha = 0.92
    ) +
    geom_text(
      aes(x = x_label, label = Bubble_Label),
      hjust = 0, fontface = "bold", size = 3.7, color = "#1C2833"
    ) +
    scale_size_continuous(
      name = "Articles (Bubble Size)",
      range = c(4, 17),
      limits = c(0.35, max_c),
      breaks = unique(pmax(1, round(seq(1, max_c, length.out = min(4, max_c)))))
    ) +
    scale_fill_manual(
      name = "Information Stream",
      values = c(
        "Filtered information" = "#1B4F72",
        "Unfiltered information" = "#2E86C1"
      )
    ) +
    coord_cartesian(xlim = c(0, x_right_limit), clip = "on") +
    labs(
      title = "Evidence Pyramid Contribution by Article Category",
      subtitle = "Top to bottom: highest quality of evidence to broadest information volume (labels outside bubbles)",
      x = "Contributing Articles (n)",
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", color = "#1B4F72"),
      plot.title.position = "plot",
      plot.subtitle = element_text(color = "#566573", size = 10.5),
      legend.position = "bottom",
      legend.box = "vertical",
      legend.spacing.y = unit(0.15, "cm"),
      legend.margin = margin(4, 4, 4, 4),
      panel.grid.minor = element_blank(),
      plot.margin = margin(16, 28, 14, 18)
    ) +
    guides(fill = guide_legend(override.aes = list(size = 5)))
}

build_plot_top_words <- function(wf_top) {
  ggplot(wf_top, aes(x = reorder(word, freq), y = freq)) +
    geom_col(fill = "#1B4F72", width = 0.7) +
    geom_text(
      aes(label = freq),
      hjust = -0.2, fontface = "bold", size = 4
    ) +
    coord_flip(ylim = c(0, max(wf_top$freq, 1) * 1.28), clip = "on") +
    labs(
      title = "Top Title Keywords (Exact Frequency)",
      x = NULL,
      y = "Occurrences in Article Titles"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", color = "#1B4F72"),
      plot.title.position = "plot",
      panel.grid.minor = element_blank(),
      plot.margin = margin(16, 28, 16, 18)
    )
}

# 6. Insights & Executive PDF Report Generator --------------------------------
build_major_insights <- function(author_name, report_date, s, ls, pyr, wf, top_journal) {
  top_tier <- pyr %>% arrange(desc(Count), desc(Citations)) %>% slice(1)
  top_kw <- if (nrow(wf) > 0) paste(head(wf$word, 6), collapse = ", ") else "None"

  c(
    paste0(
      "Portfolio Scale & Impact: Across ", s$n_pubs, " articles published from ",
      s$first_yr, " to ", s$last_yr, " across ", s$unique_journals,
      " unique journals, ", author_name, " accumulated ", s$tot_cites,
      " total citations (mean = ", s$mean_cites, ", median = ", s$med_cites,
      ", IQR = ", s$iqr_cites, ")."
    ),
    paste0(
      "Citation Indices: The portfolio achieved an h-index of ", s$h_idx,
      ", g-index of ", s$g_idx, ", e-index of ", s$e_idx,
      ", i10-index of ", s$i10_idx, ", and career-adjusted m-index of ", s$m_idx, "."
    ),
    paste0(
      "Authorship & Leadership: Single-author papers account for ", ls$n_single,
      " (", ls$pct_single, "%); first-author papers (including single-author) account for ",
      ls$n_first, " (", ls$pct_first, "%), second-author for ",
      ls$n_second, " (", ls$pct_second, "%), last/senior-author for ",
      ls$n_last, " (", ls$pct_last, "%), and middle-order (others) for ",
      ls$n_middle, " (", ls$pct_middle, "%). Corresponding authorship is ",
      ls$n_corr, " (", ls$pct_corr, "%), primary lead is ",
      ls$n_lead, " (", ls$pct_lead, "%), mean team size is ",
      ifelse(is.na(ls$mean_team), "N/A", ls$mean_team),
      ", and ", ls$n_gt10, " (", ls$pct_gt10, "%) study/studies have more than 10 authors."
    ),
    paste0(
      "Evidence Pyramid Contribution: Highest activity is in '", top_tier$Tier,
      "' (", top_tier$Count, " articles, ", top_tier$Share, "%), with ",
      pyr$Count[pyr$Tier == "Systematic reviews and meta-analyses"],
      " systematic review/meta-analysis article(s) at the top filtered tier."
    ),
    paste0(
      "Venues & Title Themes: Most frequent journal is '", top_journal,
      "'; leading title keywords include: ", top_kw, " (Report generated on ", as.character(report_date), ")."
    )
  )
}

generate_author_pdf_report <- function(file, author_name, report_date, notes_txt, s, ls, pyr, wf, df_sub, top_journal) {
  insights <- build_major_insights(author_name, report_date, s, ls, pyr, wf, top_journal)
  author_clean <- if (nzchar(trimws(author_name))) trimws(author_name) else "Author"
  date_str <- format(as.Date(report_date), "%d %B %Y")
  notes_clean <- trimws(as.character(notes_txt))
  footer_text <- "Report generated from AuthorSight version 1.0.0 (A Shiny application having MIT license) from user uploaded data."

  can_tex <- tryCatch(
    isTRUE(rmarkdown::pandoc_available()) &&
      (nzchar(Sys.which("pdflatex")) || (requireNamespace("tinytex", quietly = TRUE) && isTRUE(tinytex::is_tinytex()))),
    error = function(e) FALSE
  )

  if (isTRUE(can_tex)) {
    tmp_dir <- tempfile("authorsight_pdf_")
    dir.create(tmp_dir, recursive = TRUE)
    rmd_path <- file.path(tmp_dir, "report.Rmd")
    p1_path <- file.path(tmp_dir, "p1.png")
    p2_path <- file.path(tmp_dir, "p2.png")

    save_gg_png(build_plot_h_core(s), p1_path, width_px = 2400, height_px = 1350, res_dpi = 280)
    save_gg_png(build_plot_pyramid_bubble(pyr), p2_path, width_px = 2400, height_px = 1450, res_dpi = 280)

    esc_tex <- function(x) {
      x <- gsub("\\\\", "\\\\textbackslash{}", x)
      gsub("([#$%&_{}~^])", "\\\\\\1", x, perl = TRUE)
    }

    rmd_lines <- c(
      "---",
      "output:",
      "  pdf_document:",
      "    latex_engine: pdflatex",
      "geometry: margin=0.7in",
      "fontsize: 10.5pt",
      "header-includes:",
      "  - \\usepackage[T1]{fontenc}",
      "  - \\usepackage{tgtermes}",
      "  - \\usepackage{xcolor}",
      "  - \\usepackage{booktabs}",
      "  - \\usepackage{fancyhdr}",
      "  - \\pagestyle{fancy}",
      "  - \\fancyhf{}",
      "  - \\rhead{\\small\\textcolor[HTML]{566573}{AuthorSight v1.0.0}}",
      paste0("  - \\lhead{\\small\\textcolor[HTML]{566573}{", esc_tex(author_clean), "}}"),
      paste0("  - \\cfoot{\\footnotesize\\textcolor[HTML]{566573}{", esc_tex(footer_text), "  |  Page \\thepage}}"),
      "  - \\renewcommand{\\headrulewidth}{0.4pt}",
      "  - \\renewcommand{\\footrulewidth}{0.4pt}",
      "---",
      "",
      "\\begin{center}",
      "{\\Large\\bfseries\\color[HTML]{1B4F72} AuthorSight: Author Bibliometric \\& Leadership Report}\\\\[4pt]",
      paste0("{\\large\\bfseries\\color[HTML]{1C2833} ", esc_tex(author_clean), "}\\\\[2pt]"),
      paste0("{\\small\\color[HTML]{566573} Generated on ", esc_tex(date_str), " \\quad | \\quad Publication Span: ", s$first_yr, "--", s$last_yr, " (N = ", s$n_pubs, " articles)}"),
      "\\end{center}",
      "",
      "\\hrule",
      "\\vspace{8pt}",
      "",
      "### Major Insights",
      "",
      paste0("- ", vapply(insights, esc_tex, character(1))),
      "",
      if (nzchar(notes_clean)) c("### Context & Notes", "", esc_tex(notes_clean), "") else NULL,
      "### Key Bibliometric Indices & Leadership Snapshot",
      "",
      "| Bibliometric Index | Value | Authorship & Portfolio Metric | Value |",
      "| :--- | :---: | :--- | :---: |",
      paste0("| Total Publications ($N$) | **", s$n_pubs, "** | Total Citations | **", s$tot_cites, "** |"),
      paste0("| $h$-index | **", s$h_idx, "** | Single Author | **", ls$n_single, " (", ls$pct_single, "%)** |"),
      paste0("| $g$-index | **", s$g_idx, "** | First Author (incl. single) | **", ls$n_first, " (", ls$pct_first, "%)** |"),
      paste0("| $e$-index | **", s$e_idx, "** | Second / Last Author | **", ls$n_second, " (", ls$pct_second, "%) / ", ls$n_last, " (", ls$pct_last, "%)** |"),
      paste0("| $i10$-index | **", s$i10_idx, "** | Corresponding Author | **", ls$n_corr, " (", ls$pct_corr, "%)** |"),
      paste0("| $m$-index | **", s$m_idx, "** | Studies > 10 Authors | **", ls$n_gt10, " (", ls$pct_gt10, "%)** |"),
      "",
      "\\newpage",
      "### Visual Highlights",
      "",
      paste0("![Citation Rank Distribution and h-Core Curve](", p1_path, "){width=88%, height=42%}"),
      "",
      "\\vspace{6pt}",
      "",
      paste0("![Evidence Pyramid Contribution Bubble Chart](", p2_path, "){width=88%, height=44%}")
    )

    writeLines(rmd_lines, rmd_path)
    rendered <- rmarkdown::render(rmd_path, output_format = "pdf_document", quiet = TRUE, envir = new.env(parent = globalenv()))
    file.copy(rendered, file, overwrite = TRUE)
  } else {
    grDevices::pdf(file, width = 8.27, height = 11.69, onefile = TRUE)

    par(mar = c(0.6, 0.7, 0.6, 0.7), family = "Helvetica")
    plot.new()
    usr <- par("usr")
    rect(usr[1], usr[4] - 0.11, usr[2], usr[4], col = "#1B4F72", border = NA)
    text(usr[1] + 0.03, usr[4] - 0.042, "AuthorSight: Bibliometric & Leadership Report",
         adj = c(0, 0.5), col = "white", cex = 1.45, font = 2)
    text(usr[1] + 0.03, usr[4] - 0.082,
         paste0("Author: ", author_clean, "   |   Date: ", date_str, "   |   Span: ", s$first_yr, "-", s$last_yr),
         adj = c(0, 0.5), col = "#D6EAF8", cex = 0.92)

    y_box_top <- usr[4] - 0.14
    y_box_bot <- y_box_top - 0.095
    kpi_labels <- c("Articles", "Citations", "h-index", "g-index", "e-index", "i10 / m")
    kpi_vals <- c(
      as.character(s$n_pubs),
      as.character(s$tot_cites),
      as.character(s$h_idx),
      as.character(s$g_idx),
      sprintf("%.2f", s$e_idx),
      paste0(s$i10_idx, " / ", sprintf("%.2f", s$m_idx))
    )
    cols_seq <- seq(usr[1] + 0.02, usr[2] - 0.02, length.out = 7)
    for (k in seq_along(kpi_labels)) {
      rect(cols_seq[k] + 0.006, y_box_bot, cols_seq[k + 1] - 0.006, y_box_top,
           col = "#F4F8FB", border = "#BDC3C7", lwd = 1)
      text((cols_seq[k] + cols_seq[k + 1]) / 2, y_box_top - 0.026,
           kpi_labels[k], cex = 0.82, col = "#566573", font = 2)
      text((cols_seq[k] + cols_seq[k + 1]) / 2, y_box_bot + 0.03,
           kpi_vals[k], cex = 1.15, col = "#1B4F72", font = 2)
    }

    y_cur <- y_box_bot - 0.045
    text(usr[1] + 0.02, y_cur, "Major Insights", adj = c(0, 1), cex = 1.18, col = "#1B4F72", font = 2)
    lines(c(usr[1] + 0.02, usr[2] - 0.02), c(y_cur - 0.022, y_cur - 0.022), col = "#2E86C1", lwd = 1.5)
    y_cur <- y_cur - 0.038

    for (ins in insights) {
      wrapped <- strwrap(paste0("•  ", ins), width = 92)
      for (ln in wrapped) {
        if (y_cur < usr[3] + 0.08) break
        text(usr[1] + 0.03, y_cur, ln, adj = c(0, 1), cex = 0.9, col = "#1C2833")
        y_cur <- y_cur - 0.024
      }
      y_cur <- y_cur - 0.01
    }

    if (nzchar(notes_clean) && y_cur > usr[3] + 0.10) {
      y_cur <- y_cur - 0.01
      text(usr[1] + 0.02, y_cur, "Notes", adj = c(0, 1), cex = 1.05, col = "#1B4F72", font = 2)
      y_cur <- y_cur - 0.024
      for (ln in strwrap(notes_clean, width = 92)) {
        text(usr[1] + 0.03, y_cur, ln, adj = c(0, 1), cex = 0.88, col = "#34495E", font = 3)
        y_cur <- y_cur - 0.022
      }
    }

    lines(c(usr[1] + 0.02, usr[2] - 0.02), c(usr[3] + 0.045, usr[3] + 0.045), col = "#D5DBDB", lwd = 1)
    text(usr[1] + 0.02, usr[3] + 0.022,
         paste0(footer_text, "  |  Page 1"),
         adj = c(0, 0.5), cex = 0.72, col = "#566573")

    p1_tmp <- tempfile(fileext = ".png")
    p2_tmp <- tempfile(fileext = ".png")
    save_gg_png(build_plot_h_core(s), p1_tmp, width_px = 2400, height_px = 1350, res_dpi = 250)
    save_gg_png(build_plot_pyramid_bubble(pyr), p2_tmp, width_px = 2400, height_px = 1450, res_dpi = 250)

    par(mfrow = c(2, 1), mar = c(0.4, 0.5, 0.4, 0.5), oma = c(1.6, 0.2, 0.4, 0.2), family = "Helvetica")
    img1 <- png::readPNG(p1_tmp)
    plot.new()
    rasterImage(img1, 0, 0, 1, 1)

    img2 <- png::readPNG(p2_tmp)
    plot.new()
    rasterImage(img2, 0, 0, 1, 1)

    mtext(paste0(footer_text, "  |  Page 2"), side = 1, outer = TRUE, line = 0.4, cex = 0.72, col = "#566573")

    grDevices::dev.off()
  }
}

# 7. User Interface ------------------------------------------------------------
ui <- page_sidebar(
  title = tags$span(
    tags$strong("AuthorSight"),
    tags$small(" | Author Bibliometrics, Leadership, Evidence Pyramid & Title Explorer", style = "opacity: 0.85; font-weight: 400;")
  ),
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#1B4F72",
    secondary = "#2E86C1",
    base_font = font_google("Inter")
  ),
  withMathJax(),
  sidebar = sidebar(
    width = 320,
    h5("1. Data Input & Templates", class = "fw-bold text-primary mb-2"),
    fileInput(
      "file_upload",
      "Upload Publication Table (.xlsx or .csv)",
      accept = c(".xlsx", ".xls", ".csv")
    ),
    div(
      class = "d-grid gap-2 mb-3",
      downloadButton("dl_example_xlsx", "Download Example Excel (.xlsx)", class = "btn-outline-primary btn-sm"),
      actionButton("reset_example", "Load / Reset Built-in Example", class = "btn-light btn-sm border")
    ),
    hr(),
    h5("2. Analysis Parameters", class = "fw-bold text-primary mb-2"),
    numericInput(
      "ref_year",
      "Reference Year (for m-index):",
      value = as.integer(format(Sys.Date(), "%Y")),
      min = 1950,
      max = 2100
    ),
    sliderInput(
      "year_filter",
      "Filter Publication Year Range:",
      min = 2000, max = 2026, value = c(2000, 2026), sep = ""
    ),
    div(
      class = "d-grid mt-2",
      actionButton(
        "run_analyze",
        "Analyze",
        icon = icon("play"),
        style = "background-color: #1E8449; border-color: #1E8449; color: #FFFFFF; font-weight: 600;"
      )
    ),
    hr(),
    h5("3. Export Workbook", class = "fw-bold text-primary mb-2"),
    div(
      class = "d-grid",
      downloadButton("dl_report_xlsx", "Download Full Report (.xlsx)", class = "btn-primary btn-sm")
    ),
    uiOutput("data_status_badge")
  ),

  navset_card_tab(
    id = "main_tabs",

    # TAB 1: METRICS -----------------------------------------------------------
    nav_panel(
      title = "Bibliometric Indices",
      icon = icon("chart-line"),
      br(),
      uiOutput("metrics_kpis"),
      br(),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            strong("h-index, g-index & e-index Core Curve"),
            downloadButton("dl_png_hcore", "Download PNG", class = "btn-outline-primary btn-sm")
          ),
          plotOutput("plot_h_core", height = "420px")
        ),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            strong("Annual Publications & Citations"),
            downloadButton("dl_png_annual", "Download PNG", class = "btn-outline-primary btn-sm")
          ),
          plotOutput("plot_annual_trends", height = "420px")
        )
      ),
      br(),
      layout_columns(
        col_widths = c(5, 7),
        card(
          card_header(strong("Portfolio Summary Metrics")),
          tableOutput("tbl_metrics_summary")
        ),
        card(
          card_header(strong("Journal Distribution & Citation Impact")),
          DTOutput("tbl_journals")
        )
      )
    ),

    # TAB 2: LEADERSHIP --------------------------------------------------------
    nav_panel(
      title = "Authorship Leadership",
      icon = icon("user-tie"),
      br(),
      uiOutput("leadership_kpis"),
      br(),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            strong("Authorship Position (First, Second, Last, Middle Order)"),
            downloadButton("dl_png_pos", "Download PNG", class = "btn-outline-primary btn-sm")
          ),
          plotOutput("plot_leadership_pos", height = "360px")
        ),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            strong("Number of Authors per Article"),
            downloadButton("dl_png_team_pie", "Download PNG", class = "btn-outline-primary btn-sm")
          ),
          plotOutput("plot_authors_per_article", height = "360px")
        )
      ),
      br(),
      layout_columns(
        col_widths = c(7, 5),
        card(
          card_header(strong("Role-Stratified Performance Breakdown")),
          tableOutput("tbl_leadership_roles")
        ),
        card(
          card_header(strong("Position Role x Corresponding Cross-Tabulation")),
          tableOutput("tbl_leadership_crosstab")
        )
      )
    ),

    # TAB 3: EVIDENCE PYRAMID --------------------------------------------------
    nav_panel(
      title = "Evidence Pyramid",
      icon = icon("circle-dot"),
      br(),
      layout_columns(
        col_widths = c(7, 5),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            strong("Evidence Pyramid Bubble Chart"),
            downloadButton("dl_png_pyramid", "Download PNG", class = "btn-outline-primary btn-sm")
          ),
          plotOutput("plot_pyramid_bubble", height = "520px")
        ),
        card(
          card_header(strong("Contribution by Pyramid Category")),
          tableOutput("tbl_pyramid_summary")
        )
      )
    ),

    # TAB 4: TITLE WORD CLOUD ------------------------------------------------
    nav_panel(
      title = "Title Word Cloud",
      icon = icon("cloud"),
      br(),
      layout_columns(
        col_widths = c(3, 9),
        card(
          card_header(strong("Word Cloud Controls")),
          sliderInput("wc_min_freq", "Minimum Word Frequency:", min = 1, max = 10, value = 1, step = 1),
          sliderInput("wc_max_words", "Maximum Words Displayed:", min = 10, max = 150, value = 60, step = 5),
          selectInput(
            "wc_shape", "Cloud Shape:",
            choices = c("Circle" = "circle", "Cardioid" = "cardioid", "Diamond" = "diamond", "Star" = "star"),
            selected = "circle"
          ),
          checkboxInput("wc_remove_academic", "Remove generic fillers ('study', 'analysis', 'review', 'using', 'based')", value = FALSE),
          textInput("wc_custom_stop", "Custom Stopwords (comma-separated):", placeholder = "e.g., effect, assessment"),
          hr(),
          div(
            class = "d-grid",
            downloadButton("dl_wordcloud_img", "Download Word Cloud PNG", class = "btn-outline-primary btn-sm")
          )
        ),
        card(
          card_header(strong("Interactive Title Keyword Cloud")),
          wordcloud2Output("title_wordcloud", height = "420px")
        )
      ),
      br(),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            strong("Top 15 Title Keywords"),
            downloadButton("dl_png_words", "Download PNG", class = "btn-outline-primary btn-sm")
          ),
          plotOutput("plot_top_words", height = "330px")
        ),
        card(
          card_header(strong("Complete Title Term Frequency Table")),
          DTOutput("tbl_word_freq")
        )
      )
    ),

    # TAB 5: PDF REPORT ------------------------------------------------------
    nav_panel(
      title = "PDF Report",
      icon = icon("file-pdf"),
      br(),
      layout_columns(
        col_widths = c(4, 8),
        card(
          card_header(strong("Report Metadata & Export")),
          textInput(
            "report_author_name",
            "Author Name:",
            value = "Dr. Himel Mondal",
            placeholder = "Enter researcher full name"
          ),
          div(
            class = "mb-3",
            tags$label("Report Date (Automatic):", class = "form-label fw-bold"),
            tags$input(
              type = "text",
              class = "form-control bg-light",
              value = as.character(Sys.Date()),
              readonly = "readonly"
            )
          ),
          textAreaInput(
            "report_notes",
            "Optional Context / Notes:",
            rows = 3,
            placeholder = "e.g., Evaluation window or institutional appraisal summary"
          ),
          div(
            class = "d-grid",
            downloadButton("dl_pdf_report", "Export Major Insights PDF", class = "btn-danger")
          )
        ),
        card(
          card_header(strong("Major Insights Preview")),
          uiOutput("insights_preview_ui")
        )
      )
    ),

    # TAB 6: THEORY & FORMULAS -----------------------------------------------
    nav_panel(
      title = "Theory & Formulas",
      icon = icon("square-root-variable"),
      br(),
      card(
        card_header(class = "bg-light", strong("1. Bibliometric Indices: Mathematical Formulations & Rationale")),
        card_body(
          tags$p(tags$strong("Let \\(c_1 \\ge c_2 \\ge \\dots \\ge c_N\\) denote article citation counts sorted in descending order across \\(N\\) publications.")),
          tags$ul(
            tags$li(
              tags$strong("h-index: "),
              "$$h = \\max\\{\\, r \\in \\{1, \\dots, N\\} : c_r \\ge r \\,\\}$$",
              "Rationale: Balances output volume and citation consistency so neither a single viral article nor many uncited papers inflates the score."
            ),
            tags$li(
              tags$strong("g-index: "),
              "$$g = \\max\\left\\{\\, k \\in \\{1, \\dots, N\\} : \\sum_{j=1}^{k} c_j \\ge k^2 \\,\\right\\}$$",
              "Rationale: Allows high-citation papers to support lower-ranked ones in the cumulative sum, overcoming the h-index ceiling on top-cited work."
            ),
            tags$li(
              tags$strong("e-index: "),
              "$$e = \\sqrt{\\sum_{j=1}^{h} c_j - h^2}$$",
              "Rationale: Captures excess citations accumulated inside the h-core beyond \\(h^2\\), separating authors who share the same h-index."
            ),
            tags$li(
              tags$strong("i10-index: "),
              "$$i_{10} = \\sum_{i=1}^{N} \\mathbb{I}(c_i \\ge 10)$$",
              "Rationale: Provides a straightforward count of articles reaching at least 10 citations."
            ),
            tags$li(
              tags$strong("m-index: "),
              "$$m = \\frac{h}{Y_{\\text{ref}} - Y_{\\text{first}} + 1}$$",
              "Rationale: Adjusts the cumulative h-index by active academic career span from first publication year \\(Y_{\\text{first}}\\) to reference year \\(Y_{\\text{ref}}\\)."
            ),
            tags$li(
              tags$strong("Mean, Median & IQR of Citations: "),
              "$$\\bar{c} = \\frac{1}{N}\\sum_{i=1}^{N} c_i, \\quad \\text{IQR} = Q_3 - Q_1$$",
              "Rationale: Pairs average impact with non-parametric median and interquartile spread to handle skewed citation distributions."
            )
          )
        )
      ),
      br(),
      card(
        card_header(class = "bg-light", strong("2. Authorship Leadership, Evidence Pyramid Bubbles & Title Word Cloud")),
        card_body(
          tags$ul(
            tags$li(
              tags$strong("First, Second, Last & Middle Order (Others) Shares (%): "),
              "$$\\text{First Share (\\%)} = \\frac{100}{N}\\sum_{i=1}^{N} \\mathbb{I}(p_i = 1), \\quad \\text{Second Share (\\%)} = \\frac{100}{N}\\sum_{i=1}^{N} \\mathbb{I}(A_i > 1 \\text{ and } p_i = 2)$$",
              "Rationale: Classifies authorship roles across First (including single author), Second, Last/Senior (A_i > 1 and p_i = A_i), and Middle Order (remaining multi-author positions)."
            ),
            tags$li(
              tags$strong("Corresponding Author Share (%): "),
              "$$\\text{Corresponding Share (\\%)} = \\frac{100}{N}\\sum_{i=1}^{N} \\mathbb{I}(\\text{Corr}_i = \\text{Yes})$$",
              "Rationale: Captures editorial accountability, submission ownership, and post-publication correspondence."
            ),
            tags$li(
              tags$strong("Primary Lead Share (%), Mean Team Size & Studies > 10 Authors: "),
              "$$\\text{Primary Lead Share (\\%)} = \\frac{100}{N}\\sum_{i=1}^{N} \\mathbb{I}\\Big((p_i = 1) \\lor (A_i > 1 \\text{ and } p_i = A_i) \\lor (\\text{Corr}_i = \\text{Yes})\\Big), \\quad \\text{Count}_{>10} = \\sum_{i=1}^{N} \\mathbb{I}(A_i > 10)$$",
              "Rationale: Tracks primary leadership ownership, average co-author team size, and large-team studies exceeding 10 authors."
            ),
            tags$li(
              tags$strong("Evidence Pyramid Bubble Size & Share (%) by Tier t: "),
              "$$\\text{Tier Share}_t (\\%) = \\frac{n_t}{N} \\times 100, \\quad \\text{Tier Citations}_t = \\sum_{i \\in t} c_i$$",
              "Rationale: Maps article count \\(n_t\\) via bubble size across evidence pyramid tiers from systematic reviews and meta-analyses down to background and expert opinion."
            ),
            tags$li(
              tags$strong("Title Term Frequency TF(w): "),
              "$$\\text{TF}(w) = \\sum_{i=1}^{N} \\text{count}(w \\in \\text{clean}(\\text{Title}_i))$$",
              "Rationale: Quantifies recurring conceptual terms in article titles after lowercasing, punctuation/number stripping, and stopword removal."
            )
          )
        )
      )
    ),

    # TAB 7: DATASET INSPECTOR -----------------------------------------------
    nav_panel(
      title = "Dataset Inspector",
      icon = icon("table"),
      br(),
      card(
        card_header(strong("Active Publication Dataset (Filtered)")),
        DTOutput("tbl_raw_data")
      )
    ),

    # TAB 8: CREDITS & CITATIONS ---------------------------------------------
    nav_panel(
      title = "Credits",
      icon = icon("award"),
      br(),
      card(
        card_header(class = "bg-light", strong("Attribution, Software Credits, Original Index Citations & License")),
        card_body(
          p(
            "Prepared by Dr. Himel Mondal, MBBS, MD, PGDHE, PDGET, Associate Professor, Physiology, AIIMS Deoghar, India. Email: himel.physiology@aiimsdeoghar.edu.in",
            class = "fw-bold text-primary mb-2"
          ),
          p(tags$strong("Licence: "), "MIT License"),
          hr(),
          h5("Software & R Ecosystem Credits", class = "fw-bold"),
          p("Built with R and RStudio using open-source R packages: shiny, bslib, dplyr, tidyr, ggplot2, DT, readxl, openxlsx, wordcloud2, wordcloud, RColorBrewer, tm, rmarkdown, knitr, and png."),
          hr(),
          h5("Original Bibliometric Index Papers", class = "fw-bold"),
          tags$ul(
            tags$li("Hirsch, J. E. (2005). An index to quantify an individual's scientific research output. Proceedings of the National Academy of Sciences of the United States of America, 102(46), 16569-16572. https://doi.org/10.1073/pnas.0507655102"),
            tags$li("Egghe, L. (2006). Theory and practise of the g-index. Scientometrics, 69(1), 131-152. https://doi.org/10.1007/s11192-006-0144-7"),
            tags$li("Zhang, C. T. (2009). The e-index, complementing the h-index for excess citations. PLoS ONE, 4(5), e5429. https://doi.org/10.1371/journal.pone.0005429")
          )
        )
      )
    )
  )
)

# 8. Server Logic --------------------------------------------------------------
server <- function(input, output, session) {
  raw_data <- reactiveVal(get_example_data())
  data_source_label <- reactiveVal("Built-in Example Dataset (1 article)")

  observeEvent(input$reset_example, {
    raw_data(get_example_data())
    data_source_label("Built-in Example Dataset (1 article)")
  })

  observeEvent(input$file_upload, {
    req(input$file_upload)
    ext <- tolower(tools::file_ext(input$file_upload$name))
    tryCatch({
      df_in <- if (ext == "csv") {
        read.csv(input$file_upload$datapath, check.names = FALSE, stringsAsFactors = FALSE)
      } else if (ext %in% c("xlsx", "xls")) {
        as.data.frame(readxl::read_excel(input$file_upload$datapath))
      } else {
        stop("Unsupported file format. Please upload .xlsx, .xls, or .csv.")
      }
      cleaned <- clean_column_names(df_in)
      raw_data(cleaned)
      data_source_label(paste0("Uploaded: ", input$file_upload$name, " (", nrow(cleaned), " rows)"))
      showNotification("File loaded successfully! Click 'Analyze' to refresh results.", type = "message")
    }, error = function(e) {
      showNotification(paste("Upload error:", e$message), type = "error", duration = 8)
    })
  })

  observe({
    df <- raw_data()
    yrs <- df$Year[!is.na(df$Year)]
    if (length(yrs) > 0) {
      min_y <- min(yrs)
      max_y <- max(yrs)
      if (min_y == max_y) {
        updateSliderInput(session, "year_filter", min = min_y - 1, max = max_y + 1, value = c(min_y, max_y))
      } else {
        updateSliderInput(session, "year_filter", min = min_y, max = max_y, value = c(min_y, max_y))
      }
    }
  })

  analyzed_data <- eventReactive(input$run_analyze, {
    df <- raw_data()
    req(nrow(df) > 0)
    yr_rng <- input$year_filter
    df %>%
      filter(is.na(Year) | (Year >= yr_rng[1] & Year <= yr_rng[2])) %>%
      mutate(
        `Article category` = normalize_pyramid_category(`Article category`),
        `Position of author` = as.integer(parse_numeric_position(`Position of author`, `Total authors`)),
        Role_Category = classify_position_role(`Position of author`, `Total authors`),
        Corresponding_Clean = classify_corresponding(`Corresponding?`)
      )
  }, ignoreNULL = FALSE)

  active_ref_year <- eventReactive(input$run_analyze, {
    input$ref_year
  }, ignoreNULL = FALSE)

  output$data_status_badge <- renderUI({
    df <- analyzed_data()
    div(
      class = "mt-3 p-2 bg-light border rounded small",
      tags$strong("Active Source: "), data_source_label(), tags$br(),
      tags$strong("Analyzed Rows: "), nrow(df)
    )
  })

  output$dl_example_xlsx <- downloadHandler(
    filename = function() { "AuthorSight_single_example.xlsx" },
    content = function(file) {
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Publications")
      openxlsx::addWorksheet(wb, "Allowed_Categories", visible = FALSE)

      openxlsx::writeData(wb, "Publications", get_example_data())
      openxlsx::writeData(wb, "Allowed_Categories", pyramid_levels_top_to_bottom, colNames = FALSE)

      openxlsx::dataValidation(
        wb,
        sheet = "Publications",
        cols = 4,
        rows = 2:500,
        type = "list",
        value = "=Allowed_Categories!$A$1:$A$6",
        allowBlank = FALSE,
        showInputMsg = TRUE,
        showErrorMsg = TRUE
      )

      openxlsx::setColWidths(wb, "Publications", cols = 1:8, widths = c(10, 68, 40, 36, 15, 20, 16, 16))
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )

  bib_stats <- reactive({
    df <- analyzed_data()
    req(nrow(df) > 0)
    calc_bibliometrics(df, ref_year = active_ref_year())
  })

  # TAB 1 OUTPUTS: METRICS -----------------------------------------------------
  output$metrics_kpis <- renderUI({
    s <- bib_stats()
    layout_columns(
      col_widths = c(2, 2, 2, 2, 2, 2),
      value_box(title = "h-index", value = s$h_idx, theme = "primary", p(paste0("Core >= ", s$h_idx, " cites"), class = "small mb-0")),
      value_box(title = "g-index", value = s$g_idx, theme = "secondary", p(paste0("Top ", s$g_idx, " >= ", s$g_idx^2), class = "small mb-0")),
      value_box(title = "e-index", value = s$e_idx, theme = "info", p("h-core excess sqrt", class = "small mb-0")),
      value_box(title = "i10-index", value = s$i10_idx, theme = "success", p("Papers >= 10 cites", class = "small mb-0")),
      value_box(title = "m-index", value = s$m_idx, theme = "warning", p(paste0("Span: ", s$career_age, " yrs"), class = "small mb-0")),
      value_box(title = "Total Citations", value = s$tot_cites, theme = "dark", p(paste0("Across ", s$n_pubs, " papers"), class = "small mb-0"))
    )
  })

  output$plot_h_core <- renderPlot({
    tryCatch(build_plot_h_core(bib_stats()), error = function(e) NULL)
  })

  output$dl_png_hcore <- downloadHandler(
    filename = function() { paste0("AuthorSight_h_core_", Sys.Date(), ".png") },
    content = function(file) {
      save_gg_png(build_plot_h_core(bib_stats()), file)
    }
  )

  output$plot_annual_trends <- renderPlot({
    tryCatch(build_plot_annual(analyzed_data()), error = function(e) NULL)
  })

  output$dl_png_annual <- downloadHandler(
    filename = function() { paste0("AuthorSight_annual_trends_", Sys.Date(), ".png") },
    content = function(file) {
      save_gg_png(build_plot_annual(analyzed_data()), file)
    }
  )

  output$tbl_metrics_summary <- renderTable({
    s <- bib_stats()
    data.frame(
      Parameter = c(
        "Total Publications (N)",
        "Active Publication Years",
        "Unique Journals",
        "Total Citations",
        "Mean Citations per Paper",
        "Median Citations (IQR)",
        "Highest Cited Paper (Share)",
        "Uncited Papers (0 Citations)",
        "h-index",
        "g-index",
        "e-index",
        "i10-index",
        "m-index"
      ),
      Value = c(
        as.character(s$n_pubs),
        paste0(s$first_yr, " - ", s$last_yr, " (", s$active_span, " yrs)"),
        as.character(s$unique_journals),
        as.character(s$tot_cites),
        sprintf("%.2f", s$mean_cites),
        sprintf("%.1f (IQR: %.1f; Q1=%.1f, Q3=%.1f)", s$med_cites, s$iqr_cites, s$q25, s$q75),
        sprintf("%d (%.1f%% of total)", s$max_cites, s$top1_share),
        sprintf("%d (%.1f%%)", s$zero_cites, s$zero_pct),
        as.character(s$h_idx),
        as.character(s$g_idx),
        sprintf("%.2f", s$e_idx),
        as.character(s$i10_idx),
        sprintf("%.2f", s$m_idx)
      ),
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE, width = "100%")

  top_journal_name <- reactive({
    j_df <- analyzed_data() %>%
      count(Journal, sort = TRUE)
    if (nrow(j_df) > 0) j_df$Journal[1] else "N/A"
  })

  output$tbl_journals <- renderDT({
    j_df <- analyzed_data() %>%
      group_by(Journal) %>%
      summarise(
        Articles = n(),
        `Total Citations` = sum(`Total citation`, na.rm = TRUE),
        `Mean Citations` = round(mean(`Total citation`, na.rm = TRUE), 1),
        .groups = "drop"
      ) %>%
      arrange(desc(Articles), desc(`Total Citations`))
    datatable(j_df, options = list(pageLength = 7, dom = "tp"), rownames = FALSE)
  })

  # TAB 2 OUTPUTS: LEADERSHIP --------------------------------------------------
  leadership_stats <- reactive({
    df <- analyzed_data()
    req(nrow(df) > 0)
    n_tot <- nrow(df)

    n_single <- sum(!is.na(df$`Total authors`) & df$`Total authors` == 1)
    n_first  <- sum(df$Role_Category == "First Author")
    n_second <- sum(df$Role_Category == "Second Author")
    n_last   <- sum(df$Role_Category == "Last / Senior Author")
    n_middle <- sum(df$Role_Category == "Middle Order (Others)")
    n_corr   <- sum(df$Corresponding_Clean == "Yes")
    n_lead   <- sum(
      df$Role_Category %in% c("First Author", "Last / Senior Author") |
        df$Corresponding_Clean == "Yes"
    )
    n_gt10   <- sum(!is.na(df$`Total authors`) & df$`Total authors` > 10)
    mean_team <- if (any(!is.na(df$`Total authors`))) round(mean(df$`Total authors`, na.rm = TRUE), 1) else NA_real_

    role_tbl <- df %>%
      group_by(Role = Role_Category) %>%
      summarise(
        Articles = n(),
        `Share (%)` = round((n() / n_tot) * 100, 1),
        `Avg Team Size` = if (any(!is.na(`Total authors`))) round(mean(`Total authors`, na.rm = TRUE), 1) else NA_real_,
        `Corresponding (n)` = sum(Corresponding_Clean == "Yes"),
        `Total Citations` = sum(`Total citation`, na.rm = TRUE),
        `Mean Citations` = round(mean(`Total citation`, na.rm = TRUE), 1),
        `Median Citations` = round(median(`Total citation`, na.rm = TRUE), 1),
        `Subset h-index` = calc_bibliometrics(cur_data(), ref_year = active_ref_year())$h_idx,
        .groups = "drop"
      ) %>%
      arrange(desc(Articles))

    list(
      n_tot = n_tot,
      n_single = n_single, pct_single = round((n_single / n_tot) * 100, 1),
      n_first = n_first, pct_first = round((n_first / n_tot) * 100, 1),
      n_second = n_second, pct_second = round((n_second / n_tot) * 100, 1),
      n_last = n_last, pct_last = round((n_last / n_tot) * 100, 1),
      n_middle = n_middle, pct_middle = round((n_middle / n_tot) * 100, 1),
      n_corr = n_corr, pct_corr = round((n_corr / n_tot) * 100, 1),
      n_lead = n_lead, pct_lead = round((n_lead / n_tot) * 100, 1),
      n_gt10 = n_gt10, pct_gt10 = round((n_gt10 / n_tot) * 100, 1),
      mean_team = mean_team,
      role_tbl = role_tbl
    )
  })

  output$leadership_kpis <- renderUI({
    ls <- leadership_stats()
    layout_columns(
      col_widths = c(2, 2, 2, 2, 2, 2),
      value_box(
        title = "Single Author",
        value = paste0(ls$n_single, " (", ls$pct_single, "%)"),
        theme = "dark",
        p(paste0("of ", ls$n_tot, " articles"), class = "small mb-0")
      ),
      value_box(
        title = "First Author",
        value = paste0(ls$n_first, " (", ls$pct_first, "%)"),
        theme = "primary",
        p("incl. single author", class = "small mb-0")
      ),
      value_box(
        title = "Second Author",
        value = paste0(ls$n_second, " (", ls$pct_second, "%)"),
        theme = "secondary",
        p("of multi-author", class = "small mb-0")
      ),
      value_box(
        title = "Last Author",
        value = paste0(ls$n_last, " (", ls$pct_last, "%)"),
        theme = "info",
        p("senior / anchor role", class = "small mb-0")
      ),
      value_box(
        title = "Corresponding",
        value = paste0(ls$n_corr, " (", ls$pct_corr, "%)"),
        theme = "success",
        p(paste0("Lead: ", ls$n_lead, " (", ls$pct_lead, "%)"), class = "small mb-0")
      ),
      value_box(
        title = "> 10 Authors",
        value = paste0(ls$n_gt10, " (", ls$pct_gt10, "%)"),
        theme = "warning",
        p(paste0("Mean team: ", ifelse(is.na(ls$mean_team), "N/A", ls$mean_team)), class = "small mb-0")
      )
    )
  })

  output$plot_leadership_pos <- renderPlot({
    tryCatch(build_plot_leadership_pos(analyzed_data()), error = function(e) NULL)
  })

  output$dl_png_pos <- downloadHandler(
    filename = function() { paste0("AuthorSight_authorship_position_", Sys.Date(), ".png") },
    content = function(file) {
      save_gg_png(build_plot_leadership_pos(analyzed_data()), file)
    }
  )

  output$plot_authors_per_article <- renderPlot({
    tryCatch(build_plot_authors_per_article(analyzed_data()), error = function(e) NULL)
  })

  output$dl_png_team_pie <- downloadHandler(
    filename = function() { paste0("AuthorSight_authors_per_article_pie_", Sys.Date(), ".png") },
    content = function(file) {
      save_gg_png(build_plot_authors_per_article(analyzed_data()), file, width_px = 2200, height_px = 1600, res_dpi = 300)
    }
  )

  output$tbl_leadership_roles <- renderTable({
    leadership_stats()$role_tbl
  }, striped = TRUE, hover = TRUE, bordered = TRUE, width = "100%")

  output$tbl_leadership_crosstab <- renderTable({
    analyzed_data() %>%
      count(Role = Role_Category, Corresponding = Corresponding_Clean) %>%
      tidyr::pivot_wider(names_from = Corresponding, values_from = n, values_fill = 0)
  }, striped = TRUE, hover = TRUE, bordered = TRUE, width = "100%")

  # TAB 3 OUTPUTS: EVIDENCE PYRAMID BUBBLE CHART -------------------------------
  pyramid_summary_df <- reactive({
    df <- analyzed_data()
    req(nrow(df) > 0)
    n_tot <- nrow(df)

    agg <- df %>%
      group_by(Tier = `Article category`) %>%
      summarise(
        Count = n(),
        Citations = sum(`Total citation`, na.rm = TRUE),
        .groups = "drop"
      )

    data.frame(
      Tier = pyramid_levels_top_to_bottom,
      stringsAsFactors = FALSE
    ) %>%
      left_join(agg, by = "Tier") %>%
      mutate(
        Count = ifelse(is.na(Count), 0L, Count),
        Citations = ifelse(is.na(Citations), 0, Citations),
        Share = round((Count / n_tot) * 100, 1),
        Contributes = ifelse(Count > 0, "Yes", "No")
      )
  })

  output$plot_pyramid_bubble <- renderPlot({
    tryCatch(build_plot_pyramid_bubble(pyramid_summary_df()), error = function(e) NULL)
  })

  output$dl_png_pyramid <- downloadHandler(
    filename = function() { paste0("AuthorSight_evidence_pyramid_", Sys.Date(), ".png") },
    content = function(file) {
      save_gg_png(build_plot_pyramid_bubble(pyramid_summary_df()), file, width_px = 2800, height_px = 1900, res_dpi = 300)
    }
  )

  output$tbl_pyramid_summary <- renderTable({
    pyramid_summary_df() %>%
      select(
        `Evidence Pyramid Tier` = Tier,
        `Articles (n)` = Count,
        `Share (%)` = Share,
        `Total Citations` = Citations,
        `Contributing?` = Contributes
      )
  }, striped = TRUE, hover = TRUE, bordered = TRUE, width = "100%")

  # TAB 4 OUTPUTS: WORD CLOUD & DOWNLOAD ---------------------------------------
  word_freq_data <- reactive({
    df <- analyzed_data()
    titles <- df$Title[!is.na(df$Title) & trimws(df$Title) != ""]
    req(length(titles) > 0)

    corp <- tm::VCorpus(tm::VectorSource(titles))
    corp <- tm::tm_map(corp, tm::content_transformer(tolower))
    corp <- tm::tm_map(corp, tm::removePunctuation)
    corp <- tm::tm_map(corp, tm::removeNumbers)

    stops <- tm::stopwords("english")
    if (isTRUE(input$wc_remove_academic)) {
      stops <- c(stops, "study", "analysis", "review", "using", "based", "among", "effect", "effects", "assessment", "evaluation")
    }
    if (!is.null(input$wc_custom_stop) && trimws(input$wc_custom_stop) != "") {
      extra <- tolower(trimws(unlist(strsplit(input$wc_custom_stop, ","))))
      stops <- unique(c(stops, extra))
    }

    corp <- tm::tm_map(corp, tm::removeWords, stops)
    corp <- tm::tm_map(corp, tm::stripWhitespace)

    tdm <- tm::TermDocumentMatrix(corp, control = list(wordLengths = c(3, Inf)))
    v <- sort(rowSums(as.matrix(tdm)), decreasing = TRUE)

    data.frame(
      word = names(v),
      freq = as.integer(v),
      stringsAsFactors = FALSE
    )
  })

  filtered_wc_words <- reactive({
    word_freq_data() %>%
      filter(freq >= input$wc_min_freq) %>%
      head(input$wc_max_words)
  })

  output$title_wordcloud <- renderWordcloud2({
    wf_sub <- filtered_wc_words()
    validate(need(nrow(wf_sub) > 0, "No title keywords match the current frequency threshold."))

    wordcloud2::wordcloud2(
      data = wf_sub,
      size = 0.75,
      shape = input$wc_shape,
      color = "random-dark",
      backgroundColor = "#FFFFFF"
    )
  })

  output$dl_wordcloud_img <- downloadHandler(
    filename = function() { paste0("AuthorSight_title_wordcloud_", Sys.Date(), ".png") },
    content = function(file) {
      wf_sub <- filtered_wc_words()
      req(nrow(wf_sub) > 0)
      save_wordcloud_png(wf_sub, file)
    }
  )

  top_words_df <- reactive({
    word_freq_data() %>%
      filter(freq >= input$wc_min_freq) %>%
      head(15)
  })

  output$plot_top_words <- renderPlot({
    tryCatch(build_plot_top_words(top_words_df()), error = function(e) NULL)
  })

  output$dl_png_words <- downloadHandler(
    filename = function() { paste0("AuthorSight_top_keywords_", Sys.Date(), ".png") },
    content = function(file) {
      save_gg_png(build_plot_top_words(top_words_df()), file)
    }
  )

  output$tbl_word_freq <- renderDT({
    wf <- word_freq_data() %>%
      mutate(`Share of Titles (%)` = round((freq / nrow(analyzed_data())) * 100, 1))
    names(wf)[1:2] <- c("Keyword", "Frequency")
    datatable(wf, options = list(pageLength = 8, dom = "ftp"), rownames = FALSE)
  })

  # TAB 5 OUTPUT: PDF REPORT -------------------------------------------------
  current_insights <- reactive({
    author_nm <- if (nzchar(trimws(input$report_author_name))) trimws(input$report_author_name) else "Author"
    build_major_insights(
      author_name = author_nm,
      report_date = Sys.Date(),
      s = bib_stats(),
      ls = leadership_stats(),
      pyr = pyramid_summary_df(),
      wf = word_freq_data(),
      top_journal = top_journal_name()
    )
  })

  output$insights_preview_ui <- renderUI({
    ins <- current_insights()
    author_nm <- if (nzchar(trimws(input$report_author_name))) trimws(input$report_author_name) else "Author"
    tagList(
      p(
        tags$strong("Author: "), author_nm,
        tags$span(" | ", class = "text-muted"),
        tags$strong("Date: "), as.character(Sys.Date())
      ),
      tags$ul(lapply(ins, function(item) tags$li(class = "mb-2", item)))
    )
  })

  output$dl_pdf_report <- downloadHandler(
    filename = function() {
      clean_nm <- gsub("[^A-Za-z0-9_-]+", "_", trimws(input$report_author_name))
      if (!nzchar(clean_nm)) clean_nm <- "Author"
      paste0("AuthorSight_Insights_", clean_nm, "_", Sys.Date(), ".pdf")
    },
    content = function(file) {
      author_nm <- if (nzchar(trimws(input$report_author_name))) trimws(input$report_author_name) else "Author"
      generate_author_pdf_report(
        file = file,
        author_name = author_nm,
        report_date = Sys.Date(),
        notes_txt = input$report_notes,
        s = bib_stats(),
        ls = leadership_stats(),
        pyr = pyramid_summary_df(),
        wf = word_freq_data(),
        df_sub = analyzed_data(),
        top_journal = top_journal_name()
      )
    }
  )

  # TAB 7 OUTPUT: DATASET INSPECTOR --------------------------------------------
  output$tbl_raw_data <- renderDT({
    df <- analyzed_data() %>%
      select(
        Year, Title, Journal, `Article category`,
        `Total authors`, `Position of author`, `Corresponding?`, `Total citation`
      )
    datatable(df, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })

  # FULL EXCEL REPORT EXPORT ---------------------------------------------------
  output$dl_report_xlsx <- downloadHandler(
    filename = function() {
      paste0("AuthorSight_Full_Report_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      s <- bib_stats()
      ls <- leadership_stats()
      pyr <- pyramid_summary_df()
      wf <- word_freq_data()
      df_export <- analyzed_data() %>%
        select(
          Year, Title, Journal, `Article category`,
          `Total authors`, `Position of author`, `Corresponding?`, `Total citation`
        )

      summary_df <- data.frame(
        Metric = c(
          "Total Publications (N)", "Active Years", "Unique Journals",
          "Total Citations", "Mean Citations", "Median Citations", "IQR Citations",
          "Zero-Citation Papers", "h-index", "g-index", "e-index", "i10-index", "m-index",
          "Studies > 10 Authors"
        ),
        Value = c(
          s$n_pubs, paste0(s$first_yr, "-", s$last_yr), s$unique_journals,
          s$tot_cites, s$mean_cites, s$med_cites, s$iqr_cites,
          s$zero_cites, s$h_idx, s$g_idx, s$e_idx, s$i10_idx, s$m_idx,
          paste0(ls$n_gt10, " (", ls$pct_gt10, "%)")
        )
      )

      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "1_Bibliometric_Indices")
      openxlsx::addWorksheet(wb, "2_Leadership_Summary")
      openxlsx::addWorksheet(wb, "3_Evidence_Pyramid")
      openxlsx::addWorksheet(wb, "4_Title_Keywords")
      openxlsx::addWorksheet(wb, "5_Filtered_Dataset")

      openxlsx::writeData(wb, "1_Bibliometric_Indices", summary_df)
      openxlsx::writeData(wb, "2_Leadership_Summary", ls$role_tbl)
      openxlsx::writeData(wb, "3_Evidence_Pyramid", pyr)
      openxlsx::writeData(wb, "4_Title_Keywords", wf)
      openxlsx::writeData(wb, "5_Filtered_Dataset", df_export)

      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
}

# 9. Run Application -----------------------------------------------------------
shinyApp(ui = ui, server = server)