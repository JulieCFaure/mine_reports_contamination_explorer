# Julie Faure
# app.R
# Required CSVs inside folder: compiled_pass2_outputs/
# - mine_summary_for_map.csv
# - annual_trends_for_map.csv
# - contamination_occurrences_for_map.csv

# install.packages(c("shiny", "leaflet", "dplyr", "readr", "DT", "ggplot2", "stringr", "htmltools"))

library(shiny)
library(leaflet)
library(dplyr)
library(readr)
library(DT)
library(ggplot2)
library(stringr)
library(htmltools)

PROFILE_START_YEAR <- 2014

# ============================================================
# Helper functions
# ============================================================
marker_radius <- function(n) {
  n <- suppressWarnings(as.numeric(n))
  pmax(5, pmin(20, sqrt(n) * 0.8))
}

clean_txt <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  trimws(x)
}

dash <- function(x) {
  x <- clean_txt(x)
  ifelse(x == "", "—", x)
}

shorten <- function(x, n = 500) {
  x <- dash(x)
  ifelse(nchar(x) > n, paste0(substr(x, 1, n), "..."), x)
}

fmt_pct <- function(x) {
  paste0(round(100 * x), "%")
}

mention_text <- function(n) {
  n <- suppressWarnings(as.numeric(n))[1]
  
  if (is.na(n)) {
    return("0 mentions")
  }
  
  paste0(
    format(n, big.mark = ",", scientific = FALSE, trim = TRUE),
    ifelse(n == 1, " mention", " mentions")
  )
}

escape_regex <- function(x) {
  str_replace_all(x, "([][{}()+*^$|\\\\.?])", "\\\\\\1")
}

year_num_from_any <- function(x) {
  x <- clean_txt(x)
  suppressWarnings(as.numeric(str_extract(x, "\\d{4}")))
}

split_choices <- function(x) {
  vals <- unlist(str_split(paste(na.omit(x), collapse = ";"), "[;,]"))
  vals <- trimws(vals)
  vals <- vals[vals != ""]
  sort(unique(vals))
}

has_selected_commodity <- function(x, selected) {
  if (is.null(selected) || length(selected) == 0) {
    return(rep(TRUE, length(x)))
  }
  
  selected <- tolower(trimws(as.character(selected)))
  
  vapply(
    x,
    function(value) {
      commodities <- unlist(
        str_split(clean_txt(value), "[;,]")
      )
      
      commodities <- tolower(trimws(commodities))
      commodities <- commodities[commodities != ""]
      
      any(commodities %in% selected)
    },
    logical(1)
  )
}

contains_any <- function(x, selected) {
  if (is.null(selected) || length(selected) == 0) {
    return(rep(TRUE, length(x)))
  }
  
  pattern <- paste(escape_regex(selected), collapse = "|")
  str_detect(clean_txt(x), regex(pattern, ignore_case = TRUE))
}

valid_category_filter <- function(x) {
  x <- tolower(clean_txt(x))
  x != "" & !x %in% c(
    "unknown",
    "unknown / needs rag",
    "not applicable",
    "nan",
    "none"
  )
}

clean_commodity_list_without_primary <- function(full_list, primary_commodity = "") {
  full_list <- clean_txt(full_list)
  primary_commodity <- clean_txt(primary_commodity)
  
  if (full_list == "") return("")
  
  vals <- unlist(str_split(full_list, "[,;]"))
  vals <- trimws(vals)
  vals <- vals[vals != ""]
  
  if (primary_commodity != "") {
    vals <- vals[tolower(vals) != tolower(primary_commodity)]
  }
  
  vals <- unique(vals)
  
  paste(vals, collapse = ", ")
}

pdf_source_display <- function(row) {
  pdfs <- dash(row$n_source_pdfs)
  pages <- dash(row$n_indexed_pdf_pages)
  
  out <- ""
  
  if (pdfs != "—") {
    out <- paste0(out, "<div><b>Source PDFs:</b> ", htmlEscape(pdfs), "</div>")
  }
  
  if (pages != "—") {
    out <- paste0(out, "<div><b>Indexed PDF pages:</b> ", htmlEscape(pages), "</div>")
  }
  
  out
}

# ============================================================
# Data folder
# ============================================================

data_dir <- "compiled_pass2_outputs"
if (!dir.exists(data_dir)) data_dir <- "."

pub <- read_csv(
  file.path(data_dir, "contamination_records_for_publication.csv"),
  col_types = cols(.default = col_character())
)

trends <- read_csv(
  file.path(data_dir, "annual_trends_for_map.csv"),
  show_col_types = FALSE
)

# ---- occ: rename columns to app-internal names ------------
occ <- pub %>%
  rename(
    contaminant_clean    = contaminant,
    concern_type_clean   = concern_type,
    environment_clean    = location,
    source_context_clean = source_context,
    seasonality_clean    = seasonality,
    year_clean           = year
  ) %>%
  mutate(mine_id = trimws(as.character(mine_id)))

# ---- mines: one row per mine, aggregated from pub ---------
mines <- occ %>%
  group_by(mine_id) %>%
  mutate(map_record_count = n()) %>%
  slice(1) %>%
  ungroup() %>%
  transmute(
    mine_id              = mine_id,
    mine_name            = clean_txt(mine_name),
    latitude             = suppressWarnings(as.numeric(latitude)),
    longitude            = suppressWarnings(as.numeric(longitude)),
    sp_primary_commodity = primary_commodity,
    sp_list_commodities  = all_commodities,
    commodities          = all_commodities,
    extraction_status    = "Pass2/RAG complete",
    map_record_count     = map_record_count,
    marker_size          = marker_radius(map_record_count)
  )

pdf_counts <- occ %>%
  filter(!is.na(pdf_name), pdf_name != "") %>%
  distinct(mine_id, pdf_name) %>%
  count(mine_id, name = "n_source_pdfs")

mines <- mines %>% left_join(pdf_counts, by = "mine_id")

# ---- publication_data: same file, used for download -------
publication_data <- pub

stopifnot(!anyDuplicated(publication_data$occurrence_id))

# ============================================================
# Ensure expected columns exist
# ============================================================

needed_mine_cols <- c(
  "mine_id", "mine_name", "latitude", "longitude",
  "commodities", "sp_primary_commodity", "sp_list_commodities",
  "extraction_status", "map_record_count",
  "top_contaminants", "top_contaminants_pass1",
  "top_concern_types", "top_concern_types_pass1",
  "top_environments", "top_source_contexts", "dominant_source_context",
  "top_contaminant_source_associations", "mine_summary", "operation_years",
  "operator_or_owner", "operation_status",
  "n_pass1_pdfs", "n_indexed_pdf_pages", "n_source_pdfs"
)

for (cc in needed_mine_cols) {
  if (!cc %in% names(mines)) mines[[cc]] <- NA
}

needed_occ_cols <- c(
  "mine_id", "mine_name", "contaminant_clean", "concern_type_clean",
  "environment_clean", "source_context_clean", "seasonality_clean",
  "year_clean", "pdf_name", "page_number", "confidence", "evidence",
  "chunk_text"
)

for (cc in needed_occ_cols) {
  if (!cc %in% names(occ)) occ[[cc]] <- NA
}

needed_trend_cols <- c(
  "mine_id", "mine_name", "year", "n_records", "n_exceedance",
  "n_increasing_trend", "n_elevated", "trend_source"
)

for (cc in needed_trend_cols) {
  if (!cc %in% names(trends)) trends[[cc]] <- NA
}

mines <- mines %>%
  mutate(
    latitude = suppressWarnings(as.numeric(latitude)),
    longitude = suppressWarnings(as.numeric(longitude)),
    map_record_count = suppressWarnings(as.numeric(map_record_count)),
    map_record_count = ifelse(is.na(map_record_count), 0, map_record_count),
    marker_size = marker_radius(map_record_count),
    extraction_status = ifelse(
      is.na(extraction_status) | extraction_status == "",
      "Unknown",
      extraction_status
    )
  )

trends <- trends %>%
  mutate(
    year = suppressWarnings(as.numeric(year)),
    n_records = suppressWarnings(as.numeric(n_records)),
    n_exceedance = suppressWarnings(as.numeric(n_exceedance)),
    n_increasing_trend = suppressWarnings(as.numeric(n_increasing_trend)),
    n_elevated = suppressWarnings(as.numeric(n_elevated))
  )

# ============================================================
# Keep only mines with actual Pass 2 results
# ============================================================

pass2_mine_ids <- occ %>%
  transmute(
    mine_id = trimws(as.character(mine_id))
  ) %>%
  filter(
    !is.na(mine_id),
    mine_id != ""
  ) %>%
  distinct(mine_id) %>%
  pull(mine_id)

mines <- mines %>%
  mutate(
    mine_id = trimws(as.character(mine_id))
  ) %>%
  filter(
    mine_id %in% pass2_mine_ids
  )

occ <- occ %>%
  mutate(
    mine_id = trimws(as.character(mine_id))
  ) %>%
  filter(
    mine_id %in% pass2_mine_ids
  )

trends <- trends %>%
  mutate(
    mine_id = trimws(as.character(mine_id))
  ) %>%
  filter(
    mine_id %in% pass2_mine_ids
  )


# ============================================================
# Share tables
# ============================================================

empty_share_data <- function() {
  data.frame(category = character(), n = numeric(), pct = numeric())
}

add_missing_mentions_to_other <- function(df, target_total = NA_real_) {
  target_total <- suppressWarnings(as.numeric(target_total))[1]
  
  if (is.na(target_total)) {
    return(df)
  }
  
  current_total <- if (nrow(df) == 0) 0 else sum(df$n, na.rm = TRUE)
  missing_n <- target_total - current_total
  
  if (missing_n <= 0) {
    return(df)
  }
  
  if (nrow(df) > 0 && any(df$category == "other")) {
    df <- df %>%
      mutate(n = ifelse(category == "other", n + missing_n, n))
  } else {
    df <- bind_rows(
      df,
      data.frame(category = "other", n = missing_n)
    )
  }
  
  df
}

make_count_share_data_from_df <- function(
    df,
    value_col,
    invalid_to_other = FALSE,
    target_total = NA_real_
) {
  if (is.null(df) || !value_col %in% names(df)) {
    return(empty_share_data())
  }
  
  out <- df %>%
    transmute(category = clean_txt(.data[[value_col]]))
  
  if (invalid_to_other) {
    out <- out %>%
      mutate(
        category = ifelse(
          !valid_category_filter(category) | tolower(category) == "other",
          "other",
          category
        )
      )
  } else {
    out <- out %>%
      filter(valid_category_filter(category))
  }
  
  out <- out %>%
    count(category, name = "n") %>%
    group_by(category) %>%
    summarise(n = sum(n), .groups = "drop")
  
  if (invalid_to_other) {
    out <- add_missing_mentions_to_other(out, target_total)
  }
  
  if (nrow(out) == 0) {
    return(empty_share_data())
  }
  
  out %>%
    mutate(pct = n / sum(n)) %>%
    arrange(desc(n))
}

make_count_share_data_from_string <- function(
    x,
    invalid_to_other = FALSE,
    target_total = NA_real_
) {
  x <- clean_txt(x)
  
  out <- empty_share_data()[, c("category", "n")]
  
  if (x != "") {
    parts <- unlist(str_split(x, ";\\s*"))
    
    parsed <- lapply(parts, function(p) {
      m <- str_match(p, "^(.*)\\s+\\((\\d+)\\)$")
      
      if (is.na(m[1, 1])) {
        return(NULL)
      }
      
      data.frame(
        category = trimws(m[1, 2]),
        n = as.numeric(m[1, 3])
      )
    })
    
    out <- bind_rows(parsed)
    
    if (is.null(out) || nrow(out) == 0) {
      out <- empty_share_data()[, c("category", "n")]
    }
  }
  
  if (nrow(out) > 0) {
    if (invalid_to_other) {
      out <- out %>%
        mutate(
          category = ifelse(
            !valid_category_filter(category) | tolower(category) == "other",
            "other",
            category
          )
        )
    } else {
      out <- out %>%
        filter(valid_category_filter(category))
    }
    
    out <- out %>%
      group_by(category) %>%
      summarise(n = sum(n), .groups = "drop")
  }
  
  if (invalid_to_other) {
    out <- add_missing_mentions_to_other(out, target_total)
  }
  
  if (nrow(out) == 0) {
    return(empty_share_data())
  }
  
  out %>%
    mutate(pct = n / sum(n)) %>%
    arrange(desc(n))
}

top_n_plus_other <- function(df, top_n = 5) {
  if (is.null(df) || nrow(df) == 0) {
    return(empty_share_data())
  }
  
  df <- df %>%
    transmute(
      category = clean_txt(category),
      n = suppressWarnings(as.numeric(n))
    ) %>%
    filter(!is.na(n), n > 0) %>%
    mutate(category = ifelse(tolower(category) == "other", "other", category)) %>%
    group_by(category) %>%
    summarise(n = sum(n), .groups = "drop")
  
  if (nrow(df) == 0) {
    return(empty_share_data())
  }
  
  existing_other_n <- sum(df$n[df$category == "other"], na.rm = TRUE)
  
  ranked <- df %>%
    filter(category != "other") %>%
    arrange(desc(n))
  
  top <- ranked %>% slice_head(n = top_n)
  remaining_n <- sum(ranked$n, na.rm = TRUE) - sum(top$n, na.rm = TRUE)
  other_n <- existing_other_n + remaining_n
  
  out <- top
  
  if (other_n > 0) {
    out <- bind_rows(
      out,
      data.frame(category = "other", n = other_n)
    )
  }
  
  out %>%
    mutate(pct = n / sum(n)) %>%
    arrange(category == "other", desc(n))
}

make_share_data <- function(
    df,
    value_col,
    other_threshold = 0.01,
    invalid_to_other = FALSE,
    target_total = NA_real_
) {
  out <- make_count_share_data_from_df(
    df,
    value_col,
    invalid_to_other = invalid_to_other,
    target_total = target_total
  )
  
  if (nrow(out) == 0) {
    return(out)
  }
  
  existing_other_n <- sum(out$n[tolower(clean_txt(out$category)) == "other"], na.rm = TRUE)
  
  regular <- out %>%
    filter(tolower(clean_txt(category)) != "other")
  
  rare_n <- sum(regular$n[regular$pct < other_threshold], na.rm = TRUE)
  
  regular <- regular %>%
    filter(pct >= other_threshold)
  
  other_n <- existing_other_n + rare_n
  out <- regular
  
  if (other_n > 0) {
    out <- bind_rows(
      out,
      data.frame(category = "other", n = other_n, pct = NA_real_)
    )
  }
  
  out <- out %>%
    mutate(pct = n / sum(n)) %>%
    arrange(desc(n))
  
  out$category <- factor(out$category, levels = rev(out$category))
  
  out
}

parse_top_string_to_share_data <- function(
    x,
    other_threshold = 0.01,
    invalid_to_other = FALSE,
    target_total = NA_real_
) {
  out <- make_count_share_data_from_string(
    x,
    invalid_to_other = invalid_to_other,
    target_total = target_total
  )
  
  if (nrow(out) == 0) {
    return(out)
  }
  
  existing_other_n <- sum(out$n[tolower(clean_txt(out$category)) == "other"], na.rm = TRUE)
  
  regular <- out %>%
    filter(tolower(clean_txt(category)) != "other")
  
  rare_n <- sum(regular$n[regular$pct < other_threshold], na.rm = TRUE)
  
  regular <- regular %>%
    filter(pct >= other_threshold)
  
  other_n <- existing_other_n + rare_n
  out <- regular
  
  if (other_n > 0) {
    out <- bind_rows(
      out,
      data.frame(category = "other", n = other_n, pct = NA_real_)
    )
  }
  
  out <- out %>%
    mutate(pct = n / sum(n)) %>%
    arrange(desc(n))
  
  out$category <- factor(out$category, levels = rev(out$category))
  
  out
}

# ============================================================
# Popup donut chart
# ============================================================

polar_to_xy <- function(cx, cy, r, angle_deg) {
  angle_rad <- (angle_deg - 90) * pi / 180
  c(
    x = cx + r * cos(angle_rad),
    y = cy + r * sin(angle_rad)
  )
}

make_popup_pie_svg <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return("<div class='popup-muted'>No contaminant data available</div>")
  }
  
  df <- top_n_plus_other(df, top_n = 5)
  
  colors <- c(
    "#01B8AA", "#374649", "#FD625E",
    "#F2C80F", "#5F6B6D", "#8AD4EB"
  )
  
  df$color <- rep(colors, length.out = nrow(df))
  df$start <- c(0, head(cumsum(df$pct), -1))
  df$end <- cumsum(df$pct)
  df$mid <- (df$start + df$end) / 2
  
  cx <- 68
  cy <- 68
  r_outer <- 58
  r_inner <- 32
  total_n <- sum(df$n)
  
  donut_slice_path <- function(cx, cy, r_outer, r_inner, start_frac, end_frac) {
    start_angle <- start_frac * 360
    end_angle <- end_frac * 360
    
    outer_start <- polar_to_xy(cx, cy, r_outer, start_angle)
    outer_end <- polar_to_xy(cx, cy, r_outer, end_angle)
    inner_start <- polar_to_xy(cx, cy, r_inner, end_angle)
    inner_end <- polar_to_xy(cx, cy, r_inner, start_angle)
    
    large_arc <- ifelse((end_angle - start_angle) > 180, 1, 0)
    
    paste0(
      "M ", round(outer_start["x"], 3), " ", round(outer_start["y"], 3), " ",
      "A ", r_outer, " ", r_outer, " 0 ", large_arc, " 1 ",
      round(outer_end["x"], 3), " ", round(outer_end["y"], 3), " ",
      "L ", round(inner_start["x"], 3), " ", round(inner_start["y"], 3), " ",
      "A ", r_inner, " ", r_inner, " 0 ", large_arc, " 0 ",
      round(inner_end["x"], 3), " ", round(inner_end["y"], 3), " Z"
    )
  }
  
  slices <- vapply(seq_len(nrow(df)), function(i) {
    if (df$pct[i] >= 0.999) {
      paste0(
        "<circle cx='", cx, "' cy='", cy, "' r='", r_outer,
        "' fill='", df$color[i], "'></circle>",
        "<circle cx='", cx, "' cy='", cy, "' r='", r_inner,
        "' fill='white'></circle>"
      )
    } else {
      paste0(
        "<path d='", donut_slice_path(cx, cy, r_outer, r_inner, df$start[i], df$end[i]),
        "' fill='", df$color[i], "' stroke='white' stroke-width='1.5'></path>"
      )
    }
  }, character(1))
  
  labels <- vapply(seq_len(nrow(df)), function(i) {
    label_pos <- polar_to_xy(cx, cy, 45, df$mid[i] * 360)
    
    if (df$pct[i] < 0.05) {
      return("")
    }
    
    paste0(
      "<text x='", round(label_pos["x"], 1), "' y='", round(label_pos["y"], 1),
      "' text-anchor='middle' dominant-baseline='middle'",
      " font-size='10' font-weight='700' fill='white'>",
      fmt_pct(df$pct[i]),
      "</text>"
    )
  }, character(1))
  
  center_text <- paste0(
    "<text x='", cx, "' y='", cy - 4,
    "' text-anchor='middle' font-size='16' font-weight='700' fill='#333333'>",
    total_n,
    "</text>",
    "<text x='", cx, "' y='", cy + 13,
    "' text-anchor='middle' font-size='9' fill='#666666'>mentions</text>"
  )
  
  legend <- vapply(seq_len(nrow(df)), function(i) {
    paste0(
      "<div class='popup-legend-row'>",
      "<span class='popup-swatch' style='background:", df$color[i], ";'></span>",
      "<span class='popup-legend-label'>", htmlEscape(df$category[i]), "</span>",
      "</div>"
    )
  }, character(1))
  
  paste0(
    "<div class='popup-pie-title'>Top contaminant mentions</div>",
    "<div class='popup-pie-wrap'>",
    "<svg width='150' height='150' viewBox='0 0 136 136'>",
    paste0(slices, collapse = ""),
    paste0(labels, collapse = ""),
    center_text,
    "</svg>",
    "<div class='popup-legend'>",
    paste0(legend, collapse = ""),
    "</div>",
    "</div>"
  )
}

make_popup_percent_list <- function(df, title, top_n = 6) {
  if (is.null(df) || nrow(df) == 0) {
    return(paste0(
      "<div class='popup-section-title'>", htmlEscape(title), "</div>",
      "<div class='popup-muted'>No data available</div>"
    ))
  }
  
  df <- top_n_plus_other(df, top_n = top_n)
  
  rows <- vapply(seq_len(nrow(df)), function(i) {
    paste0(
      "<li><span>", htmlEscape(df$category[i]), "</span>",
      "<span class='popup-pct'>", fmt_pct(df$pct[i]), "</span></li>"
    )
  }, character(1))
  
  paste0(
    "<div class='popup-section-title'>", htmlEscape(title), "</div>",
    "<ul class='popup-percent-list'>",
    paste0(rows, collapse = ""),
    "</ul>"
  )
}

# ============================================================
# Plot helpers
# ============================================================

plot_share_bar <- function(df, title, x_label = "Number of mentions") {
  if (is.null(df) || nrow(df) == 0) {
    plot.new()
    text(0.5, 0.5, "No data available", cex = 1.4)
    return()
  }
  
  max_n <- max(df$n, na.rm = TRUE)
  
  ggplot(df, aes(x = category, y = n)) +
    geom_col(width = 0.75, fill = "#2c7fb8") +
    coord_flip() +
    geom_text(
      aes(label = paste0(n, " (", fmt_pct(pct), ")")),
      hjust = -0.08,
      size = 5
    ) +
    expand_limits(y = max_n * 1.18) +
    labs(
      title = title,
      x = NULL,
      y = x_label
    ) +
    theme_minimal(base_size = 16) +
    theme(
      plot.title = element_text(face = "bold", size = 18),
      axis.text.y = element_text(size = 14),
      axis.text.x = element_text(size = 13),
      axis.title.x = element_text(size = 14),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank()
    )
}

get_top_profile_stat <- function(df, value_col) {
  if (
    is.null(df) ||
    nrow(df) == 0 ||
    !value_col %in% names(df)
  ) {
    return(list(
      label = "No classified data",
      n = 0,
      pct = NA_real_
    ))
  }
  
  out <- df %>%
    transmute(category = clean_txt(.data[[value_col]])) %>%
    filter(valid_category_filter(category)) %>%
    count(category, name = "n", sort = TRUE)
  
  if (nrow(out) == 0) {
    return(list(
      label = "No classified data",
      n = 0,
      pct = NA_real_
    ))
  }
  
  list(
    label = out$category[1],
    n = out$n[1],
    pct = out$n[1] / sum(out$n)
  )
}

profile_summary_row <- function(label, value, detail = NULL) {
  tags$div(
    class = "profile-summary-row",
    tags$div(
      class = "profile-summary-row-label",
      label
    ),
    tags$div(
      class = "profile-summary-row-value",
      tags$span(value),
      if (!is.null(detail) && detail != "") {
        tags$span(
          class = "profile-summary-row-detail",
          detail
        )
      }
    )
  )
}

profile_colors <- c(
  "#01B8AA",
  "#374649",
  "#FD625E",
  "#F2C80F",
  "#5F6B6D",
  "#8AD4EB",
  "#A66999"
)

make_profile_donut_data <- function(
    df,
    value_col,
    top_n = 4
) {
  donut_df <- make_count_share_data_from_df(
    df,
    value_col,
    invalid_to_other = TRUE
  )
  
  if (nrow(donut_df) == 0) {
    return(empty_share_data())
  }
  
  donut_df <- top_n_plus_other(
    donut_df,
    top_n = top_n
  ) %>%
    mutate(
      category = as.character(category),
      slice_label = ifelse(
        pct >= 0.06,
        fmt_pct(pct),
        ""
      )
    )
  
  # Preserve the ranked order used by the donut and legend.
  donut_df$category <- factor(
    donut_df$category,
    levels = donut_df$category
  )
  
  donut_df
}

plot_profile_donut <- function(
    df,
    value_col,
    title,
    top_n = 4
) {
  donut_df <- make_profile_donut_data(
    df,
    value_col,
    top_n
  )
  
  if (nrow(donut_df) == 0) {
    plot.new()
    text(
      0.5,
      0.5,
      "No data available",
      cex = 1.3
    )
    return()
  }
  
  total_n <- sum(donut_df$n)
  
  ggplot(
    donut_df,
    aes(
      x = 2,
      y = n,
      fill = category
    )
  ) +
    geom_col(
      width = 1,
      color = "white",
      linewidth = 0.8
    ) +
    geom_text(
      aes(label = slice_label),
      position = position_stack(vjust = 0.5),
      color = "white",
      fontface = "bold",
      size = 5
    ) +
    coord_polar(
      theta = "y",
      start = 0,
      clip = "off"
    ) +
    xlim(0.5, 2.5) +
    scale_fill_manual(
      values = rep(
        profile_colors,
        length.out = nrow(donut_df)
      ),
      drop = FALSE
    ) +
    labs(
      title = title,
      subtitle = mention_text(total_n),
      fill = NULL
    ) +
    theme_void(base_size = 17) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 20,
        hjust = 0
      ),
      plot.subtitle = element_text(
        size = 14,
        color = "#666666",
        hjust = 0
      ),
      legend.position = "none",
      plot.margin = margin(5, 8, 5, 8)
    )
}

make_profile_donut_legend <- function(
    df,
    value_col,
    top_n = 4
) {
  donut_df <- make_profile_donut_data(
    df,
    value_col,
    top_n
  )
  
  if (nrow(donut_df) == 0) {
    return(
      tags$div(
        class = "profile-donut-legend profile-donut-legend-empty",
        "No categories available"
      )
    )
  }
  
  category_values <- as.character(donut_df$category)
  legend_colors <- rep(
    profile_colors,
    length.out = nrow(donut_df)
  )
  
  tags$div(
    class = "profile-donut-legend",
    
    lapply(
      seq_len(nrow(donut_df)),
      function(i) {
        tags$div(
          class = "profile-donut-legend-item",
          
          tags$span(
            class = "profile-donut-swatch",
            style = paste0(
              "background:",
              legend_colors[i],
              ";"
            )
          ),
          
          tags$span(
            class = "profile-donut-legend-label",
            category_values[i]
          )
        )
      }
    )
  )
}

make_yearly_composition <- function(
    df,
    value_col,
    top_n = 6
) {
  if (
    is.null(df) ||
    nrow(df) == 0 ||
    !value_col %in% names(df)
  ) {
    return(data.frame())
  }
  
  tmp <- df %>%
    mutate(
      year_num = year_num_from_any(year_clean),
      category = clean_txt(.data[[value_col]]),
      category = ifelse(
        valid_category_filter(category),
        category,
        "other"
      )
    ) %>%
    filter(!is.na(year_num), year_num >= PROFILE_START_YEAR)
  
  if (nrow(tmp) == 0) {
    return(data.frame())
  }
  
  top_categories <- tmp %>%
    filter(category != "other") %>%
    count(
      category,
      name = "n_total",
      sort = TRUE
    ) %>%
    slice_head(n = top_n) %>%
    pull(category)
  
  out <- tmp %>%
    mutate(
      category = ifelse(
        category %in% top_categories,
        category,
        "other"
      )
    ) %>%
    count(
      year_num,
      category,
      name = "n"
    ) %>%
    filter(n > 0)
  
  # Rank the stacked categories by their total mentions across
  # all displayed years. The same order is used in the legend.
  category_order <- out %>%
    group_by(category) %>%
    summarise(
      total_mentions = sum(n),
      .groups = "drop"
    ) %>%
    arrange(desc(total_mentions), category) %>%
    pull(category)
  
  out %>%
    mutate(
      category = factor(
        category,
        levels = category_order
      ),
      year_label = factor(
        year_num,
        levels = sort(unique(year_num))
      )
    )
}

plot_stacked_yearly_profile <- function(df, title) {
  if (is.null(df) || nrow(df) == 0) {
    plot.new()
    text(
      0.5,
      0.5,
      "No yearly profile data available",
      cex = 1.4
    )
    return()
  }
  
  totals <- df %>%
    group_by(year_num, year_label) %>%
    summarise(
      total_n = sum(n),
      .groups = "drop"
    )
  
  max_total <- max(totals$total_n, na.rm = TRUE)
  
  ggplot(
    df,
    aes(
      x = year_label,
      y = n,
      fill = category
    )
  ) +
    geom_col(
      width = 0.78,
      position = position_stack(reverse = TRUE)
    ) +
    scale_fill_manual(
      values = rep(
        profile_colors,
        length.out = nlevels(df$category)
      ),
      drop = FALSE
    ) +
    guides(
      fill = guide_legend(
        nrow = 2,
        byrow = TRUE
      )
    ) +
    geom_text(
      data = totals,
      aes(
        x = year_label,
        y = total_n,
        label = total_n
      ),
      inherit.aes = FALSE,
      vjust = -0.35,
      size = 4.1
    ) +
    expand_limits(y = max_total * 1.12) +
    labs(
      title = title,
      subtitle = paste(
        "Counts of selected-contaminant mentions;",
        "the number above each bar is the yearly total"
      ),
      x = "Report year",
      y = "Number of mentions",
      fill = NULL
    ) +
    theme_minimal(base_size = 16) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 18
      ),
      plot.subtitle = element_text(
        size = 13,
        color = "#666666"
      ),
      axis.text = element_text(size = 13),
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      ),
      axis.title = element_text(size = 14),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      legend.text = element_text(size = 12),
      legend.key.width = grid::unit(12, "pt"),
      legend.key.height = grid::unit(12, "pt")
    )
}

# ============================================================
# Popup builder
# ============================================================

make_popup <- function(row, occ_data) {
  mine_id_value <- as.character(row$mine_id)
  complete <- dash(row$extraction_status) == "Pass2/RAG complete"
  
  full_commodity <- dash(row$sp_list_commodities)
  if (full_commodity == "—") full_commodity <- dash(row$commodities)
  
  primary_commodity <- dash(row$sp_primary_commodity)
  
  other_commodities <- clean_commodity_list_without_primary(
    full_commodity,
    primary_commodity
  )
  
  if (other_commodities == "") other_commodities <- "—"
  
  if (complete) {
    mine_occ <- occ_data %>%
      filter(as.character(.data$mine_id) == mine_id_value)
    
    contaminant_share <- make_count_share_data_from_df(
      mine_occ,
      "contaminant_clean",
      invalid_to_other = TRUE,
      target_total = row$map_record_count
    )
    concern_share <- make_count_share_data_from_df(mine_occ, "concern_type_clean")
    source_share <- make_count_share_data_from_df(mine_occ, "source_context_clean")
  } else {
    contaminant_share <- make_count_share_data_from_string(
      row$top_contaminants_pass1,
      invalid_to_other = TRUE,
      target_total = row$map_record_count
    )
    concern_share <- make_count_share_data_from_string(row$top_concern_types_pass1)
    source_share <- data.frame(category = character(), n = numeric(), pct = numeric())
  }
  
  source_block <- if (complete) {
    make_popup_percent_list(source_share, "Top source context", top_n = 6)
  } else {
    paste0(
      "<div class='popup-section-title'>Top source context</div>",
      "<div class='popup-muted'>Available after Pass2/RAG completion</div>"
    )
  }
  
  paste0(
    "<div class='popup-box'>",
    "<div class='popup-title'>", htmlEscape(dash(row$mine_name)), "</div>",
    "<div><b>Status:</b> ", htmlEscape(dash(row$extraction_status)), "</div>",
    "<div><b>Primary commodity:</b> ", htmlEscape(primary_commodity), "</div>",
    "<div><b>Other commodities:</b> <span class='popup-commodity-list'>",
    htmlEscape(other_commodities),
    "</span></div>",
    "<div><b>Contamination concern mentions:</b> ", htmlEscape(dash(row$map_record_count)), "</div>",
    pdf_source_display(row),
    "<hr class='popup-hr'/>",
    make_popup_pie_svg(contaminant_share),
    make_popup_percent_list(concern_share, "Concern / exceedance type", top_n = 6),
    source_block,
    "<div class='popup-muted' style='margin-top:6px;'>Click marker for full details and charts below the map.</div>",
    "</div>"
  )
}

# ============================================================
# UI choices
# ============================================================
map_contaminant_choices <- occ %>%
  transmute(
    contaminant = clean_txt(contaminant_clean)
  ) %>%
  filter(
    valid_category_filter(contaminant)
  ) %>%
  distinct(contaminant) %>%
  arrange(contaminant) %>%
  pull(contaminant)

profile_contaminant_choices <- sort(unique(clean_txt(occ$contaminant_clean)))
profile_contaminant_choices <- profile_contaminant_choices[valid_category_filter(profile_contaminant_choices)]

preferred_default_contaminant <- "arsenic"

default_profile_contaminant <- if (
  preferred_default_contaminant %in% profile_contaminant_choices
) {
  preferred_default_contaminant
} else if (length(profile_contaminant_choices) > 0) {
  profile_contaminant_choices[1]
} else {
  ""
}

profile_mine_choices <- sort(unique(clean_txt(occ$mine_name)))
profile_mine_choices <- profile_mine_choices[profile_mine_choices != ""]

simple_dropdown_choices <- function(x) {
  vals <- sort(unique(clean_txt(x)))
  vals[vals != ""]
}

record_mine_choices <- simple_dropdown_choices(occ$mine_name)
record_contaminant_choices <- simple_dropdown_choices(occ$contaminant_clean)
record_concern_choices <- simple_dropdown_choices(occ$concern_type_clean)
record_environment_choices <- simple_dropdown_choices(occ$environment_clean)
record_source_choices <- simple_dropdown_choices(occ$source_context_clean)
record_seasonality_choices <- simple_dropdown_choices(occ$seasonality_clean)
record_year_choices <- simple_dropdown_choices(occ$year_clean)

# Put recognizable years in chronological order when possible.
record_year_numbers <- suppressWarnings(as.numeric(record_year_choices))
if (length(record_year_choices) > 0 && all(!is.na(record_year_numbers))) {
  record_year_choices <- record_year_choices[order(record_year_numbers)]
}

# ============================================================
# UI
# ============================================================

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        font-size: 15px;
      }

      .leaflet-popup-content-wrapper {
        max-height: 88vh;
        overflow-y: auto;
      }

      .leaflet-popup-content {
        width: 540px !important;
        max-width: 540px !important;
        font-size: 16px;
        line-height: 1.35;
      }

      .popup-title {
        font-weight: 700;
        font-size: 20px;
        margin-bottom: 4px;
      }

      .popup-hr {
        margin: 10px 0;
      }

      .popup-commodity-list {
        display: block;
        white-space: normal;
        word-break: break-word;
        overflow-wrap: anywhere;
      }

      .popup-pie-title,
      .popup-section-title {
        font-weight: 700;
        margin-top: 10px;
        margin-bottom: 6px;
        color: #222222;
      }

      .popup-pie-wrap {
        display: flex;
        align-items: center;
        gap: 18px;
      }

      .popup-legend {
        flex: 1;
        min-width: 180px;
      }

      .popup-legend-row {
        display: flex;
        align-items: center;
        gap: 8px;
        margin-bottom: 5px;
        font-size: 15px;
      }

      .popup-swatch {
        width: 11px;
        height: 11px;
        display: inline-block;
        border-radius: 50%;
        flex-shrink: 0;
      }

      .popup-legend-label {
        white-space: normal;
        color: #333333;
      }

      .popup-percent-list {
        padding-left: 0;
        margin: 0;
        list-style: none;
      }

      .popup-percent-list li {
        display: flex;
        justify-content: space-between;
        gap: 12px;
        border-bottom: 1px solid #eeeeee;
        padding: 2px 0;
      }

      .popup-pct {
        font-weight: 700;
        white-space: nowrap;
      }

      .popup-muted {
        color: #666666;
        font-style: italic;
      }

      .map-legend-box {
        background: rgba(255, 255, 255, 0.94);
        padding: 10px 12px;
        border-radius: 6px;
        box-shadow: 0 1px 5px rgba(0,0,0,0.25);
        font-size: 13px;
        line-height: 1.35;
        color: #333333;
      }

      .map-legend-title {
        font-weight: 700;
        margin-bottom: 6px;
      }

      .map-legend-row {
        display: flex;
        align-items: center;
        gap: 7px;
        margin-bottom: 3px;
      }

      .map-legend-swatch {
        width: 13px;
        height: 13px;
        display: inline-block;
        border-radius: 2px;
      }

      .map-legend-note {
        border-top: 1px solid #dddddd;
        margin-top: 7px;
        padding-top: 7px;
        color: #555555;
      }

      .profile-summary-box {
        padding: 15px;
        background-color: #f7f7f7;
        border-radius: 8px;
        margin: 8px 0 22px 0;
        font-size: 15px;
      }

      .profile-summary-grid {
        display: grid;
        grid-template-columns: repeat(4, minmax(130px, 1fr));
        gap: 10px;
        margin-bottom: 14px;
      }

      .profile-stat {
        background: white;
        border-left: 4px solid #2c7fb8;
        border-radius: 6px;
        padding: 10px 12px;
        min-height: 78px;
      }

      .profile-stat-value {
        font-size: 22px;
        line-height: 1.15;
        font-weight: 700;
        color: #222222;
        overflow-wrap: anywhere;
      }

      .profile-stat-label {
        margin-top: 5px;
        font-size: 12px;
        color: #666666;
        text-transform: uppercase;
        letter-spacing: 0.03em;
      }

      .profile-summary-list {
        background: white;
        border-radius: 6px;
        padding: 4px 12px;
      }

      .profile-summary-row {
        display: flex;
        justify-content: space-between;
        gap: 20px;
        padding: 7px 0;
        border-bottom: 1px solid #eeeeee;
      }

      .profile-summary-row:last-child {
        border-bottom: none;
      }

      .profile-summary-row-label {
        color: #444444;
      }

      .profile-summary-row-value {
        text-align: right;
        font-weight: 700;
        color: #222222;
      }

      .profile-summary-row-detail {
        display: block;
        margin-top: 2px;
        color: #666666;
        font-size: 13px;
        font-weight: 400;
      }

      .profile-summary-text {
        margin: 14px 0 0 0;
        font-size: 16px;
        line-height: 1.5;
      }

      .profile-section-title {
        font-weight: 700;
        font-size: 20px;
        color: #222222;
        margin-top: 18px;
        margin-bottom: 8px;
        border-bottom: 1px solid #eeeeee;
        padding-bottom: 5px;
      }

      .profile-donut-block {
        min-height: 555px;
      }

      .profile-donut-legend {
        display: grid;
        grid-template-columns: repeat(2, minmax(0, 1fr));
        column-gap: 18px;
        row-gap: 10px;
        min-height: 145px;
        align-content: start;
        padding: 4px 8px 8px 8px;
        font-size: 15px;
        line-height: 1.25;
      }

      .profile-donut-legend-item {
        display: flex;
        align-items: flex-start;
        gap: 9px;
        min-width: 0;
      }

      .profile-donut-swatch {
        width: 14px;
        height: 14px;
        display: inline-block;
        flex: 0 0 14px;
        margin-top: 2px;
        border-radius: 1px;
      }

      .profile-donut-legend-label {
        color: #333333;
        overflow-wrap: anywhere;
      }

      .profile-donut-legend-empty {
        color: #666666;
        font-style: italic;
      }

      @media (max-width: 900px) {
        .profile-summary-grid {
          grid-template-columns: repeat(2, minmax(130px, 1fr));
        }

        .profile-donut-legend {
          grid-template-columns: 1fr;
        }
      }

      .records-filter-row .form-group {
        margin-bottom: 10px;
      }

      .records-help {
        color: #666666;
        margin-top: 2px;
        margin-bottom: 12px;
      }

      .chunk-text-box {
        margin-top: 18px;
        padding: 16px;
        background: #f7f7f7;
        border: 1px solid #dddddd;
        border-radius: 8px;
      }

      .chunk-text-title {
        font-size: 18px;
        font-weight: 700;
        margin-bottom: 8px;
      }

      .chunk-text-meta {
        color: #666666;
        margin-bottom: 10px;
      }

      .chunk-text-content {
        white-space: pre-wrap;
        overflow-wrap: anywhere;
        line-height: 1.45;
        font-size: 15px;
        max-height: 420px;
        overflow-y: auto;
        background: white;
        border: 1px solid #eeeeee;
        border-radius: 5px;
        padding: 12px;
      }
    "))
  ),
  
  titlePanel("Mine Contamination Evidence Map"),
  
  tabsetPanel(
    tabPanel(
      "Map",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 3,
          
          selectizeInput(
            "mine_filter",
            "Mine",
            choices = sort(unique(mines$mine_name)),
            selected = NULL,
            multiple = TRUE,
            options = list(placeholder = "All mines")
          ),
          
          selectizeInput(
            "commodity_filter",
            "Commodity",
            choices = split_choices(mines$sp_list_commodities),
            selected = NULL,
            multiple = TRUE,
            options = list(placeholder = "All commodities")
          ),
          
          selectizeInput(
            "contaminant_filter",
            "Reported contaminant",
            choices = map_contaminant_choices,
            selected = NULL,
            multiple = TRUE,
            options = list(placeholder = "All contaminants")
          )
        ),
        
        mainPanel(
          width = 9,
          leafletOutput("map", height = 820),
          br(),
          uiOutput("mine_details"),
          br(),
          fluidRow(
            column(6, plotOutput("contaminant_bar", height = 360)),
            column(6, plotOutput("concern_bar", height = 360))
          ),
          br(),
          plotOutput("trend_plot", height = 300)
        )
      )
    ),
    
    tabPanel(
      "Contaminant profiles",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 3,
          
          selectInput(
            "profile_contaminant",
            "Contaminant",
            choices = profile_contaminant_choices,
            selected = default_profile_contaminant
          ),
          
          selectizeInput(
            "profile_mine_filter",
            "Mine filter",
            choices = character(0),
            selected = NULL,
            multiple = TRUE,
            options = list(placeholder = "All mines")
          ),
          
          selectInput(
            "profile_breakdown",
            "Yearly stacked profile",
            choices = c(
              "Concern / exceedance type" = "concern_type_clean",
              "Environment / location" = "environment_clean",
              "Source context" = "source_context_clean"
            ),
            selected = "concern_type_clean"
          ),
          
          hr(),
          
          helpText(
            paste(
              "The first yearly chart shows the total number",
              "of mentions of the selected contaminant."
            )
          ),
          
          helpText(
            paste(
              "The stacked chart shows how those yearly mentions",
              "are divided across the selected profile categories."
            )
          )
        ),
        
        mainPanel(
          width = 9,
          
          h3(
            textOutput("profile_title")
          ),
          
          uiOutput("profile_summary"),
          
          div(
            class = "profile-section-title",
            "Where is it reported?"
          ),
          
          fluidRow(
            column(
              6,
              
              div(
                class = "profile-donut-block",
                
                plotOutput(
                  "profile_environment_donut",
                  height = 395
                ),
                
                uiOutput(
                  "profile_environment_legend"
                )
              )
            ),
            
            column(
              6,
              
              div(
                class = "profile-donut-block",
                
                plotOutput(
                  "profile_source_donut",
                  height = 395
                ),
                
                uiOutput(
                  "profile_source_legend"
                )
              )
            )
          ),
          
          div(
            class = "profile-section-title",
            "How is the concern described?"
          ),
          
          plotOutput(
            "profile_concern_bar",
            height = 360
          ),
          
          div(
            class = "profile-section-title",
            "How does reporting change over time?"
          ),
          
          plotOutput(
            "profile_share_trend",
            height = 330
          ),
          
          br(),
          
          plotOutput(
            "profile_breakdown_trend",
            height = 450
          )
        )
      )
    ),
    
    tabPanel(
      "Records",
      br(),
      
      div(
        class = "records-filter-row",
        fluidRow(
          column(
            3,
            selectInput(
              "records_mine",
              "Mine",
              choices = c("All" = "", record_mine_choices),
              selected = ""
            )
          ),
          column(
            3,
            selectInput(
              "records_contaminant",
              "Contaminant",
              choices = c("All" = "", record_contaminant_choices),
              selected = ""
            )
          ),
          column(
            3,
            selectInput(
              "records_concern",
              "Concern type",
              choices = c("All" = "", record_concern_choices),
              selected = ""
            )
          ),
          column(
            3,
            selectInput(
              "records_environment",
              "Environment",
              choices = c("All" = "", record_environment_choices),
              selected = ""
            )
          )
        ),
        
        fluidRow(
          column(
            3,
            selectInput(
              "records_source",
              "Source context",
              choices = c("All" = "", record_source_choices),
              selected = ""
            )
          ),
          column(
            3,
            selectInput(
              "records_seasonality",
              "Seasonality",
              choices = c("All" = "", record_seasonality_choices),
              selected = ""
            )
          ),
          column(
            3,
            selectInput(
              "records_year",
              "Year",
              choices = c("All" = "", record_year_choices),
              selected = ""
            )
          ),
          column(
            3,
            br(),
            downloadButton(
              "download_filtered_records",
              "Download filtered CSV"
            )
          )
        )
      ),
      
      tags$p(
        class = "records-help",
        "The table includes a shortened source-chunk preview. Hover over the preview to read the full source chunk."
      ),
      
      DTOutput("occ_table")
    ),
    
    tabPanel(
      "Notes",
      br(),
      h4("About this app"),
      p("This app displays contaminant concerns extracted from British Columbia mine environmental monitoring reports using a natural language processing (NLP) pipeline. Each record represents a contaminant flagged as a concern in a specific passage of a report. The extracted concerns reflect what is reported in the source documents and have not been independently verified by the authors. While the NLP pipeline has been technically validated, individual records have not been manually checked. If you use findings from this app, we recommend spot-checking the corresponding source passages available in the ", tags$code("chunk_text"), " field of the downloadable dataset."),
      h4("Interpreting the records"),
      tags$ul(
        tags$li(tags$b("Record counts reflect reporting, not contamination severity."), " A mine with more records may simply have more detailed or repetitive reporting."),
        tags$li(tags$b("Data-quality limitation concerns may be overrepresented"), " because repeated laboratory disclaimers were sometimes extracted as concerns. You can exclude this concern type in the Records tab."),
        tags$li(tags$b("Detailed location and source-context fields are less accurate than their grouped equivalents."), " If your analysis relies on these fields, consider using the broader categories in the downloaded CSV (", tags$code("location_grouped"), ", ", tags$code("source_context_grouped"), ", ", tags$code("downstream_binary"), ") and reviewing supporting text for a sample of records."),
        tags$li(tags$b("Coverage may be incomplete for mines with many reports."), " Extraction stopped at 3,000 chunks per mine. The absence of a record does not mean a concern was absent from the reports."),
        tags$li(tags$b("Annual trends show counts of extracted mentions, not measured concentrations."), " Peaks may reflect changes in reporting volume rather than environmental change."),
        tags$li(tags$b("Contaminant profiles show reporting patterns across mines and years,"), " not concentration data or confirmed contamination trends.")
      ),
      hr(),
      h4("Using the app"),
      tags$ul(
        tags$li(tags$b("Map: "), "Circle size reflects the number of contamination concern mentions. Click a marker to see the top contaminants, concern types, and source contexts for that mine, and to load charts and annual trends below the map."),
        tags$li(tags$b("Contaminant profiles: "), "Select a contaminant to explore where it is reported, how the concern is described, and how reporting changes over time. Use the mine filter to focus on specific sites."),
        tags$li(tags$b("Records: "), "Filter and browse individual extracted records. Hover over the chunk-text preview to read the full source passage. Use the Download button to export the filtered records as a CSV.")
      ),
      hr(),
      h4("Data and code"),
      p("The full dataset (including grouped fields and the binary downstream indicator), field definitions, and pipeline code are available in the linked data and GitHub repositories. See the data paper for details on the extraction methodology and validation.")
    )
  )
)
# ============================================================
# Server
# ============================================================

server <- function(input, output, session) {
  
  selected_mine_id <- reactiveVal(NULL)
  
  filtered_mines <- reactive({
    df <- mines
    
    if (!is.null(input$mine_filter) &&
        length(input$mine_filter) > 0) {
      df <- df %>%
        filter(.data$mine_name %in% input$mine_filter)
    }
    
    if (!is.null(input$commodity_filter) &&
        length(input$commodity_filter) > 0) {
      df <- df %>%
        filter(
          has_selected_commodity(
            .data$sp_list_commodities,
            input$commodity_filter
          )
        )
    }
    
    if (!is.null(input$contaminant_filter) &&
        length(input$contaminant_filter) > 0) {
      selected_contaminants <- tolower(
        clean_txt(input$contaminant_filter)
      )
      
      contaminant_mine_ids <- occ %>%
        transmute(
          mine_id = trimws(as.character(mine_id)),
          contaminant = tolower(clean_txt(contaminant_clean))
        ) %>%
        filter(contaminant %in% selected_contaminants) %>%
        distinct(mine_id) %>%
        pull(mine_id)
      
      df <- df %>%
        filter(
          trimws(as.character(mine_id)) %in% contaminant_mine_ids
        )
    }
    
    df %>%
      filter(!is.na(.data$latitude), !is.na(.data$longitude))
  })
  
  output$map <- renderLeaflet({
    df <- filtered_mines()
    
    m <- leaflet() %>%
      addTiles() %>%
      setView(lng = -124.5, lat = 53.5, zoom = 5)
    
    if (nrow(df) == 0) {
      return(m)
    }
    
    df <- df %>%
      mutate(
        color = ifelse(.data$extraction_status == "Pass2/RAG complete", "#2c7fb8", "#fdae61"),
        popup = vapply(
          seq_len(nrow(.)),
          function(i) make_popup(.[i, ], occ),
          character(1)
        )
      )
    
    legend_counts <- c(100, 1000)
    
    legend_rows <- vapply(
      legend_counts,
      function(n) {
        radius <- marker_radius(n)
        diameter <- 2 * radius
        
        paste0(
          "<div class='map-legend-row'>",
          "<span style='",
          "display:inline-block;",
          "width:", diameter, "px;",
          "height:", diameter, "px;",
          "border-radius:50%;",
          "background:#2c7fb8;",
          "opacity:0.75;",
          "border:1px solid #2c7fb8;",
          "flex-shrink:0;",
          "'></span>",
          "<span>", mention_text(n), "</span>",
          "</div>"
        )
      },
      character(1)
    )
    
    legend_html <- HTML(
      paste0(
        "<div class='map-legend-box'>",
        "<div class='map-legend-title'>Number of mentions</div>",
        paste0(legend_rows, collapse = ""),
        "</div>"
      )
    )
    
    m %>%
      addCircleMarkers(
        data = df,
        lng = ~longitude,
        lat = ~latitude,
        layerId = ~mine_id,
        radius = ~marker_size,
        color = ~color,
        fillColor = ~color,
        fillOpacity = 0.75,
        stroke = TRUE,
        weight = 1,
        popup = ~popup,
        label = ~mine_name,
        popupOptions = popupOptions(maxWidth = 580, minWidth = 520)
      ) %>%
      addControl(
        html = legend_html,
        position = "bottomright"
      )
  })
  
  observeEvent(input$map_marker_click, {
    selected_mine_id(input$map_marker_click$id)
  })
  
  selected_mine <- reactive({
    id <- selected_mine_id()
    
    if (is.null(id)) {
      return(NULL)
    }
    
    mines %>% filter(as.character(.data$mine_id) == as.character(id)) %>% slice(1)
  })
  
  output$mine_details <- renderUI({
    row <- selected_mine()
    
    if (is.null(row) || nrow(row) == 0) {
      return(tags$div(
        style = "padding: 12px; background-color: #f7f7f7; border-radius: 6px;",
        tags$em("Click a mine marker to view details.")
      ))
    }
    
    complete <- row$extraction_status == "Pass2/RAG complete"
    
    full_commodity <- dash(row$sp_list_commodities)
    if (full_commodity == "—") full_commodity <- dash(row$commodities)
    
    other_commodities <- clean_commodity_list_without_primary(
      full_commodity,
      dash(row$sp_primary_commodity)
    )
    
    if (other_commodities == "") other_commodities <- "—"
    
    tags$div(
      style = "padding: 15px; background-color: #f7f7f7; border-radius: 8px; font-size: 15px;",
      
      tags$h3(dash(row$mine_name)),
      
      tags$p(tags$b("Extraction status: "), dash(row$extraction_status)),
      tags$p(tags$b("Primary commodity: "), dash(row$sp_primary_commodity)),
      tags$p(tags$b("Other commodities: "), other_commodities),
      tags$p(tags$b("Operator/owner: "), dash(row$operator_or_owner)),
      tags$p(tags$b("Operation status: "), dash(row$operation_status)),
      tags$p(tags$b("Operation years: "), dash(row$operation_years)),
      tags$p(tags$b("Coordinates: "), paste0(dash(row$latitude), ", ", dash(row$longitude))),
      tags$p(tags$b("Contamination concern mentions: "), dash(row$map_record_count)),
      HTML(pdf_source_display(row)),
      
      if (complete) {
        tags$div(
          tags$p(tags$b("Top environments: "), dash(row$top_environments)),
          tags$p(tags$b("Top source contexts: "), dash(row$top_source_contexts)),
          tags$p(tags$b("Dominant source context: "), dash(row$dominant_source_context)),
          tags$p(tags$b("Top contaminant × source associations: "), dash(row$top_contaminant_source_associations))
        )
      },
      
      tags$hr(),
      
      tags$p(tags$b("Mine summary: "), shorten(row$mine_summary, 700))
    )
  })
  
  output$contaminant_bar <- renderPlot({
    row <- selected_mine()
    
    if (is.null(row) || nrow(row) == 0) {
      plot.new()
      text(0.5, 0.5, "Click a mine marker", cex = 1.4)
      return()
    }
    
    if (row$extraction_status == "Pass2/RAG complete") {
      df <- occ %>% filter(as.character(.data$mine_id) == as.character(row$mine_id))
      bar_df <- make_share_data(
        df,
        "contaminant_clean",
        other_threshold = 0.01,
        invalid_to_other = TRUE,
        target_total = row$map_record_count
      )
      title <- paste("Contaminant mentions:", row$mine_name)
    } else {
      bar_df <- parse_top_string_to_share_data(
        row$top_contaminants_pass1,
        other_threshold = 0.01,
        invalid_to_other = TRUE,
        target_total = row$map_record_count
      )
      title <- paste("Preliminary contaminant mentions:", row$mine_name)
    }
    
    plot_share_bar(bar_df, title)
  })
  
  output$concern_bar <- renderPlot({
    row <- selected_mine()
    
    if (is.null(row) || nrow(row) == 0) {
      plot.new()
      text(0.5, 0.5, "Click a mine marker", cex = 1.4)
      return()
    }
    
    if (row$extraction_status == "Pass2/RAG complete") {
      df <- occ %>% filter(as.character(.data$mine_id) == as.character(row$mine_id))
      bar_df <- make_share_data(df, "concern_type_clean", other_threshold = 0.01)
      title <- paste("Concern type mentions:", row$mine_name)
    } else {
      bar_df <- parse_top_string_to_share_data(row$top_concern_types_pass1, other_threshold = 0.01)
      title <- paste("Preliminary concern type mentions:", row$mine_name)
    }
    
    plot_share_bar(bar_df, title)
  })
  
  output$trend_plot <- renderPlot({
    row <- selected_mine()
    
    if (is.null(row) || nrow(row) == 0) {
      plot.new()
      text(0.5, 0.5, "Click a mine marker to show annual trends", cex = 1.4)
      return()
    }
    
    df <- trends %>%
      filter(as.character(.data$mine_id) == as.character(row$mine_id)) %>%
      mutate(
        year = suppressWarnings(as.numeric(year)),
        n_records = suppressWarnings(as.numeric(n_records)),
        n_exceedance = suppressWarnings(as.numeric(n_exceedance)),
        n_exceedance_plot = ifelse(
          !is.na(n_exceedance) & n_exceedance > 0,
          n_exceedance,
          NA_real_
        )
      ) %>%
      filter(
        !is.na(year),
        n_records > 0
      ) %>%
      arrange(year) %>%
      mutate(
        year = factor(year, levels = sort(unique(year)))
      )
    
    if (nrow(df) == 0) {
      plot.new()
      text(0.5, 0.5, "No annual trend data available for this mine", cex = 1.4)
      return()
    }
    
    ggplot(df, aes(x = year)) +
      geom_col(
        aes(
          y = n_records,
          fill = "All extracted mentions"
        ),
        alpha = 0.7
      ) +
      geom_line(
        aes(
          y = n_exceedance_plot,
          group = 1,
          color = "Exceedance mentions"
        ),
        linewidth = 1.1,
        na.rm = TRUE
      ) +
      geom_point(
        aes(
          y = n_exceedance_plot,
          color = "Exceedance mentions"
        ),
        size = 2.8,
        na.rm = TRUE
      ) +
      scale_x_discrete(
        drop = TRUE
      ) +
      scale_fill_manual(
        values = c(
          "All extracted mentions" = "grey55"
        )
      ) +
      scale_color_manual(
        values = c(
          "Exceedance mentions" = "#2c7fb8"
        )
      ) +
      labs(
        title = paste(
          "Annual extracted evidence mentions:",
          row$mine_name
        ),
        subtitle = paste(
          "Trend source:",
          unique(df$trend_source)
        ),
        x = "Report year",
        y = "Number of extracted mentions",
        fill = NULL,
        color = NULL
      ) +
      guides(
        fill = guide_legend(order = 1),
        color = guide_legend(order = 2)
      ) +
      theme_minimal(base_size = 16) +
      theme(
        plot.title = element_text(
          face = "bold",
          size = 18
        ),
        axis.text = element_text(size = 13),
        axis.text.x = element_text(
          angle = 45,
          hjust = 1
        ),
        axis.title = element_text(size = 14),
        legend.position = "bottom",
        legend.box = "horizontal"
      )
  })
  
  # ==========================================================
  # Contaminant profile tab
  # ==========================================================
  
  observeEvent(
    input$profile_contaminant,
    {
      req(input$profile_contaminant)
      
      available_mines <- occ %>%
        transmute(
          contaminant_clean = clean_txt(contaminant_clean),
          mine_name = clean_txt(mine_name)
        ) %>%
        filter(
          contaminant_clean == input$profile_contaminant,
          mine_name != ""
        ) %>%
        distinct(mine_name) %>%
        arrange(mine_name) %>%
        pull(mine_name)
      
      current_selection <- isolate(
        input$profile_mine_filter
      )
      
      valid_selection <- intersect(
        current_selection,
        available_mines
      )
      
      updateSelectizeInput(
        session,
        "profile_mine_filter",
        choices = available_mines,
        selected = valid_selection,
        server = TRUE
      )
    },
    ignoreInit = FALSE
  )
  
  profile_base_occ <- reactive({
    df <- occ %>%
      mutate(
        contaminant_clean = clean_txt(contaminant_clean),
        mine_name = clean_txt(mine_name),
        year_num = year_num_from_any(year_clean)
      )
    
    if (!is.null(input$profile_mine_filter) && length(input$profile_mine_filter) > 0) {
      df <- df %>% filter(.data$mine_name %in% input$profile_mine_filter)
    }
    
    df
  })
  
  profile_contam_occ <- reactive({
    req(input$profile_contaminant)
    
    profile_base_occ() %>%
      filter(.data$contaminant_clean == input$profile_contaminant)
  })
  
  output$profile_title <- renderText({
    req(input$profile_contaminant)
    
    if (!is.null(input$profile_mine_filter) && length(input$profile_mine_filter) > 0) {
      paste0("Profile for ", input$profile_contaminant, " — selected mines")
    } else {
      paste0("Profile for ", input$profile_contaminant, " — all mines")
    }
  })
  
  output$profile_summary <- renderUI({
    df <- profile_contam_occ()
    
    if (nrow(df) == 0) {
      return(
        tags$div(
          class = "profile-summary-box",
          tags$em("No records are available for this selection.")
        )
      )
    }
    
    total_mentions <- nrow(df)
    
    mine_values <- clean_txt(df$mine_name)
    mine_values <- mine_values[mine_values != ""]
    n_mines <- length(unique(mine_values))
    
    top_mine <- get_top_profile_stat(df, "mine_name")
    top_environment <- get_top_profile_stat(df, "environment_clean")
    top_source <- get_top_profile_stat(df, "source_context_clean")
    top_concern <- get_top_profile_stat(df, "concern_type_clean")
    
    year_counts <- df %>%
      filter(!is.na(year_num)) %>%
      count(year_num, name = "n", sort = TRUE)
    
    all_year_counts <- profile_base_occ() %>%
      filter(!is.na(year_num)) %>%
      count(year_num, name = "all_n", sort = TRUE)
    
    if (nrow(year_counts) > 0) {
      peak_year_num <- year_counts$year_num[1]
      peak_year <- as.character(peak_year_num)
      peak_year_n <- year_counts$n[1]
      year_min <- min(year_counts$year_num)
      year_max <- max(year_counts$year_num)
      
      year_span <- ifelse(
        year_min == year_max,
        as.character(year_min),
        paste0(year_min, "–", year_max)
      )
      
      peak_year_all_n <- all_year_counts %>%
        filter(year_num == peak_year_num) %>%
        pull(all_n)
      
      if (length(peak_year_all_n) == 0) {
        peak_year_all_n <- NA_real_
      } else {
        peak_year_all_n <- peak_year_all_n[1]
      }
      
      peak_year_share <- ifelse(
        is.na(peak_year_all_n) || peak_year_all_n == 0,
        NA_real_,
        peak_year_n / peak_year_all_n
      )
    } else {
      peak_year_num <- NA_real_
      peak_year <- "No year data"
      peak_year_n <- 0
      peak_year_all_n <- NA_real_
      peak_year_share <- NA_real_
      year_span <- "No year data"
    }
    
    if (nrow(all_year_counts) > 0) {
      overall_peak_year <- as.character(all_year_counts$year_num[1])
      overall_peak_n <- all_year_counts$all_n[1]
    } else {
      overall_peak_year <- "No year data"
      overall_peak_n <- 0
    }
    
    pct_text <- function(x) {
      if (is.na(x)) "—" else fmt_pct(x)
    }
    
    reporting_context_sentence <- if (
      peak_year != "No year data" &&
      overall_peak_year != "No year data" &&
      peak_year == overall_peak_year
    ) {
      paste0(
        " The selected contaminant and overall concern reporting both peak in <b>",
        peak_year,
        "</b>, so the annual peak should be interpreted alongside the higher total reporting volume that year."
      )
    } else if (
      peak_year != "No year data" &&
      overall_peak_year != "No year data"
    ) {
      paste0(
        " The selected contaminant peaks in <b>",
        peak_year,
        "</b>, whereas overall concern reporting peaks in <b>",
        overall_peak_year,
        "</b>."
      )
    } else {
      ""
    }
    
    summary_sentence <- paste0(
      htmlEscape(input$profile_contaminant),
      " appears in <b>",
      total_mentions,
      "</b> extracted mentions across <b>",
      n_mines,
      "</b> mine",
      ifelse(n_mines == 1, "", "s"),
      ". It is reported most often at <b>",
      htmlEscape(top_mine$label),
      "</b>. Among classified records, the leading environment is <b>",
      htmlEscape(top_environment$label),
      "</b>, the leading source context is <b>",
      htmlEscape(top_source$label),
      "</b>, and the most frequent concern type is <b>",
      htmlEscape(top_concern$label),
      "</b>. Reporting spans <b>",
      year_span,
      "</b> and peaks in <b>",
      peak_year,
      "</b>",
      ifelse(
        is.na(peak_year_share),
        "",
        paste0(
          ", when it represents <b>",
          fmt_pct(peak_year_share),
          "</b> of all concern mentions"
        )
      ),
      ".",
      reporting_context_sentence
    )
    
    tags$div(
      class = "profile-summary-box",
      
      tags$div(
        class = "profile-summary-grid",
        
        tags$div(
          class = "profile-stat",
          tags$div(
            class = "profile-stat-value",
            format(total_mentions, big.mark = ",")
          ),
          tags$div(
            class = "profile-stat-label",
            "Total mentions"
          )
        ),
        
        tags$div(
          class = "profile-stat",
          tags$div(
            class = "profile-stat-value",
            n_mines
          ),
          tags$div(
            class = "profile-stat-label",
            "Mines represented"
          )
        ),
        
        tags$div(
          class = "profile-stat",
          tags$div(
            class = "profile-stat-value",
            top_mine$label
          ),
          tags$div(
            class = "profile-stat-label",
            paste0(
              "Top mine (",
              mention_text(top_mine$n),
              ")"
            )
          )
        ),
        
        tags$div(
          class = "profile-stat",
          tags$div(
            class = "profile-stat-value",
            peak_year
          ),
          tags$div(
            class = "profile-stat-label",
            paste0(
              "Peak year (",
              mention_text(peak_year_n),
              ")"
            )
          )
        )
      ),
      
      tags$div(
        class = "profile-summary-list",
        
        profile_summary_row(
          "Environment / location",
          top_environment$label,
          paste0(
            top_environment$n,
            " mentions · ",
            pct_text(top_environment$pct),
            " of classified records"
          )
        ),
        
        profile_summary_row(
          "Source context",
          top_source$label,
          paste0(
            top_source$n,
            " mentions · ",
            pct_text(top_source$pct),
            " of classified records"
          )
        ),
        
        profile_summary_row(
          "Concern / exceedance type",
          top_concern$label,
          paste0(
            top_concern$n,
            " mentions · ",
            pct_text(top_concern$pct),
            " of classified records"
          )
        ),
        
        profile_summary_row(
          "Reporting period",
          year_span,
          paste0(
            "Selected contaminant peak: ",
            peak_year,
            " (",
            peak_year_n,
            " mentions",
            ifelse(
              is.na(peak_year_share),
              "",
              paste0(" · ", fmt_pct(peak_year_share), " of all concerns")
            ),
            ")"
          )
        ),
        
        profile_summary_row(
          "Overall annual reporting",
          paste0(
            "Peak: ",
            overall_peak_year
          ),
          paste0(
            format(overall_peak_n, big.mark = ","),
            " total contaminant-concern mentions"
          )
        )
      ),
      
      tags$p(
        class = "profile-summary-text",
        HTML(summary_sentence)
      )
    )
  })
  
  output$profile_concern_bar <- renderPlot({
    df <- profile_contam_occ()
    bar_df <- make_share_data(
      df,
      "concern_type_clean",
      other_threshold = 0.01
    )
    plot_share_bar(
      bar_df,
      "Concern / exceedance type"
    )
  })
  
  output$profile_environment_donut <- renderPlot({
    plot_profile_donut(
      profile_contam_occ(),
      "environment_clean",
      "Environment / location",
      top_n = 4
    )
  })
  
  output$profile_source_donut <- renderPlot({
    plot_profile_donut(
      profile_contam_occ(),
      "source_context_clean",
      "Source context",
      top_n = 4
    )
  })
  
  output$profile_environment_legend <- renderUI({
    make_profile_donut_legend(
      profile_contam_occ(),
      "environment_clean",
      top_n = 4
    )
  })
  
  output$profile_source_legend <- renderUI({
    make_profile_donut_legend(
      profile_contam_occ(),
      "source_context_clean",
      top_n = 4
    )
  })
  
  output$profile_share_trend <- renderPlot({
    req(input$profile_contaminant)
    
    all_by_year <- profile_base_occ() %>%
      filter(!is.na(year_num), year_num >= PROFILE_START_YEAR) %>%
      count(
        year_num,
        name = "all_mentions"
      )
    
    selected_by_year <- profile_contam_occ() %>%
      filter(!is.na(year_num), year_num >= PROFILE_START_YEAR) %>%
      count(
        year_num,
        name = "selected_mentions"
      )
    
    df <- all_by_year %>%
      left_join(
        selected_by_year,
        by = "year_num"
      ) %>%
      mutate(
        selected_mentions = ifelse(
          is.na(selected_mentions),
          0,
          selected_mentions
        ),
        selected_share = ifelse(
          all_mentions > 0,
          selected_mentions / all_mentions,
          NA_real_
        ),
        selected_mentions_plot = ifelse(
          selected_mentions > 0,
          selected_mentions,
          NA_real_
        )
      ) %>%
      filter(all_mentions > 0) %>%
      arrange(year_num) %>%
      mutate(
        year_label = factor(
          year_num,
          levels = year_num
        )
      )
    
    if (nrow(df) == 0) {
      plot.new()
      text(
        0.5,
        0.5,
        "No yearly trend data available",
        cex = 1.4
      )
      return()
    }
    
    ggplot(
      df,
      aes(x = year_label)
    ) +
      geom_col(
        aes(
          y = all_mentions,
          fill = "All contaminant-concern mentions"
        ),
        width = 0.72,
        alpha = 0.75
      ) +
      geom_line(
        aes(
          y = selected_mentions_plot,
          group = 1,
          color = "Selected contaminant mentions"
        ),
        linewidth = 1.15,
        na.rm = TRUE
      ) +
      geom_point(
        aes(
          y = selected_mentions_plot,
          color = "Selected contaminant mentions"
        ),
        size = 3,
        na.rm = TRUE
      ) +
      geom_text(
        aes(
          y = selected_mentions_plot,
          label = ifelse(
            is.na(selected_mentions_plot),
            "",
            paste0(
              selected_mentions,
              " (",
              fmt_pct(selected_share),
              ")"
            )
          )
        ),
        vjust = -0.65,
        size = 3.8,
        color = "#2c7fb8",
        fontface = "bold",
        na.rm = TRUE
      ) +
      scale_fill_manual(
        values = c(
          "All contaminant-concern mentions" = "grey65"
        )
      ) +
      scale_color_manual(
        values = c(
          "Selected contaminant mentions" = "#2c7fb8"
        )
      ) +
      guides(
        fill = guide_legend(order = 1),
        color = guide_legend(order = 2)
      ) +
      labs(
        title = paste(
          "Annual reporting context:",
          input$profile_contaminant
        ),
        x = "Report year",
        y = "Number of mentions",
        fill = NULL,
        color = NULL,
        caption = paste(
          "Point labels show the selected-contaminant count",
          "and its share of all contaminant-concern mentions that year."
        )
      ) +
      theme_minimal(base_size = 16) +
      theme(
        plot.title = element_text(
          face = "bold",
          size = 18
        ),
        plot.subtitle = element_text(
          size = 13,
          color = "#666666"
        ),
        axis.text = element_text(size = 13),
        axis.text.x = element_text(
          angle = 45,
          hjust = 1
        ),
        axis.title = element_text(size = 14),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "bottom",
        legend.box = "horizontal",
        legend.text = element_text(size = 12),
        plot.caption = element_text(
          color = "#666666",
          hjust = 0
        )
      )
  })
  
  output$profile_breakdown_trend <- renderPlot({
    req(input$profile_contaminant)
    req(input$profile_breakdown)
    
    df <- profile_contam_occ()
    
    value_col <- input$profile_breakdown
    
    title_lookup <- c(
      "concern_type_clean" = "Yearly concern / exceedance profile",
      "environment_clean" = "Yearly environment / location profile",
      "source_context_clean" = "Yearly source-context profile"
    )
    
    comp_df <- make_yearly_composition(df, value_col, top_n = 6)
    
    plot_stacked_yearly_profile(
      comp_df,
      paste(title_lookup[[value_col]], "for", input$profile_contaminant)
    )
  })
  
  # ==========================================================
  # Records table
  # ==========================================================
  
  filtered_records <- reactive({
    df <- occ %>%
      mutate(
        mine_name = clean_txt(mine_name),
        contaminant_clean = clean_txt(contaminant_clean),
        concern_type_clean = clean_txt(concern_type_clean),
        environment_clean = clean_txt(environment_clean),
        source_context_clean = clean_txt(source_context_clean),
        seasonality_clean = clean_txt(seasonality_clean),
        year_clean = clean_txt(year_clean),
        chunk_text = clean_txt(chunk_text)
      )
    
    if (!is.null(input$records_mine) && input$records_mine != "") {
      df <- df %>% filter(.data$mine_name == input$records_mine)
    }
    
    if (!is.null(input$records_contaminant) && input$records_contaminant != "") {
      df <- df %>% filter(.data$contaminant_clean == input$records_contaminant)
    }
    
    if (!is.null(input$records_concern) && input$records_concern != "") {
      df <- df %>% filter(.data$concern_type_clean == input$records_concern)
    }
    
    if (!is.null(input$records_environment) && input$records_environment != "") {
      df <- df %>% filter(.data$environment_clean == input$records_environment)
    }
    
    if (!is.null(input$records_source) && input$records_source != "") {
      df <- df %>% filter(.data$source_context_clean == input$records_source)
    }
    
    if (!is.null(input$records_seasonality) && input$records_seasonality != "") {
      df <- df %>% filter(.data$seasonality_clean == input$records_seasonality)
    }
    
    if (!is.null(input$records_year) && input$records_year != "") {
      df <- df %>% filter(.data$year_clean == input$records_year)
    }
    
    df
  })
  
  output$download_filtered_records <- downloadHandler(
    filename = function() {
      paste0("filtered_contamination_records_", Sys.Date(), ".csv")
    },
    
    content = function(file) {
      selected_ids <- as.character(filtered_records()$occurrence_id)
      
      publication_data %>%
        filter(occurrence_id %in% selected_ids) %>%
        write_csv(file, na = "")
    }
  )
  
  output$occ_table <- renderDT({
    df <- filtered_records() %>%
      mutate(
        chunk_text = clean_txt(chunk_text),
        
        chunk_preview = ifelse(
          chunk_text == "",
          "—",
          ifelse(
            nchar(chunk_text) > 240,
            paste0(substr(chunk_text, 1, 240), "…"),
            chunk_text
          )
        ),
        
        chunk_preview = paste0(
          '<span title="',
          htmlEscape(chunk_text, attribute = TRUE),
          '">',
          htmlEscape(chunk_preview),
          "</span>"
        )
      )
    
    display_df <- df %>%
      select(
        mine_name,
        contaminant_clean,
        concern_type_clean,
        environment_clean,
        source_context_clean,
        seasonality_clean,
        year_clean,
        pdf_name,
        #page_number,
        #confidence,
        chunk_preview
      )
    
    names(display_df) <- c(
      "Mine",
      "Contaminant",
      "Concern type",
      "Environment",
      "Source context",
      "Seasonality",
      "Year",
      "PDF",
      #"Report page",
      #"Confidence",
      "Chunk text preview"
    )
    
    datatable(
      display_df,
      rownames = FALSE,
      selection = "single",
      escape = 1:8,
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        autoWidth = FALSE,
        columnDefs = list(
          #list(width = "420px", targets = 10)
          list(width = "420px", targets = 8)
        )
      )
    ) %>%
      formatStyle(
        "Chunk text preview",
        whiteSpace = "normal",
        lineHeight = "1.35",
        minWidth = "360px",
        maxWidth = "420px"
      )
  })
  
}

shinyApp(ui, server)