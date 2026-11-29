# CV network -------------------------------------------------------------------
#
# The network is generated entirely from local data and vendored JavaScript so
# HTML and PDF builds do not depend on a live website or a network connection.

combination_indices <- function(count) {
  # Return every unique pair of row indices for a group of overlapping entries.
  if (count < 2L) {
    return(dplyr::tibble(a = integer(), b = integer()))
  }

  repetitions <- (count:1) - 1L
  dplyr::tibble(
    a = rep(seq_len(count), times = repetitions),
    b = purrr::flatten_int(purrr::map(repetitions, ~ tail(seq_len(count), .x)))
  )
}

build_network_edges <- function(positions) {
  # Two edge types encode distinct meanings:
  # - sequence: consecutive education or career steps (solid in JavaScript)
  # - overlap: entries active in the same calendar year (dashed in JavaScript)
  current_year <- lubridate::year(Sys.Date())

  overlap_edges <- positions |>
    dplyr::select(id, start_year, end_year) |>
    dplyr::mutate(
      start_year = pmin(start_year, current_year),
      end_year = pmin(end_year, current_year)
    ) |>
    purrr::pmap_dfr(function(id, start_year, end_year) {
      dplyr::tibble(year = seq.int(start_year, end_year), id = id)
    }) |>
    dplyr::group_by(year) |>
    tidyr::nest(ids_for_year = c(id)) |>
    purrr::pmap_dfr(function(year, ids_for_year) {
      combinations <- combination_indices(nrow(ids_for_year))
      if (nrow(combinations) == 0L) {
        return(dplyr::tibble(
          year = integer(),
          source = integer(),
          target = integer()
        ))
      }

      dplyr::transmute(
        combinations,
        year = year,
        source = ids_for_year$id[a],
        target = ids_for_year$id[b]
      )
    }) |>
    dplyr::group_by(source, target) |>
    dplyr::summarise(
      year = max(year),
      overlap_years = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::mutate(edge_type = "overlap")

  sequence_edges <- positions |>
    dplyr::mutate(
      section_key = section |>
        stringr::str_replace_all("_", " ") |>
        stringr::str_to_lower()
    ) |>
    dplyr::filter(section_key %in% c("education", "research positions")) |>
    dplyr::group_by(section_key) |>
    dplyr::arrange(start_year, end_year, id, .by_group = TRUE) |>
    dplyr::transmute(
      raw_source = id,
      raw_target = dplyr::lead(id),
      year = dplyr::lead(start_year),
      overlap_years = 0L,
      edge_type = "sequence"
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(!is.na(raw_target)) |>
    dplyr::mutate(
      source = pmin(raw_source, raw_target),
      target = pmax(raw_source, raw_target)
    ) |>
    dplyr::select(source, target, year, overlap_years, edge_type)

  # Prefer the sequence edge when a pair is also connected through a shared
  # year. This avoids drawing a solid and a dashed line on top of each other.
  overlap_edges <- overlap_edges |>
    dplyr::anti_join(
      dplyr::select(sequence_edges, source, target),
      by = c("source", "target")
    )

  dplyr::bind_rows(overlap_edges, sequence_edges)
}

network_section_palette <- function() {
  # Keep colors stable across variants; labels not present in a variant are
  # simply omitted from that variant's legend.
  c(
    "Research Positions" = "#1f4e79",
    "Education" = "#7a5195",
    "Publications" = "#c94c4c",
    "Academic Articles" = "#c94c4c",
    "Conferences" = "#d79a28",
    "Dry Skills" = "#6c5b8f",
    "Wet Skills" = "#4f8f5b"
  )
}

network_section_labels <- function() {
  c(
    "Research Positions" = "Experience",
    "Education" = "Education",
    "Publications" = "Papers",
    "Academic Articles" = "Publication groups",
    "Conferences" = "Conferences & courses",
    "Dry Skills" = "Computational projects",
    "Wet Skills" = "Experimental skills"
  )
}

build_cv_network <- function(entries) {
  # Serialize normalized entries, inline the local D3 renderer, and add the
  # category legend. Inlining is required for a self-contained PDF render.
  positions <- entries |>
    dplyr::mutate(
      id = dplyr::row_number(),
      title = stringr::str_remove_all(title, "(\\(.+?\\))|(\\[)|(\\])"),
      section = section |>
        stringr::str_replace_all("_", " ") |>
        stringr::str_to_title()
    )

  sections <- unique(positions$section)
  palette <- network_section_palette()
  labels <- network_section_labels()
  missing_sections <- setdiff(sections, names(palette))
  if (length(missing_sections) > 0L) {
    stop(
      "Missing network color for section(s): ",
      paste(missing_sections, collapse = ", "),
      call. = FALSE
    )
  }

  section_colors <- palette[sections]
  network_data <- list(
    nodes = dplyr::select(positions, id, title, section),
    edges = build_network_edges(positions),
    colors = as.list(section_colors)
  ) |>
    jsonlite::toJSON(auto_unbox = TRUE, na = "null")

  d3_path <- file.path("assets", "js", "vendor", "d3.v5.16.0.min.js")
  renderer_path <- file.path("assets", "js", "cv_network.js")
  required_files <- c(d3_path, renderer_path)
  missing_files <- required_files[!file.exists(required_files)]

  if (length(missing_files) > 0L) {
    stop("Missing network asset(s): ", paste(missing_files, collapse = ", "), call. = FALSE)
  }

  d3_script <- readr::read_file(d3_path)
  renderer_script <- readr::read_file(renderer_path)

  legend_html <- purrr::map2_chr(
    sections,
    unname(section_colors),
    ~ glue::glue(
      "<span class='network-legend-item'>",
      "<span class='network-legend-swatch' style='background:{.y}'></span>",
      "{htmltools::htmlEscape(labels[[.x]])}</span>"
    )
  ) |>
    paste(collapse = "")

  glue::glue(
    "<div class='cv-network'>",
    "<script id='data_for_network' type='application/json'>{network_data}</script>",
    "<script>{d3_script}</script>",
    "<svg id='cv_network_viz' aria-label='CV timeline network'></svg>",
    "<script>{renderer_script}</script>",
    "<div class='network-legend'>{legend_html}</div>",
    "</div>"
  ) |>
    as.character() |>
    cat()

  invisible(entries)
}
