# Data loading and normalization ------------------------------------------------
#
# Every repository CSV starts with one human-readable documentation row. The
# real header is therefore read with `skip = 1`; keep this convention when
# adding or replacing data files.

read_cv_csv <- function(path) {
  if (!file.exists(path)) {
    stop("Missing CV data file: ", path, call. = FALSE)
  }

  readr::read_csv(path, skip = 1, show_col_types = FALSE)
}

extract_year <- function(dates) {
  # Missing/open-ended dates sort after completed entries. The future sentinel
  # is capped to the current year before network edges are calculated.
  years <- stringr::str_extract(as.character(dates), "(20|19)[0-9]{2}")
  years[is.na(years)] <- lubridate::year(Sys.Date()) + 10L
  as.integer(years)
}

parse_entry_date <- function(dates) {
  # Parse the heterogeneous month/year strings used by the comprehensive data.
  months <- stringr::str_extract(
    as.character(dates),
    "(\\w+|\\d+)(?=(\\s|\\/|-)(20|19)[0-9]{2})"
  )
  months[is.na(months)] <- "1"

  lubridate::dmy(paste("1", months, extract_year(dates), sep = "-"))
}

prepare_entries <- function(entries) {
  # Normalize the broad academic source table into printable text and dates.
  description_columns <- grep("^description_", names(entries), value = TRUE)

  entries |>
    tidyr::unite(
      "description_bullets",
      dplyr::all_of(description_columns),
      sep = "\n- ",
      na.rm = TRUE
    ) |>
    dplyr::mutate(
      # Convert legacy HTML-separated subitems into proper Markdown bullets.
      description_bullets = stringr::str_replace_all(
        description_bullets,
        "<br>\\s*-\\s*",
        "\n- "
      ),
      description_bullets = dplyr::if_else(
        description_bullets == "",
        "",
        paste0("- ", description_bullets)
      ),
      start = dplyr::na_if(as.character(start), "NULL"),
      end = dplyr::na_if(as.character(end), "NULL"),
      start_year = extract_year(start),
      end_year = extract_year(end),
      timeline = dplyr::case_when(
        is.na(start) & is.na(end) ~ "N/A",
        is.na(start) ~ end,
        is.na(end) ~ paste("Current", "-", start),
        TRUE ~ paste(end, "-", start)
      )
    ) |>
    dplyr::arrange(dplyr::desc(parse_entry_date(end)))
}

prepare_experience <- function(experience) {
  # Normalize the shared experience table used by both CV variants.
  description_columns <- grep("^description_", names(experience), value = TRUE)

  experience |>
    tidyr::unite(
      "description_bullets",
      dplyr::all_of(description_columns),
      sep = "\n- ",
      na.rm = TRUE
    ) |>
    dplyr::mutate(
      description_bullets = dplyr::if_else(
        description_bullets == "",
        "",
        paste0("- ", description_bullets)
      ),
      timeline = dplyr::case_when(
        is.na(end) | end == "Current" ~ paste(start, "- Present"),
        TRUE ~ paste(start, "-", end)
      ),
      start_year = extract_year(start),
      end_year = dplyr::if_else(
        is.na(end) | end == "Current",
        lubridate::year(Sys.Date()) + 10L,
        extract_year(end)
      )
    ) |>
    dplyr::arrange(dplyr::desc(start_year))
}

experience_for_network <- function(experience) {
  # Map experience rows to the common schema expected by `build_cv_network()`.
  experience |>
    dplyr::transmute(
      section = "research_positions",
      title,
      loc = institution,
      institution = location,
      start,
      end,
      description_bullets,
      start_year,
      end_year,
      timeline
    )
}

publications_for_network <- function(publications) {
  # Represent each paper as a one-year node in the career network.
  publications |>
    dplyr::transmute(
      section = "publications",
      title,
      loc = journal,
      institution = journal,
      start = as.character(year),
      end = as.character(year),
      description_bullets = contribution,
      start_year = as.integer(year),
      end_year = as.integer(year),
      timeline = as.character(year)
    )
}

load_cv_data <- function(data_dir = "data", variant = "academic") {
  # Load all source tables once, then assemble the variant-specific network.
  skills_dir <- file.path(data_dir, "skills")

  valid_variants <- c("academic", "industry")
  if (!variant %in% valid_variants) {
    stop(
      "Unknown CV variant: ", variant,
      ". Expected one of: ", paste(valid_variants, collapse = ", "),
      call. = FALSE
    )
  }

  cv <- list(
    entries_data = read_cv_csv(file.path(data_dir, "entries.csv")),
    experience = read_cv_csv(file.path(data_dir, "experience.csv")),
    publications = read_cv_csv(file.path(data_dir, "publications.csv")),
    industry_skills = read_cv_csv(file.path(data_dir, "industry_skills.csv")),
    text_blocks = read_cv_csv(file.path(data_dir, "text_blocks.csv")),
    abstracts = read_cv_csv(file.path(data_dir, "abstracts.csv")),
    skills = read_cv_csv(file.path(skills_dir, "coding.csv")),
    spoken = read_cv_csv(file.path(skills_dir, "spoken_languages.csv")),
    proteomics = read_cv_csv(file.path(skills_dir, "proteomics.csv")),
    genomics = read_cv_csv(file.path(skills_dir, "genomics.csv"))
  )

  cv$entries_data <- prepare_entries(cv$entries_data)
  cv$experience <- prepare_experience(cv$experience)
  if (variant == "industry") {
    cv$network_entries <- dplyr::bind_rows(
      dplyr::filter(cv$entries_data, section == "education"),
      experience_for_network(cv$experience),
      publications_for_network(cv$publications)
    )
  } else {
    cv$network_entries <- dplyr::bind_rows(
      dplyr::filter(cv$entries_data, section != "research_positions"),
      experience_for_network(cv$experience)
    )
  }
  cv
}
