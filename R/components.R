# Reusable CV components -------------------------------------------------------
#
# Functions in this file turn normalized data frames from `load_cv_data()` into
# Markdown or HTML fragments. They write fragments with `cat()` because the Rmd
# chunks use `results = "asis"`.

print_section <- function(cv, section_id) {
  standard_template <- "
### {title}

{loc}

{institution}

{timeline}

{description_bullets}



"

  section_data <- dplyr::filter(cv$entries_data, section == section_id)
  if (nrow(section_data) == 0L) {
    stop("No CV entries found for section: ", section_id, call. = FALSE)
  }

  section_data <- section_data |>
    dplyr::mutate(
      dplyr::across(
        c(loc, institution, timeline),
        ~ dplyr::if_else(is.na(.x) | .x == "NA", "N/A", as.character(.x))
      )
    )

  inline_metadata_sections <- c(
    "dry_skills", "wet_skills", "academic_articles", "conferences"
  )

  if (section_id %in% inline_metadata_sections) {
    section_data <- section_data |>
      dplyr::mutate(
        inline_metadata = dplyr::if_else(
          section %in% c("dry_skills", "wet_skills"),
          stringr::str_replace(
            institution,
            stringr::fixed("__Keywords:__"),
            "<strong>Keywords:</strong>"
          ),
          institution
        )
      )

    template <- "
### {title}

{inline_metadata}

N/A

N/A

{description_bullets}



"
  } else {
    template <- standard_template
  }

  cat(as.character(glue::glue_data(section_data, template)), sep = "\n\n")
  invisible(cv)
}

split_description_bullets <- function(text) {
  # Convert the Markdown bullet string stored in the data model into one item
  # per element for the custom industry HTML renderer.
  text |>
    stringr::str_remove("^- ") |>
    stringr::str_split("\n- ", simplify = FALSE) |>
    unlist(use.names = FALSE) |>
    stringr::str_trim() |>
    purrr::discard(~ !nzchar(.x))
}

print_academic_experience <- function(cv) {
  # The academic CV retains every experience row flagged for that variant.
  experience <- cv$experience |>
    dplyr::filter(academic) |>
    dplyr::mutate(division = dplyr::coalesce(division, ""))

  template <- "
### {title}

{institution}

<span class='experience-division'>{division}</span>

{location}

{timeline}

{description_bullets}



"

  cat(as.character(glue::glue_data(experience, template)), sep = "\n\n")
  invisible(cv)
}

print_industry_experience <- function(cv, ids = NULL) {
  # `ids` controls both selection and display order for the concise CV.
  experience <- cv$experience |>
    dplyr::filter(industry)

  if (!is.null(ids)) {
    experience <- experience |>
      dplyr::filter(id %in% ids) |>
      dplyr::mutate(display_order = match(id, ids)) |>
      dplyr::arrange(display_order)
  } else {
    experience <- experience |>
      dplyr::arrange(dplyr::desc(start_year))
  }

  for (row in seq_len(nrow(experience))) {
    bullets <- split_description_bullets(experience$description_bullets[row])
    bullet_limit <- as.integer(experience$max_industry_bullets[row])
    if (!is.na(bullet_limit) && bullet_limit > 0L) {
      bullets <- head(bullets, bullet_limit)
    }

    bullet_html <- paste0(
      "<li>", htmltools::htmlEscape(bullets), "</li>",
      collapse = ""
    )

    division_html <- ""
    if (!is.na(experience$division[row]) && nzchar(experience$division[row])) {
      division_html <- glue::glue(
        "<p class='division'>{htmltools::htmlEscape(experience$division[row])}</p>"
      )
    }

    cat(glue::glue(
      "<article class='experience-item'>",
      "<div class='item-heading'>",
      "<div><h3>{htmltools::htmlEscape(experience$title[row])}</h3>",
      "<p class='institution'>{htmltools::htmlEscape(experience$institution[row])}</p>",
      "{division_html}</div>",
      "<div class='item-meta'><span>{htmltools::htmlEscape(experience$timeline[row])}</span>",
      "<span>{htmltools::htmlEscape(experience$location[row])}</span></div>",
      "</div><ul>{bullet_html}</ul></article>"
    ))
  }

  invisible(cv)
}

print_academic_publications <- function(cv) {
  # Preserve publication categories while ordering entries newest first.
  publications <- cv$publications |>
    dplyr::arrange(dplyr::desc(year), industry_order, title)

  for (category in unique(publications$category)) {
    category_data <- dplyr::filter(publications, category == !!category)
    cat("### ", category, "\n\n", sep = "")

    lines <- glue::glue_data(
      category_data,
      "- {year} | _{journal}_ | [{title}](https://doi.org/{doi}) | {author_role}"
    )
    cat(as.character(lines), sep = "\n")
    cat("\n\n")
  }

  invisible(cv)
}

print_industry_publications <- function(cv) {
  # Summarize the complete record, then show the curated lead-author subset in
  # conventional citation format. Citation authors are stored as plain text;
  # only the CV owner's name and equal-contribution markers are styled here.
  all_publications <- cv$publications
  publications <- cv$publications |>
    dplyr::filter(industry_selected) |>
    dplyr::arrange(dplyr::desc(year), industry_order, title)

  first_author_count <- sum(all_publications$author_role == "First author")
  co_first_author_count <- sum(all_publications$author_role == "Co-first author")
  pluralize_articles <- function(count) {
    if (identical(count, 1L)) "article" else "articles"
  }

  cat(glue::glue(
    "<p class='publication-summary'>{nrow(all_publications)} peer-reviewed publications · ",
    "{first_author_count} first-author {pluralize_articles(first_author_count)} · ",
    "{co_first_author_count} co-first-author {pluralize_articles(co_first_author_count)}</p>"
  ))

  for (row in seq_len(nrow(publications))) {
    doi_url <- paste0("https://doi.org/", publications$doi[row])
    authors_html <- publications$citation_authors[row] |>
      htmltools::htmlEscape() |>
      stringr::str_replace_all(stringr::fixed("*"), "<sup>&ast;</sup>") |>
      stringr::str_replace(
        stringr::fixed("Albert Fradera-Sola"),
        "<strong>Albert Fradera-Sola</strong>"
      ) |>
      stringr::str_replace(stringr::fixed("et al."), "<em>et al.</em>")

    cat(glue::glue(
      "<article class='publication-item'>",
      "<p>{authors_html} ",
      "<a href='{doi_url}'>{htmltools::htmlEscape(publications$title[row])}</a>. ",
      "<em>{htmltools::htmlEscape(publications$journal[row])}</em> ",
      "({publications$year[row]}).</p>",
      "<p class='contribution'>{htmltools::htmlEscape(publications$contribution[row])}</p>",
      "</article>"
    ))
  }

  if (any(publications$equal_contribution, na.rm = TRUE)) {
    cat("<p class='publication-note'><sup>&ast;</sup> Equal contribution.</p>")
  }

  invisible(cv)
}

print_industry_skills <- function(cv) {
  # Each skill has a capability statement plus a compact tools line.
  skills <- cv$industry_skills |>
    dplyr::arrange(display_order)

  cat("<div class='skills-grid'>")
  for (row in seq_len(nrow(skills))) {
    cat(glue::glue(
      "<div class='skill-group'><h3>{htmltools::htmlEscape(skills$category[row])}</h3>",
      "<div class='skill-detail'>",
      "<p class='skill-capability'>{htmltools::htmlEscape(skills$capability[row])}</p>",
      "<p class='skill-tools'><strong>Tools:</strong> ",
      "{htmltools::htmlEscape(skills$tools[row])}</p></div></div>"
    ))
  }
  cat("</div>")

  invisible(cv)
}

print_industry_education <- function(cv) {
  # The industry layout uses a compact institution/location/date grid.
  education <- cv$entries_data |>
    dplyr::filter(section == "education") |>
    dplyr::arrange(dplyr::desc(end_year)) |>
    dplyr::mutate(
      industry_institution = dplyr::recode(
        loc,
        "University of Vic" = "UVic University",
        "University of Barcelona" = "UB University",
        .default = loc
      )
    )

  cat("<div class='education-list'>")
  for (row in seq_len(nrow(education))) {
    education_period <- paste(education$start[row], education$end[row], sep = " - ")
    cat(glue::glue(
      "<div class='education-item'><div><h3>{htmltools::htmlEscape(education$title[row])}</h3>",
      "<div class='education-meta-row'>",
      "<p class='education-institution'>{htmltools::htmlEscape(education$industry_institution[row])}</p>",
      "<p class='education-location'>{htmltools::htmlEscape(education$institution[row])}</p>",
      "</div></div>",
      "<span class='education-timeline'>{htmltools::htmlEscape(education_period)}</span></div>"
    ))
  }
  cat("</div>")

  invisible(cv)
}

print_text_block <- function(cv, label) {
  text <- cv$text_blocks |>
    dplyr::filter(loc == label) |>
    dplyr::pull(text)

  if (length(text) != 1L) {
    stop("Expected one text block named: ", label, call. = FALSE)
  }

  cat(text)
  invisible(cv)
}

print_skill_bars <- function(skills, out_of = 5) {
  # Render the numeric skill tables as CSS gradients for the academic sidebar.
  template <- "
<div class='skill-bar' style='background:linear-gradient(to right,
  #262626 {width_percent}%, #969696 {width_percent}% 100%)'><span>{skill}</span><span class='skill-level'>{level}/{out_of}</span></div>"

  skills |>
    dplyr::mutate(width_percent = round(100 * as.numeric(level) / out_of)) |>
    glue::glue_data(template) |>
    as.character() |>
    cat()

  invisible(skills)
}

print_coding_skills <- function(cv) print_skill_bars(cv$skills)
print_language_skills <- function(cv) print_skill_bars(cv$spoken)
print_proteomics_skills <- function(cv) print_skill_bars(cv$proteomics)
print_genomics_skills <- function(cv) print_skill_bars(cv$genomics)

print_skill_legend <- function(left_label = "Beginner", right_label = "Expert") {
  cat(glue::glue(
    "<div class='skill-legend'><span>1 - {left_label}</span>",
    "<span>{right_label} - 5</span></div>"
  ))
}

print_wordcloud <- function(cv) {
  # Build the academic word cloud from CV descriptions and publication
  # abstracts. A fixed seed makes its layout reproducible across renders.
  sections <- c("education", "conferences")
  entry_descriptions <- cv$entries_data |>
    dplyr::filter(section %in% sections) |>
    dplyr::pull(description_bullets)
  descriptions <- c(entry_descriptions, cv$experience$description_bullets)

  text <- iconv(
    c(descriptions, cv$abstracts$abstract),
    from = "ISO-8859-1",
    to = "UTF-8"
  )

  documents <- tm::Corpus(tm::VectorSource(text))
  replace_with_space <- tm::content_transformer(
    function(value, pattern) gsub(pattern, " ", value)
  )

  for (pattern in c("/", "@", "\\|")) {
    documents <- tm::tm_map(documents, replace_with_space, pattern)
  }

  stopwords <- c(
    "using", "however", "one", "thesis", "based", "either", "thus",
    "aberacuk", "naf", "project", "also", "firstauthor", "falk",
    "coauthor", "phd", "spp", "can", "gos", "esc", "year", "pot",
    "might", "scientific", "remains", "par", "pol", "vivo", "paper",
    "furthermore", "play", "butter", "https", "erasmus", "known",
    "estimated", "two", "talk", "potential", "majority", "show",
    "study", "discussed", "four", "leads", "studies"
  )

  documents <- documents |>
    tm::tm_map(tm::content_transformer(tolower)) |>
    tm::tm_map(tm::removeNumbers) |>
    tm::tm_map(tm::removeWords, tm::stopwords("english")) |>
    tm::tm_map(tm::removeWords, stopwords) |>
    tm::tm_map(tm::removePunctuation) |>
    tm::tm_map(tm::stripWhitespace)

  matrix <- as.matrix(tm::TermDocumentMatrix(documents))
  frequencies <- sort(rowSums(matrix), decreasing = TRUE)

  set.seed(666)
  wordcloud::wordcloud(
    words = names(frequencies),
    freq = frequencies,
    min.freq = 1,
    max.words = 200,
    random.order = FALSE,
    rot.per = 0.35,
    colors = RColorBrewer::brewer.pal(8, "Blues")[4:8]
  )
}
