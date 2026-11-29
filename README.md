# Albert Fradera-Sola CV

This repository generates two CV variants from shared local data:

| Variant | Purpose | Template | Default output |
| --- | --- | --- | --- |
| `academic` | Comprehensive academic record | `cv.Rmd` | `output/YYYYMMDD_cv_academic.{html,pdf}` |
| `industry` | Concise, impact-oriented applications | `cv_industry.Rmd` | `output/YYYYMMDD_cv_industry.{html,pdf}` |

Both variants produce a self-contained HTML file and an A4 PDF. The repository
owns its data loading, formatting, and career-network code; it does not depend
on the discontinued `datadrivencv` package or on the old online network.

## Quick start in Positron or RStudio

Open `CV.Rproj`, then run the following commands from the repository root.
The project file is convenient but not required; its main purpose is to make
the working directory and session settings predictable.

Restore the recorded R environment after the first clone, or after
`renv.lock` changes:

```r
install.packages("renv") # only when renv is not already installed
renv::restore()
```

Render the academic CV:

```r
Sys.setenv(CV_VARIANT = "academic")
Sys.unsetenv(c("CV_RENDER_DATE", "CV_OUTPUT_STEM"))
source("render_cv.R")
```

Render the industry CV:

```r
Sys.setenv(CV_VARIANT = "industry")
Sys.unsetenv(c("CV_RENDER_DATE", "CV_OUTPUT_STEM"))
source("render_cv.R")
```

Render both variants:

```r
Sys.setenv(CV_VARIANT = "all")
Sys.unsetenv(c("CV_RENDER_DATE", "CV_OUTPUT_STEM"))
source("render_cv.R")
```

Generated files are written to `output/` and are tracked so the current CVs are
available without rebuilding the project. Review the rendered PDFs before
committing them. The renderer stops when the active package library differs
from `renv.lock`; run `renv::restore()` if that happens.

## Optional build settings

`render_cv.R` reads the following environment variables:

| Variable | Accepted value | Default |
| --- | --- | --- |
| `CV_VARIANT` | `academic`, `industry`, or `all` | `academic` |
| `CV_RENDER_DATE` | ISO date (`YYYY-MM-DD`) | Current date |
| `CV_OUTPUT_STEM` | Filename without an extension | Date and variant |
| `PAGEDOWN_BROWSER` | Chrome/Chromium executable path | Auto-detected Chrome |

A custom output stem can only be used with one variant. For example:

```r
Sys.setenv(
  CV_VARIANT = "academic",
  CV_RENDER_DATE = "2025-03-29",
  CV_OUTPUT_STEM = "20250329_cv_academic_rebuilt"
)
source("render_cv.R")
```

On macOS, Google Chrome is detected automatically at its standard application
path. If Chrome is installed elsewhere, set `PAGEDOWN_BROWSER` explicitly.

## Where content lives

All CSV files begin with one documentation row followed by the actual header.
The loader deliberately skips that first row, so preserve this convention when
editing or adding data.

| File | Content and consumers |
| --- | --- |
| `data/experience.csv` | Shared professional experience; variant flags and industry bullet limits control what is shown |
| `data/publications.csv` | Complete publication record, industry selection, contribution summaries, and publication network nodes |
| `data/entries.csv` | Academic education, projects, conferences, skills, and other comprehensive sections |
| `data/text_blocks.csv` | Profile and introductory prose for both variants |
| `data/industry_skills.csv` | Industry technical-expertise capability statements and tools |
| `data/skills/*.csv` | Academic skill bars and language proficiency |
| `data/abstracts.csv` | Source text for the academic word cloud |

The industry template explicitly chooses and orders its featured experience in
`cv_industry.Rmd`. The complete career network is broader: it combines all
education, experience, and publication records. The academic network combines
the comprehensive entries with the shared experience table.

## Repository structure

```text
CV/
├── cv.Rmd                  # Academic document structure
├── cv_industry.Rmd         # Industry document structure
├── render_cv.R             # Single build entry point
├── R/
│   ├── data.R              # CSV loading and normalization
│   ├── components.R        # Academic and industry section renderers
│   └── network.R           # Network data, edges, palette, and HTML wrapper
├── data/                   # Editable CV content
├── assets/
│   ├── css/                # Variant-specific page styling
│   ├── images/             # Portrait and academic package graphics
│   ├── icons/              # Local profile icons
│   ├── js/                 # Local network renderer and vendored D3
│   └── vendor/fontawesome/ # Local icon CSS and fonts
├── references/             # Deliberately retained comparison PDF
├── output/                 # Generated HTML and PDF deliverables; tracked
├── renv.lock               # Reproducible package versions
└── renv/                   # renv activation and settings
```

The JavaScript and font dependencies are vendored so PDF generation does not
require internet access. Do not remove the webfont files merely because their
names do not appear in the R Markdown files: Font Awesome loads them indirectly
from its CSS.

## Updating the CV

1. Edit the relevant CSV rather than hard-coding recurring content in a
   template.
2. Keep identifiers stable in `experience.csv`; the industry template uses
   them to choose and order featured roles.
3. Use the selection/order columns in `publications.csv` and
   `industry_skills.csv` for industry-specific curation.
4. Render the affected variant and inspect every PDF page, including page
   breaks, the sidebar, icons, and the career network.
5. If dependencies changed intentionally, run `renv::snapshot()` and review the
   resulting `renv.lock` diff before committing it.

## Troubleshooting

- **The renderer reports an unsynchronized environment:** run
  `renv::restore()` and render again.
- **Chrome cannot be found:** set `PAGEDOWN_BROWSER` to the full executable
  path, then rerun `source("render_cv.R")`.
- **A custom stem fails with `CV_VARIANT = "all"`:** unset
  `CV_OUTPUT_STEM`, or render one variant at a time.
- **A CSV column appears shifted or missing:** verify that the file still has
  exactly one documentation row before its header.
- **The output uses an unexpected old date or name:** clear retained session
  settings with `Sys.unsetenv(c("CV_RENDER_DATE", "CV_OUTPUT_STEM"))`.
