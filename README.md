---
---
---

# prepR

prepR is an internal R package developed by Madeline Arnold for the UC Berkeley Graduate Division Institutional Research (IR) team. prepR functions help to standardize and automate the preparation of survey responses, metadata, and institutional data for the Graduate Division's data dashboards and comprehensive survey question catalogs.

## Why prepR?

Transforming survey data into clean, contextual, summarized datasets for visualization involves complex, recurring steps across multiple instruments and administrations. prepR addresses the challenges of this complex workflow so we can:

- Create shared logic and eliminate repetitive code, making it easier to make updates and fix bugs

- Empower analysts to pick and choose functions from modular pipelines across different projects

- Deliver results to users more quickly

- Reproduce prior analyses or data outputs, allowing discrete locations for raw and processed files

- Collaborate, validate, and improve code

## Installation

You can install `prepR` directly from GitHub:

``` r
# devtools::install_github("your-org/prepR")
```

## Core Pipelines

The functions in `prepR` are organized into four sequential pipelines, plus a few general-purpose utilities.

### 1. Survey Metadata (`varinfo`) Pipeline

Maintains the cumulative variable metadata table (`varinfo`) across survey administrations, flags variables for display, and exports slimmed tables for dashboards and catalogs.

1.  `load_survey_column_info()` extracts variable names and question text from a raw Qualtrics survey response CSV for a new administration.

2.  `join_varinfo()` runs a two-pass join (fuzzy match on question text, then exact coalesce join on variable name) to merge new variables into the cumulative `varinfo`.

3.  `check_and_export_unmatched()` identifies new or unmatched variables and optionally writes them to CSV for manual review.

4.  `patch_table()` applies manual edits from a patch CSV back into `varinfo` (preserving existing values where the patch is `NA`, and using a sentinel string like `"DELETE"` to force `NA`).

5.  `update_survey_admin_summaries()` generates `AllSurveyAdmin` and `MostRecentSurveyAdmin` columns from administration-specific columns.

6.  `sort_varinfo()` orders `varinfo` with metadata at the top, followed by questions sorted by recency (those asked in most recent administration first) and original Qualtrics survey order.

7.  `add_label_metadata()` populates `label` from `ITEM_MEMBER` and calculates `label_length` to flag labels that need shortening (to keep text from overrunning charts).

8.  Flag variables for display in dashboards, survey question catalog, or add custom display column. `add_dash_display_flag()` sets `DASH_DISPLAY`, excluding metadata, open text, and items without a presentation type, `add_catalog_display_flag()` sets `CATALOG_DISPLAY`, excluding metadata/admin items with optional administration filtering, and `add_display_flag()` creates custom display columns.

9.  Export slimmed tables with `get_dashboard_varinfo()` (filters by a dashboard display flag and selects dashboard-required columns) or `get_catalog_varinfo()` (filters by `CATALOG_DISPLAY` and selects core plus dynamic question-text columns).

``` r
new_info <- load_survey_column_info("raw_2026.csv", survey_admin = "2026")

varinfo <- prior_varinfo |>
  join_varinfo(new_info, var_name_col = "ITEM_NAME", text_col = "QualtricsVariableText.2025")

check_and_export_unmatched(varinfo, new_info, export_path = "unmatched_2026.csv")

varinfo_clean <- varinfo |>
  patch_table(patches_df, by = "ITEM_NAME") |>
  update_survey_admin_summaries(recency_order = c("2026", "2025")) |>
  sort_varinfo(new_info, recency_order = c("2026", "2025")) |>
  add_label_metadata() |>
  add_dash_display_flag(admin_to_include = c("2025", "2026")) |>
  add_catalog_display_flag(admin_to_include = c("2025", "2026"))

dash_varinfo    <- get_dashboard_varinfo(varinfo_clean)
catalog_varinfo <- get_catalog_varinfo(varinfo_clean, admin_ids = c("2025", "2026"))
```

### 2. Survey Response Cleaning & Deduplication Pipeline

Cleans raw Qualtrics exports, standardizes variable names, resolves duplicate submissions, and prepares IDs for institutional data matching and pseudonymization.

1.  `drop_initial_rows()` removes non-data Qualtrics header rows (defaults to skipping the first 2 rows).

2.  `trim_white_space()` strips leading and trailing whitespace from column names and all character columns.

3.  `recode_missing()` replaces common missing-value strings (`"-99"`, `""`, `"NA"`, `"N/A"`, plus any custom values) with `NA`.

4.  `rename_vars()` renames raw Qualtrics columns to standardized `ITEM_NAME`s using `varinfo`.

5.  `add_completeness_score()` calculates a row-wise non-`NA` count across question columns to serve as a progress proxy.

6.  `deduplicate_responses()` deduplicates by ID (e.g., `UID`), keeping the row with the highest progress/completeness score and dropping rows with missing IDs.

7.  `write_id_list()` exports distinct IDs to CSV (optionally filtered by administration or year) for querying additional data sources (like Cal Answers).

8.  `pseudonymize_and_write_map()` appends a `pseudoID` column and writes the `pseudoID`-to-original-ID mapping table to CSV.

``` r
responses_clean <- raw_responses |>
  drop_initial_rows(skip_rows = 2) |>
  trim_white_space() |>
  recode_missing(additional_values = "Not applicable") |>
  rename_vars(varinfo, old_names_col = "QualtricsVariableName.2025") |>
  add_completeness_score(columns_to_sum = question_cols) |>
  deduplicate_responses(id_col = "UID", progress_col = "completeness_score")

write_id_list(responses_clean, id_col = "UID", filter_col = "SurveyAdminYear", filter_value = 2026)
responses_pseudo <- pseudonymize_and_write_map(responses_clean, map_cols = c("UID"), path = "id_map.csv")
```

### 3. Institutional Data & Academic Plan Prep Pipeline

Standardizes student academic plans, program types, and demographic groupings pulled from institutional data sources before joining with survey responses.

1.  `clean_cdp_plans()` maps Concurrent Degree Program (CDP) academic plan names to standardized non-CDP equivalents.

2.  `add_program_type_classification()` categorizes academic programs into standardized types (`doctoral`, `academic masters`, `professional`, `self-supporting`, `other`).

3.  `add_ac_masters_en_route_phd()` flags students whose first plan is an academic master's en route to a PhD in the same major (`ac_masters_en_route_PhD`).

4.  `pivot_two_academic_cols()` consolidates first and second academic plan/major columns into a single column, optionally dropping en-route master's plans, duplicates, and placeholders (`"-"`).

5.  `add_age_bands()` categorizes numerical age into standardized `AGE_BAND` and `AGE_BAND_CD` columns.

``` r
inst_clean <- inst_data |>
  clean_cdp_plans(cdp_map) |>
  add_program_type_classification("Academic Program Nm - First Plan", "Degree Offered Nm - First Plan", "program_type_1") |>
  add_ac_masters_en_route_phd(
    plan2_col = "Academic Plan Nm - Second Plan",
    major2_col = "Major Nm - Second Major",
    degree2_col = "Degree Offered Nm - Second Plan",
    program1_col = "Academic Program Nm - First Plan"
  ) |>
  add_age_bands("Age At Snapshot") |>
  pivot_two_academic_cols("Academic Plan Nm - First Plan", "Academic Plan Nm - Second Plan", "Academic_Plan")
```

### 4. Aggregation & Privacy Suppression Pipeline

Reshapes respondent-level data to long format, filters valid response options, calculates grouped response counts and percentages, and applies low-N privacy suppression for dashboard publication.

1.  `pivot_responses_longer()` expands wide respondent-level data to one row per respondent per variable (`rowid`, `ITEM_NAME`, `response`).

2.  `filter_valid_response_options()` joins `varinfo` and `scale_options` metadata to drop `INCLUDE = FALSE` items and excluded responses (e.g., `"Not applicable"`).

3.  `summarize_response_counts()` computes `count`, `total` (handling Single Select vs. Multi Select denominators), and `perc` across flexible academic, demographic, and time groupings.

4.  Apply privacy suppression using one of two approaches:

    - For respondent-level group filtering, run `identify_lowN_groups()` to find grouping combinations below a respondent count threshold, then `filter_lowN_groups()` to remove these groups from the summarized table. This approach is used for filtering low N academic plans from displaying in the program dashboard.

    - For two-tier summary flagging, run `add_proxy_population()` to calculate `GROUP_PROXY_N` (max respondents across all questions for a grouping), then `add_suppression_flag()` to add `SUPPRESSION_FLAG` using strict question-level thresholds for sensitive dimensions (like demographics) and proxy-population thresholds for broader groupings. This approach is used to balance sharing data and privacy for sensitive groups, allowing questions with sufficient N to survive suppression but suppressing questions with

``` r
summary_df <- joined_data |>
  pivot_responses_longer(variables_to_pivot = dash_vars) |>
  filter_valid_response_options(varinfo, scale_options) |>
  summarize_response_counts(acad_group_var = "Department", time_group_var = "Year") |>
  add_proxy_population(group_dims = c("acad_group_value", "time_group_value")) |>
  add_suppression_flag()
```

## General Utilities & QA

|  |  |
|------------------------------------|------------------------------------|
| **Function** | **Purpose** |
| `coalesce_join()` / `coalesce_left_join()` | Joins two data frames and coalesces overlapping non-key columns, filling `NA`s in `x` with values from `y`. |
| `sync_column_schema()` | Ensures a target data frame contains all columns and storage modes of a template data frame, initializing missing columns with `NA`. |
| `find_similar_values()` | Scans character columns using Jaro-Winkler similarity to flag potential typos or inconsistent casing across unique values. |

## License & Maintainer

Maintained by Madeline Arnold (`madeline_arnold@berkeley.edu`). Released under the MIT License (Copyright © 2025 Grad-Div).
