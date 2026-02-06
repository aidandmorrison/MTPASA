library(tidyverse)
library(readr)
library(janitor)
library(lubridate)

file <- "PUBLIC_MTPASA_202601120100_0000000498550081.CSV"

# ---- helpers ----

strip_outer_quotes <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, '^"(.*)"$', "\\1")
  x
}

parse_aemo_datetime <- function(x, tz = "Australia/Sydney") {
  # Handles "YYYY/MM/DD HH:MM:SS" with or without quotes
  x <- strip_outer_quotes(x)
  suppressWarnings(ymd_hms(x, tz = tz))
}

maybe_parse_datetimes <- function(df, tz = "Australia/Sydney") {
  # Only attempt on character columns with plausible datetime patterns
  dt_pat <- "^\"?\\d{4}/\\d{2}/\\d{2} \\d{2}:\\d{2}:\\d{2}\"?$"
  
  df %>%
    mutate(across(where(is.character), strip_outer_quotes)) %>%
    mutate(across(
      where(is.character),
      ~ if (mean(str_detect(.x %||% "", dt_pat), na.rm = TRUE) > 0.8) parse_aemo_datetime(.x, tz = tz) else .x
    ))
}

# Parse a single CSV line into fields using a real CSV parser
parse_csv_line <- function(line) {
  readr::read_csv(I(line), col_names = FALSE, col_types = cols(.default = "c")) %>%
    as.list() %>%
    unlist(use.names = FALSE)
}

# ---- load raw lines ----
lines <- readr::read_lines(file)

# ---- metadata ("C" rows) ----
meta_lines <- lines[startsWith(lines, "C,")]
metadata <- if (length(meta_lines)) {
  meta_fields <- map(meta_lines, parse_csv_line)
  
  # Create a wide tibble: type, then remaining fields
  max_len <- max(lengths(meta_fields))
  meta_mat <- map(meta_fields, ~ { length(.x) <- max_len; .x }) %>% do.call(rbind, .)
  
  as_tibble(meta_mat) %>%
    rename_with(~ paste0("V", seq_along(.x))) %>%
    rename(record_type = V1) %>%
    mutate(across(everything(), ~ na_if(.x, "")))
} else {
  tibble()
}

# ---- table boundaries ("I" rows) ----
i_idx <- which(startsWith(lines, "I,"))

if (length(i_idx) == 0) {
  stop("No 'I,' table header rows found. Check that this is an AEMO PUBLIC_* MTPASA-style file.")
}

# Parse one table segment using its I row and following D rows up to next I
parse_table_segment <- function(start, end, tz = "Australia/Sydney") {
  seg <- lines[start:end]
  
  # Parse I header
  i_fields <- parse_csv_line(seg[1])
  
  report  <- i_fields[2] %||% NA_character_
  tabname <- i_fields[3] %||% NA_character_
  version <- i_fields[4] %||% NA_character_
  
  # Column names begin at field 5
  cn_raw <- i_fields[5:length(i_fields)]
  cn_raw <- cn_raw[!(is.na(cn_raw) | cn_raw == "")]
  cn <- janitor::make_clean_names(cn_raw)
  
  # Data lines: only D lines, and only those matching this report/table/version prefix
  prefix <- paste0("D,", report, ",", tabname, ",", version, ",")
  d_lines <- seg[-1]
  d_lines <- d_lines[startsWith(d_lines, prefix)]
  
  # If no data or no columns, return empty
  if (length(d_lines) == 0 || length(cn) == 0) {
    return(list(
      name = paste0(tabname, "_v", version, "_atrow", start),
      report = report, table = tabname, version = version,
      header_row = start, n_rows = 0L, n_cols = length(cn),
      data = tibble()
    ))
  }
  
  # Strip the prefix; remaining payload should align with cn
  payload <- sub(paste0("^", stringr::fixed(prefix)), "", d_lines)
  
  # Build a mini-CSV with header row + payload rows
  mini_csv <- c(paste(cn, collapse = ","), payload)
  
  # Parse with a real CSV parser (handles quoting properly)
  df <- readr::read_csv(
    I(mini_csv),
    col_types = cols(.default = "c"),
    na = c("", "NA")
  ) %>%
    mutate(across(everything(), ~ na_if(.x, ""))) %>%
    # best-effort type conversion
    readr::type_convert(na = c("", "NA")) %>%
    # best-effort datetime parsing for columns that look like datetimes
    maybe_parse_datetimes(tz = tz)
  
  list(
    name = paste0(tabname, "_v", version, "_atrow", start),
    report = report, table = tabname, version = version,
    header_row = start, n_rows = nrow(df), n_cols = ncol(df),
    data = df
  )
}

parsed <- map(seq_along(i_idx), function(j) {
  start <- i_idx[j]
  end   <- if (j < length(i_idx)) i_idx[j + 1] - 1 else length(lines)
  parse_table_segment(start, end, tz = "Australia/Sydney")
})

tables <- parsed %>%
  set_names(map_chr(., "name")) %>%
  map("data")

index <- tibble(
  name = map_chr(parsed, "name"),
  report = map_chr(parsed, "report"),
  table = map_chr(parsed, "table"),
  version = map_chr(parsed, "version"),
  header_row = map_int(parsed, "header_row"),
  n_rows = map_int(parsed, "n_rows"),
  n_cols = map_int(parsed, "n_cols")
) %>% arrange(header_row)

# ---- quick diagnostics ----

# tables that still look "bunched" (lots of commas inside cells)
bunched <- names(tables)[imap_lgl(tables, ~ {
  df <- .x
  any(map_lgl(df, ~ is.character(.x) && mean(str_detect(.x %||% "", ","), na.rm = TRUE) > 0.8))
})]

cat("Parsed", nrow(index), "tables.\n")
if (length(bunched)) {
  cat("WARNING: these tables still have comma-bunched columns:\n")
  print(bunched)
} else {
  cat("No obvious comma-bunched columns detected.\n")
}

# ---- output objects ----
# metadata: tibble of C lines
# index:    what tables were found
# tables:   named list of tibbles

# Example:
# index
# tables$REGIONRESULT_v2_atrow312313 %>% glimpse()

rs <- tables$REGIONSUMMARY_v1_atrow315959

library(tidyverse)

rs_long <- rs %>%
  select(period_ending, regionid, demand_poe_type, aggregation_period,
         starts_with("use_event_"),
         starts_with("use_percentile"),
         use_average, use_weighted_avg, weight) %>%
  pivot_longer(
    cols = c(starts_with("use_event_"),
             starts_with("use_percentile"),
             use_average, use_weighted_avg),
    names_to = "metric",
    values_to = "value"
  )


rs %>%
  ggplot(aes(x = period_ending, y = use_average, group = regionid, colour = regionid)) +
  geom_line() +
  geom_point() +
  facet_wrap(~ demand_poe_type, scales = "free_y") +
  scale_x_datetime(date_labels = "%Y-%m", date_breaks = "1 month") +
  labs(title = "USE event average over time by region",
       x = "Period ending", y = "use_average") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


rs_long %>%
  filter(metric %in% c("use_event_max", "use_event_median", "use_event_upperquartile")) %>%
  ggplot(aes(x = regionid, y = value)) +
  geom_boxplot(outlier.alpha = 0.4) +
  facet_grid(demand_poe_type ~ metric, scales = "free_y") +
  labs(title = "Distribution of USE event metrics by region",
       x = "Region", y = "Value") +
  theme_minimal()

fan <- rs %>%
  select(period_ending, regionid, demand_poe_type,
         starts_with("use_percentile")) %>%
  pivot_longer(starts_with("use_percentile"),
               names_to = "p", values_to = "use") %>%
  mutate(p = readr::parse_number(p))  # 10,20,...,100

fan %>%
  filter(regionid == "NSW1") %>%
  ggplot(aes(x = period_ending, y = use, group = p, colour = factor(p))) +
  geom_line() +
  facet_wrap(~ demand_poe_type, scales = "free_y") +
  scale_x_datetime(date_labels = "%Y-%m", date_breaks = "1 month") +
  labs(title = "NSW1 USE percentile fan chart over time",
       x = "Period ending", y = "USE percentile value", colour = "Percentile") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


##### Annual standards ------

rs_annual <- rs %>%
  mutate(year = lubridate::year(period_ending)) %>%
  group_by(year, regionid, demand_poe_type) %>%
  summarise(
    annual_use_mwh = sum(use_average, na.rm = TRUE),
    annual_demand_mwh = sum(nativedemand, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    use_fraction = annual_use_mwh / annual_demand_mwh,
    use_percent = 100 * use_fraction
  )
reliability_standard <- 0.00002   # 0.002%
irm <- 0.000006                  # 0.0006%


rs_annual %>%
  ggplot(aes(x = factor(year), y = use_fraction, fill = regionid)) +
  geom_col(position = "dodge") +
  geom_hline(yintercept = reliability_standard, colour = "red", linewidth = 1) +
  geom_hline(yintercept = irm,
             colour = "black", linetype = "dashed") +
  facet_wrap(~ demand_poe_type) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 0.001)
  ) +
  labs(
    title = "Expected unserved energy vs reliability standard",
    subtitle = "Annual expected USE as a share of regional energy consumption",
    x = "Year",
    y = "USE (% of energy)",
    fill = "Region",
    caption = "Red line = Reliability Standard (0.002%); dashed = Interim Reliability Measure"
  ) +
  theme_minimal()


