library(tidyverse)
library(readr)
library(janitor)
library(lubridate)

strip_outer_quotes <- function(x) {
  x <- as.character(x)
  stringr::str_replace_all(x, '^"(.*)"$', "\\1")
}

parse_aemo_datetime <- function(x, tz = "Australia/Sydney") {
  x <- strip_outer_quotes(x)
  suppressWarnings(lubridate::ymd_hms(x, tz = tz))
}

maybe_parse_datetimes <- function(df, tz = "Australia/Sydney") {
  dt_pat <- '^"?\\d{4}/\\d{2}/\\d{2} \\d{2}:\\d{2}:\\d{2}"?$'
  
  df %>%
    mutate(across(where(is.character), strip_outer_quotes)) %>%
    mutate(across(
      where(is.character),
      ~ if (mean(stringr::str_detect(.x %||% "", dt_pat), na.rm = TRUE) > 0.8)
        parse_aemo_datetime(.x, tz = tz) else .x
    ))
}

parse_csv_line <- function(line) {
  readr::read_csv(I(line), col_names = FALSE, col_types = cols(.default = "c")) %>%
    as.list() %>%
    unlist(use.names = FALSE)
}

parse_mtpsa_public <- function(file, tz = "Australia/Sydney") {
  lines <- readr::read_lines(file)
  
  i_idx <- which(startsWith(lines, "I,"))
  if (length(i_idx) == 0) stop("No 'I,' table header rows found in: ", file)
  
  parse_table_segment <- function(start, end) {
    seg <- lines[start:end]
    
    i_fields <- parse_csv_line(seg[1])
    
    report  <- i_fields[2] %||% NA_character_
    tabname <- i_fields[3] %||% NA_character_
    version <- i_fields[4] %||% NA_character_
    
    cn_raw <- i_fields[5:length(i_fields)]
    cn_raw <- cn_raw[!(is.na(cn_raw) | cn_raw == "")]
    cn <- janitor::make_clean_names(cn_raw)
    
    prefix <- paste0("D,", report, ",", tabname, ",", version, ",")
    d_lines <- seg[-1]
    d_lines <- d_lines[startsWith(d_lines, prefix)]
    
    if (length(d_lines) == 0 || length(cn) == 0) {
      return(list(name = paste0(tabname, "_v", version, "_atrow", start),
                  report = report, table = tabname, version = version,
                  header_row = start, data = tibble()))
    }
    
    payload <- sub(paste0("^", stringr::fixed(prefix)), "", d_lines)
    mini_csv <- c(paste(cn, collapse = ","), payload)
    
    df <- readr::read_csv(I(mini_csv), col_types = cols(.default = "c"), na = c("", "NA")) %>%
      mutate(across(everything(), ~ na_if(.x, ""))) %>%
      readr::type_convert(na = c("", "NA")) %>%
      maybe_parse_datetimes(tz = tz)
    
    list(
      name = paste0(tabname, "_v", version, "_atrow", start),
      report = report, table = tabname, version = version,
      header_row = start,
      data = df
    )
  }
  
  parsed <- map(seq_along(i_idx), function(j) {
    start <- i_idx[j]
    end   <- if (j < length(i_idx)) i_idx[j + 1] - 1 else length(lines)
    parse_table_segment(start, end)
  })
  
  tables <- parsed %>% set_names(map_chr(., "name")) %>% map("data")
  
  # Grab the REGION SUMMARY table (pick the first matching name)
  rs_name <- names(tables)[stringr::str_detect(names(tables), "^REGIONSUMMARY_")]
  if (length(rs_name) == 0) stop("No REGIONSUMMARY table found in: ", file)
  
  rs <- tables[[rs_name[1]]]
  
  # Version stamp (use run_datetime in the table; fallback to file name)
  version_run_datetime <- suppressWarnings(unique(rs$run_datetime)[1])
  if (is.na(version_run_datetime)) version_run_datetime <- NA
  
  rs <- rs %>%
    mutate(
      version_run_datetime = version_run_datetime,
      source_file = basename(file)
    )
  
  list(rs = rs, rs_name = rs_name[1])
}

# files <- list.files(pattern = "^PUBLIC_MTPASA_.*\\.CSV$", ignore.case = TRUE)
files <- list.files(
  pattern = "^PUBLIC_MTPASA_.*\\.CSV$",
  full.names = TRUE
)

file_dates <- tibble(file = files) %>%
  mutate(
    run_datetime = ymd_hm(stringr::str_extract(file, "\\d{12}")),
    run_date = as.Date(run_datetime)
  )

start_date <- as.Date("2025-07-15")
end_date   <- as.Date("2026-12-01")

files_filtered <- file_dates %>%
  filter(run_date >= start_date,
         run_date <= end_date) %>%
  pull(file)


# parse them all
all_rs <- files_filtered %>%
  set_names() %>%
  map(~ parse_mtpsa_public(.x)$rs) %>%
  bind_rows() %>%
  mutate(version_run_date = as.Date(version_run_datetime))  # convenient faceting label

all_rs %>% count(source_file, version_run_date)

all_rs %>%
  ggplot(aes(x = period_ending, y = use_average, colour = regionid, group = regionid)) +
  geom_line() +
  geom_point(size = 1) +
  facet_grid(version_run_date ~ demand_poe_type, scales = "fixed") +
  scale_x_datetime(date_labels = "%Y-%m", date_breaks = "2 months") +
  labs(
    title = "USE average over time by region (across weekly MTPASA runs)",
    x = "Period ending",
    y = "use_average (MWh)",
    colour = "Region"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


fan_all <- all_rs %>%
  select(version_run_date, period_ending, regionid, demand_poe_type, starts_with("use_percentile")) %>%
  pivot_longer(starts_with("use_percentile"), names_to = "p", values_to = "use") %>%
  mutate(p = readr::parse_number(p))

fan_all %>%
  filter(regionid == "NSW1") %>%
  ggplot(aes(x = period_ending, y = use, group = p, colour = factor(p))) +
  geom_line() +
  facet_grid(version_run_date ~ demand_poe_type, scales = "fixed") +
  scale_x_datetime(date_labels = "%Y-%m", date_breaks = "2 months") +
  labs(
    title = "NSW1 USE percentile fan chart over time (by weekly run date)",
    x = "Period ending",
    y = "USE percentile value (MWh)",
    colour = "Percentile"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

reliability_standard <- 0.00002  # 0.002%
irm <- 0.000006                 # 0.0006%

rs_annual_all <- all_rs %>%
  mutate(year = lubridate::year(period_ending)) %>%
  group_by(version_run_date, year, regionid, demand_poe_type) %>%
  summarise(
    annual_use_mwh = sum(use_average, na.rm = TRUE),
    annual_demand_mwh = sum(nativedemand, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(use_fraction = annual_use_mwh / annual_demand_mwh)

year_bands <- rs_annual_all %>%
  distinct(year) %>%
  arrange(year) %>%
  mutate(
    xmin = as.numeric(factor(year)) - 0.5,
    xmax = as.numeric(factor(year)) + 0.5,
    shade = row_number() %% 2
  )

rs_annual_all %>%
  ggplot(aes(x = factor(year), y = use_fraction, fill = regionid)) +
  
  geom_rect(
    data = year_bands %>% filter(shade == 1),
    aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = "grey95"
  ) +
  
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  
  geom_hline(yintercept = reliability_standard, colour = "red", linewidth = 1) +
  geom_hline(yintercept = irm, colour = "black", linetype = "dashed") +
  
  facet_grid(version_run_date ~ demand_poe_type, scales = "fixed") +
  
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 0.001),
    expand = expansion(mult = c(0, 0.05))
  ) +
  
  labs(
    title = "Expected unserved energy vs reliability standard (by weekly MTPASA run)",
    subtitle = "Annual expected USE as a share of regional energy consumption",
    x = "Year",
    y = "USE (% of energy)",
    fill = "Region"
  ) +
  
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank()
  )


