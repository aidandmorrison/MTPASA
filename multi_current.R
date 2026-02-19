library(tidyverse)
library(readr)
library(janitor)
library(lubridate)
library(scales)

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
  filter(aggregation_period == "MONTH") %>% 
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

rs_m <- all_rs %>%
  filter(aggregation_period == "MONTH") %>%
  mutate(
    use_fraction = use_average / nativedemand,
    use_percent  = 100 * use_fraction
  )


rs_m %>%
  ggplot(aes(x = period_ending, y = use_percent, colour = regionid, group = regionid)) +
  geom_line() +
  geom_point(size = 1) +
  facet_grid(version_run_date ~ demand_poe_type, scales = "fixed") +
  scale_x_datetime(date_labels = "%Y-%m", date_breaks = "2 months") +
  scale_y_continuous(labels = scales::percent_format(scale = 1)) +
  labs(
    title = "Monthly Expected Unserved Energy (% of demand)",
    subtitle = "USE average as share of monthly regional energy demand",
    x = "Period ending",
    y = "USE (% of demand)",
    colour = "Region"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



fan_all <- all_rs %>%
  filter(aggregation_period == "MONTH") %>%   # <- key fix
  select(
    version_run_date, period_ending, regionid, demand_poe_type,
    starts_with("use_percentile")
  ) %>%
  pivot_longer(
    cols = starts_with("use_percentile"),
    names_to = "p",
    values_to = "use"
  ) %>%
  mutate(p = readr::parse_number(p))  # 10, 20, ..., 100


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


####### Reliability Standard plot ---------
reliability_standard_annual <- 0.00002  # 0.002%
irm_annual                  <- 0.000006 # 0.0006%



###### Log scale  -------

rs_monthly_all <- all_rs %>%
  filter(aggregation_period == "MONTH") %>%
  mutate(
    use_fraction = if_else(nativedemand > 0,
                           use_average / nativedemand,
                           NA_real_)
  )

reliability_standard_monthly <- reliability_standard_annual / 12
irm_monthly                  <- irm_annual / 12

# region colours (optional, but helps legend clarity)
region_cols <- c(
  NSW1 = "#d73027",
  QLD1 = "#e6ab02",
  SA1  = "#1b9e77",
  TAS1 = "#1f78b4",
  VIC1 = "#984ea3"
)

# standards as a df (clean linetype legend, no colour legend duplication)
standards_df <- tibble(
  y = c(reliability_standard_annual, irm_annual,
        reliability_standard_monthly, irm_monthly),
  standard = factor(c(
    "Annual Reliability Standard",
    "Annual IRM",
    "Monthly Equivalent Reliability Standard (÷12)",
    "Monthly Equivalent IRM (÷12)"
  ), levels = c(
    "Annual Reliability Standard",
    "Annual IRM",
    "Monthly Equivalent Reliability Standard (÷12)",
    "Monthly Equivalent IRM (÷12)"
  ))
)


plot_df <- rs_monthly_all %>%
  filter(
    aggregation_period == "MONTH",
    date(version_run_date) %in% as.Date(c("2026-01-18", "2026-01-20"))
  ) %>%
  mutate(
    use_fraction_plot = pmax(use_fraction, 1e-7), # avoid log(0)
    # nicer facet label
    simulation_date = paste("Simulation date", as.character(date(version_run_date))),
    poe_label = recode(demand_poe_type,
                       "POE10" = "Probability of Exceedance: 10%",
                       "POE50" = "Probability of Exceedance: 50%")
  )

plot_df %>%
  ggplot(aes(x = period_ending, y = use_fraction_plot, colour = regionid, group = regionid)) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1) +
  
  # Reliability (red)
  geom_hline(
    data = standards_df %>% filter(standard %in% c(
      "Annual Reliability Standard",
      "Monthly Equivalent Reliability Standard (÷12)"
    )),
    aes(yintercept = y, linetype = standard),
    colour = "red",
    linewidth = 1
  ) +
  
  # IRM (black)
  geom_hline(
    data = standards_df %>% filter(standard %in% c(
      "Annual IRM",
      "Monthly Equivalent IRM (÷12)"
    )),
    aes(yintercept = y, linetype = standard),
    colour = "black",
    linewidth = 1
  ) +
  
  
  
  facet_grid(simulation_date ~ poe_label, scales = "fixed") +
  
  scale_colour_manual(values = region_cols, name = "Region") +
  
  scale_linetype_manual(
    name = "Standards",
    values = c(
      "Annual Reliability Standard" = "solid",
      "Annual IRM" = "solid",
      "Monthly Equivalent Reliability Standard (÷12)" = "dashed",
      "Monthly Equivalent IRM (÷12)" = "dashed"
    )
  ) +
  
  scale_x_datetime(
    date_labels = "%Y-%m",
    date_breaks = "1 month"          # monthly ticks
  ) +
  
  scale_y_log10(
    labels = percent_format(accuracy = 0.001),
    breaks = c(1e-7, 2e-7, 5e-7, 1e-6, 2e-6, 5e-6,
               1e-5, 2e-5, 5e-5, 1e-4, 2e-4, 5e-4,
               1e-3, 2e-3, 5e-3, 1e-2)
  ) +
  
  labs(
    title = "Monthly expected unserved energy vs reliability standards",
    subtitle = "Solid lines = actual annual standards. Dashed lines = monthly equivalent (÷12) for visual comparison.",
    x = "Period ending",
    y = "USE (% of monthly demand, log scale)"
  ) +
  
  guides(
    linetype = guide_legend(order = 1),
    colour   = guide_legend(order = 2)
  )+

  
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor.x = element_blank()
  )


##### Summary of bad months -----
reliability_standard <- 0.00002  # 0.002%
hours_per_year_standard  <- reliability_standard * 8760
minutes_per_week_standard <- reliability_standard * 7 * 24 * 60

cat("Annual Reliability Standard (0.002%) corresponds approximately to:\n")
cat(sprintf("  %.2f hours per year\n", hours_per_year_standard))
cat(sprintf("  %.2f minutes per week\n\n", minutes_per_week_standard))

breaches_monthly <- all_rs %>%
  filter(aggregation_period == "MONTH") %>%
  filter(demand_poe_type == "POE50") %>% 
  filter(version_run_date == as.Date("2026-01-18")) %>% 
  mutate(
    use_fraction = use_average / nativedemand
  ) %>%
  filter(use_fraction > reliability_standard) %>%   # <-- breach condition
  mutate(
    state = regionid,
    percent_unserved = 100 * use_fraction,
    multiple_of_standard = use_fraction / reliability_standard,
    hours_per_year_equivalent = use_fraction * 8760,
    minutes_per_week_equivalent = use_fraction * 7 * 24 * 60
  ) %>%
  select(
    version_run_date,
    period_ending,
    state,
    demand_poe_type,
    percent_unserved,
    multiple_of_standard,
    hours_per_year_equivalent,
    minutes_per_week_equivalent
  ) %>%
  arrange(version_run_date, state, period_ending)




