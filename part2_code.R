rm(list = ls())
required_packages <- c("dplyr", "ggplot2", "readr", "DBI", "RSQLite", "tidyr")

missing_packages <- required_packages[!sapply(required_packages, requireNamespace, quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(dplyr)
library(ggplot2)
library(readr)
library(DBI)
library(RSQLite)
library(tidyr)

data_dir <- "."

years <- 2004:2008
flight_files <- file.path(data_dir, paste0(years, ".csv.bz2"))
airports_file <- file.path(data_dir, "airports.csv")
carriers_file <- file.path(data_dir, "carriers.csv")
planes_file   <- file.path(data_dir, "plane-data.csv")

all_required_files <- c(flight_files, airports_file, carriers_file, planes_file)
missing_files <- all_required_files[!file.exists(all_required_files)]

if (length(missing_files) > 0) {
  stop(
    "Не найдены следующие файлы:\n",
    paste(missing_files, collapse = "\n"),
    "\n\nПоложи все файлы в ту же папку, где лежит part2_code.R, ",
    "или измени переменную data_dir."
  )
}

cat("Все входные файлы найдены.\n")

db_path <- file.path(data_dir, "flights_2004_2008.sqlite")
con <- dbConnect(SQLite(), dbname = db_path)

if (!dbExistsTable(con, "flights")) {
  cat("\nСоздаю таблицу flights и загружаю данные...\n")
  
  for (i in seq_along(years)) {
    yr <- years[i]
    file_path <- flight_files[i]
    
    cat("Loading", yr, "from", basename(file_path), "...\n")
    df <- read_csv(file_path, show_col_types = FALSE)
    
    if ("Year" %in% names(df)) df$Year <- suppressWarnings(as.integer(df$Year))
    if ("Cancelled" %in% names(df)) df$Cancelled <- suppressWarnings(as.numeric(df$Cancelled))
    if ("ArrDelay" %in% names(df)) df$ArrDelay <- suppressWarnings(as.numeric(df$ArrDelay))
    if ("Diverted" %in% names(df)) df$Diverted <- suppressWarnings(as.numeric(df$Diverted))
    
    dbWriteTable(con, "flights", df, append = TRUE)
    rm(df)
    gc()
  }
} else {
  cat("\nТаблица flights уже существует, повторно yearly files не загружаю.\n")
}

if (!dbExistsTable(con, "planes")) {
  cat("Loading planes...\n")
  planes_raw <- read_csv(planes_file, show_col_types = FALSE)
  dbWriteTable(con, "planes", planes_raw, overwrite = TRUE)
} else {
  cat("Таблица planes уже существует.\n")
}

if (!dbExistsTable(con, "airports")) {
  cat("Loading airports...\n")
  airports_raw <- read_csv(airports_file, show_col_types = FALSE)
  dbWriteTable(con, "airports", airports_raw, overwrite = TRUE)
} else {
  cat("Таблица airports уже существует.\n")
}

if (!dbExistsTable(con, "carriers")) {
  cat("Loading carriers...\n")
  carriers_raw <- read_csv(carriers_file, show_col_types = FALSE)
  dbWriteTable(con, "carriers", carriers_raw, overwrite = TRUE)
} else {
  cat("Таблица carriers уже существует.\n")
}

tryCatch({
  dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_flights_year ON flights(Year)")
  dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_flights_tailnum ON flights(TailNum)")
  dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_flights_origin ON flights(Origin)")
  dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_flights_dest ON flights(Dest)")
  dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_flights_carrier ON flights(UniqueCarrier)")
  cat("Индексы созданы/проверены.\n")
}, error = function(e) {
  cat("Предупреждение при создании индексов:", conditionMessage(e), "\n")
})

cat("\nПроверка количества строк по годам:\n")
for (yr in years) {
  n <- dbGetQuery(con, paste0("SELECT COUNT(*) AS n FROM flights WHERE Year = ", yr))
  cat("Year", yr, ":", n$n, "records\n")
}

cat("\n=============================\n")
cat("Starting Part 2(a)\n")
cat("=============================\n")

query_dow <- "
SELECT Year,
       DayOfWeek,
       AVG(ArrDelay) AS mean_delay,
       COUNT(*) AS n_flights
FROM flights
WHERE ArrDelay IS NOT NULL
  AND Cancelled = 0
  AND DayOfWeek IS NOT NULL
GROUP BY Year, DayOfWeek
ORDER BY Year, DayOfWeek
"

delay_dow <- dbGetQuery(con, query_dow)

delay_dow$Year <- as.factor(delay_dow$Year)

day_names <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
delay_dow$DayOfWeek <- as.integer(delay_dow$DayOfWeek)
delay_dow <- delay_dow %>%
  filter(!is.na(DayOfWeek), DayOfWeek >= 1, DayOfWeek <= 7)

delay_dow$DayName <- factor(day_names[delay_dow$DayOfWeek], levels = day_names)

best_day <- delay_dow %>%
  group_by(Year) %>%
  slice_min(order_by = mean_delay, n = 1, with_ties = FALSE) %>%
  select(Year, DayName, mean_delay)

cat("\nBest day per year:\n")
print(best_day)

p_day <- ggplot(delay_dow, aes(x = DayName, y = mean_delay, fill = Year)) +
  geom_col(position = "dodge") +
  labs(
    title = "Average Arrival Delay by Day of Week and Year",
    x = "Day of Week",
    y = "Mean Arrival Delay (minutes)"
  ) +
  theme_minimal()

ggsave("part2a_day_of_week.png", p_day, width = 10, height = 6, dpi = 300)

query_hour <- "
SELECT Year,
       CAST(CRSDepTime / 100 AS INTEGER) AS DepHour,
       AVG(ArrDelay) AS mean_delay,
       COUNT(*) AS n_flights
FROM flights
WHERE ArrDelay IS NOT NULL
  AND Cancelled = 0
  AND CRSDepTime IS NOT NULL
GROUP BY Year, DepHour
ORDER BY Year, DepHour
"

delay_hour <- dbGetQuery(con, query_hour)

delay_hour <- delay_hour %>%
  mutate(
    Year = as.factor(Year),
    DepHour = suppressWarnings(as.integer(DepHour))
  ) %>%
  filter(!is.na(DepHour), DepHour >= 0, DepHour <= 23)

best_hour <- delay_hour %>%
  group_by(Year) %>%
  slice_min(order_by = mean_delay, n = 1, with_ties = FALSE) %>%
  select(Year, DepHour, mean_delay)

cat("\nBest departure hour per year:\n")
print(best_hour)

p_hour <- ggplot(delay_hour, aes(x = DepHour, y = mean_delay, color = Year)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "Average Arrival Delay by Scheduled Departure Hour and Year",
    x = "Scheduled Departure Hour",
    y = "Mean Arrival Delay (minutes)"
  ) +
  theme_minimal()

ggsave("part2a_departure_hour.png", p_hour, width = 10, height = 6, dpi = 300)

cat("\nPart 2(a) completed.\n")

cat("\n=============================\n")
cat("Starting Part 2(b)\n")
cat("=============================\n")

query_age <- "
SELECT f.Year,
       f.TailNum,
       f.ArrDelay,
       p.year AS ManufactureYear
FROM flights f
INNER JOIN planes p
  ON f.TailNum = p.tailnum
WHERE f.ArrDelay IS NOT NULL
  AND f.Cancelled = 0
  AND f.TailNum IS NOT NULL
"

delay_age <- dbGetQuery(con, query_age)

delay_age$ManufactureYear <- suppressWarnings(as.numeric(delay_age$ManufactureYear))
delay_age$ArrDelay <- suppressWarnings(as.numeric(delay_age$ArrDelay))
delay_age$Year <- suppressWarnings(as.integer(delay_age$Year))

delay_age <- delay_age %>%
  filter(!is.na(ManufactureYear), !is.na(ArrDelay), !is.na(Year)) %>%
  mutate(PlaneAge = Year - ManufactureYear) %>%
  filter(PlaneAge >= 0, PlaneAge <= 50)

cat("Rows after cleaning for Part 2(b):", nrow(delay_age), "\n")

age_summary <- delay_age %>%
  group_by(Year, PlaneAge) %>%
  summarise(
    mean_delay = mean(ArrDelay, na.rm = TRUE),
    n_flights = n(),
    .groups = "drop"
  ) %>%
  filter(n_flights >= 100)

age_summary$Year <- as.factor(age_summary$Year)

p_age <- ggplot(age_summary, aes(x = PlaneAge, y = mean_delay, color = Year)) +
  geom_line(linewidth = 0.9) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed", linewidth = 0.7) +
  labs(
    title = "Average Arrival Delay by Plane Age and Year",
    x = "Plane Age (years)",
    y = "Mean Arrival Delay (minutes)"
  ) +
  theme_minimal()

ggsave("part2b_plane_age.png", p_age, width = 10, height = 6, dpi = 300)


cor_results <- lapply(years, function(yr) {
  sub <- delay_age %>%
    filter(Year == yr, !is.na(PlaneAge), !is.na(ArrDelay))
  
  if (nrow(sub) < 2) {
    data.frame(
      Year = yr,
      Correlation = NA_real_,
      N = nrow(sub)
    )
  } else {
    data.frame(
      Year = yr,
      Correlation = cor(sub$PlaneAge, sub$ArrDelay),
      N = nrow(sub)
    )
  }
}) %>%
  bind_rows()

cat("\nCorrelation between PlaneAge and ArrDelay by year:\n")
print(cor_results)

delay_age <- delay_age %>%
  mutate(
    AgeGroup = cut(
      PlaneAge,
      breaks = c(-1, 5, 10, 15, 20, 25, 50),
      labels = c("0-5", "6-10", "11-15", "16-20", "21-25", "26+")
    )
  )

age_group_summary <- delay_age %>%
  group_by(Year, AgeGroup) %>%
  summarise(
    mean_delay = mean(ArrDelay, na.rm = TRUE),
    n_flights = n(),
    .groups = "drop"
  )

age_group_summary$Year <- as.factor(age_group_summary$Year)

p_age_group <- ggplot(age_group_summary, aes(x = AgeGroup, y = mean_delay, fill = Year)) +
  geom_col(position = "dodge") +
  labs(
    title = "Average Arrival Delay by Plane Age Group and Year",
    x = "Plane Age Group (years)",
    y = "Mean Arrival Delay (minutes)"
  ) +
  theme_minimal()

ggsave("part2b_plane_age_groups.png", p_age_group, width = 10, height = 6, dpi = 300)

cat("\nPart 2(b) completed.\n")

cat("\n=============================\n")
cat("Starting Part 2(c)\n")
cat("=============================\n")

airports <- dbGetQuery(con, "SELECT iata, lat, long FROM airports")

fit_logistic_per_year <- function(yr, con, airports, max_non_diverted = 100000, seed = 123) {
  cat("\nPreparing data for year", yr, "...\n")
  
  query <- paste0("
    SELECT Year,
           Month,
           DayofMonth,
           DayOfWeek,
           CRSDepTime,
           CRSArrTime,
           UniqueCarrier,
           Origin,
           Dest,
           Distance,
           Diverted
    FROM flights
    WHERE Year = ", yr, "
      AND Diverted IS NOT NULL
      AND Cancelled = 0
      AND CRSDepTime IS NOT NULL
      AND CRSArrTime IS NOT NULL
      AND Distance IS NOT NULL
      AND Origin IS NOT NULL
      AND Dest IS NOT NULL
      AND UniqueCarrier IS NOT NULL
  ")
  
  df <- dbGetQuery(con, query)
  
  df <- df %>%
    left_join(airports, by = c("Origin" = "iata")) %>%
    rename(origin_lat = lat, origin_long = long) %>%
    left_join(airports, by = c("Dest" = "iata")) %>%
    rename(dest_lat = lat, dest_long = long)
  
  df <- df %>%
    mutate(
      Distance = suppressWarnings(as.numeric(Distance)),
      Diverted = suppressWarnings(as.integer(Diverted)),
      DepHour = suppressWarnings(as.integer(CRSDepTime %/% 100)),
      ArrHour = suppressWarnings(as.integer(CRSArrTime %/% 100))
    ) %>%
    filter(
      !is.na(origin_lat), !is.na(origin_long),
      !is.na(dest_lat), !is.na(dest_long),
      !is.na(Distance),
      !is.na(Diverted),
      !is.na(DepHour), !is.na(ArrHour),
      DepHour >= 0, DepHour <= 23,
      ArrHour >= 0, ArrHour <= 23
    ) %>%
    mutate(
      Month = as.factor(Month),
      DayOfWeek = as.factor(DayOfWeek),
      UniqueCarrier = as.character(UniqueCarrier)
    )
  
  
  top_carriers <- df %>%
    count(UniqueCarrier, sort = TRUE) %>%
    filter(n >= 1000) %>%
    pull(UniqueCarrier)
  
  df <- df %>%
    filter(UniqueCarrier %in% top_carriers) %>%
    mutate(UniqueCarrier = as.factor(UniqueCarrier))
  
  diverted_df <- df %>% filter(Diverted == 1)
  non_diverted_df <- df %>% filter(Diverted == 0)
  
  set.seed(seed + yr)
  if (nrow(non_diverted_df) > max_non_diverted) {
    non_diverted_df <- non_diverted_df %>% slice_sample(n = max_non_diverted)
  }
  
  model_df <- bind_rows(diverted_df, non_diverted_df)
  
  cat("Year", yr, 
      "- diverted =", nrow(diverted_df),
      ", non-diverted used =", nrow(non_diverted_df),
      ", total for model =", nrow(model_df), "\n")
  
  if (length(unique(model_df$Diverted)) < 2) {
    return(list(model = NULL, data = model_df))
  }
  
  model <- glm(
    Diverted ~ Month + DayOfWeek + DepHour + ArrHour +
      origin_lat + origin_long + dest_lat + dest_long +
      Distance + UniqueCarrier,
    data = model_df,
    family = binomial()
  )
  
  list(
    model = model,
    data = model_df
  )
}

model_results <- list()

for (yr in years) {
  cat("Fitting logistic regression for year", yr, "...\n")
  model_results[[as.character(yr)]] <- fit_logistic_per_year(
    yr = yr,
    con = con,
    airports = airports,
    max_non_diverted = 100000
  )
}

model_summary_table <- lapply(years, function(yr) {
  res <- model_results[[as.character(yr)]]
  
  if (is.null(res$model)) {
    data.frame(
      Year = yr,
      Observations = nrow(res$data),
      AIC = NA_real_,
      NullDeviance = NA_real_,
      ResidualDeviance = NA_real_
    )
  } else {
    sm <- summary(res$model)
    data.frame(
      Year = yr,
      Observations = nrow(res$data),
      AIC = AIC(res$model),
      NullDeviance = sm$null.deviance,
      ResidualDeviance = sm$deviance
    )
  }
}) %>%
  bind_rows()

cat("\nModel summary table:\n")
print(model_summary_table)


coef_df_list <- lapply(names(model_results), function(yr) {
  res <- model_results[[yr]]
  if (is.null(res$model)) return(NULL)
  
  cf <- as.data.frame(summary(res$model)$coefficients)
  cf$term <- rownames(cf)
  rownames(cf) <- NULL
  
  cf %>%
    transmute(
      Year = yr,
      term = term,
      estimate = Estimate,
      std_error = `Std. Error`,
      z_value = `z value`,
      p_value = `Pr(>|z|)`
    )
})

coef_df <- bind_rows(coef_df_list)

if (nrow(coef_df) > 0) {
  coef_df_no_intercept <- coef_df %>%
    filter(term != "(Intercept)")
  
  
  selected_patterns <- c(
    "^DepHour$",
    "^ArrHour$",
    "^Distance$",
    "^origin_lat$",
    "^origin_long$",
    "^dest_lat$",
    "^dest_long$"
  )
  
  selected_coef <- coef_df_no_intercept %>%
    filter(grepl(paste(selected_patterns, collapse = "|"), term))
  
  selected_coef$Year <- as.factor(selected_coef$Year)
  
  p_coef_main <- ggplot(selected_coef, aes(x = Year, y = estimate, group = term, color = term)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    labs(
      title = "Logistic Regression Coefficients by Year",
      subtitle = "Continuous and time-based predictors for diverted flights",
      x = "Year",
      y = "Coefficient estimate",
      color = "Predictor"
    ) +
    theme_minimal()
  
  ggsave("part2c_main_coefficients.png", p_coef_main, width = 10, height = 6, dpi = 300)
  
  
  carrier_coef <- coef_df_no_intercept %>%
    filter(grepl("^UniqueCarrier", term))
  
  carrier_counts <- carrier_coef %>% count(term)
  common_carrier_terms <- carrier_counts %>%
    filter(n == length(unique(carrier_coef$Year))) %>%
    pull(term)
  
  carrier_coef_common <- carrier_coef %>%
    filter(term %in% common_carrier_terms)
  
  if (nrow(carrier_coef_common) > 0) {
    carrier_coef_common$Year <- as.factor(carrier_coef_common$Year)
    
    p_coef_carrier <- ggplot(carrier_coef_common, aes(x = Year, y = estimate, group = term, color = term)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      labs(
        title = "Carrier Coefficients by Year",
        subtitle = "Carrier effects in the diversion model",
        x = "Year",
        y = "Coefficient estimate",
        color = "Carrier term"
      ) +
      theme_minimal()
    
    ggsave("part2c_carrier_coefficients.png", p_coef_carrier, width = 10, height = 6, dpi = 300)
  }
} else {
  cat("Coefficient table is empty: no logistic models were successfully fitted.\n")
}

dbDisconnect(con)

cat("\nAll Part 2 outputs completed.\n")