format_numbers <- function(data){
  rate_cols <- rate_cols <- setdiff(str_subset(names(data), "rate"), "exp_rate")
  time_cols <- str_subset(names(data), "_to_")
  perc_cols <- str_subset(names(data), "perc|exp_rate|fail_|ongoing_|exempt_")
  num_cols <- setdiff(names(data), c(rate_cols, time_cols, perc_cols, names(data)[!sapply(data, is.numeric)]))
  
  data %>%
    mutate(
      across(any_of(perc_cols), ~ ifelse(!is.na(.x), paste0(round(.x, 1), "%"), "-")),
      across(any_of(num_cols), ~ ifelse(!is.na(.x), format(.x, big.mark = ","), "-")),
      across(any_of(rate_cols), ~ ifelse(!is.na(.x), sprintf("%.1f", .x), "-")),
      across(any_of(time_cols), ~ ifelse(!is.na(.x), as.character(.x), "-"))
    )
}     
