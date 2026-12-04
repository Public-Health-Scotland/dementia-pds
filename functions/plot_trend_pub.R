plot_trend_pub <- function(data, measure){
  
  # Helper function to add provisional and revised superscripts
  add_superscripts <- function(fy){
    fy = case_when(
      fy %in% tail(sort(unique(fy)), 2) ~ paste0(fy, "\u1D3E"),   # last 2 → ᴾ
      fy == tail(sort(unique(fy)), 3)[1] ~ paste0(fy, "\u1D3F"),  # 3rd last → ᴿ
      TRUE ~ fy
    )
  }
  
  # Prepare data
  data <- data %>% 
    filter(
      fy %in% c(fy_in_pub, next_fy),
      demog == "none",
      geog == "Scotland") %>%
    mutate(
      fy = add_superscripts(fy),
      diagnosis_to_contact = as.numeric(diagnosis_to_contact))
  
  # Conditional parameters
  if (measure == "referrals"){
    ylim <- 300
    breaks <- 2500
    ylab <- "Number of Referrals"
  } else if (measure == "rate"){
    ylim <- 5
    breaks <- 15
    ylab <- "Number of Referrals per 10,000 Population"
  } else if (measure == "diagnosis_to_contact"){
    ylim <- 2
    breaks <- 25
    ylab <- "Median Wait (Days)"
  }
  
  # Plot
  data %>%
    ggplot(aes(x = fy, y = .data[[measure]], group = 1)) +
    geom_line(colour = "#3F3685", linewidth = 1.3) +
    theme_dementia_pub() +
    scale_y_continuous(
      expand = c(0, 0), limits = c(0, max(data[[measure]]) + ylim), 
      labels = comma, breaks = seq(0, max(data[[measure]]) + ylim, by = breaks)) +
    scale_x_discrete(
      labels = function(x) {
        idx <- seq_along(x)
        show <- idx %% 2 == 1 # Only label every other year
        show[1] <- TRUE # Force first year to be labelled
        show[length(show)] <- TRUE # Force current year to be labelled
        ifelse(show, x, "")}) +
    xlab("Financial Year of Diagnosis") +
    ylab(str_wrap(ylab, width = 10))
}
