plot_demog_pub <- function(data, demographic, measure){
  
  # Helper function to format percentages for labels
  format_perc <- function(x){
    paste0(format(round_half_up(x, 1), nsmall = 1), "%")
  }
  
  # Prepare data
  if (demographic == "age"){
    # Need to use LDP for age as groups are different to the MI report)
    total_referrals <- nrow(filter(data, fy == max(fy_in_pub)))
    data <- data %>% 
      mutate(age = case_when(
        age == "Unknown" ~ "Unknown",
        age <= 59 ~ "59 and Under",
        age >= 90 ~ "90+",
        TRUE ~ age_grp)) %>% 
      filter(
        fy == max(fy_in_pub),
        age != "Unknown") %>% 
      group_by(fy, age) %>%
      summarise(
        perc_ref = n()/total_referrals * 100,
        perc_met = sum(str_detect(ldp, "complete|exempt"), na.rm = TRUE) /
          sum(str_detect(ldp, "complete|exempt|fail"), na.rm = TRUE) * 100,
        .groups = "drop")
    
    xlab <- "Age Group"
    
  } else {
    total_referrals <- sum((data %>% filter(geog == "Scotland", demog == "none", fy == max(fy_in_pub)))$referrals)
    data <- data %>% 
      filter(
        fy == max(fy_in_pub),
        demog == demographic,
        geog == "Scotland") %>%
      arrange(.data[[demographic]]) %>%
      mutate(perc_ref = referrals/total_referrals * 100)
    
    if (demographic == "sex"){
      xlab <- "Sex"
    } else if (demographic == "simd"){
      xlab <- "Deprivation Quintile"
    }
  }
  
  # Conditional parameters
  if (measure == "perc_ref"){
    ylab <- "Percentage of total referrals"
    ylim <- ceiling(max(data[[measure]])) + 5
    by <- ifelse(demographic == "sex", 10, 5)
  } else if (measure == "perc_met"){
    ylab <- "Percentage of Referrals Achieved LDP Standard"
    ylim <- 100
    by <- 25
  }
  
  # Plot
  data %>% 
    ggplot(aes(x = .data[[demographic]], y = .data[[measure]], fill = 1)) +
    geom_bar(stat = "identity", width = 0.5, fill = "#3F3685") +
    geom_text(
      aes(label = format_perc(.data[[measure]])), 
      vjust = -0.5,
      size = 3) +
    theme_dementia_pub() +
    scale_y_continuous(
      limits = c(0, ylim),
      breaks = seq(0, ylim, by = by),
      labels = paste0(seq(0, ylim, by = by), "%"),
      expand = c(0, 0)) +
    scale_x_discrete(labels = str_wrap(data[[demographic]], width = 8)) +
    xlab(xlab) +
    ylab(str_wrap(ylab, width = 10))
}
