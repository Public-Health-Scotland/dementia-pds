plot_bar_pub <- function(data, geog_filter, measure, xlab, summary = FALSE){
  
  # Helper function to format percentages for labels
  format_perc <- function(x){
    paste0(format(round_half_up(x, 1), nsmall = 1), "%")
  }
  
  # Prepare data
  data <- data %>% 
    filter(
      fy == max(fy_in_pub),
      demog == "none") %>%
    mutate(
      perc_ref = referrals/diagnoses * 100,
      diagnosis_to_contact = as.numeric(diagnosis_to_contact))

  # Set conditional parameters
  if (measure == "diagnosis_to_contact"){
    data <- data %>% mutate(geog = factor(
      geog, levels = c(rev(sort(setdiff(unique(geog), "Scotland"))), "Scotland")))
    xscale <- scale_x_continuous(expand = expansion(mult = c(0, 0.05)))
    text <- geom_text(
      aes(x = .data[[measure]], y = geog, label = .data[[measure]]),
      nudge_x = 16, colour = "black", size = 3)
    xlab <- str_wrap(
      paste0("Average (median) days from diagnosis to first contact by PDS practitioner"),
      width = 45)
    
  } else {
    data <- data %>% mutate(geog = fct_reorder(as_factor(geog), .data[[measure]]))
    xscale <- scale_x_continuous(expand = c(0, 0), limits = c(0, 100))
    text <- geom_text(
      aes(x = .data[[measure]], y = geog, label = format_perc(.data[[measure]])),
      nudge_x = -5, colour = "white", size = 3)
  
    if (measure == "perc_ref"){
      xlab <- str_wrap(paste0(
        "Percentage of Estimated Number of People Newly Diagnosed ",
        "with Dementia Referred to PDS"), width = 45)
      
    } else if (measure == "perc_met"){
      xlab <- "Percentage of Referrals Achieved LDP Standard"
    }
  }
  
  # Plot
  plot <- data %>%
    filter(name %in% geog_filter) %>%
    ggplot(aes(x = .data[[measure]], y = geog, fill = geog == "Scotland")) +
    geom_bar(stat = "identity", width = 0.8) +
    text +
    theme_dementia_pub() +
    scale_fill_manual(values = c("#3F3685", "#9B4393")) +
    theme(panel.grid.major.y = element_blank()) +
    xscale +
    xlab(xlab) +
    ylab("")
  
  if (isTRUE(summary)){
    plot$layers[[2]] <- NULL
    plot +
      geom_text(
        aes(x = .data[[measure]], y = geog, label = format_perc(.data[[measure]])),
        nudge_x = -10.5, colour = "white", size = 3) +
      theme(
        axis.title.x = element_text(size = 7.5),
        axis.text = element_text(size = 7.5))
  } else {
    plot
  }

}
