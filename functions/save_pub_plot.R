save_pub_plot <- function(plot, type, height, width){
  ggsave(
    get_pub_figures_path(
      type = type, 
      pub_date = pub_date,
      test_output = test_output,
      check_mode = "write", 
      create_dir = TRUE),
    plot = plot,
    height = height,
    width = width,
    dpi = 600,
    device = "png")
}
