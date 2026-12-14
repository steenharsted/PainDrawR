library(devtools)
load_all()


my_data <- pdr_import_json(list.files(
  "R_sandbox/spiral",
  pattern = "json$",
  full.names = TRUE
)) |>
  dplyr::mutate(
    pdr_data = pdr_add_rgba(pdr_data)
  )

bg <- pdr_example_file("bg_spiral.png")

# PLots
my_data |>
  pdr_plot_rgba(
    background_image = bg
  )

my_data |>
  pdr_plot_rgba_heatmap()
