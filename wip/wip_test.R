library(here)
library(devtools)
library(tidyverse)

load_all()


load(file = here("wip", "pd_sample_data.rda"))
background_image <- png::readPNG("inst/extdata/mird_body_background.png")

alpha_data <- pd_json2pd("data-raw/Alpha_01_til_10.json")

alpha_data |> pd_recreate_drawing()

alpha_data |> pd_recreate_drawing(rasterize = FALSE)


grid::grid.newpage()
alpha_data |> pd_to_png_single() |> grid::grid.raster()

out |> filter(row_number() < 10) |> pd_recreate_drawing()
