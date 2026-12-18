# Scientific background and template references ----------------------------
#
# The four geometric drawing templates are inspired by previously published
# motor assessment protocols. They are adapted to a common digital canvas
# and are not intended as exact reproductions of the original tests.
#
# All templates:
# - Canvas dimensions: 140 x 140 mm
# - Image resolution: 700 x 700 px
# - Intended spatial resolution: 5 px/mm
# - Reference line thickness: approximately 0.5 mm
#
#
# 1. Three-turn Archimedean spiral -----------------------------------------
#
# Based on the spiral tracing protocol described by Berki et al. (2025),
# using three turns and 15 mm spacing between consecutive turns.
#
# Berki AJ, Ding H, Palotai M, et al. (2025).
# Subthalamic stimulation evokes hyperdirect high beta interruption
# and cortical high gamma entrainment in Parkinson's disease.
# npj Parkinson's Disease.
# https://doi.org/10.1038/s41531-025-00965-6
#
# Implemented geometry:
# - Three turns
# - 15 mm spacing between turns
# - Initial radius: 2 mm
# - Final radius: 47 mm
#
#
# 2. Five-turn Archimedean spiral ------------------------------------------
#
# Inspired by Smits et al. (2014), who used a spiral template with
# 12 mm spacing between turns, and Hopfner et al. (2024), who used
# a five-turn spiral template with a radius of 65 mm.
#
# Smits EJ, Tolonen AJ, Cluitmans L, et al. (2014).
# Standardized handwriting to assess bradykinesia, micrographia
# and tremor in Parkinson's disease.
# PLOS ONE, 9(5), e97614.
# https://doi.org/10.1371/journal.pone.0097614
#
# Original template illustrations (Figure 1):
# https://doi.org/10.1371/journal.pone.0097614.g001
#
# Hopfner F, Tietz A, D'Elia Y, et al. (2024).
# Archimedes Spiral Ratings: Determinants and Population-Based
# Limits of Normal.
# Movement Disorders Clinical Practice, 11(10), 1257-1265.
# https://doi.org/10.1002/mdc3.14201
#
# Implemented geometry:
# - Five turns
# - 12 mm spacing between turns
# - Initial radius: 2 mm
# - Final radius: 62 mm
#
# Note: Hopfner et al. used a tracing corridor rather than
# a single reference line.
#
#
# 3. Circle test -----------------------------------------------------------
#
# Based on Smits et al. (2014), described above.
#
# Implemented geometry:
# - Diameter: 120 mm
# - Radius: 60 mm
# - Starting position marked at 12 o'clock
#
# Original protocol:
# Ten continuous clockwise revolutions.
#
#
# 4. Star test -------------------------------------------------------------
#
# Adapted from Smits et al. (2014), described above.
#
# Implemented geometry:
# - Eight radial lines
# - Angular separation: 45 degrees
# - Radius: 50 mm
# - Total diameter: 100 mm
#
# Original protocol:
# Trace each line from the centre to its endpoint and back,
# starting with the upward-pointing line and progressing clockwise.
#
# The radial line length has been adapted to fit the common
# digital canvas.

library(tidyverse)

# Common canvas parameters -------------------------------------------------

canvas_mm <- 140
img_px <- 700

xlim <- c(-canvas_mm / 2, canvas_mm / 2)
ylim <- c(-canvas_mm / 2, canvas_mm / 2)

px_per_mm <- img_px / canvas_mm
dpi <- px_per_mm * 25.4

line_width_mm <- 0.5
line_lw <- line_width_mm / 0.75

output_dir <- "inst/extdata"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


# Functions ----------------------------------------------------------------

# Generate Archimedean spiral
create_spiral <- function(
  n_turns,
  turn_spacing_mm,
  initial_radius_mm = 2,
  clockwise = TRUE,
  n_points = 5000
) {
  b <- turn_spacing_mm / (2 * pi)
  direction <- if (clockwise) -1 else 1

  tibble(
    theta = seq(0, n_turns * 2 * pi, length.out = n_points)
  ) |>
    mutate(
      r = initial_radius_mm + b * theta,
      x = r * cos(theta),
      y = direction * r * sin(theta),
      path_id = 1
    )
}


# Generate circle
create_circle <- function(
  radius_mm = 60,
  n_points = 5000
) {
  tibble(
    theta = seq(0, 2 * pi, length.out = n_points)
  ) |>
    mutate(
      x = radius_mm * sin(theta),
      y = radius_mm * cos(theta),
      path_id = 1
    )
}


# Generate star
create_star <- function(
  radius_mm = 50,
  n_directions = 8,
  n_points_per_line = 500
) {
  angles <- seq(
    0,
    2 * pi,
    length.out = n_directions + 1
  )[-(n_directions + 1)]

  map2(
    angles,
    seq_along(angles),
    \(angle, id) {
      tibble(
        r = seq(0, radius_mm, length.out = n_points_per_line),
        x = r * sin(angle),
        y = r * cos(angle),
        path_id = id
      )
    }
  ) |>
    list_rbind()
}


# Common plotting function
plot_template <- function(df) {
  ggplot(df, aes(x, y, group = path_id)) +
    geom_path(
      colour = "black",
      linewidth = line_lw,
      lineend = "round"
    ) +
    coord_equal(
      xlim = xlim,
      ylim = ylim,
      expand = FALSE
    ) +
    theme_void() +
    theme(
      plot.margin = margin(0, 0, 0, 0),
      plot.background = element_rect(
        fill = "white",
        colour = NA
      )
    )
}


# Common export function
save_template <- function(df, filename) {
  ggsave(
    filename = file.path(output_dir, filename),
    plot = plot_template(df),
    width = img_px,
    height = img_px,
    units = "px",
    dpi = dpi,
    bg = "white"
  )
}


# Generate templates -------------------------------------------------------

spiral_3 <- create_spiral(
  n_turns = 3,
  turn_spacing_mm = 15
)

spiral_5 <- create_spiral(
  n_turns = 5,
  turn_spacing_mm = 12
)

circle_bg <- plot_template(circle) +
  annotate(
    "point",
    x = 0,
    y = 60,
    shape = 4,
    size = 3,
    stroke = 0.6
  ) +
  annotate(
    "text",
    x = 0,
    y = 65,
    label = "Start",
    size = 3
  )

star <- create_star(
  radius_mm = 50,
  n_directions = 8
)


# Save background images ---------------------------------------------------

save_template(spiral_3, "bg_spiral_3.png")
save_template(spiral_5, "bg_spiral_5.png")
save_template(star, "bg_star.png")

ggsave(
  filename = file.path(output_dir, "bg_circle.png"),
  plot = circle_bg,
  width = img_px,
  height = img_px,
  units = "px",
  dpi = dpi,
  bg = "white"
)
