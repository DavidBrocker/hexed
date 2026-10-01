library(tidyverse)
library(fs)
library(magick)

# Source hex stickers to convert
source_hex <- dir_ls("~/Desktop/SVG Files/SVG/", glob = "*.svg")

bw_dir <- path("bw/")
dir_create(bw_dir)

# Grayscale + resize a single hex sticker, writing the result into bw/
hex_bw <- function(file_path, file_name) {
  image_read(file_path) |>
    image_convert(colorspace = "Gray") |>
    image_resize("200x400") |>
    image_write(
      path = path(bw_dir, file_name),
      format = "svg"
    )
}

# Convert every sticker in parallel over (path, name) pairs
file_names <- path_file(source_hex)
walk2(source_hex, file_names, hex_bw)

# Read the grayscale versions back in for downstream use (e.g. vis node images)
bw_hex <- dir_ls(bw_dir, glob = "*.svg")
map_hex <- map(bw_hex, image_read)
