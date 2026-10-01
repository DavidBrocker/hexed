library(tidyverse)

tibble(
  x = c(1, 1, 1, 2, 2, 3, 3, 3, 2, 2, 1, 3),
  y = c(1, 2, 1, 1, 2, 2, 2, 3, 3, 3, 3, 1)
) |> ggplot(aes(x, y)) +
  geom_tile(
    color = "white"
  ) +
  coord_fixed()

proc_fill <- function(x) {
  tibble(
    x = c(1, 2, 2, 1),
    y = c(1, 1, 2, 2),
    z = letters[1:4],
    fill =
      sample(
        c("grey", "black"),
        size = 4,
        replace = TRUE
      )
  ) |> ggplot(aes(x, y, fill = fill)) +
    geom_tile(
      color = "white"
    ) +
    coord_fixed() +
    theme_void() +
    scale_fill_identity()
}


# Formula
# proc_fill(n)
# n*n


proc_fill <- function(n) {
  tibble(
    x = rep(1:n, n) |> sort(),
    y = rep(1:n, n),
    fill = sample(colors(), n * n, replace = TRUE)
  ) |>
    ggplot(aes(x, y, fill = fill)) +
    geom_tile(
      color = "white"
    ) +
    coord_fixed() +
    theme_void() +
    scale_fill_identity()
}
