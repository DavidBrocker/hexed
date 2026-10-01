# Load packages
library(visNetwork)
library(tidyverse)
# library(musickitr)
library(tools)
library(htmltools)
# library(themekitr)
library(glue)
library(base64enc)

# --- Pull real descriptions out of the package's Rd docs ---

get_rd_description <- function(rd) {
  desc_tag <- Filter(\(x) attr(x, "Rd_tag") == "\\description", rd)
  if (length(desc_tag) == 0) {
    return(NA_character_)
  }

  lines <- capture.output(Rd2txt(
    desc_tag[[1]],
    fragment = TRUE,
    options = list(underline_titles = FALSE)
  ))
  lines <- trimws(lines)
  lines <- lines[lines != "" & lines != "Description:"]
  paste(lines, collapse = " ")
}

# --- Pull author/creator names out of DESCRIPTION ---
# Modern packages (basically everything tidyverse-adjacent) use the
# Authors@R field, which is R code defining a vector of person() objects
# with roles ("aut", "cre", "ctb", ...) -- eval it and keep only authors
# and creators, not every contributor. Older-style packages just have a
# plain-text Author field, which becomes the fallback. Wrapped in
# tryCatch because Authors@R is arbitrary code -- no guarantee it evals
# cleanly for every package on CRAN.
get_pkg_authors <- function(pkg_name) {
  desc <- packageDescription(pkg_name)
  authors_r <- desc$`Authors@R`

  from_authors_r <- tryCatch(
    {
      if (is.null(authors_r) || !nzchar(authors_r)) {
        NA_character_
      } else {
        people <- eval(parse(text = authors_r))
        people <- people[map_lgl(people, \(p) any(p$role %in% c("aut", "cre")))]
        if (length(people) == 0) {
          NA_character_
        } else {
          format(people, include = c("given", "family")) |>
            str_flatten_comma(last = " and ")
        }
      }
    },
    error = \(e) NA_character_
  )

  if (!is.na(from_authors_r)) {
    return(from_authors_r)
  }

  if (!is.null(desc$Author) && nzchar(desc$Author)) {
    desc$Author |>
      str_remove_all("\\[[^]]*\\]") |>
      str_squish()
  } else {
    "Unknown author"
  }
}

# --- Central-node hex sticker, embedded as a data URI so the widget ---
# --- stays self-contained (no relative-path image that breaks the ---
# --- moment the HTML file is opened from somewhere else) ---
# Coverage is Posit/tidyverse-ecosystem stickers (see bw/), not every
# CRAN package -- NA when there's no sticker for this one, and the shape
# logic below falls back to a plain hexagon so the central node still
# reads as "the special one."
hex_data_uri <- function(pkg_name, hex_dir = "bw") {
  path <- file.path(hex_dir, paste0(pkg_name, ".svg"))
  if (!file.exists(path)) {
    return(NA_character_)
  }
  paste0("data:image/svg+xml;base64,", base64enc::base64encode(path))
}

# --- Detect prefix clusters among the exported functions ---
# e.g. str_detect/str_extract/str_replace all share the "str" prefix.
# Only prefixes that recur at least `min_n` times become a real group --
# a one-off "foo_bar" shouldn't get its own cluster. Non-function nodes
# (datasets, the package itself) don't participate.
detect_prefix_groups <- function(nodes, min_n = 3) {
  nodes |>
    mutate(prefix = if_else(type == "function", str_extract(id, "^[a-zA-Z0-9]+(?=_)"), NA_character_)) |>
    add_count(prefix, name = "prefix_n") |>
    mutate(
      group = if_else(!is.na(prefix) & prefix_n >= min_n, prefix, "ungrouped"),
      prefix = NULL,
      prefix_n = NULL
    )
}

# --- Build the node/edge tables for one package ---
build_package_tree <- function(pkg_name, hex_dir = "bw") {
  requireNamespace(pkg_name, quietly = TRUE)
  ns <- asNamespace(pkg_name)
  exported <- getNamespaceExports(pkg_name)

  rd_db <- Rd_db(pkg_name)

  description_lookup <-
    map(rd_db, function(rd) {
      aliases <- Filter(\(x) attr(x, "Rd_tag") == "\\alias", rd) |>
        map_chr(\(x) as.character(x[[1]]))

      tibble(alias = aliases, description = get_rd_description(rd))
    }) |>
    list_rbind() |>
    distinct(alias, .keep_all = TRUE)

  pkg_description <- packageDescription(pkg_name)$Description |> trimws()
  pkg_author <- get_pkg_authors(pkg_name)

  # is.function() distinguishes functions from exported datasets/other
  # objects (R6 generators, environments, S4 classes...) -- anything
  # that isn't a function currently gets bucketed as "dataset". That's
  # an approximation, not a real type system; fine for a first pass.
  is_fn <- map_lgl(exported, \(nm) {
    obj <- tryCatch(get(nm, envir = ns), error = \(e) NULL)
    is.function(obj)
  })

  # `id` has to be a genuinely unique key -- it can't just be pkg_name,
  # because glue::glue(), visNetwork::visNetwork(), and presumably a
  # few others export a function with the exact same name as the
  # package. `label` (what's actually shown/read) is kept separate from
  # `id` (what's used internally to key nodes/edges) specifically so
  # that coincidence can't collide -- no exported symbol can ever equal
  # "<pkg>::self" since "::" isn't legal inside a bare identifier.
  pkg_id <- paste0(pkg_name, "::self")

  nodes <-
    tibble(
      id = c(pkg_id, exported),
      label = c(pkg_name, exported),
      type = c("package", if_else(is_fn, "function", "dataset"))
    ) |>
    detect_prefix_groups() |>
    left_join(description_lookup, by = c("label" = "alias")) |>
    mutate(
      description = case_when(
        type == "package" ~ pkg_description,
        is.na(description) ~ "No description available.",
        TRUE ~ description
      ),
      title = map2_chr(label, description, \(nm, desc) {
        as.character(
          tagList(
            tags$strong(nm),
            tags$br(),
            tags$span(style = "color:#aaa;", desc)
          )
        )
      }),
      font = "14px proximanovaexcn-regular black",
      image = if_else(type == "package", hex_data_uri(pkg_name, hex_dir), NA_character_),
      shape = case_when(
        type == "package" & !is.na(image) ~ "image",
        type == "package" ~ "hexagon",
        type == "function" ~ "dot",
        type == "dataset" ~ "database"
      )
    )

  edges <- tibble(from = pkg_id, to = exported)

  list(
    nodes = nodes,
    edges = edges,
    pkg_description = pkg_description,
    pkg_author = pkg_author
  )
}

# --- Render one package as a visNetwork widget ---
# Building nodes/edges fresh inside this function every call (rather
# than mutating a persistent widget/proxy) is what keeps this safe to
# call again for a different package -- there's no shared state left
# over from the previous call for a stale root node to hide in. That
# only becomes a real risk again if this gets wrapped in Shiny with
# visNetworkProxy() for smoother package-to-package transitions --
# worth remembering if that's the direction this goes next, since a
# proxy update needs an explicit visRemoveNodes()/visRemoveEdges() (or
# a full visNetworkProxy() |> visSetData()... i.e a full reset) before
# adding the new package's nodes, or the old root lingers.
plot_package_tree <- function(pkg_name, hex_dir = "bw") {
  g <- build_package_tree(pkg_name, hex_dir)

  visNetwork(
    main = list(
      text = paste0("{", pkg_name, "}"),
      style = "font-family: Muna;
           font-size: 22px;"
    ),
    submain = list(
      text = paste0(g$pkg_description, "   ·   {", pkg_name, "} — ", g$pkg_author),
      style = "font-family: Muna;
           text-align: left;
           font-size: 12px;"
    ),
    g$nodes,
    g$edges
  ) |>
    visInteraction(
      tooltipStyle = "
      position: fixed;
      visibility: hidden;
      padding: 10px;
      background-color: #1e1e2e;
      color: #f5f5f5;
      border-radius: 8px;
      font-family: 'Segoe UI', sans-serif;
      font-size: 13px;
      box-shadow: 0 2px 8px rgba(0,0,0,0.3);
    "
    )
}

# Guarded so app.R can source() this file for its function definitions
# without also re-running (and paying for) these demo calls every time
# the app starts -- interactive() is TRUE in a console/RStudio session,
# FALSE when this file is sourced from a script or a running Shiny app.
if (interactive()) {
  x <- plot_package_tree("purrr")
}

# --- One level up: the ecosystem view -----------------------------------
# Same hub-and-spoke shape as build_package_tree(), just one layer
# higher: instead of package -> its functions, this is hub package ->
# its member packages. tidyverse_packages(include_self = FALSE) is the
# real, maintained member list (from the tidyverse package itself), not
# a hardcoded vector that goes stale the next time a package joins or
# leaves the tidyverse.
#
# Every node here is itself a package, unlike the per-package tree
# (where only the central node got a hex image and children were plain
# dots/database icons) -- so `image` is looked up for every row, and
# `value` gives the hub a bit more visual weight so it reads as the
# center of the force layout, not just another spoke.
build_ecosystem_tree <- function(hub = "tidyverse", hex_dir = "bw") {
  requireNamespace(hub, quietly = TRUE)
  members <- tidyverse_packages(include_self = FALSE)

  member_desc <- map_chr(members, \(p) {
    tryCatch(packageDescription(p)$Description |> trimws(), error = \(e) NA_character_)
  })

  hub_description <- packageDescription(hub)$Description |> trimws()
  hub_author <- get_pkg_authors(hub)
  hub_id <- paste0(hub, "::self")

  nodes <-
    tibble(
      id = c(hub_id, members),
      label = c(hub, members),
      type = c("hub", rep("package", length(members))),
      description = c(hub_description, member_desc)
    ) |>
    mutate(
      description = if_else(is.na(description), "No description available.", description),
      title = map2_chr(label, description, \(nm, desc) {
        as.character(
          tagList(
            tags$strong(nm),
            tags$br(),
            tags$span(style = "color:#aaa;", desc)
          )
        )
      }),
      font = "14px proximanovaexcn-regular black",
      image = map_chr(label, \(nm) hex_data_uri(nm, hex_dir)),
      shape = if_else(!is.na(image), "image", "hexagon"),
      value = if_else(type == "hub", 3, 1)
    )

  edges <- tibble(from = hub_id, to = members)

  list(
    nodes = nodes,
    edges = edges,
    hub_description = hub_description,
    hub_author = hub_author
  )
}

# Clicking a package node sends its id to Shiny as `node_clicked`, used
# by app.R to drill into that package's own plot_package_tree() as a
# separate view (not a modal). This deliberately does NOT use
# visNetwork's automatic input$<id>_selected -- that only invalidates
# when the clicked value *changes*, so going back to this view and
# re-clicking the same package wouldn't refire it (Shiny dedupes
# identical consecutive input values). {priority: "event"} forces every
# click to register regardless of repeats. Using doubleClick rather
# than select on purpose -- single-click fires too easily off the tail
# end of a drag on a force-directed graph, and with ~30 nodes on screen
# at once that's a lot of accidental navigation.
plot_ecosystem_tree <- function(hub = "tidyverse", hex_dir = "bw") {
  g <- build_ecosystem_tree(hub, hex_dir)

  visNetwork(
    main = list(
      text = paste0("{", hub, "}"),
      style = "font-family: Muna;
           font-size: 22px;"
    ),
    submain = list(
      text = paste0(g$hub_description, "   ·   {", hub, "} — ", g$hub_author),
      style = "font-family: Muna;
           text-align: left;
           font-size: 12px;"
    ),
    g$nodes,
    g$edges
  ) |>
    visNodes(scaling = list(min = 15, max = 45)) |>
    visInteraction(
      tooltipStyle = "
      position: fixed;
      visibility: hidden;
      padding: 10px;
      background-color: #1e1e2e;
      color: #f5f5f5;
      border-radius: 8px;
      font-family: 'Segoe UI', sans-serif;
      font-size: 13px;
      box-shadow: 0 2px 8px rgba(0,0,0,0.3);
    "
    ) |>
    visEvents(doubleClick = "function(props) {
      Shiny.setInputValue(
        'node_clicked',
        props.nodes.length ? props.nodes[0] : null,
        {priority: 'event'}
      );
    }")
}

if (interactive()) {
  y <- plot_ecosystem_tree()
}

# Next up:
# - drill-down: clicking a package node in the ecosystem view should
#   plausibly hand off into plot_package_tree() for that package --
#   needs Shiny (or at least visNetworkProxy) to do live, not a static
#   widget swap
# - starfield/scroll integration with musickitr is still its own,
#   separate layer -- deliberately not started
# - prefix clustering (detect_prefix_groups()) currently just feeds a
#   `group` column to visNetwork's automatic per-group coloring -- kept
#   as color-only for now since whether/how to lean into it is a
#   narrative call, not a technical one
# - is.function() bucketing is coarse -- R6 generators, S4 classes, and
#   environments all currently fall into "dataset"; worth a real type
#   check later if that turns out to matter for a given package
