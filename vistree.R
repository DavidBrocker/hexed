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

# --- Usage signature from formals (function-precise) ------------------------
# The reliable spine: every closure has formals, so this never depends on a
# package shipping good Rd. Renders `name(arg, arg = default, ...)`; defaults
# are deparsed and truncated so a monster default can't blow out the header.
fn_usage <- function(fn_name, ns) {
  obj <- tryCatch(get(fn_name, envir = ns), error = \(e) NULL)
  if (!is.function(obj) || is.primitive(obj)) {
    return(paste0(fn_name, "(...)"))
  }
  fmls <- formals(obj)
  if (length(fmls) == 0) {
    return(paste0(fn_name, "()"))
  }
  parts <- imap_chr(fmls, function(default, arg) {
    dep <- paste(deparse(default), collapse = " ")
    if (!nzchar(dep)) {
      return(arg)
    }
    if (str_length(dep) > 30) dep <- paste0(str_sub(dep, 1, 27), "...")
    paste0(arg, " = ", dep)
  })
  paste0(fn_name, "(", str_flatten_comma(parts), ")")
}

# --- Per-argument descriptions from the Rd \arguments block (topic-level) ----
# Parallels get_rd_description(): same Rd_db source, same Rd2txt fragment
# trick, walking \item tags inside \arguments. One \item can name several
# args ("x, y") -- split onto their own rows.
get_rd_arguments <- function(rd) {
  arg_block <- Filter(\(x) attr(x, "Rd_tag") == "\\arguments", rd)
  if (length(arg_block) == 0) {
    return(tibble(arg = character(), description = character()))
  }
  items <- Filter(\(x) attr(x, "Rd_tag") == "\\item", arg_block[[1]])
  if (length(items) == 0) {
    return(tibble(arg = character(), description = character()))
  }
  map(items, function(item) {
    names_txt <- str_squish(paste(capture.output(Rd2txt(item[[1]], fragment = TRUE)), collapse = " "))
    desc_txt <- paste(trimws(capture.output(Rd2txt(item[[2]], fragment = TRUE))), collapse = " ")
    tibble(arg = str_split_1(names_txt, "\\s*,\\s*"), description = str_squish(desc_txt))
  }) |>
    list_rbind() |>
    filter(arg != "")
}

# --- The real argument list: formals decide which, Rd supplies meaning -------
# Correctness step. One .Rd documents a whole family (pluck / pluck<- /
# chuck), so get_rd_arguments() returns the union; the left-join on this
# function's own formals drops the siblings' args. Undocumented args keep a
# placeholder rather than vanishing.
fn_arguments <- function(fn_name, ns, rd_args) {
  obj <- tryCatch(get(fn_name, envir = ns), error = \(e) NULL)
  if (!is.function(obj) || is.primitive(obj)) {
    return(tibble(arg = character(), description = character()))
  }
  real <- names(formals(obj))
  if (is.null(real)) {
    return(tibble(arg = character(), description = character()))
  }
  tibble(arg = real) |>
    left_join(rd_args, by = "arg") |>
    mutate(description = coalesce(description, "\u2014"))
}

# --- Compose the modal body (client-side overlay injects this string) -------
# Mirrors how the hover `title` is pre-rendered: all HTML built in R with
# htmltools so the browser-side click handler stays dumb (show overlay, drop
# this string in). Monospace usage line, description, then an args table.
build_modal_html <- function(label, usage, description, arguments) {
  arg_rows <-
    if (nrow(arguments) == 0) {
      tags$p(style = "color:#888;font-style:italic;", "No documented arguments.")
    } else {
      tags$table(
        style = "border-collapse:collapse;margin-top:8px;width:100%;",
        pmap(arguments, function(arg, description) {
          tags$tr(
            tags$td(style = "vertical-align:top;padding:3px 10px 3px 0;font-family:monospace;
                             color:#8ec07c;white-space:nowrap;", arg),
            tags$td(style = "padding:3px 0;color:#ddd;", description)
          )
        })
      )
    }
  as.character(tagList(
    tags$h3(style = "margin:0 0 4px;font-family:'Muna',sans-serif;", label),
    tags$pre(style = "margin:0 0 10px;padding:8px;background:#282828;border-radius:6px;
                      font-size:13px;overflow-x:auto;color:#fabd2f;", usage),
    tags$p(style = "margin:0;color:#ccc;", description),
    arg_rows
  ))
}

# Quick isolated sanity check on the capture helpers.
if (interactive()) {
  .ns <- asNamespace("purrr")
  .rd <- Rd_db("purrr")
  .al <- map(.rd, \(rd) Filter(\(x) attr(x, "Rd_tag") == "\\alias", rd) |>
    map_chr(\(x) as.character(x[[1]])))
  .ri <- which(map_lgl(.al, \(a) "map" %in% a))[1]
  cat(fn_usage("map", .ns), "\n")
  print(fn_arguments("map", .ns, get_rd_arguments(.rd[[.ri]])))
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
# Hover tooltips should tease, not duplicate the click modal: first sentence of
# the description, capped at `max` characters.
first_sentence <- function(x, max = 140) {
  s <- str_squish(x)
  s <- coalesce(str_extract(s, "^.*?[.!?](?=\\s|$)"), s)
  if_else(str_length(s) > max, paste0(str_sub(s, 1, max - 1), "\u2026"), s)
}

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

  # Parallel to description_lookup: alias -> that function's Rd \arguments
  # tibble. Built here (not at top level) because it needs rd_db, which only
  # exists inside this function.
  arguments_lookup <- map(rd_db, function(rd) {
    aliases <- Filter(\(x) attr(x, "Rd_tag") == "\\alias", rd) |>
      map_chr(\(x) as.character(x[[1]]))
    set_names(rep(list(get_rd_arguments(rd)), length(aliases)), aliases)
  }) |> list_flatten(name_spec = "{inner}") # drop the Rd-file prefix, or lookups by alias miss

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
      title = pmap_chr(list(label, description, type), \(nm, desc, ty) {
        as.character(
          tagList(
            tags$strong(nm),
            tags$br(),
            tags$span(style = "color:#aaa;", if (ty == "function") first_sentence(desc) else desc)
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
      ),
      # usage signature only for functions; modal_html is the pre-rendered
      # body the client-side click handler will inject into the overlay.
      usage = map2_chr(label, type, \(nm, ty) {
        if (ty == "function") fn_usage(nm, ns) else NA_character_
      }),
      modal_html = pmap_chr(
        list(label, type, usage, description),
        \(nm, ty, use, desc) {
          if (ty != "function") {
            NA_character_
          } else {
            build_modal_html(
              nm, use, desc,
              fn_arguments(nm, ns, arguments_lookup[[nm]] %||%
                tibble(arg = character(), description = character()))
            )
          }
        }
      ),
      used = NA_integer_ # <- reserved for usage-based styling later
    )

  edges <- tibble(from = pkg_id, to = exported)

  list(
    nodes = nodes,
    edges = edges,
    pkg_description = pkg_description,
    pkg_author = pkg_author
  )
}

# --- Client-side click modal ------------------------------------------------
# Static-build replacement for the Shiny node_clicked hook. Builds one hidden
# overlay inside the widget, and on node click drops that node's pre-rendered
# `modal_html` (from build_package_tree()) into it. Nodes without modal_html
# (the hub, datasets) do nothing. Close with the x, a backdrop click, or Esc.
# Reads node data from the live vis DataSet so it works regardless of how
# htmlwidgets serialised the nodes data frame.
add_fn_modal <- function(vis) {
  htmlwidgets::onRender(vis, r"---(
    function(el, x) {
      var network = this.network;
      el.style.position = 'relative';

      var overlay = document.createElement('div');
      overlay.style.cssText = 'display:none;position:absolute;inset:0;z-index:10;' +
        'background:rgba(0,0,0,0.55);align-items:center;justify-content:center;';

      var card = document.createElement('div');
      card.style.cssText = 'position:relative;box-sizing:border-box;width:min(560px,90%);' +
        'max-height:80%;overflow:auto;padding:18px 20px;background:#1e1e2e;color:#f5f5f5;' +
        'border-radius:10px;box-shadow:0 8px 30px rgba(0,0,0,0.5);' +
        'font-family:Segoe UI,sans-serif;font-size:13px;';

      var closeBtn = document.createElement('button');
      closeBtn.textContent = '×';
      closeBtn.setAttribute('aria-label', 'Close');
      closeBtn.style.cssText = 'position:absolute;top:6px;right:10px;border:0;' +
        'background:none;color:#aaa;font-size:22px;cursor:pointer;line-height:1;';

      var body = document.createElement('div');
      card.appendChild(closeBtn);
      card.appendChild(body);
      overlay.appendChild(card);
      el.appendChild(overlay);

      function hide() { overlay.style.display = 'none'; body.innerHTML = ''; }
      function show(html) {
        el.querySelectorAll('.vis-tooltip').forEach(function(t) { t.style.visibility = 'hidden'; });
        body.innerHTML = html;
        overlay.style.display = 'flex';
      }

      overlay.addEventListener('click', function(e) { if (e.target === overlay) hide(); });
      closeBtn.addEventListener('click', hide);
      document.addEventListener('keydown', function(e) { if (e.key === 'Escape') hide(); });

      function openNode(id) {
        var node = network.body.data.nodes.get(id);
        var html = node && node.modal_html;
        if (html && html !== 'NA') show(html);
      }

      network.on('click', function(params) {
        if (!params.nodes.length) return;
        openNode(params.nodes[0]);
      });

      // --- Search box: find a function in the hairball by name -------------
      // Autocomplete over every node that has a modal (i.e. functions). Picking
      // one selects + centres the node and opens its modal.
      var all = network.body.data.nodes.get();
      var fnNodes = all.filter(function(n) { return n.modal_html && n.modal_html !== 'NA'; });
      fnNodes.sort(function(a, b) { return String(a.label).localeCompare(String(b.label)); });

      var listId = 'fn-search-' + Math.random().toString(36).slice(2);
      var list = document.createElement('datalist');
      list.id = listId;
      fnNodes.forEach(function(n) {
        var o = document.createElement('option');
        o.value = n.label;
        list.appendChild(o);
      });

      var box = document.createElement('input');
      box.type = 'search';
      box.placeholder = 'Find a function\u2026';
      box.setAttribute('list', listId);
      box.setAttribute('aria-label', 'Find a function');
      box.autocomplete = 'off';
      box.style.cssText = 'position:absolute;top:8px;right:8px;z-index:5;width:210px;' +
        'padding:6px 10px;border:1px solid #444;border-radius:8px;background:#1e1e2e;' +
        'color:#f5f5f5;font-size:13px;font-family:Segoe UI,sans-serif;outline:none;';
      el.appendChild(list);
      el.appendChild(box);

      function findNode(q) {
        q = q.trim().toLowerCase();
        if (!q) return null;
        var hit = fnNodes.find(function(n) { return String(n.label).toLowerCase() === q; }) ||
          fnNodes.find(function(n) { return String(n.label).toLowerCase().indexOf(q) === 0; }) ||
          fnNodes.find(function(n) { return String(n.label).toLowerCase().indexOf(q) !== -1; });
        return hit || null;
      }

      function goTo(q) {
        var n = findNode(q);
        if (!n) {
          box.style.borderColor = '#e06c75';
          setTimeout(function() { box.style.borderColor = '#444'; }, 700);
          return;
        }
        box.value = n.label;
        openNode(n.id);
        try {
          if (el.__fnReveal) el.__fnReveal(n.id);  // open its cluster first, if any
          network.selectNodes([n.id]);
          network.focus(n.id, { scale: 1.2, animation: { duration: 500, easingFunction: 'easeInOutQuad' } });
        } catch (err) { console.error('search focus failed:', err); }
        box.blur();
      }

      box.addEventListener('change', function() { goTo(box.value); });
      box.addEventListener('keydown', function(e) {
        e.stopPropagation();
        if (e.key === 'Enter') goTo(box.value);
      });
    }
  )---")
}

# --- Prefix clustering: collapse the hairball -------------------------------
# build_package_tree() tags every function with a `group` (its name prefix:
# map_*, flatten_*, is_*, ...; see detect_prefix_groups()). On render each group
# of 3+ functions collapses into one labelled cluster node, plus one catch-all
# cluster for functions that share no prefix. Behaviour:
#   - Click a cluster: it opens as concentric rings of functions. Only one
#     cluster is open at a time (opening another closes the first).
#   - Click the hub or empty canvas: closes the open cluster.
#   - Toolbar button: expand / collapse everything.
#   - The view auto-fits after each change; layout is frozen once it settles
#     so rings stay put.
#   - The search box (add_fn_modal) calls el.__fnReveal() so finding a function
#     inside a closed cluster opens that cluster first.
add_prefix_clusters <- function(vis) {
  htmlwidgets::onRender(vis, r"---(
    function(el, x) {
      var net = this.network;
      var data = net.body.data.nodes.get();
      var hub = data.find(function(n) { return n.type === 'package'; });
      var hubId = hub ? hub.id : null;

      // Named prefix groups, plus one catch-all cluster for the functions that
      // share no prefix with anything else.
      var OTHER = '(other)';
      var PREFIX = 'cluster:';
      var members = {}, otherSet = {};
      data.forEach(function(n) {
        if (n.group && n.group !== 'ungrouped') {
          (members[n.group] = members[n.group] || []).push(n.id);
        } else if (n.modal_html && n.modal_html !== 'NA') {
          (members[OTHER] = members[OTHER] || []).push(n.id);
          otherSet[n.id] = true;
        }
      });
      var groups = Object.keys(members);
      var openGroup = null;
      var canvas = el.querySelector('canvas');

      net.setOptions({
        interaction: { hover: true },
        physics: { barnesHut: { springLength: 200, avoidOverlap: 0.8, gravitationalConstant: -6000 } }
      });

      var ANIM = { duration: 500, easingFunction: 'easeInOutQuad' };
      function fitAll() { net.fit({ animation: ANIM }); }
      function fitTo(ids) {
        var live = ids.filter(function(id) { return net.body.nodes[id]; });
        if (hubId) live.push(hubId);
        net.fit({ nodes: live, animation: ANIM });
      }

      // Concentric rings, ~58px per node, so big groups stay readable.
      function ringRelease(clusterPos, positions) {
        var ids = Object.keys(positions), out = {};
        var r = 90, placed = 0;
        while (placed < ids.length) {
          var cap = Math.max(6, Math.floor(2 * Math.PI * r / 58));
          var n = Math.min(cap, ids.length - placed);
          for (var i = 0; i < n; i++) {
            var a = 2 * Math.PI * i / n;
            out[ids[placed + i]] = { x: clusterPos.x + r * Math.cos(a), y: clusterPos.y + r * Math.sin(a) };
          }
          placed += n;
          r += 60;
        }
        return out;
      }

      function clusterGroup(g) {
        var isOther = (g === OTHER);
        var first = net.body.nodes[members[g][0]];
        var col = first && first.options && first.options.color ? first.options.color : {};
        if (isOther) col = { background: '#9aa0a6', border: '#6b7076' };
        var name = isOther ? 'other' : g + '_*';
        net.cluster({
          joinCondition: isOther ? function(o) { return otherSet[o.id] === true; }
                                 : function(o) { return o.group === g; },
          clusterNodeProperties: {
            id: PREFIX + g,
            label: name + '  (' + members[g].length + ')',
            shape: 'dot',
            size: 18 + 4 * Math.sqrt(members[g].length),
            borderWidth: 3,
            shapeProperties: { borderDashes: [5, 4] },  // dashed = "closed, click to open"
            color: { background: col.background, border: col.border },
            font: { size: 18, color: '#000000' },
            title: '<strong>' + name + '</strong><br><span style="color:#aaa;">' +
                   members[g].length + ' functions — click to open</span>'
          },
          clusterEdgeProperties: { width: 1.5 }
        });
      }

      function collapseAll() { groups.forEach(clusterGroup); openGroup = null; }

      function closeOpen() {
        if (openGroup) { clusterGroup(openGroup); openGroup = null; fitAll(); syncBtn(); }
      }

      function openGroupFn(g) {
        if (openGroup && openGroup !== g) { clusterGroup(openGroup); openGroup = null; }
        net.openCluster(PREFIX + g, { releaseFunction: ringRelease });
        openGroup = g;
        setTimeout(function() { fitTo(members[g]); }, 30);
        syncBtn();
      }

      function openEverything() {
        Object.keys(net.body.nodes).forEach(function(id) {
          if (net.isCluster(id)) net.openCluster(id, { releaseFunction: ringRelease });
        });
        openGroup = null;
        setTimeout(fitAll, 30);
      }

      function anyClosed() {
        return Object.keys(net.body.nodes).some(function(id) { return net.isCluster(id); });
      }

      // Used by the search box: open the cluster holding this node, if any.
      el.__fnReveal = function(id) {
        var held = net.clustering.clusteredNodes && net.clustering.clusteredNodes[id];
        if (held) openGroupFn(String(held.clusterId).slice(PREFIX.length));
      };

      // --- Hint line: tells first-time visitors what's clickable -----------
      var hint = document.createElement('div');
      hint.textContent = 'Click a group to open it · click the hub or empty space to close it · search to jump to a function';
      hint.style.cssText = 'position:absolute;bottom:10px;left:50%;transform:translateX(-50%);z-index:4;' +
        'font:12px Segoe UI,sans-serif;color:#777;pointer-events:none;transition:opacity .8s;' +
        'white-space:nowrap;';
      el.appendChild(hint);
      var hintGone = false;
      function hideHint() { if (!hintGone) { hintGone = true; hint.style.opacity = '0'; } }

      // --- Toolbar button --------------------------------------------------
      var btn = document.createElement('button');
      btn.style.cssText = 'position:absolute;top:8px;right:230px;z-index:5;padding:6px 10px;' +
        'border:1px solid #444;border-radius:8px;background:#1e1e2e;color:#f5f5f5;' +
        'font-size:13px;font-family:Segoe UI,sans-serif;cursor:pointer;';
      function syncBtn() { btn.textContent = anyClosed() ? 'Expand all' : 'Collapse groups'; }
      btn.addEventListener('click', function() {
        hideHint();
        if (anyClosed()) openEverything(); else { collapseAll(); setTimeout(fitAll, 30); }
        syncBtn();
      });
      el.appendChild(btn);

      // --- Interaction -----------------------------------------------------
      net.on('click', function(params) {
        hideHint();
        var id = params.nodes.length ? params.nodes[0] : null;
        if (id && net.isCluster(id)) { openGroupFn(String(id).slice(PREFIX.length)); return; }
        if (!id || id === hubId) closeOpen();
      });
      net.on('hoverNode', function(p) {
        if (canvas && net.isCluster(p.node)) canvas.style.cursor = 'pointer';
      });
      net.on('blurNode', function() { if (canvas) canvas.style.cursor = 'default'; });

      // --- Start collapsed; freeze layout once it settles ------------------
      collapseAll();
      syncBtn();
      var frozen = false;
      function freeze() {
        if (frozen) return;
        frozen = true;
        net.setOptions({ physics: false });
        fitAll();
      }
      net.once('stabilized', freeze);
      setTimeout(freeze, 5000);
    }
  )---")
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
    g$edges,
    width = "100%",
    height = "88vh"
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
    ) |>
    add_prefix_clusters() |>
    add_fn_modal()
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
# - client-side modal: DONE as add_fn_modal() (onRender click handler);
#   written 2026-11-27, awaiting browser click test (map, reduce)
# - drill-down, static version: clustering (network.cluster/openCluster)
#   rather than the Shiny widget swap
# - starfield/scroll integration with musickitr is still its own,
#   separate layer -- deliberately not started
# - prefix clustering (detect_prefix_groups()) currently just feeds a
#   `group` column to visNetwork's automatic per-group coloring -- kept
#   as color-only for now since whether/how to lean into it is a
#   narrative call, not a technical one
# - is.function() bucketing is coarse -- R6 generators, S4 classes, and
#   environments all currently fall into "dataset"; worth a real type
#   check later if that turns out to matter for a given package
