# =============================================================
# BIRD COUNT TRENDS: 3 regions x 2 seasons, any species
# Curved trend line + 95% band + CI bar on the side, exported as PNG/PDF.
#
# HOW TO USE
#   1. Set the working directory to this script's folder
#      (RStudio: Session > Set Working Directory > To Source File Location)
#   2. Edit the SETTINGS below, then run the whole script.
# The first run reads and cleans the raw files (slower) and saves the result to
# cache/all_data.rds. Later runs load that file instead, so they are much faster.
# =============================================================
library(tidyverse)

# =============================================================
# 0. SETTINGS
# =============================================================
species_to_plot <- c("Wood Duck", "Canada Goose")  # only used when run_all_species is FALSE
run_all_species <- TRUE       # TRUE = every species (curves are computed for all of them)
make_dropdown   <- TRUE       # TRUE = builds species_trends.html with a clickable species dropdown
span_value      <- 0.6        # curviness: 0.3-0.5 wigglier, 0.8-1 smoother
min_years       <- 8          # sites with fewer years show points only (no curve)

save_png <- FALSE             # one PNG per species in out_dir (slow for all species)
save_pdf <- FALSE             # one multi-page PDF, one page per species (slow for all species)

# entries that are NOT a single species get removed: genus-level / general "sp." names
# (e.g. "Accipiter sp.", "duck sp."), unidentified, slash pairs (e.g. "Cooper's/Sharp-shinned Hawk"),
# and hybrids. Edit this pattern if it removes too much or too little.
exclude_pattern <- "\\bsp{1,2}\\.?(\\s|$)|\\bunid|/|\\bhybrid|\\bx\\b"

out_dir  <- "output"

refresh_data <- FALSE         # TRUE = re-read the raw CSVs (use if your data changed)

# names the automatic matching can't catch: "variant" = "name to keep"
manual_fixes <- c(
  # "Rock Dove"    = "Rock Pigeon",
  # "Grey Catbird" = "Gray Catbird"
)

t0 <- Sys.time()
dir.create(out_dir, showWarnings = FALSE)
dir.create("cache",  showWarnings = FALSE)

# =============================================================
# 1. CLEANING FUNCTIONS
# =============================================================

# ignores capitalization, hyphens/dashes, apostrophes, accents and extra spaces,
# so "Eastern Screech-Owl" and "eastern screech owl" get the same key
name_key <- function(x) {
  x |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_replace_all("&", " and ") |>
    str_replace_all("[-\u2010-\u2015]", " ") |>
    str_replace_all("[^a-z0-9 ]", "") |>
    str_squish()
}

# normal wide files: species column + one column per year
tidy_wide <- function(df, region, season, species_col = NULL) {
  
  idx <- if (is.numeric(species_col)) {
    species_col
  } else if (is.character(species_col)) {
    which(str_to_lower(names(df)) == str_to_lower(species_col))[1]
  } else {
    which(str_detect(str_to_lower(names(df)), "species|common"))[1]
  }
  
  if (is.na(idx)) {
    stop("Can't find the species column for ", region, " ", season,
         ". First columns are: ", paste(head(names(df), 8), collapse = ", "))
  }
  
  df |>
    rename(species = all_of(names(df)[idx])) |>
    pivot_longer(
      cols             = matches("\\d{4}"),
      names_to         = "year",
      names_transform  = parse_number,
      values_to        = "count",
      values_transform = as.numeric
    ) |>
    select(species, year, count) |>
    mutate(region = region, season = season)
}

# Durham winter: title rows on top, years sit in a data row, species in column 3
tidy_durham_winter <- function(df) {
  is_year <- function(x) replace_na(str_detect(as.character(x), "^(19|20)\\d{2}$"), FALSE)
  
  hdr   <- which.max(apply(head(df, 15), 1, function(r) sum(is_year(r))))
  years <- as.character(unlist(df[hdr, ]))
  keep  <- is_year(years)
  body  <- df[-seq_len(hdr), ]
  
  body[, keep] |>
    set_names(years[keep]) |>
    mutate(species = body[[3]], .before = 1) |>
    pivot_longer(-species, names_to = "year", values_to = "count",
                 names_transform  = as.numeric,
                 values_transform = as.numeric) |>
    mutate(region = "Durham", season = "Winter")
}

# optional helper: lists names that differ by 1-2 letters (e.g. Gray / Grey) to review.
# Use it by hand:  find_possible_duplicates(unique(all_data$species))
find_possible_duplicates <- function(names_vec, max_dist = 2) {
  keys <- name_key(names_vec)
  d <- adist(keys); diag(d) <- Inf
  p <- which(d <= max_dist, arr.ind = TRUE)
  p <- p[p[, 1] < p[, 2], , drop = FALSE]
  tibble(name_a = names_vec[p[, 1]], name_b = names_vec[p[, 2]], distance = d[p]) |>
    arrange(distance, name_a)
}

# =============================================================
# 2. LOAD DATA (from cache if available, otherwise read + clean)
# =============================================================
cache_file <- "cache/all_data.rds"

if (file.exists(cache_file) && !refresh_data) {
  
  message("Loading cleaned data from cache...")
  all_data <- readRDS(cache_file)
  
} else {
  
  message("Reading and cleaning the raw files (first run only)...")
  
  durham_spring <- read_csv("../data/spring/durham_spring_final.csv", show_col_types = FALSE)
  jordan_lake_spring <- read_csv("../data/spring/jordan_lake_spring_final.csv", show_col_types = FALSE)
  chapel_hill_spring <- read_csv("../data/spring/chapel_hill_spring_final.csv", show_col_types = FALSE)
  
  durham_winter <- read_csv("../data/winter/Durham-1968-2023-winter.xlsx - DURCBC.csv", show_col_types = FALSE)
  chapel_hill_winter <- read_csv("../data/winter/chapel_hill_winter_final.csv", show_col_types = FALSE)
  jordan_lake_winter <- read_csv("../data/winter/jordan_lake_winter_final.csv", show_col_types = FALSE)
  
  all_data <- bind_rows(
    tidy_wide(durham_spring,      "Durham",      "Spring"),
    tidy_wide(jordan_lake_spring, "Jordan Lake", "Spring"),
    tidy_wide(chapel_hill_spring, "Chapel Hill", "Spring"),
    tidy_durham_winter(durham_winter),
    tidy_wide(jordan_lake_winter, "Jordan Lake", "Winter"),
    tidy_wide(chapel_hill_winter, "Chapel Hill", "Winter")
  ) |>
    mutate(species = str_squish(species)) |>
    filter(!is.na(species), species != "") |>
    mutate(species = if (length(manual_fixes) > 0)
      coalesce(unname(manual_fixes[species]), species) else species)
  
  # merge look-alike names: keep the spelling with the most hyphens, then the most common
  crosswalk <- all_data |>
    count(species, name = "n_rows") |>
    mutate(key = name_key(species), n_hyphens = str_count(species, "-")) |>
    group_by(key) |>
    arrange(desc(n_hyphens), desc(n_rows), species, .by_group = TRUE) |>
    mutate(canonical = first(species)) |>
    ungroup()
  
  all_data <- all_data |>
    left_join(select(crosswalk, species, canonical), by = "species") |>
    mutate(species = canonical) |>
    select(-canonical)
  
  merged <- crosswalk |>
    group_by(key) |> filter(n_distinct(species) > 1) |> ungroup() |>
    arrange(canonical, species) |>
    select(kept_as = canonical, variant = species)
  if (nrow(merged) > 0) { message("Merged look-alike names:"); print(merged, n = Inf) }
  
  saveRDS(all_data, cache_file)
}

# remove genus-level / general entries (see exclude_pattern in the settings)
is_general <- str_detect(all_data$species, regex(exclude_pattern, ignore_case = TRUE))
removed <- tibble(removed_entry = sort(unique(all_data$species[is_general])))
message(nrow(removed), " non-species entries removed:")
print(removed, n = Inf)
all_data <- all_data[!is_general, ]

# one total per species / region / season / year (blank cells = not measured, dropped)
counts <- all_data |>
  drop_na(count) |>
  group_by(species, region, season, year) |>
  summarise(count = sum(count), .groups = "drop") |>
  mutate(region = factor(region, levels = c("Durham", "Jordan Lake", "Chapel Hill")),
         season = factor(season, levels = c("Spring", "Winter")))

# =============================================================
# 3. WHICH SPECIES, AND THEIR SMOOTHED CURVES (computed once, in one pass)
# =============================================================
all_names <- sort(unique(counts$species))

if (run_all_species) {
  targets <- all_names
} else {
  targets <- all_names[match(name_key(species_to_plot), name_key(all_names))]
  if (anyNA(targets)) {
    warning("Not found: ", paste(species_to_plot[is.na(targets)], collapse = ", "))
    targets <- targets[!is.na(targets)]
  }
}
if (length(targets) == 0) stop("No matching species to plot.")

# loess curve + 95% band for one region/season
fit_smooth <- function(d) {
  mod <- tryCatch(suppressWarnings(loess(count ~ year, data = d, span = span_value)),
                  error = function(e) NULL)
  if (is.null(mod)) return(tibble())
  grid <- seq(min(d$year), max(d$year), length.out = 80)
  p <- tryCatch(suppressWarnings(predict(mod, data.frame(year = grid), se = TRUE)),
                error = function(e) NULL)
  if (is.null(p) || is.null(p$se.fit)) return(tibble())
  half <- qt(0.975, p$df) * p$se.fit
  tibble(year = grid,
         fit  = as.numeric(p$fit),
         lo   = pmax(as.numeric(p$fit) - half, 0),    # counts can't go below 0
         hi   = as.numeric(p$fit) + half) |>
    drop_na()
}

message("Fitting curves for ", length(targets), " species...")
curves <- counts |>
  filter(species %in% targets) |>
  group_by(species, region, season) |>
  filter(n() >= min_years) |>
  group_modify(~ fit_smooth(.x)) |>
  ungroup()

if (nrow(curves) == 0 || !"fit" %in% names(curves)) {
  curves <- tibble(species = character(), region = factor(), season = factor(),
                   year = numeric(), fit = numeric(), lo = numeric(), hi = numeric())
}

# the side bar: 95% CI of the smoothed value in each site's last year
end_ci <- curves |>
  group_by(species, region, season) |>
  mutate(x_bar = max(year) + 0.04 * (max(year) - min(year))) |>
  slice_max(year, n = 1, with_ties = FALSE) |>
  ungroup()

# =============================================================
# 4. THE PLOT
# =============================================================
season_cols <- c(Spring = "#2E8B57", Winter = "#2B6CB0")

plot_species <- function(sp) {
  d  <- filter(counts, species == sp)
  cv <- filter(curves, species == sp)
  ci <- filter(end_ci, species == sp)
  
  p <- ggplot(d, aes(x = year, y = count)) +
    geom_point(color = "grey40", size = 1.9, alpha = 0.75)
  
  if (nrow(cv) > 0) {
    p <- p +
      geom_ribbon(data = cv, aes(x = year, ymin = lo, ymax = hi, fill = season),
                  inherit.aes = FALSE, alpha = 0.25) +
      geom_line(data = cv, aes(x = year, y = fit, color = season),
                inherit.aes = FALSE, linewidth = 1.2) +
      geom_linerange(data = ci, aes(x = x_bar, ymin = lo, ymax = hi, color = season),
                     inherit.aes = FALSE, linewidth = 1.6) +
      geom_point(data = ci, aes(x = x_bar, y = fit, color = season),
                 inherit.aes = FALSE, size = 2.4)
  }
  
  p +
    facet_grid(season ~ region, scales = "free_x") +        # each panel keeps its own years
    scale_color_manual(values = season_cols, guide = "none") +
    scale_fill_manual(values = season_cols, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0.03, 0.10))) +   # room for the side bar
    scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.05))) +
    coord_cartesian(ylim = c(0, NA)) +
    labs(title    = sp,
         subtitle = "Yearly counts by region and season",
         caption  = paste0("Curve: loess smooth (span = ", span_value, "). Shaded band: 95% CI. ",
                           "Side bar: 95% CI of the final smoothed value. ",
                           "Sites with fewer than ", min_years, " years show points only."),
         x = "Year", y = "Count") +
    theme_minimal(base_size = 13) +
    theme(plot.title       = element_text(face = "bold", size = 18),
          plot.subtitle    = element_text(color = "grey30"),
          plot.caption     = element_text(color = "grey45", size = 9, hjust = 0),
          strip.text       = element_text(face = "bold"),
          strip.background = element_rect(fill = "grey93", color = NA),
          panel.grid.minor = element_blank(),
          panel.border     = element_rect(color = "grey85", fill = NA),
          panel.spacing    = unit(1, "lines"),
          plot.background  = element_rect(fill = "white", color = NA))
}

# =============================================================
# 5. EXPORT
# =============================================================
safe_name <- function(x) str_replace_all(x, "[^A-Za-z0-9]+", "_")

if (save_pdf) pdf(file.path(out_dir, "all_species_trends.pdf"), width = 12, height = 7)

plots_to_make <- if (save_png || save_pdf || !run_all_species) seq_along(targets) else integer(0)
for (i in plots_to_make) {
  sp <- targets[i]
  message(i, " / ", length(targets), ": ", sp)
  
  tryCatch({
    p <- plot_species(sp)
    if (save_png) {
      suppressWarnings(ggsave(file.path(out_dir, paste0(safe_name(sp), ".png")), p,
                              width = 12, height = 7, dpi = 200, bg = "white"))
    }
    if (save_pdf || !run_all_species) suppressWarnings(print(p))  # PDF page, or on screen
  }, error = function(e) message("  skipped: ", conditionMessage(e)))
}

if (save_pdf) dev.off()

# =============================================================
# 6. CLICKABLE DROPDOWN PAGE (no Shiny): pick any species and see its 6 panels
# Opens species_trends.html in your browser. Needs internet to load Plotly.
# =============================================================
if (make_dropdown) {
  message("Building the dropdown page...")
  
  points_json <- jsonlite::toJSON(
    counts |>
      filter(species %in% targets) |>
      mutate(region = as.character(region), season = as.character(season)),
    dataframe = "columns", na = "null", digits = NA)
  
  curves_json <- jsonlite::toJSON(
    curves |>
      mutate(region = as.character(region), season = as.character(season),
             across(c(year, fit, lo, hi), ~ round(.x, 2))),
    dataframe = "columns", na = "null", digits = NA)
  
  html_template <- r"---(<!DOCTYPE html>
<html>
<head>
<meta charset="utf-8">
<title>Bird Species Count Trends</title>
<script src="https://cdn.plot.ly/plotly-2.35.2.min.js"></script>
<style>
  body { font-family: Arial, sans-serif; margin: 20px; color: #222; }
  h1 { font-size: 22px; margin-bottom: 10px; }
  .controls { display: flex; gap: 24px; align-items: center; margin-bottom: 12px; flex-wrap: wrap; }
  label { font-weight: bold; margin-right: 6px; }
  select { font-size: 15px; padding: 6px 8px; min-width: 300px; }
  #plot { width: 100%; height: 680px; }
  .hint { color: #777; font-size: 13px; }
</style>
</head>
<body>
<h1>Bird Species Count Trends</h1>
<div class="controls">
  <div>
    <label for="sp">Species:</label>
    <select id="sp"></select>
  </div>
  <span class="hint">Shaded band = 95% CI of the curve; side bar = 95% CI of the final smoothed value. Hover for values, drag to zoom.</span>
</div>
<div id="plot"></div>

<script>
const D = __DATA__;      // yearly counts
const C = __CURVES__;    // smoothed curves + confidence bands
const regions = ["Durham", "Jordan Lake", "Chapel Hill"];
const seasons = ["Spring", "Winter"];
const lineCol = { "Spring": "#2E8B57", "Winter": "#2B6CB0" };
const fillCol = { "Spring": "rgba(46,139,87,0.25)", "Winter": "rgba(43,108,176,0.25)" };

function indexBy(obj) {
  const m = {};
  const sp = obj.species || [];
  for (let i = 0; i < sp.length; i++) { (m[sp[i]] = m[sp[i]] || []).push(i); }
  return m;
}
const ptsBy = indexBy(D), curBy = indexBy(C);
const speciesList = Object.keys(ptsBy).sort();

function draw(sp) {
  const pi = ptsBy[sp] || [];
  const ci = curBy[sp] || [];
  if (!pi.length) return;

  const traces = [], annotations = [];
  const layout = { title: { text: "<b>" + sp + "</b>" },
                   margin: { t: 80, r: 20 }, annotations: annotations, showlegend: false,
                   grid: { rows: 2, columns: 3, pattern: "independent", xgap: 0.08, ygap: 0.2 } };

  seasons.forEach((se, i) => {
    regions.forEach((re, j) => {
      const pts = pi.filter(k => D.region[k] === re && D.season[k] === se)
                    .sort((a, b) => D.year[a] - D.year[b]);
      const x = pts.map(k => D.year[k]), y = pts.map(k => D.count[k]);

      const cidx = ci.filter(k => C.region[k] === re && C.season[k] === se);
      const cv = { x: cidx.map(k => C.year[k]), fit: cidx.map(k => C.fit[k]),
                   lo: cidx.map(k => C.lo[k]),  hi: cidx.map(k => C.hi[k]) };
      const hasCurve = cv.x.length > 1;
      const last = cv.x.length - 1;
      const name = re + " - " + se;

      const panel = i * 3 + j + 1;
      const sfx = panel === 1 ? "" : String(panel);
      const ax = { xaxis: "x" + sfx, yaxis: "y" + sfx };

      traces.push(Object.assign({
        x: x, y: y, mode: "markers", type: "scatter", showlegend: false,
        marker: { color: "#555", size: 6, opacity: 0.7 },
        hovertemplate: "Year %{x}<br>Count %{y}<extra>" + name + "</extra>"
      }, ax));

      if (hasCurve) {
        const xb = cv.x[last] + 0.04 * (cv.x[last] - cv.x[0]);
        traces.push(Object.assign({ x: cv.x, y: cv.hi, mode: "lines", type: "scatter",
          line: { width: 0 }, showlegend: false, hoverinfo: "skip" }, ax));
        traces.push(Object.assign({ x: cv.x, y: cv.lo, mode: "lines", type: "scatter",
          line: { width: 0 }, fill: "tonexty", fillcolor: fillCol[se],
          showlegend: false, hoverinfo: "skip" }, ax));
        traces.push(Object.assign({ x: cv.x, y: cv.fit, mode: "lines", type: "scatter",
          line: { color: lineCol[se], width: 3 }, showlegend: false,
          hovertemplate: "Smoothed: %{y:.1f}<extra></extra>" }, ax));
        traces.push(Object.assign({ x: [xb, xb], y: [cv.lo[last], cv.hi[last]],
          mode: "lines", type: "scatter", line: { color: lineCol[se], width: 5 },
          showlegend: false,
          hovertemplate: "95% CI of final value: " + cv.lo[last].toFixed(1) + " to " +
                         cv.hi[last].toFixed(1) + "<extra></extra>" }, ax));
        traces.push(Object.assign({ x: [xb], y: [cv.fit[last]], mode: "markers", type: "scatter",
          marker: { color: lineCol[se], size: 9 }, showlegend: false, hoverinfo: "skip" }, ax));
      }

      layout["xaxis" + sfx] = { tickformat: "d" };
      layout["yaxis" + sfx] = { rangemode: "tozero" };
      const xgap = 0.08, ygap = 0.2;
      const w = (1 - 2 * xgap) / 3, h = (1 - ygap) / 2;
      annotations.push({ text: "<b>" + name + "</b>", showarrow: false,
        xref: "paper", yref: "paper", xanchor: "center", yanchor: "bottom",
        x: j * (w + xgap) + w / 2, y: 1 - i * (h + ygap) + 0.01 });
    });
  });

  Plotly.react("plot", traces, layout, { responsive: true });
}

// fill the dropdown with every species
const spBox = document.getElementById("sp");
speciesList.forEach(s => {
  const o = document.createElement("option"); o.value = s; o.textContent = s; spBox.appendChild(o);
});
spBox.value = speciesList.includes("Canada Goose") ? "Canada Goose" : speciesList[0];

draw(spBox.value);
spBox.addEventListener("change", () => draw(spBox.value));
</script>
</body>
</html>
)---"

fill_in <- function(x, key, value) {
  p <- strsplit(x, key, fixed = TRUE)[[1]]
  paste0(p[1], value, p[2])
}
html <- html_template |>
  fill_in("__DATA__",   points_json) |>
  fill_in("__CURVES__", curves_json)

html_file <- file.path(out_dir, "species_trends.html")
writeLines(html, html_file, useBytes = TRUE)
message("Dropdown page saved: ", normalizePath(html_file))
if (interactive()) browseURL(html_file)     # opens it in your browser
}

# cleaned data and smoothed values, handy for sharing or other software
write_csv(counts, file.path(out_dir, "cleaned_counts.csv"))
write_csv(curves, file.path(out_dir, "smoothed_trends.csv"))

message("Done in ", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), " seconds. ",
        "Files saved in: ", normalizePath(out_dir))