# Build a plain Markdown appendix from final CSV/Excel files and final-named sheets.
# Run from project root: Rscript r-files/build-habitat-appendix.R
# Manuscript_fig.md is the unmodified local MarkItDown conversion.
# manuscript_table_rows.json preserves PDF text in row/content-stream order,
# because MarkItDown interleaves the tightly packed table columns.
library(jsonlite)
library(readxl)
arg <- grep('^--file=', commandArgs(FALSE), value = TRUE)
root <- if (length(arg)) dirname(dirname(normalizePath(sub('^--file=', '', arg[1])))) else normalizePath('.')
mapping <- fromJSON(file.path(root, 'r-files/habitat_species_mapping.json'), simplifyVector = FALSE)
manuscript_md <- readLines(file.path(root, 'reports/Manuscript_fig.md'), warn = FALSE)
stopifnot(any(grepl('Breeding.Biome', manuscript_md, fixed = TRUE)))
rows <- fromJSON(file.path(root, 'reports/manuscript_table_rows.json'))
candidates <- sort(list.files(file.path(root, 'data'), pattern = '[.](csv|xlsx|xls|xlsm)$',
                             recursive = TRUE, full.names = TRUE, ignore.case = TRUE))
sources <- list(); workbook_inventory <- list(); collected <- character()
for (f in candidates) {
  final_file <- grepl('final', basename(f), ignore.case = TRUE)
  if (tolower(tools::file_ext(f)) == 'csv') {
    if (!final_file) next
    d <- read.csv(f, check.names = FALSE, colClasses = 'character')
    found <- trimws(d[[1]])
    sources[[length(sources)+1]] <- list(file=f, sheet=NA_character_, header_row=1L)
    collected <- c(collected, found)
  } else {
    sheets <- excel_sheets(f)
    workbook_inventory[[length(workbook_inventory)+1]] <- list(file=f, sheets=sheets)
    selected <- if (final_file) sheets else sheets[grepl('final', sheets, ignore.case=TRUE)]
    before <- length(sources)
    for (sheet in selected) {
      d <- read_excel(f, sheet=sheet, col_names=FALSE, col_types='text', .name_repair='minimal')
      if (!nrow(d) || !ncol(d)) next
      # Locate the species header even if the worksheet has introductory rows.
      preview <- as.matrix(d[seq_len(min(30L, nrow(d))), , drop=FALSE])
      key <- matrix(tolower(gsub('[^[:alnum:]]', '', preview)), nrow=nrow(preview))
      hit <- which(key %in% c('species', 'commonname', 'birdspecies', 'speciesname'), arr.ind=FALSE)
      if (!length(hit)) next # A workbook may also contain notes/summary sheets.
      loc <- arrayInd(hit[1], dim(key)); hr <- loc[1]; col <- loc[2]
      if (hr == nrow(d)) next
      found <- trimws(as.character(d[[col]][seq.int(hr+1L, nrow(d))]))
      collected <- c(collected, found)
      sources[[length(sources)+1]] <- list(file=f, sheet=sheet, header_row=hr)
    }
    if (length(selected) && length(sources)==before)
      stop('Final workbook/sheet has no recognized species header: ', f)
  }
}
# User-designated sixth final source: Durham winter workbook or its DURCBC export.
durham_xlsx <- file.path(root, 'data/winter/Durham-1968-2023-winter.xlsx')
durham_csv <- file.path(root, 'data/winter/Durham-1968-2023-winter.xlsx - DURCBC.csv')
if (file.exists(durham_xlsx)) {
  durham_file <- durham_xlsx
  raw <- as.data.frame(read_excel(durham_file, sheet='DURCBC', col_names=FALSE,
                                 col_types='text', .name_repair='minimal'))
} else {
  stopifnot(file.exists(durham_csv))
  durham_file <- durham_csv
  raw <- read.csv(durham_file, header=FALSE, colClasses='character',
                  check.names=FALSE, fill=TRUE, blank.lines.skip=FALSE)
}
# Include only the bird-name block, excluding effort and summary rows.
stopifnot(raw[4,3] == 'Common Name', raw[4,5] == '1968',
          raw[4,59] == '2023', raw[185,3] == 'reported # species')
collected <- c(collected, trimws(raw[6:183,3]))
sources[[length(sources)+1]] <- list(file=durham_file, sheet='DURCBC',
                                    header_row=4L, species_rows='6:183',
                                    designation='User-designated sixth final source')
labels <- sort(unique(collected[!is.na(collected) & nzchar(collected)]))
files <- unique(vapply(sources, `[[`, '', 'file'))
unknown <- setdiff(labels, names(mapping))
if (length(unknown)) stop('Review new species or non-species labels before rebuilding: ', paste(unknown, collapse=', '))
stopifnot(length(files) > 0)
assigned <- Filter(function(x) !is.null(x$species), mapping[labels])
assigned <- assigned[!duplicated(vapply(assigned, `[[`, '', 'species'))]
biome_groups <- c('Eastern Forest'='forest_birds', 'Western Forest'='forest_birds',
 'Boreal Forest'='forest_birds', 'Forest Generalist'='forest_birds',
 'Grassland'='grassland_birds', 'Aridlands'='aridland_birds',
 'Wetland'='wetland_and_coastal_birds', 'Coasts'='wetland_and_coastal_birds',
 'Arctic Tundra'='tundra_birds', 'Habitat Generalist'='habitat_generalists')
pattern <- paste0('[0-9](', paste(c(names(biome_groups), 'Introduced'), collapse='|'), ')')
verified <- list()
for (x in assigned) {
  hits <- which(startsWith(rows$row, x$species))
  if (length(hits) == 0) {
    stopifnot(x$species %in% c('"Brewster\'s" Warbler', 'Iceland Gull', 'Lesser Black-backed Gull', 'Red Phalarope', 'White-throated Sparrow x Dark-eyed Junco'))
    next
  }
  stopifnot(length(hits) == 1)
  token <- regmatches(rows$row[hits], regexpr(pattern, rows$row[hits]))
  biome <- substring(token, 2)
  stopifnot(identical(biome, x$biome))
  if (biome != 'Introduced') stopifnot(unname(biome_groups[biome]) == x$habitat)
  verified[[length(verified)+1]] <- list(species=x$species, biome=biome, page=rows$page[hits])
}
groups <- c('grassland_birds', 'forest_birds', 'aridland_birds',
            'wetland_and_coastal_birds', 'tundra_birds', 'habitat_generalists')
titles <- c('Grassland birds', 'Forest birds', 'Aridland birds',
            'Wetland and coastal birds', 'Tundra birds', 'Habitat generalists')
lines <- character(); emitted <- character()
for (i in seq_along(groups)) {
  members <- Filter(function(x) x$habitat == groups[i], assigned)
  names <- vapply(members, `[[`, '', 'species')
  names <- names[order(tolower(names))]
  # Two trailing spaces preserve one-name-per-line Markdown rendering.
  lines <- c(lines, paste0(titles[i], ':  '), paste0(names, '  '), '')
  emitted <- c(emitted, names)
  message(titles[i], ': ', length(names))
}
stopifnot(length(emitted) == length(assigned), !anyDuplicated(emitted))
unresolved <- labels[vapply(mapping[labels], function(x) is.null(x$species), TRUE)]
summary_rows <- intersect(unresolved, c('Party Species', 'RARER SPECIES'))
unresolved <- setdiff(unresolved, summary_rows)
lines <- c(lines, 'Unresolved identifications (not a habitat category):  ',
           paste0(unresolved, '  '), '', 'Notes:', '',
 paste0('Includes every named species in the ', length(files), ' final source files found, once per standardized species name, plus two hybrids. The search includes CSV, XLS, XLSX, and XLSM files whose names contain final, and final-named worksheets in other Excel workbooks, plus the user-designated Durham winter source. Alternate spellings and historical names are consolidated using the existing project mapping. Species are included even when their counts are zero or missing.'), '',
 'Primary source: [Manuscript_fig.md](../reports/Manuscript_fig.md), converted from the supplied Manuscript_fig.pdf with local MarkItDown. Assignments use Breeding.Biome, including for winter observations. PDF row layout was checked because the Markdown conversion interleaves columns.', '',
 'The six project groups combine Eastern Forest, Western Forest, Boreal Forest, and Forest Generalist as Forest birds; Wetland and Coasts as Wetland and coastal birds. Grassland, Aridlands, Arctic Tundra, and Habitat Generalist map to the remaining four headings.', '',
 'Exceptions retained from the existing project classification: the manuscript labels Mute Swan, European Starling, House Sparrow, and Rock Pigeon as Introduced, not as a habitat. Mute Swan is placed in Wetland and coastal birds; the other three in Habitat generalists. Iceland Gull and Lesser Black-backed Gull are absent from the manuscript and retain their supplementary Wetland and coastal assignments. Brewster\'s Warbler is placed in Forest birds because its parents, Blue-winged and Golden-winged Warblers, are Eastern Forest birds in the manuscript. Red Phalarope is also absent from the manuscript and retains its supplementary Tundra assignment. The White-throated Sparrow x Dark-eyed Junco hybrid is assigned to Forest birds because both parents belong to that group in the manuscript. These nine entries are project assignments rather than direct manuscript habitat labels.', '',
 'Unresolved labels are preserved above exactly as written in the CSVs, including spelling variants. They cannot be assigned reliably to a single habitat from this manuscript. Party Species and RARER SPECIES are summary/section labels, not birds, and are omitted from the lists.', '',
 'Source files:', '', vapply(sources, function(s) paste0('- ', sub(paste0(root, '/'), '', s$file, fixed=TRUE), if (!is.na(s$sheet)) paste0(' (sheet: ', s$sheet, ')') else ''), ''), '',
 'The six sources are the five final CSVs and the user-designated Durham-1968-2023-winter workbook. The project currently stores Durham winter as its DURCBC CSV export, which is used here. Only bird names in column C, rows 6-183, are included; later summary and effort rows are excluded. The script prefers the DURCBC worksheet in the original XLSX if that file is subsequently added.', '',
 'Supplementary assignment sources:', '',
 '- [Red Phalarope](https://www.allaboutbirds.org/guide/Red_Phalarope/lifehistory)',
 '- [Iceland Gull](https://www.allaboutbirds.org/guide/Iceland_Gull/lifehistory)',
 '- [Lesser Black-backed Gull](https://www.allaboutbirds.org/guide/Lesser_Black-backed_Gull/lifehistory)',
 '- Existing assignments, aliases, and sources: [habitat_species_mapping.json](../r-files/habitat_species_mapping.json)')
target <- file.path(root, 'habitat_data/bird_species_habitat_appendix.md')
writeLines(lines, target, useBytes=TRUE)
write_json(list(final_sources=sources, excel_workbooks_checked=workbook_inventory,
               original_labels=length(labels), distinct_assigned_entries=length(assigned),
               manuscript_matches=verified, unresolved_labels=unresolved,
               non_species_labels=summary_rows),
           file.path(root, 'reports/habitat_appendix_audit.json'), pretty=TRUE, auto_unbox=TRUE)
stopifnot(all(paste0(emitted, '  ') %in% readLines(target)))
message('Wrote ', target, '; ', length(assigned), ' assigned entries; ', length(unresolved), ' unresolved labels.')

