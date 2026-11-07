# Build a PDF handout from a revealjs deck: one page per slide (builds collapsed),
# slide image on top, speaker notes below.
#
# Pipeline
#   1. Render the deck to HTML in a temp folder (uses the root _quarto.yml for UW styling)
#   2. Screenshot every slide with headless Chrome (chromote) and read its notes
#   3. Collapse build sequences (same title; each slide keeps all text/figures of the previous
#      one) into their final slide, combining notes; split if notes exceed max_words
#   4. Write a Quarto/Typst document and render it to PDF in the project root
#
# Usage: source("mak_handout.R") from the project root (takes a few minutes; renders the deck)

library(tidyverse)

deck <- "usf.qmd"
out_pdf <- here::here("usf_handout.pdf")
caption <- str_c("Slides and speaker notes. Psychology Department keynote, ",
                 "University of South Florida, November 6, 2026.")
max_words <- 380   # notes that still fit under a slide image on one letter page

# Work in a session temp folder so intermediate files never land in the project
path_work <- file.path(tempdir(), "handout")
dir.create(file.path(path_work, "slides"), recursive = TRUE, showWarnings = FALSE)


####################################
# 1. Render deck to HTML
####################################

if (!file.exists(here::here("_quarto.yml"))) {
  stop("_quarto.yml is missing; recreate it with: cp _quarto_uw.yml _quarto.yml")
}

path_html_dir <- file.path(path_work, "html")
status <- system2("quarto", c("render", here::here(deck), "--output-dir", path_html_dir))
if (status != 0) stop("quarto render failed")
path_html <- file.path(path_html_dir, str_replace(deck, "\\.qmd$", ".html"))


####################################
# 2. Screenshot slides and read notes
####################################

# 16:9 window at the deck's native 700px height (2x pixel density). Keeps reveal's scale <= 1:
# presentation.css sets `.reveal .slides {width: 100%}`, so at larger windows the scaled slides
# overflow and the left edge is cropped. 16:9 also lets background-image slides fill the frame.
b <- chromote::ChromoteSession$new(width = 1244, height = 700)
b$Emulation$setDeviceMetricsOverride(width = 1244, height = 700, deviceScaleFactor = 2,
                                     mobile = FALSE)

js <- function(code) b$Runtime$evaluate(code, returnByValue = TRUE)$result$value

b$Page$navigate(str_c("file://", path_html))
Sys.sleep(5)
js("Reveal.layout()")

# Hide presenter chrome (arrows, progress bar, menu button) and turn off transitions
js("Reveal.configure({controls: false, progress: false, transition: 'none',
                      backgroundTransition: 'none'});
    const s = document.createElement('style');
    s.textContent = '.slide-menu-button {display: none !important;}';
    document.head.appendChild(s);")

slides <- js("JSON.stringify(Reveal.getSlides().map(s => {
  const c = s.cloneNode(true);
  c.querySelectorAll('aside.notes').forEach(n => n.remove());
  const w = document.createTreeWalker(c, NodeFilter.SHOW_TEXT);
  const text = [];
  while (w.nextNode()) { const v = w.currentNode.nodeValue.trim(); if (v) text.push(v); }
  const h = s.querySelector('h1, h2');
  return {id: s.id,
          title: h ? h.textContent.trim() : '',
          bg: s.getAttribute('data-background-image') || '',
          text: text,
          imgs: Array.from(c.querySelectorAll('img')).map(i => i.getAttribute('src')),
          notes: Array.from(s.querySelectorAll('aside.notes')).map(n => n.innerHTML).join('\\n')};
}))") |>
  jsonlite::fromJSON(simplifyVector = FALSE) |>
  map(\(s) tibble(id = s$id, title = s$title, bg = s$bg,
                  text = list(unlist(s$text) %||% character()),
                  imgs = list(unlist(s$imgs) %||% character()),
                  notes = s$notes)) |>
  list_rbind() |>
  mutate(slide = row_number() - 1,
         png = file.path("slides", sprintf("slide_%02d.png", slide)),
         blank = title == "" & bg == "" & lengths(text) == 0 & lengths(imgs) == 0)

# Identify figures by content (duplicated chunks have different file names, same pixels)
img_key <- function(src) {
  local <- file.path(path_html_dir, src)
  if_else(file.exists(local), unname(tools::md5sum(local)), src)
}
slides <- slides |> mutate(img_keys = map(imgs, img_key))

for (i in seq_len(nrow(slides))) {
  s <- slides[i, ]
  if (s$blank) next
  js(sprintf("Reveal.slide(%d); while (Reveal.nextFragment()) {}", s$slide))
  Sys.sleep(if (s$bg != "") 3 else 1)
  # Wait (up to ~10 s) for remote images to finish loading
  for (k in 1:20) {
    done <- js("Array.from(Reveal.getCurrentSlide().querySelectorAll('img')).every(i => i.complete)")
    if (isTRUE(done)) break
    Sys.sleep(0.5)
  }
  b$screenshot(file.path(path_work, s$png), show = FALSE, scale = 2)
}
b$close()


####################################
# 3. Group builds and prepare notes
####################################

# Speaker-only cues like [PAUSE] are dropped; then notes HTML -> markdown via pandoc
notes_to_md <- function(html) {
  html <- html |>
    str_remove_all("\\[[^\\]<>]*\\]") |>
    str_remove_all("<p>\\s*</p>")
  if (str_trim(html) == "") return("")
  f_in <- tempfile(fileext = ".html", tmpdir = path_work)
  write_lines(html, f_in)
  md <- system2("quarto",
                c("pandoc", f_in, "-f", "html",
                  "-t", "markdown-raw_html-native_divs-native_spans-bracketed_spans",
                  "--wrap=none"),
                stdout = TRUE)
  str_trim(str_c(md, collapse = "\n"))
}

slides <- slides |>
  mutate(notes_md = map_chr(notes, notes_to_md),
         words = str_count(notes_md, "\\S+"))

# A slide continues the previous one's build if it has the same (non-empty) title and keeps
# all of its text and figures
is_build <- function(prev, cur) {
  prev$title != "" && prev$title == cur$title &&
    all(prev$text[[1]] %in% cur$text[[1]]) &&
    all(prev$img_keys[[1]] %in% cur$img_keys[[1]])
}

group <- integer(nrow(slides))
group[1] <- 1
for (i in seq_len(nrow(slides))[-1]) {
  same <- (slides$blank[i] && slides$blank[i - 1]) ||
    (!slides$blank[i] && !slides$blank[i - 1] && is_build(slides[i - 1, ], slides[i, ]))
  group[i] <- group[i - 1] + !same
}
slides$group <- group

# Split groups whose combined notes are too long for one page (greedy, in order)
slides <- slides |>
  group_by(group) |>
  mutate(chunk = {
    out <- integer(n()); cur <- 1; tot <- 0
    for (j in seq_len(n())) {
      if (j > 1 && !blank[j] && tot + words[j] > max_words) { cur <- cur + 1; tot <- 0 }
      out[j] <- cur; tot <- tot + words[j]
    }
    out
  }) |>
  ungroup()

pages <- slides |>
  group_by(group, chunk) |>
  summarize(blank = first(blank),
            png = last(png),
            slides = str_c(range(slide), collapse = "-"),
            notes_md = str_c(notes_md[notes_md != ""], collapse = "\n\n"),
            words = sum(words),
            .groups = "drop")


####################################
# 4. Write and render the handout
####################################

page_md <- function(blank, png, notes_md) {
  img <- if (blank) "" else
    str_c("```{=typst}\n",
          "#align(center, box(stroke: 0.5pt + luma(170), image(\"", png, "\", width: 100%)))\n",
          "```\n\n")
  str_c(img, notes_md)
}

body <- pages |>
  mutate(md = pmap_chr(list(blank, png, notes_md), page_md)) |>
  pull(md)
body[1] <- str_c(body[1], "\n\n_", caption, "_")

qmd <- c("---",
         "format:",
         "  typst:",
         "    papersize: us-letter",
         "    margin: {x: 0.7in, y: 0.6in}",
         "    mainfont: Source Sans Pro",
         "    fontsize: 10.5pt",
         "    page-numbering: \"1\"",
         "---",
         "",
         str_c(body, collapse = "\n\n{{< pagebreak >}}\n\n"))

path_qmd <- file.path(path_work, "handout.qmd")
write_lines(qmd, path_qmd)
status <- system2("quarto", c("render", path_qmd))
if (status != 0) stop("handout render failed")

file.copy(file.path(path_work, "handout.pdf"), out_pdf, overwrite = TRUE)
message("Handout: ", out_pdf, " (", nrow(pages), " pages from ", nrow(slides), " slides)")
