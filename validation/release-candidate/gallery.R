# Each standalone R script is rendered on all three local devices.
library(ggforma)
library(ggplot2)
library(grid)
library(ragg)
library(xml2)
out <- "review/release-candidate/gallery"
ids <- c("mosaic-2d","mosaic-3d","mosaic-4d","residuals","calibration","conditional",
         "matrix","pie","donut","multi-centre","styles","math","mixed","locale-switch",
         "bidi","cjk","wrap","design-comparison")
titles <- c("Two-dimensional Mosaic", "Three dimensions", "Four dimensions", "Signed residual shading",
            "Simulation-calibrated shading", "Conditional views", "Pair matrix", "Pie", "Donut",
            "Several pies in one panel", "Styled text", "Mathematical expressions",
            "Inline text and equations", "One chart, two languages", "Arabic and Hebrew",
            "Chinese, Japanese and Korean", "Lao and Thai wrapping", "Theme and palette comparison")
details <- c(
  "No gaps: each tile occupies its observed proportion of a two-way table.",
  "Successive splits preserve the three-way table of hair colour, eye colour and sex.",
  "Four dimensions share the same recursive layout. The smallest border labels depend on physical size.",
  "Pearson residuals show signed departures from the independence model at fixed descriptive thresholds.",
  "The 999 simulations preserve both margins. Each simulated maximum ranges over every cell of this two-way table.",
  "Department defines the panels. Compare admissions with gender within each department.",
  "The two triangles use different hypotheses. Pairwise and conditional views use a common model and layout engine.",
  "Each original category receives one sector and a stable fill key.",
  "The centre of the ring displays the total used for the percentages.",
  "The two geometric centres have different denominators. Labels read the shared stat's computed variables.",
  "Nested colour, weight, superscript and decoration share one measured paragraph.",
  "Native plotmath draws a mean, a standard deviation and a cumulative distribution on the output device.",
  "Text, an inline fraction and a display expression use measured boxes and a common baseline.",
  "English and Chinese share exactly the same counts, angular bounds and fill values.",
  "Numbers, a Latin ID and an inline equation occur inside right-to-left text.",
  "Region-specific installed fonts draw short library labels in Chinese, Japanese and Korean.",
  "ICU line breaks and local glyphs draw Lao and Thai inside fixed-width boxes.",
  "The two charts share observations, shape mappings and source IDs. Their themes and palettes target different backgrounds.")
languages <- c(rep("English", 13), "English, Simplified Chinese", "Arabic, Hebrew, English",
               "Chinese, Japanese, Korean, English", "Lao, Thai, English", "English")
packages <- c("ggforma","ggplot2","grid","grDevices","systemfonts","textshaping","stringi","ragg","vcd")
versions <- vapply(packages, function(pkg) as.character(getNamespaceVersion(loadNamespace(pkg))), "")
versions <- c(R = as.character(getRversion()), versions, Cairo = unname(grDevices::grSoftVersion()["cairo"]))
writeLines(paste(names(versions), versions), file.path(out, "versions.txt"))
writeLines(capture.output(sessionInfo()), file.path(out, "session.txt"))
escape <- function(x) as.character(htmltools::htmlEscape(x))
records <- list()
cards <- character(length(ids))
for (i in seq_along(ids)) {
  id <- ids[i]
  source.path <- file.path(out, "code", paste0(id, ".R"))
  dimensions <- if (id %in% c("conditional","matrix","mosaic-4d")) c(8.5, 6.1) else c(7.5, 4.35)
  families <- systemfonts::font_info(family = "sans")$family[1]
  for (ext in c("png", "svg", "pdf")) {
    path <- file.path(out, "figures", paste0(id, ".", ext))
    w <- dimensions[1]; h <- dimensions[2]
    switch(ext, png = ragg::agg_png(path, width = w, height = h, units = "in", res = 144,
                                   background = "white"),
           svg = grDevices::svg(path, width = w, height = h, bg = "white"),
           pdf = grDevices::cairo_pdf(path, width = w, height = h, bg = "white"))
    env <- new.env(parent = globalenv())
    tryCatch(source(source.path, local = env, echo = FALSE, print.eval = TRUE, encoding = "UTF-8"), finally = dev.off())
    if (exists("fonts", env, inherits = FALSE) && is.character(env$fonts)) families <- unique(unname(env$fonts))
    if (id == "locale-switch") families <- unique(c(families, env$family))
    records[[length(records) + 1L]] <- data.frame(id, device = ext, width_in = w, height_in = h,
       dpi = if (ext == "png") 144 else NA_integer_, font_families = paste(families, collapse = ", "),
       language = languages[i], bytes = file.size(path))
  }
  formats <- c("PNG", "SVG", "PDF")
  downloads <- paste0('<a href="figures/', id, '.', tolower(formats), '">', formats, '</a>', collapse = " ")
  code <- paste(readLines(source.path, encoding = "UTF-8"), collapse = "\n")
  meta <- paste0(languages[i], " · ", paste(families, collapse = ", "), " · ",
                 dimensions[1], " × ", dimensions[2], " in")
  export.code <- sprintf(paste0(
    "# Run in the folder containing the downloaded %1$s.R script.\n",
    "draw_example <- function(ext) {\n  path <- paste0('%1$s.', ext)\n",
    "  switch(ext,\n",
    "    png = ragg::agg_png(path, width = %2$g, height = %3$g, units = 'in', res = 144, background = 'white'),\n",
    "    svg = grDevices::svg(path, width = %2$g, height = %3$g, bg = 'white'),\n",
    "    pdf = grDevices::cairo_pdf(path, width = %2$g, height = %3$g, bg = 'white')\n  )\n",
    "  on.exit(grDevices::dev.off())\n",
    "  source('%1$s.R', local = new.env(), echo = FALSE, print.eval = TRUE, encoding = 'UTF-8')\n}\n",
    "invisible(lapply(c('png', 'svg', 'pdf'), draw_example))"), id, dimensions[1], dimensions[2])
  parse(text = export.code)
  cards[i] <- paste0('<article id="', id, '"><h2>', titles[i], '</h2><p>', details[i],
     '</p><img src="figures/', id, '.png" alt="', escape(details[i]), '"><p class="meta">',
     escape(meta), ' · <a href="versions.txt">Device and package versions</a></p><div class="links">',
     downloads, ' <a href="code/', id, '.R">Download R code</a></div>',
     '<details><summary>Show R code</summary><pre><code>', escape(code), '</code></pre></details>',
     '<details><summary>Reproduce all three exports</summary><pre><code>', escape(export.code),
     '</code></pre></details></article>')
  message("Rendered ", id)
}
write.csv(do.call(rbind, records), file.path(out, "manifest.csv"), row.names = FALSE)
nav <- paste0('<a href="#', ids, '">', titles, '</a>', collapse = " ")
html <- c('<!doctype html><html lang="en"><head><meta charset="utf-8">',
 '<meta name="viewport" content="width=device-width, initial-scale=1"><title>Gallery · ggforma</title>',
 '<style>*{box-sizing:border-box}body{background:#f9f8f3;color:#183235;font:1rem/1.5 system-ui,sans-serif;margin:0}main{max-width:1020px;margin:auto;padding:24px clamp(16px,5vw,54px) 44px}h1,h2{font:normal clamp(1.7rem,4vw,2.7rem)/1.15 Georgia,serif;margin:.55em 0 .2em}h1{font-size:clamp(2.4rem,6vw,4.4rem)}p{max-width:80ch}a,summary{color:#005b63}a{text-underline-offset:.19em}nav,.links{display:flex;flex-wrap:wrap;gap:.4em 1em}nav{padding:12px 0 18px;border-bottom:1px solid #bdcbc5}article{padding:18px 0 25px;border-bottom:1px solid #bdcbc5}article img{display:block;width:100%;height:auto;border:1px solid #d1d9d4;background:white}details{margin-top:12px}summary{cursor:pointer}.meta{font-size:.9em}pre{font-size:.84rem;background:#eaf0ed;padding:12px;overflow:auto}</style></head>',
 '<body><main><nav aria-label="Site"><a href="../index.html">Home</a><a href="../articles/ggforma.html">Get started</a><a href="../articles/index.html">Articles</a><a href="../reference/index.html">Reference</a><a href="../news/index.html">News</a><a href="../articles/multilingual.html">Languages</a></nav>',
 '<h1>Example gallery</h1><p>Explore eighteen real outputs from ggforma. Download the standalone R source to recreate a figure. PNG uses ragg at 144 dpi. SVG and PDF use Cairo. All example fonts are local. Native plotmath also uses the device’s symbol face.</p>',
 '<nav aria-label="Examples">', nav, '</nav>', cards, '</main></body></html>')
html <- sub('<a href="../articles/multilingual.html">Languages</a>',
            '<a href="../languages.html">Languages</a>', html, fixed = TRUE)
html <- gsub('href="../', 'href="../site/', html, fixed = TRUE)
writeBin(charToRaw(enc2utf8(paste(html, collapse = "\n"))), file.path(out, "index.html"))
