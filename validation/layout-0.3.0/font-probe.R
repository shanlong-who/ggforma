# Test font selection even on platforms with no unreadable system font.
# Evaluate only the selection block of the maintained composition tutorial.
lines <- readLines("vignettes/composition.qmd", encoding = "UTF-8")
first <- grep("^chinese <- ", lines)
last <- grep("^paper_figure <- ", lines)
stopifnot(length(first) == 1L, length(last) == 1L, last > first)
selection <- parse(text = lines[first:(last - 1L)])

probe <- function(available) {
  font_check <- function(text, family, warn) {
    if (family == "PingFang SC") stop("Font backend cannot open this face.")
    data.frame(family_available = family %in% available,
               missing = family == "sans", fallback = family == "Microsoft YaHei")
  }
  eval(selection)
  families[covered]
}
stopifnot(identical(probe(character()), character()),
          identical(probe(c("Noto Sans CJK SC", "Microsoft YaHei", "sans")), "Noto Sans CJK SC"))
cat("Unreadable, substituted, missing and usable faces handled.\n")
