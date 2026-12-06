# UTF-8 locale (required for non-ASCII project paths in lintr/callr).
local({
  for (loc in c("en_US.UTF-8", "C.UTF-8")) {
    if (!is.na(Sys.setlocale("LC_ALL", loc))) break
  }
})

# Lintr defaults for IDE diagnostics (languageserver may not read .lintr on lintr >= 3.3).
if (requireNamespace("lintr", quietly = TRUE)) {
  options(
    lintr.linters = lintr::linters_with_defaults(
      line_length_linter = NULL,
      object_usage_linter = NULL
    )
  )
}
