# Render the installed example offline in a temporary directory.
source_file <- system.file("examples", "comprehensive_demo.qmd",
                           package = "FocusGroup", mustWork = TRUE)
input <- tempfile(fileext = ".Rmd")
stopifnot(file.copy(source_file, input))
page <- rmarkdown::render(input, output_format = "html_document")
print(page)
