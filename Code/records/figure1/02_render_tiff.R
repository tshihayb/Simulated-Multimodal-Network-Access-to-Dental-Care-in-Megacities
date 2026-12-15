# Figure 1 of the article (the study workflow): turns the two SVG drawings of step 1 into TIFF files (step 3 writes the
# article's file from the colour one).
#
# Each drawing is read at 600 dpi, flattened on white, shrunk to 1,950 pixels wide and written as a TIFF at 300 dpi
# with LZW compression.
#
# Inputs:  figure1/figure1_workflow.svg and figure1/figure1_workflow_grey.svg in the output folder (step 1)
# Outputs: figure1/Figure 1 (drawing).tiff and figure1/Figure 1 (grey).tiff in the output folder
# Run from the repository's top folder:  Rscript Code/records/figure1/02_render_tiff.R   (a few seconds)
source("Code/paths.R")
suppressMessages(library(magick))

todo <- list(c("figure1_workflow.svg", "Figure 1 (drawing).tiff"),
             c("figure1_workflow_grey.svg", "Figure 1 (grey).tiff"))
for (p in todo) {
  im <- image_read(need(outp("figure1", p[1])), density = 600)
  im <- image_flatten(image_background(im, "white"))
  im <- image_resize(im, "1950x")
  image_write(im, outp("figure1", p[2]), format = "tiff", density = "300x300", compression = "lzw")
  cat(p[1], "->", p[2], image_info(im)$width, "x", image_info(im)$height, "\n")
}
