# isotib 0.3.0

* isotib has been rewritten from scratch. The previous functions (`draw_column()`, `draw_row()`, `make_wall()`, `paint_x()`, `delete_x()`, and so on), together with the vendored isocubes, heightmap, and signed distance field code, have been removed.

* New `isotib()` and `isotib_dim()` create a specification of an isometric picture from a data frame or from dimensions. Nothing is drawn until the object is printed. Grouped data frames become row groups automatically.

* New `iso_rows()` and `iso_cols()` split rows and columns into groups and separate them by gaps, by colour, or both. Columns can be grouped with tidyselect or by type.

* New `iso_highlight()`, `iso_labels()`, and `iso_theme()` paint cells, add row and column labels that follow the layout, and control appearance. Column labels are slanted along the depth axis by default; `iso_theme(col_label_style = "flat")` makes them horizontal.

* New `iso_summarize()`, `iso_mutate()`, and `iso_across()` derive the picture of a dplyr step from the picture of its input, and `iso_compose()` arranges the steps side by side with arrows.

* New `isotib_grob()`, `iso_save()`, and `iso_asp()` handle output. Figures scale to fit their device and are saved without surplus whitespace. In knitr and Quarto documents, figure height is set automatically.
