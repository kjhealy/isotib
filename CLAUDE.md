# NA

This is an old, half-finished R package that I want to update, refactor,
and improve. The idea of the package is to provide a set of composable
functions to draw isometric cube-style pictures of tibbles where cells
in a tibble are represented by cubes, and where both rows and columns of
the tibble can be separated into groups. Separation for both rows and
columns should be possible using both spatial differentiation (putting
gaps between rows or columns) and color (coloring rows or columns
differently). The aim is to have a set of functions that allow
tidyverse/dplyr split-apply-combine operations (grouping, acting on
groups, mutating or summarizing to get a new tibble, etc) to be
represented visually. We want horizontal separation by spaces and/or
colors in order to show e.g. grouped data and mutate/summarize/map
operations. We want vertical separation in the same ways to be able to
e.g. show columns differentiated by type, and to demonstrate `across()`
operations and `map_` operations.

Images should be relatively compact and well-proportioned, and for
issues like scaling the cube arrays (so as to allow for effective use of
space in the image) to be handled eleganty. We don’t need the functions
to display very large numbers of cubes, but the ability to draw isotibs
representing portions or subsets of a real dataset (e.g. a given
column-and-row subset/sample of
[`socviz::gss_sm`](https://kjhealy.github.io/socviz/reference/gss_sm.html))
would be very nice.

Right now the functions partly work but they are not elegant or properly
composable, so this refactor can reconceive how they work (including
names, etc); we’re not committed to the particular way it’s implemented
at present.
