# mpg Shiny explorer

Simple Shiny app to interactively explore the ggplot2::mpg dataset.

Files - `app.R`: single-file Shiny application

Requirements - R (\>= 4.0) - Packages: shiny, ggplot2, dplyr, plotly, DT, shinythemes, readr

Run

1.  Install required packages if needed, e.g.

``` r
install.packages(c("shiny","ggplot2","dplyr","plotly","DT","shinythemes","readr"))
```

2.  From R console or RStudio, run:

``` r
shiny::runApp(".")
```

or open `app.R` in RStudio and click "Run App".

Notes - The app allows filtering by manufacturer, model, year, cylinders and transmission. - Choose x/y variables, color, facet and toggle smoothing. Export filtered CSV or PNG of the plot.