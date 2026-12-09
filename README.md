## A reproducible report for Pacific groundfish commercial biological sampling data

Updated in October 2026, this repository holds the code to produce a technical 
report on the available fishery-dependent biological data of Pacific Groundfish species.


### Overview

The first iteration of the commercial biosampling compendium contained 
figure and text summaries of groundfish commercial biosampling in British 
Columbia, Canada from 1996--2022. The figure and text summaries were then formatted as a CSAS 
Technical Report using the R package [csasdown](https://github.com/pbs-assess/csasdown). 
The first technical report was published in 2025 (see `report/report-rmd-2025`).

**[English](https://doi.org/10.60825/ywpx-4051)** 

In late 2026, the repository was updated to use an automated workflow 
to generate a similar report, without the text summaries, for any year range of 
interest. Though, a five year range will work best for the figure sizes.
The aim is to create a more reproducible report that can be updated every few
years as new commercial biosampling pilot projects are introduced.


### Dependencies

Most packages can be installed from CRAN, but some need special installation:

```{r}
# install.packages("remotes")
remotes::install_github("pbs-assess/gfdata")
remotes::install_github("pbs-assess/gfplot")
remotes::install_github("pbs-assess/csasdown")
```


### Use

1. If required, update the species list to contain all species of interest.
The current list of species includes all species with commercial catch quota.
This list is found in `data/species.csv`. Be sure to fill out all the columns.

2. Duplicate the latest report folder and rename, e.g., `report/report-rmd-YEAR/`
- If major updates have been done to the `csasdown` package, empty the folder and 
run `csasdown::draft("techreport", directory = "report-dir")`

3. In `report/make.R`, complete the checklist at the top of the script.
The `make.R` script contains all the code to create the species specific plot pages. 
This script pulls data from the databases, creates the figures (and writes them 
to the `report/report-rmd-YEAR/figs/` sub-folder), and generates the 
`05-plot-pages.Rmd` file. 

4. All the `.Rmd` files used to create the tech report are found in the 
`report/report-rmd-YEAR/` sub-folder. Update the text sections (e.g., introduction, 
discussion) as desired. If the user wishes to include species summaries like the 
original report, update the summary column in `report/spp_summaries.csv`, and 
un-comment out the corresponding code in `report/make.R`.

5. To render the report, open `index.Rmd` in RStudio and click the knit button.
A Word Document of the report will be saved to the `report/report-rmd-YEAR/_book/`
sub-folder.

\* If there are any issues or a desire to recreate the original report, the old
R/ folder and old make.R file are saved in `report/report-rmd-2025` (though the 
file paths will be incorrect).


### Output

The `csasdown` package writes the tech report to the report/report-rmd/_book/ 
folder.


### Notes and Cautions

- Please note that "sample" should refer to the collection of specimens taken in a sampling event, while "specimen" should refer to an individual fish.
