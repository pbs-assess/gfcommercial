# This file generates all the figures for the plot pages and the plot pages RMD

# Things to update below prior to running this script:
# - [ ] check and complete the use instructions in the README.md file
# - [ ] set 'build_dir' as the new report folder (line 18)
# - [ ] set 'update_data' to 'TRUE' if data needs updated (lines 22-23)
# - [ ] update 'plot_years' to the desired years to be included in the report (line 24)
# - [ ] update 'report/COSEWIC-species.csv' if the status of any species has changed
# - [ ] update 'report/spp-refs.csv' for new CSAS or SARA/COSEWIC reports

# Load functions and suppress summarize info -----------------------------------
options(dplyr.summarise.inform = FALSE)
lapply(list.files("R", full.names = TRUE), source)

# Set directories and paths
data_cache_path <- here::here("data-cache")
dir.create(data_cache_path, showWarnings = FALSE)
build_dir <- "report/report-rmd-2026"
fig_store_dir <- here::here(paste0(build_dir), "figs")

# Set variables
update_data <- FALSE
plot_years <- 2022:2026
fig_ext <- ".png"
fig_units <- "mm"
fig_dpi <- 200


# Load species list ------------------------------------------------------------
file <- here::here("data", "species.csv")
spp <- get_spp_names(file)
spp_list <- as.list(spp$spp_w_hyphens)

spp$species_common_name[spp$species_common_name == "rougheye blackspotted rockfish complex"] <-
  "rougheye/blackspotted rockfish complex"
spp$species_common_name[spp$species_common_name == "pacific spiny dogfish"] <-
  "north pacific spiny dogfish"

filenames <- file.path(data_cache_path, paste0(spp$spp_w_hyphens, ".rds"))


# Update data if required ------------------------------------------------------

# Last pull: 2026-Oct-22, for a 2022--2026 report

# Update data cache (requires database authorization!)
# Contains commercial specimen and catch data for each species
# Not saved on the repository - must run to before making plot pages
# Make sure gfdata package is up to date! See R/pull-data.R if authorization issues persist
pull_data(update_data,
          spp,
          filenames)

# Update fishing event data (for spatial info)
get_FE_dat(update_data,
           plot_years)

# Update Sablefish head data (for Sablefish lengths predicted from head measurements)
get_sablefish_heads(update_data)

spp$species_common_name[spp$species_common_name == "north pacific spiny dogfish"] <-
  "pacific spiny dogfish"

# Gather and arrange species metadata ------------------------------------------

# Use WoRMS ID for taxonomic info instead of itis (WoRMS is more up to date)
worms_file <- here::here("report", "worms.rds")

if (!file.exists(worms_file)) {
  cls <- taxize::classification(spp$worms_id[!is.na(spp$worms_id) & spp$worms_id != "unknown"],
                                db = 'worms')
  saveRDS(cls, file = worms_file)
} else {
  cls <- readRDS(worms_file)
}

cls <- cls |>
  purrr::map_dfr(~ .x, .id = "worms_id") |>
  dplyr::filter(rank %in% c('Order', 'Family')) |>
  tidyr::pivot_wider(
    id_cols = -id,
    names_from = rank,
    values_from = name
  ) |>
  dplyr::rename_with(tolower)

spp <- dplyr::left_join(spp, cls, by = "worms_id")

spp$order[spp$species_common_name == "rougheye/blackspotted rockfish complex"] <-
  spp$order[spp$species_common_name == "pacific ocean perch"]
spp$family[spp$species_common_name == "rougheye/blackspotted rockfish complex"] <-
  spp$family[spp$species_common_name == "pacific ocean perch"]


# downloaded from:
# https://species-registry.canada.ca/index-en.html#/species?ranges=1,18&taxonomyId=4&sortBy=commonNameSort&sortDirection=asc&pageSize=10
# on 2023-04-18
cos <- readr::read_csv(here::here("report/COSEWIC-species.csv"), show_col_types = FALSE)
cos <- dplyr::rename(cos, species_common_name = `COSEWIC common name`,
                     species_science_name = `Scientific name`,
                     cosewic_status = `COSEWIC status`,
                     sara_status = `Schedule status`)
# duplicate of inside YE:
cos <- dplyr::filter(cos, !grepl("Pacific Ocean outside waters population", `COSEWIC population`))
cos <- dplyr::select(cos, species_common_name, species_science_name, cosewic_status, sara_status)
cos <- dplyr::mutate(cos, species_science_name = ifelse(grepl("type I", species_science_name), "Sebastes aleutianus/melanostictus", species_science_name))
cos$species_common_name <- tolower(cos$species_common_name)
cos$species_science_name <- tolower(cos$species_science_name)
spp <- dplyr::left_join(spp, cos, by = c("species_common_name", "species_science_name"))

# Parse metadata that will be used at the top of each species page:
refs <- readr::read_csv(here::here("report/spp-refs.csv"), show_col_types = FALSE)
spp <- dplyr::left_join(spp, refs, by = "species_common_name")

spp$species_science_name <- gfplot:::firstup(spp$species_science_name)
spp$species_science_name <- gsub(" complex", "", spp$species_science_name)
spp$resdoc <- gsub(", ", ", @", spp$resdoc)
spp$resdoc <- ifelse(is.na(spp$resdoc), "", paste0("@", spp$resdoc, ""))
spp$sar <- gsub(", ", ", @", spp$sar)
spp$sar <- ifelse(is.na(spp$sar), "", paste0("@", spp$sar, ""))
spp$other_ref_cite <- ifelse(is.na(spp$other_ref), "", paste0(spp$type_other_ref, ": @", spp$other_ref, ""))
spp$other_ref_cite <- gsub(", ", ", @", spp$other_ref_cite)
spp$species_common_name[spp$species_common_name == "rougheye blackspotted rockfish complex"] <- "rougheye/blackspotted rockfish complex"
#filenames <- file.path(data_cache_path, paste0(spp$spp_w_hyphens, ".rds"))

# summaries <- readr:: read_csv(here::here("report/spp_summaries.csv"), show_col_types = FALSE)
# spp <- dplyr::left_join(spp, summaries, by = "species_common_name")

spp <- spp |>
  dplyr::arrange(species_code)


# Check for and make missing species plot pages --------------------------------
missing_spp <- NULL

# Check figs folder if any species missing
for (i in 1:length(spp_list)) {
  fig_check <- paste0(here::here(), "/", build_dir, "/" , "figs", "/", spp_list[i])
  fig_check1 <- paste0(fig_check, "-pg-1", fig_ext)
  fig_check2 <- paste0(fig_check, "-pg-2", fig_ext)

  missing <- !file.exists(fig_check1) | !file.exists(fig_check2)

  if (!missing){
    print(paste0("Figure pages for ", spp_list[i], " already exists"))
  } else {
    missing_spp <- c(missing_spp, spp_list[i])
  }
}

# Make pages for missing species
if (!is.null(missing_spp)) {
  suppressWarnings(
    for (i in 1:length(missing_spp)) {
      plot_layout_pg_1(missing_spp[i], years = plot_years, fl_path_store = fig_store_dir,
                       fl_type = fig_ext, units = fig_units, dpi = fig_dpi)
      plot_layout_pg_2(missing_spp[i], years = plot_years, fl_path_store = fig_store_dir,
                       fl_type = fig_ext, units = fig_units, dpi = fig_dpi)
    }
  )
}


# Generate plot-pages.RMD ------------------------------------------------------
temp <- lapply(spp$species_common_name, function(x) {

  french <- FALSE
  out <- list()

  spp_title <- stringr::str_to_title(x)
  spp_hyphen <- spp$spp_w_hyphens[spp$species_common_name == x]
  latin_name <- spp$species_science_name[spp$species_common_name == x]
  sar <- spp$sar[spp$species_common_name == x]
  resdoc <- spp$resdoc[spp$species_common_name == x]
  species_code <- spp$species_code[spp$species_common_name == x]
  other_ref <- spp$other_ref_cite[spp$species_common_name == x]
  sara_status <- spp$sara_status[spp$species_common_name == x]
  cosewic_status <- spp$cosewic_status[spp$species_common_name == x]
  cosewic_report <- spp$cosewic_status_reports[spp$species_common_name == x]
  worms_id <- spp$worms_id[spp$species_common_name == x]
  #summary_pgraph <- spp$summary[spp$species_common_name == x]

  resdoc_text <- if (grepl(",", resdoc)) {
    paste0("Last Research Document", "s: ")
  } else {
    paste0("Last Research Document", ": ")
  }
  sar_text <- if (grepl(",", sar)) {
    paste0("Last Science Advisory Report", "s: ")
  } else {
    paste0("Last Science Advisory Report", ": ")
  }

  i <- 1
  out[[i]] <- "\\newpage\n"
  i <- i + 1
  out[[i]] <- paste0("## ", spp_title, " `r run_bookmark(\"", spp_hyphen, "\", ftext(\"\"))`\n")
  i <- i + 1
  out[[i]] <- paste0("*", latin_name,"*", " (", species_code, ")  ", "\n",
                     "Order", ": ", spp$order[spp$species_common_name == x], ", ",
                     "Family", ": ", spp$family[spp$species_common_name == x],
                     ", ")
  i <- i + 1
  if (species_code == "394") { # Sebastes aleutianus/melanostictus
    .names <- rougheye_split(gfplot:::firstup(latin_name))
    out[[i]] <- paste0(
      "[FishBase 1]",
      "(http://www.fishbase.org/summary/", .names[1], "),"
    )
    i <- i + 1
    out[[i]] <- paste0(
      "[FishBase 2]",
      "(http://www.fishbase.org/summary/", .names[2], ")"
    )
  } else {
    out[[i]] <- paste0("[FishBase]",
                       "(http://www.fishbase.org/summary/",
                       gsub(" ", "-", gfplot:::firstup(latin_name)), ")")
  }
  if (worms_id != "unknown") {
    out[[i]] <- paste0(out[[i]], ", ")
    i <- i + 1
    out[[i]] <- paste0(
      "[WoRMS]",
      "(http://www.marinespecies.org/aphia.php?p=taxdetails&id=",
      worms_id, ")")
  }
  # else if (worms_id == "unknown") {
  #   out[[i]] <- paste0(out[[i]], "\\")
  # }
  if (resdoc != "") {
    i <- i + 1
    out[[i]] <- paste0("\\")
    i <- i + 1
    out[[i]] <- paste0(resdoc_text, resdoc)
  }
  if (sar != "") {
    i <- i + 1
    out[[i]] <- paste0("\\")
    i <- i + 1
    out[[i]] <- paste0(sar_text, sar)
  }
  i <- i + 1

  if (!is.na(other_ref)) {
    if (other_ref != "") {
      out[[i]] <- paste0("\\")
      i <- i + 1
      out[[i]] <- paste0(other_ref)
      if (!is.na(cosewic_status) && cosewic_status != "") {
      }
      i <- i + 1
    }
  }
  if (!is.na(cosewic_report)) {
    if (cosewic_report != "") {
      out[[i]] <- paste0("\\")
      i <- i + 1
      out[[i]] <- paste0("COSEWIC Status Report", ": @", cosewic_report)
      i <- i + 1
    }
  }
  if (!is.na(cosewic_status)) {
    if (cosewic_status != "") {
      out[[i]] <- paste0("\\")
      i <- i + 1
      out[[i]] <- paste0("COSEWIC Status", ": ", cosewic_status)
      if (!is.na(sara_status)) {
        if (sara_status != "") {
          if (sara_status != "No Status") {
            out[[i]] <- paste0(out[[i]], ", ", "SARA Status", ": ", sara_status)
          }
        }
      }
      i <- i + 1
    }
  }
  if (species_code == "394") {
    out[[i]] <- paste0("\\")
    i <- i + 1
    out[[i]] <- paste0("COSEWIC Status", ": ", "Special Concern", ", ", "SARA Status", ": ", "Special Concern")
    i <- i + 1
  }
  out[[i]] <- "\n"
  i <- i + 1
  # out[[i]] <- paste0("\n", summary_pgraph)
  # i <- i + 1
  out[[i]] <- paste0("```{r ", spp_hyphen, "-1, ", "echo=FALSE, out.width=", "\"100", "%\"", "}")
  i <- i + 1

  out[[i]] <- paste0("knitr::include_graphics(normalizePath(here::here(\"report/report-rmd-2026/figs/",
                     spp_hyphen, "-pg-1", fig_ext, "\"", ")), dpi = NA)")
  i <- i + 1
  out[[i]] <- "```\n"
  i <- i + 1
  out[[i]] <- "\\newpage\n"
  i <- i + 1
  out[[i]] <- paste0("```{r ", spp_hyphen, "-2, ", "echo=FALSE, out.width=", "\"100", "%\"", "}")
  i <- i + 1

  out[[i]] <- paste0("knitr::include_graphics(normalizePath(here::here(\"report/report-rmd-2026/figs/",
                     spp_hyphen, "-pg-2", fig_ext, "\"", ")), dpi = NA)")
  i <- i + 1
  out[[i]] <- "```\n"
  out
})

temp <- lapply(temp, function(x) paste(x, collapse = "\n"))
temp <- paste(temp, collapse = "\n")
temp <- c("<!-- This page has been automatically generated: do not edit by hand -->\n",
          temp)
con <- file(file.path(build_dir, "05-plot-pages.Rmd"), encoding = "UTF-8")
writeLines(temp, con = con)




