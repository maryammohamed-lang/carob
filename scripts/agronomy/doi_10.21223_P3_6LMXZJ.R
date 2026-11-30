# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Season 2 exact dates are not given (planted Sep/Oct 2017, harvested Dec 2017/Jan 2018).
# Not clear if NPK 300 kg/ha is the total or per application; total is assumed.
# Coordinates are estimated with geocode.

carob_script <- function(path) {
  
  "
Dataset for: On-farm potato tuber yields along an altitude gradient in Northern Rwanda

Field experiments were conducted during 2016 and 2017 growing seasons at 24 different farmers' fields representing three different altitudes classes 1800, 2000 and 2400 masl of potato production in Ruhengeri, Rwanda. Since almost no irrigation is practiced by farmers in the study area, all on-farm potato trials were planted under dry-land conditions. Twelve potato fields were set up in a completely randomized block design with four replications at three altitude ranges: 1800 (Ntaruka) 2000 (Nyange) and 2400 (Gataraga) masl in the project action sites of Rwanda. Season 1 trials were planted in April and harvested in August 2016 while season 2 trials were planted in Sep/Oct 2017 and harvested in Dec 2017/Jan 2018. The four treatments consisted of: 1. Fungicide + insecticide + clean seed; 2. Fungicide + insecticide + farmer seed; 3. fungicide only + clean seed; 4. insecticide only + clean seed; 5. the control (no fungicide + no insecticide + clean seed). Two commonly grown varieties were used Kinigi (tolerant to pests and diseases) and Kirundo (highly susceptible to pests and diseases but high yielding). Clean seed was sourced from the Rwanda Agricultural Board research stations while farmers seed was bought from local weekly markets in Musanze district. Net plot size was 8.4 (1.4 X 6 m2) with 80 (40 plants per variety, 20 plants per row) in two rows. Spacing was 0.7 m between rows and 0.3 m between plants.  Fertilization and weed control as well as any other agricultural activities was uniform for all plots of the trial and conformed to local agriculture practices. This included application of NPK 17:17:17 fertilizers at rates of 300 kg/ha (at planting and at first weeding). Weeds were removed whenever it necessary (2-3 times) and this was done by the farmer. Insecticides (Cypermethrin and Abamectin) and fungicides (Metalaxyl and Mancozeb) were sprayed on a bi-weekly basis or whenever signs of pest or disease damage were seen. Metalxyl was sprayed only twice in the first month.  Data were subjected to analysis of variance (ANOVA) using SAS software computer program (SAS 9.3). Mean values of tuber yields across altitudinal classes and treatments were tested for significant differences using the F-test at 5% and were separated using Fisher's least significance difference (LSD) test at P ≤ 0.05. Potato tuber yield data for the two seasons was combined and analyzed together because some plots were lost due to theft.
"
  
  uri <- "doi:10.21223/P3/6LMXZJ"
  group <- "agronomy"
  ff <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
    data_organization = "CIP",
    publication = NA,
    project = NA,
    design = "RCBD",
    data_type = "on-farm experiment",
    treatment_vars = "variety;fungicide_used;insecticide_used;seed_source",
    response_vars = "yield",
    notes = NA,
    carob_contributor = "Maryam Yahya",
    carob_date = "2026-11-29",
    carob_completion = 80,
    carob_effort = 3.0
  )
  
  f1 <- ff[basename(ff) == "Data_onfarm_yield_Rwanda.xls"]
  r1 <- carobiner::read.excel(f1)
  r1[r1 == "."] <- NA
  
  d1 <- data.frame(
    location = r1$Location,
    season = r1$Season,
    elevation = as.numeric(r1[["Altitude (m)"]]),
    rep = as.integer(r1$Rep),
    treatment = r1$Treatment,
    variety = "Kirundo",
    yield = as.numeric(r1[["KIRUNDO (t/ha)"]]) * 1000
  )
  d2 <- data.frame(
    location = r1$Location,
    season = r1$Season,
    elevation = as.numeric(r1[["Altitude (m)"]]),
    rep = as.integer(r1$Rep),
    treatment = r1$Treatment,
    variety = "Kinigi",
    yield = as.numeric(r1[["KINIGI (t/ha)"]]) * 1000
  )
  d <- rbind(d1, d2)
  
  d$trial_id <- paste(d$location, d$season, sep = "_")
  
  # treatments: F = fungicide, I = insecticide, Farmer = fungicide + insecticide + farmer seed
  d$fungicide_used <- d$treatment %in% c("F", "F+I", "Farmer")
  d$insecticide_used <- d$treatment %in% c("I", "F+I", "Farmer")
  d$seed_source <- ifelse(d$treatment == "Farmer", "local market", "RAB research station")
  d$fungicide_product <- ifelse(d$fungicide_used, "metalaxyl;mancozeb", NA)
  d$insecticide_product <- ifelse(d$insecticide_used, "cypermethrin;abamectin", NA)
  
  d$planting_date <- ifelse(d$season == 1, "2016-04", "2017")
  d$harvest_date <- ifelse(d$season == 1, "2016-08", NA)
  d$season <- NULL
  
  geo <- data.frame(
    location = c("Gataraga", "Nyange", "Ntaruka"),
    longitude = c(29.5159, 29.6360, 29.7504),
    latitude = c(-1.5375, -1.4295, -1.4774)
  )
  d <- merge(d, geo, by = "location", all.x = TRUE)
  
  d$country <- "Rwanda"
  d$adm1 <- "Northern"
  d$geo_from_source <- FALSE
  d$crop <- "potato"
  d$on_farm <- TRUE
  d$is_survey <- FALSE
  d$irrigated <- FALSE
  d$row_spacing <- 70
  d$plant_spacing <- 30
  d$plot_area <- 8.4
  
  ## NPK 17:17:17 at 300 kg/ha; P = P2O5 / 2.29, K = K2O / 1.2051
  d$fertilizer_type <- "NPK"
  d$N_fertilizer <- 300 * 0.17
  d$P_fertilizer <- 300 * 0.17 / 2.29
  d$K_fertilizer <- 300 * 0.17 / 1.2051
  
  d$yield_part <- "tubers"
  d$yield_isfresh <- TRUE
  d$yield_moisture <- NA
  
  carobiner::write_files(path, meta, d)
}