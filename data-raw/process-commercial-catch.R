# This script does the following:
# 1. summarized landings from PacFIN
# 2. pulls in historical reconstructions (or catch from the 2013 assessments)
# 3. brings in the GEMM discard rates to calculated catch for pacfin and historical
# years.
drive <- "G:/Shared drives/NMFS NWC FRAM Population Ecology/Assessment Data (contains PII)/2027 Assessment Cycle/Category_3"

# Notes:
# 1. For pacific sanddab, the mink fishery catches are pulled straight from the
#    2013 assessment. The only reconstruction that we have (10/20) that included
#    the mink fishery was OR. These OR removals were filtered out below.

species_list <- c(
  "bank rockfish",
  "pacific sanddab",
  "stripetail rockfish",
  "yellowmouth rockfish",
  "pacific cod",
  "starry rockfish",
  "shortraker rockfish",
  "redstripe rockfish",
  "silvergray rockfish",
  "rosethorn rockfish",
  "flathead sole"
)
species_abr <- c(
  "BANK",
  "SDAB",
  "PDAB",
  "STRK",
  "UDAB",
  "YMTH",
  "PCOD",
  "STAR",
  "SRKR",
  "REDS",
  "RSTN",
  "SLGR",
  "FSOL"
)

# Historical catch reconstructions
ca_comm_recon_data <- readr::read_rds(
  file = file.path(
    drive,
    "Catch reconstructions",
    "CA_commercial",
    "ca_comm_recon_data.rds"
  )
) |>
  dplyr::filter(species %in% c(species_abr)) |>
  dplyr::mutate(
    species = dplyr::recode_values(
      species,
      "STRK" ~ "stripetail rockfish",
      "BANK" ~ "bank rockfish",
      "SDAB" ~ "pacific sanddab",
      "YMTH" ~ "yellowmouth rockfish",
      "PCOD" ~ "pacific cod",
      "STAR" ~ "starry rockfish",
      "SRKR" ~ "shortraker rockfish",
      "REDS" ~ "redstripe rockfish",
      "RSTN" ~ "rosethorn rockfish",
      "SLGR" ~ "silvergray rockfish",
      "FSOL" ~ "flathead sole"
    )
  )
load(
  file = file.path(
    drive,
    "Catch reconstructions",
    "CA_commercial",
    "CA_Recon_comm_data_69_77.rds"
  )
)
ca_comm_recon_data_69 <- CA_Recon_comm_data_69_77 |>
  dplyr::filter(Species %in% species_abr) |>
  dplyr::mutate(
    year = Year,
    species = dplyr::recode_values(
      Species,
      "STRK" ~ "stripetail rockfish",
      "BANK" ~ "bank rockfish",
      "UDAB" ~ "pacific sanddab",
      "YMTH" ~ "yellowmouth rockfish",
      "STRK" ~ "stripetail rockfish",
      "BANK" ~ "bank rockfish",
      "SDAB" ~ "pacific sanddab",
      "YMTH" ~ "yellowmouth rockfish",
      "PCOD" ~ "pacific cod",
      "STAR" ~ "starry rockfish",
      "SRKR" ~ "shortraker rockfish",
      "REDS" ~ "redstripe rockfish",
      "RSTN" ~ "rosethorn rockfish",
      "SLGR" ~ "silvergray rockfish",
      "FSOL" ~ "flathead sole"
    ),
    landings_mt = 0.000453592 * Pounds,
    state = "california",
    fleet = "commercial"
  )

load(
  file = file.path(
    drive,
    "Catch reconstructions",
    "CA_commercial",
    "CA_Recon_comm_data_78_80.rds"
  )
)

ca_comm_recon_data_79 <- CA_Recon_comm_data_78_80 |>
  dplyr::filter(SPECIES %in% species_abr) |>
  dplyr::mutate(
    year = YEAR,
    species = dplyr::recode_values(
      SPECIES,
      "STRK" ~ "stripetail rockfish",
      "BANK" ~ "bank rockfish",
      "UDAB" ~ "pacific sanddab",
      "YMTH" ~ "yellowmouth rockfish",
      "STRK" ~ "stripetail rockfish",
      "BANK" ~ "bank rockfish",
      "SDAB" ~ "pacific sanddab",
      "YMTH" ~ "yellowmouth rockfish",
      "PCOD" ~ "pacific cod",
      "STAR" ~ "starry rockfish",
      "SRKR" ~ "shortraker rockfish",
      "REDS" ~ "redstripe rockfish",
      "RSTN" ~ "rosethorn rockfish",
      "SLGR" ~ "silvergray rockfish",
      "FSOL" ~ "flathead sole"
    ),
    landings_mt = 0.000453592 * POUNDS,
    state = "california",
    fleet = "commercial"
  )

#Filters out year 2001 and after, which uses PacFIN
WA_rf_ct_recon <- read.csv(here::here(
  drive,
  "Catch reconstructions",
  "WA rockfish catch reconstruction",
  "SpeciesSumOutput2_2017.csv"
)) |>
  dplyr::filter(
    SPID %in% species_abr,
    CompositionType != "Existing PacFIN",
    Year < 2001
  ) |>
  dplyr::rename_all(tolower) |>
  dplyr::mutate(
    species = dplyr::recode_values(
      spid,
      "BANK" ~ "bank rockfish",
      "STRK" ~ "stripetail rockfish",
      "YMTH" ~ "yellowmouth rockfish",
      "STRK" ~ "stripetail rockfish",
      "SDAB" ~ "pacific sanddab",
      "PCOD" ~ "pacific cod",
      "STAR" ~ "starry rockfish",
      "SRKR" ~ "shortraker rockfish",
      "REDS" ~ "redstripe rockfish",
      "RSTN" ~ "rosethorn rockfish",
      "SLGR" ~ "silvergray rockfish",
      "FSOL" ~ "flathead sole"
    )
  )

OR_recon <- readxl::read_excel(
  path = here::here(
    drive,
    "Catch reconstructions",
    "ODFW catch reconstruction",
    "1889-1986 OR Commercial Landings_v1.0.xls"
  ),
  sheet = "final_odfw_landings"
) |>
  dplyr::mutate(species = tolower(SPECIES_NAME)) |>
  dplyr::filter(
    species %in% species_list
  ) |>
  dplyr::rename_with(tolower)
OR_urock <- read.csv(
  here::here(
    drive,
    "Catch reconstructions",
    "ODFW catch reconstruction",
    "Speciated_URCK_POP1_Tickets.csv"
  )
) |>
  dplyr::mutate(
    species = tolower(COMMON_NAM)
  ) |>
  dplyr::filter(
    species %in% species_list
  ) |>
  dplyr::rename_with(tolower) |>
  dplyr::mutate(species = tolower(species))

# 2013 Assessment historical catch
historical_catch_sanddab_raw <- read.csv(here::here(
  drive,
  "Pacific Sanddab",
  "historical_data",
  "pacific_sanddab_historical_catches_2013_assessment.csv"
))
historical_catch_stripetail_raw <- read.csv(here::here(
  drive,
  "Stripetail Rockfish",
  "historical_data",
  "stripetail_rockfish_historical_catches_2013_assessment.csv"
))

# PacFIN data
load(here::here(
  drive,
  "Redstripe Rockfish",
  "pacfin",
  "PacFIN.REDS.CompFT.13.Nov.2026.RData"
))
landings_redstripe <- catch.pacfin

load(here::here(
  drive,
  "Flathead Sole",
  "pacfin",
  "PacFIN.FSOL.CompFT.25.Sep.2026.RData"
))
landings_flathead <- catch.pacfin

load(here::here(
  drive,
  "Pacific Cod",
  "pacfin",
  "PacFIN.PCOD.CompFT.25.Sep.2026.RData"
))
landings_pcod <- catch.pacfin

load(here::here(
  drive,
  "Rosethorn Rockfish",
  "pacfin",
  "PacFIN.RSTN.CompFT.25.Sep.2026.RData"
))
landings_rosethorn <- catch.pacfin

load(here::here(
  drive,
  "Shortraker Rockfish",
  "pacfin",
  "PacFIN.SRKR.CompFT.25.Sep.2026.RData"
))
landings_shortraker <- catch.pacfin

load(here::here(
  drive,
  "Silvergray Rockfish",
  "pacfin",
  "PacFIN.SLGR.CompFT.25.Sep.2026.RData"
))
landings_silvergray <- catch.pacfin

load(here::here(
  drive,
  "Starry Rockfish",
  "pacfin",
  "PacFIN.STAR.CompFT.25.Sep.2026.RData"
))
landings_starry <- catch.pacfin

load(here::here(
  drive,
  "Yellowmouth Rockfish",
  "pacfin",
  "PacFIN.YMTH.CompFT.25.Sep.2026.RData"
))
landings_yellowmouth <- catch.pacfin

load(here::here(
  drive,
  "Bank Rockfish",
  "pacfin",
  "PacFIN.BANK.CompFT.25.Sep.2026.RData"
))
landings_bank <- catch.pacfin

load(here::here(
  drive,
  "Stripetail Rockfish",
  "pacfin",
  "2026-09-10",
  "PacFIN.STRK.CompFT.10.Sep.2026.RData"
))
landings_stripetail <- catch.pacfin

load(here::here(
  drive,
  "Pacific Sanddab",
  "pacfin",
  "2026-09-10",
  "PacFIN.PDAB.CompFT.10.Sep.2026.RData"
))
landings_sanddab <- catch.pacfin

load(here::here(
  drive,
  "Pacific Sanddab",
  "pacfin",
  "2026-09-10",
  "PacFIN.UDAB.CompFT.16.Sep.2026.RData"
))
landings_sanddab_general <- catch.pacfin
# all of the unspecified sanddab landings are from CA and WA, no OR
# the are records from 1981-2026, species-specific landings are similar to
# the GEMM starting in 2002. The previous assessment notes that 98% of the
# landed sanddabs were Pacific sanddabs between 2003-2011. The amount of
# unspecified sanddabs in CA declines to single digits starting in 2003,
# this implies that 2002 needs to be allocated and that pacfin landings
# will exceed those in the GEMM for that year
# It appears that WA does not sort out sanddabs (even post-2003). General sanddab
# landings is Washington is low and there are 0 specified landings in Washington.
# There are bds samples in 2021 and 2023 in WA where the FTID matches landings
# in the unspecified sanddab landings.

#===============================================================================
# State provided historical reconstructions
#===============================================================================
commercial_reconstruction_wa <- WA_rf_ct_recon |>
  dplyr::mutate(
    species_metric_tons = 0.000453592 * speciespounds,
    source = "wa_rockfish_reconstruction",
    fleet = "commercial",
    state = "washington",
    gear = dplyr::if_else(
      geargroup == "TWL",
      "TWL",
      "FG"
    )
  ) |>
  dplyr::summarise(
    .by = c(species, source, gear, fleet, year),
    state = "washington",
    landings_mt = round(sum(species_metric_tons, na.rm = TRUE), 4),
    discard_mt = 0
  )

# cols needed: species, source, fleet, year, gear_group, landings_mt, discard_mt
commercial_reconstruction_rockfish_or <- OR_urock |>
  dplyr::rename(
    year = landing_year
  ) |>
  dplyr::summarise(
    .by = c(species, year),
    source = "or_urock_reconstruction",
    fleet = "commercial",
    state = "oregon",
    gear = "TWL",
    landings_mt = 0.000453592 * round(sum(species.lbs), 4),
    discard_mt = 0
  )

commercial_reconstruction_species_specific_or <- OR_recon |>
  dplyr::filter(
    !(mkt_cat_name == "Mink Food" & species == c("pacific sanddab"))
  ) |>
  dplyr::mutate(
    year = as.numeric(year),
    fleet = "commercial",
    gear = dplyr::if_else(
      gear_code %in% c(390, 360, 380, 370, 330),
      "TWL",
      "FG"
    )
  ) |>
  dplyr::summarise(
    .by = c(species, gear, year, fleet),
    source = "or_reconstruction",
    state = "oregon",
    landings_mt = round(sum(round_mtons), 4),
    discard_mt = 0
  ) |>
  as.data.frame()

commercial_reconstruction_ca <- ca_comm_recon_data |>
  dplyr::mutate(
    gear = dplyr::if_else(gear %in% c("ALL", "TWL", "UNK"), "TWL", "FG")
  ) |>
  dplyr::summarise(
    .by = c(species, gear, year),
    source = "ca_reconstruction",
    state = "california",
    landings_mt = round(sum(catch_mt, na.rm = TRUE), 4),
    discard_mt = 0
  ) |>
  as.data.frame()

commercial_reconstruction_ca_69 <- ca_comm_recon_data_69 |>
  dplyr::mutate(
    landings_mt = dplyr::if_else(
      species == "pacific sanddab",
      0.98 * landings_mt,
      landings_mt
    ),
    gear = dplyr::if_else(
      Gear %in% c("TWL"),
      "TWL",
      "FG"
    )
  ) |>
  dplyr::summarise(
    .by = c(species, gear, year),
    source = "ca_reconstruction",
    state = "california",
    landings_mt = round(sum(landings_mt, na.rm = TRUE), 4),
    discard_mt = 0
  ) |>
  as.data.frame()
commercial_reconstruction_ca_79 <- ca_comm_recon_data_79 |>
  dplyr::mutate(
    landings_mt = dplyr::if_else(
      species == "pacific sanddab",
      0.98 * landings_mt,
      landings_mt
    ),
    gear = dplyr::if_else(
      GEAR_GRP == "TWL",
      "TWL",
      "FG"
    )
  ) |>
  dplyr::summarise(
    .by = c(species, gear, year),
    source = "ca_reconstruction",
    state = "california",
    landings_mt = round(sum(landings_mt, na.rm = TRUE), 4),
    discard_mt = 0
  ) |>
  as.data.frame()


commercial_reconstructions <- dplyr::bind_rows(
  commercial_reconstruction_wa,
  commercial_reconstruction_rockfish_or,
  commercial_reconstruction_species_specific_or,
  commercial_reconstruction_ca,
  commercial_reconstruction_ca_69,
  commercial_reconstruction_ca_79,
  historical_catch_sanddab_raw |>
    dplyr::filter(year < 1931, state == "california", fleet == "commercial") |>
    dplyr::rename(
      landings_mt = catch_mt
    ) |>
    dplyr::mutate(discard_mt = 0, gear = "TWL"),
  historical_catch_sanddab_raw |>
    dplyr::filter(fleet == "mink") |>
    dplyr::mutate(
      state = "coastwide",
      landings_mt = catch_mt,
      gear = "TWL"
    ) |>
    dplyr::mutate(discard_mt = 0)
) |>
  dplyr::mutate(fleet = "commercial")

ggplot2::ggplot(
  commercial_reconstructions,
  ggplot2::aes(x = year, y = landings_mt, fill = state)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_wrap("species", scales = "free_y")

ggplot2::ggplot(
  commercial_reconstructions,
  ggplot2::aes(x = year, y = landings_mt, fill = gear)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_grid("species", scales = "free_y")

#===============================================================================
# PacFIN landings
#===============================================================================
cols_to_keep <- c(
  "LANDING_YEAR",
  "AGENCY_CODE",
  "PACFIN_SPECIES_COMMON_NAME",
  "ROUND_WEIGHT_MTONS",
  "PACFIN_GROUP_GEAR_CODE"
)
pacfin_landings_by_state <- dplyr::bind_rows(
  landings_pcod[, cols_to_keep],
  landings_starry[, cols_to_keep],
  landings_shortraker[, cols_to_keep],
  landings_redstripe[, cols_to_keep],
  landings_silvergray[, cols_to_keep],
  landings_rosethorn[, cols_to_keep],
  landings_flathead[, cols_to_keep],
  landings_yellowmouth[, cols_to_keep],
  landings_bank[, cols_to_keep],
  landings_stripetail[, cols_to_keep],
  landings_sanddab[, cols_to_keep],
  landings_sanddab_general[, cols_to_keep] |>
    dplyr::filter(!(AGENCY_CODE == "C" & LANDING_YEAR >= 2003)) |>
    dplyr::mutate(
      ROUND_WEIGHT_MTONS = ROUND_WEIGHT_MTONS * 0.98,
      PACFIN_SPECIES_COMMON_NAME = "pacific sanddab"
    )
) |>
  dplyr::rename_with(tolower) |>
  dplyr::filter(
    !(landing_year < 1987 & agency_code == "O")
  ) |>
  dplyr::mutate(
    species = tolower(pacfin_species_common_name),
    species = dplyr::replace_values(
      species,
      "nom. starry rockfish" ~ "starry rockfish",
      "nom. rosethorn rockfish" ~ "rosethorn rockfish",
      "nom. shortraker rockfish" ~ "shortraker rockfish",
      "nom. pacific sanddab" ~ "pacific sanddab",
      "nom. stripetail rockfish" ~ "stripetail rockfish",
      "nom. bank rockfish" ~ "bank rockfish"
    ),
    landings_mt = round_weight_mtons,
    year = landing_year,
    state = dplyr::if_else(
      agency_code == "C",
      "california",
      dplyr::if_else(agency_code == "O", "oregon", "washington")
    ),
    gear = dplyr::if_else(
      pacfin_group_gear_code %in% c("TWL", "MSC", "TWS"),
      "TWL",
      "FG"
    ),
    fleet = "commercial",
    source = "pacfin"
  ) |>
  dplyr::summarise(
    .by = c(species, source, fleet, gear, state, year),
    landings_mt = round(sum(landings_mt), 4),
    discard_mt = 0
  )

#===============================================================================
# Catches from the 2013 assessment
#===============================================================================
historical_catch_sanddab <- historical_catch_sanddab_raw |>
  dplyr::filter(
    # historical recreational catch prior to 1980 are brought in in the
    # process-recreational-landings script based on the 2013 assessment.
    # It assumes that all of the historical catch in the 2013 model are
    # from california.
    year != 1888,
    fleet != "recreational",
    # Working from the assumption that "mink" catches from the 2013
    # assessment are captured in PacFIN. Keep only the historical values.
    !(fleet == "mink" & year >= 1981),
    # PacFIN appears to be missing catches prior to 1994. The values from
    # the 2013 assessment were significantly higher.
    # Issue: do not know what the discard assumptions were applied to the
    # the PacFIN years 1981-1993 and historically.
    !(fleet == "commercial" & year >= 1981)
  ) |>
  dplyr::summarise(
    .by = c(species, source, state, fleet, year),
    gear = "TWL",
    landings_mt = 0,
    catch_mt = sum(catch_mt)
  )

historical_catch_stripetail <- historical_catch_stripetail_raw |>
  dplyr::filter(
    year < 1981
  ) |>
  dplyr::summarise(
    .by = c(species, source, state, fleet, year),
    gear = "TWL",
    landings_mt = 0,
    catch_mt = sum(catch_mt)
  )

historical_assessment_catch <- dplyr::bind_rows(
  historical_catch_stripetail,
  historical_catch_sanddab
)

#===============================================================================
# Bring all sources together
#===============================================================================
commercial_mortality_by_source <- dplyr::bind_rows(
  pacfin_landings_by_state,
  commercial_reconstructions
) |>
  dplyr::summarise(
    .by = c(species, source, gear, state, fleet, year),
    landings_mt = sum(landings_mt),
    discard_mt = sum(discard_mt)
  )

ggplot2::ggplot(
  commercial_mortality_by_source,
  ggplot2::aes(x = year, y = landings_mt, fill = source)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_wrap("species", scales = "free_y")

ggplot2::ggplot(
  commercial_mortality_by_source,
  ggplot2::aes(x = year, y = landings_mt, fill = state)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_wrap("species", scales = "free_y")

ggplot2::ggplot(
  commercial_mortality_by_source |> dplyr::filter(species == "pacific sanddab"),
  ggplot2::aes(x = year, y = landings_mt, fill = source)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_wrap("species", scales = "free_y")

ggplot2::ggplot(
  commercial_mortality_by_source,
  ggplot2::aes(x = year, y = landings_mt, fill = gear)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_wrap("species", scales = "free_y")

ggplot2::ggplot(
  historical_assessment_catch,
  ggplot2::aes(x = year, y = catch_mt, fill = state)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_wrap("species", scales = "free_y")

ggplot2::ggplot(
  commercial_mortality_by_source |> dplyr::filter(species != "bank rockfish"),
  ggplot2::aes(x = year, y = landings_mt, fill = source)
) +
  ggplot2::xlim(c(1888, 1980)) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_wrap("species", scales = "free_y")


#===============================================================================
# Format removals for used to composition expansions
#===============================================================================
landings_by_state_for_expansion <- commercial_mortality_by_source |>
  dplyr::filter(state != "coastwide") |>
  dplyr::mutate(
    gear = dplyr::if_else(
      !species %in% c("bank rockfish"),
      "ALL",
      gear
    )
  ) |>
  dplyr::summarise(
    .by = c(species, state, gear, year),
    landings_mt = round(sum(landings_mt), 4)
  ) |>
  dplyr::arrange(species, state, year)

usethis::use_data(
  landings_by_state_for_expansion,
  overwrite = TRUE
)

#===============================================================================
# Add discard mortality to get to catch
#===============================================================================
commercial_catch <- dplyr::left_join(
  x = commercial_mortality_by_source |>
    dplyr::mutate(
      gear = dplyr::if_else(
        species != "bank rockfish",
        "ALL",
        gear
      )
    ),
  y = commercial_discard_rates |>
    dplyr::group_by(species, year) |>
    dplyr::mutate(
      gemm_mortality = sum(discard + landings)
    ) |>
    dplyr::select(species, year, discard_rate, gemm_mortality),
  by = c("species", "year")
) |>
  dplyr::filter(year < 2026) |>
  dplyr::group_by(species) |>
  dplyr::mutate(
    average_discard_rate = mean(discard_rate, na.rm = TRUE),
    # yellowmouth: the discard rate is very variable pre-2011 ranging from
    # 0.00-0.73. The average across all years is 0.125 versus pre-2011 0.32.
    # Using the average across all years for now
    #
    # 2002 in CA includes both sanddab and urock-apply the GEMM discard rate
    # ends up with > 2200 mt in discards for this year which seem unrealistic
    # apply lower rate to all states
    discard_rate = dplyr::if_else(
      year == 2002 & species == "pacific sanddab",
      0.22,
      # Don't apply addition discard mortality to the mink fishery
      dplyr::if_else(
        state == "coastwide" & species == "pacific sanddab",
        0,
        discard_rate
      )
    ),
    # landings for stripetail are unusually high in 1994, assume that discard
    # was different for this reason for unknown reasons
    discard_rate = dplyr::if_else(
      year == 1994 & species == "stripetail rockfish",
      0.10,
      discard_rate
    ),
    rate_applied = dplyr::case_when(
      is.na(discard_rate) ~ average_discard_rate,
      is.na(discard_rate) & species == "stripetail rockfish" ~ 0.45,
      is.na(discard_rate) & species == "pacific sanddab" ~ 0.22,
      is.na(discard_rate) & species == "bank rockfish" ~ 0.01,
      is.na(discard_rate) & species == "yellowmouth rockfish" ~
        average_discard_rate,
      .default = discard_rate
    ),
    discard_mt = round(
      (rate_applied * landings_mt) / (1 - rate_applied),
      4
    ),
    catch_mt = round(discard_mt + landings_mt, 4)
  ) |>
  dplyr::ungroup() |>
  dplyr::summarise(
    .by = c(species, gear, year),
    landings_mt = sum(landings_mt),
    discard_mt = sum(discard_mt),
    catch_mt = sum(catch_mt)
  ) |>
  dplyr::arrange(species, year)


plot_1 <- ggplot2::ggplot(
  commercial_catch,
  ggplot2::aes(x = year, y = catch_mt)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_wrap("species", scales = "free_y")

plot_2 <- ggplot2::ggplot(
  commercial_catch,
  ggplot2::aes(x = year, y = discard_mt)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_wrap("species", scales = "free_y")

plot_3 <- ggplot2::ggplot(
  commercial_catch,
  ggplot2::aes(x = year, y = landings_mt)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_wrap("species", scales = "free_y")

cowplot::plot_grid(
  plot_1,
  plot_2,
  plot_3,
  nrow = 3
)

ggplot2::ggplot(
  commercial_catch,
  ggplot2::aes(x = year, y = catch_mt, fill = gear)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_grid("species", scales = "free_y")

ggplot2::ggplot(
  historical_assessment_catch,
  ggplot2::aes(x = year, y = catch_mt, fill = state)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_grid("species", scales = "free_y")

ggplot2::ggplot(
  commercial_catch |> dplyr::filter(species != "bank rockfish", year < 1981),
  ggplot2::aes(x = year, y = catch_mt)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_grid("species", scales = "free_y")

#===============================================================================
# Add research mortality for strieptail rockfish
#===============================================================================

research_mortality <- nwfscSurvey::pull_gemm(
  common_name = c("stripetail rockfish", "redstripe rockfish")
) |>
  dplyr::mutate(species = tolower(species)) |>
  dplyr::filter(sector == "Research") |>
  dplyr::summarise(
    .by = c(species, year),
    landings_mt = 0,
    discard_mt = 0,
    gear = "research",
    catch_mt = sum(mortality_landings_and_discard_mortality)
  )

commercial_catch <- dplyr::bind_rows(
  commercial_catch,
  research_mortality
)

#===============================================================================
# Save output
#===============================================================================
write_named_csvs(
  commercial_catch,
  dir = "data-tables"
)

usethis::use_data(
  commercial_catch,
  overwrite = TRUE
)
