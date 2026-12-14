# ========================================
# DATA CLEANING FUNCTIONS
# ========================================
# File: R/cleaning_functions.R
# Purpose: Functions for cleaning and standardizing data from different sources

# ========================================
# SIMPLIFIED CLEANING FUNCTIONS - DEFAULT ONLY
# ========================================

# ========================================
# ETHIOPIAN CALENDAR CONVERSION
# ========================================
# Ethiopia uses its own calendar which is ~7-8 years behind Gregorian.
# Ethiopian New Year falls on Sept 11 (Gregorian).
# For annual data, we use a 7-year offset as approximation.
#
# DHS data for Ethiopia already comes in Ethiopian calendar years.
# UNWPP and MICS data come in Gregorian and need conversion.

#' Convert Gregorian year to Ethiopian calendar year
#' @param gregorian_year Integer Gregorian year
#' @return Integer Ethiopian calendar year
ETHIOPIAN_YEAR_OFFSET <- 8L

gregorian_to_ethiopian <- function(gregorian_year) {

  # The Ethiopian new year falls ~11 September, so the offset is 8 for Jan-Sep dates
  # and 7 for Sep-Dec. This used to subtract 7. That was WRONG for this database:
  #
  #   every ET survey in survey_data_unified.csv uses Gregorian - 8
  #     ET2000DHS -> 1992   ET2011DHS -> 2003   ET2019DHS -> 2011   ET2025DHS -> 2017
  #   the Ethiopian HMIS periods run 200907..201705, i.e. Ethiopian calendar
  #
  # Ethiopian DHS fieldwork lands in the Jan-Sep window (EDHS 2019 ran Mar-Jun; EDHS
  # 2024-25 ran Aug 2024 - Apr 2025), so 8 is the correct offset AND the one the rest
  # of the database and the HMIS already use. Subtracting 7 put WUENIC/UNWPP rows one
  # year off from every DHS row for the same country. Fixed 2026 Jul 14.
  return(as.integer(gregorian_year) - ETHIOPIAN_YEAR_OFFSET)
}

#' Apply Ethiopian calendar conversion to data frame
#' Only converts for Ethiopia (iso3_code == "ETH"). DHS data already arrives in
#' Ethiopian calendar years; this is for UNWPP / MICS / WUENIC, which arrive Gregorian.
#'
#' IDEMPOTENT: converting twice would shift Ethiopia by 16 years. This function is
#' called from three different cleaners (clean_unicef_data, clean_mics_wuenic_data,
#' clean_unwpp_data) and previously had NO guard, so any data passing through more than
#' one of them — or any re-clean of already-cleaned data — silently double-shifted.
#' The guard below makes a second call a no-op and warns loudly.
#'
#' @param df Data frame with year and iso3_code columns
#' @return Data frame with years converted for Ethiopia
apply_ethiopian_calendar_conversion <- function(df) {
  if(nrow(df) == 0) return(df)
  if(!"iso3_code" %in% names(df) || !"year" %in% names(df)) return(df)

  if(isTRUE(attr(df, "ethiopian_calendar_applied"))) {
    warning("apply_ethiopian_calendar_conversion() called twice on the same data — ",
            "skipping. Converting again would shift Ethiopia by another ",
            ETHIOPIAN_YEAR_OFFSET, " years.")
    return(df)
  }

  eth_records <- sum(df$iso3_code == "ETH", na.rm = TRUE)

  if(eth_records > 0) {
    df <- df %>%
      mutate(
        year = ifelse(iso3_code == "ETH", gregorian_to_ethiopian(year), year)
      )
    message("Ethiopian calendar conversion: ", eth_records,
            " records Gregorian -> Ethiopian (year - ", ETHIOPIAN_YEAR_OFFSET, ")")
  }

  attr(df, "ethiopian_calendar_applied") <- TRUE
  return(df)
}

# ========================================
# INDICATOR MAPPING
# ========================================

#' Auto-generate a common ID for indicators not in the predefined mapping
#' @param indicator_id The original indicator ID
#' @param label The indicator label/name (optional)
#' @param source The data source (DHS, MICS, WUENIC, UNWPP)
#' @return A standardized common_id string
get_or_generate_common_id <- function(indicator_id, label = NULL, source = "unknown") {
  # Convert to lowercase and remove special characters for consistency
  clean_id <- tolower(gsub("[^a-z0-9_]", "_", indicator_id))

  # If label is provided and informative, try to create a more meaningful ID
  if(!is.null(label) && nchar(label) > 0) {
    # Extract key words from label to create a meaningful ID
    label_clean <- tolower(label)

    # Common patterns to create semantic IDs
    if(grepl("bcg", label_clean)) return("bcg")
    if(grepl("dtp|penta", label_clean)) {
      if(grepl("1", label_clean)) return("penta1")
      if(grepl("2", label_clean)) return("penta2")
      if(grepl("3", label_clean)) return("penta3")
      return("penta")
    }
    if(grepl("polio|pol", label_clean)) {
      if(grepl("1", label_clean)) return("polio1")
      if(grepl("2", label_clean)) return("polio2")
      if(grepl("3", label_clean)) return("polio3")
      return("polio")
    }
    if(grepl("measles|mcv|rcv", label_clean)) {
      if(grepl("2", label_clean)) return("measles2")
      return("measles1")
    }
    if(grepl("rotavirus|rota", label_clean)) {
      if(grepl("1", label_clean)) return("rota1")
      if(grepl("2", label_clean)) return("rota2")
      return("rotavirus")
    }
    if(grepl("anc", label_clean)) {
      if(grepl("4", label_clean)) return("anc4")
      return("anc1")
    }
    if(grepl("delivery|institutional", label_clean)) return("delivery")
    if(grepl("pnc|postnatal", label_clean)) return("pnc1")
    # Do NOT bucket every FP/contraceptive label into "fp" — that name is retired and
    # the concepts differ (current use vs demand vs unmet need vs method source).
    # Fall through to the cleaned indicator id so the distinction survives.
    if(grepl("contraceptive.*prevalen|modern.*contracepti", label_clean)) return("contraceptive_modern")
    if(grepl("infant.*mort|imr", label_clean)) return("imr")
    if(grepl("neonatal.*mort|nmr", label_clean)) return("nmr")
    if(grepl("under.*five|u5mr", label_clean)) return("u5mr")
    if(grepl("maternal.*mort|mmr", label_clean)) return("mmr")
    if(grepl("total.*fertil|tfr", label_clean)) return("total_fertility_rate")
  }

  # Fallback: use cleaned indicator ID
  return(clean_id)
}

get_indicator_mapping <- function() {
  data.frame(
    original_id = c(
      "rh_ancp_w_skp",
      "rh_ancn_w_n4p",
      "rh_delp_c_dhf",
      "rh_pcmt_w_dy2",
      "rh_pcmn_w_mot",  # PNC indicator (alternative ID)
      "rh_ancc_w_irn",

      "ch_vacc_c_bcg",
      "ch_vacc_c_pt1",
      "ch_vacc_c_pt2",
      "ch_vacc_c_pt3",
      "ch_vacc_c_dp1",  # DPT codes: older surveys report DTP as DPT, not pentavalent
      "ch_vacc_c_dp2",
      "ch_vacc_c_dp3",

      "ch_vacc_c_msl",
      "ch_vacc_c_ms2",
      "ch_vacc_c_rt1",
      "ch_vacc_c_rt2",
      "ch_vacc_c_op1",
      "ch_vacc_c_op2",
      "ch_vacc_c_op3",
      "ch_vacc_c_bas",  # Fully immunized (basic vaccinations)
      "ch_vacs_c_op1",  # Polio1 (alternative DHS ID, VACS spelling)

      "ml_iptp_w_spf", "ml_iptp_w_2sp", "ml_iptp_w_3sp",
      "cm_ecmt_c_imr", "cm_ecmr_c_nnr", "cm_pnmr_c_nsb",
      "cm_pnmr_c_sbr", "cm_ecmr_c_u5m",
      "fe_frty_w_npg", "fe_frtr_w_cbr", "fe_frtr_w_tfr",
      "fp_srcm_w_tot",
      "cn_miac_c_mmn", "cn_miac_c_dwm", "cn_miac_c_vas", "ch_diat_c_orz"
    ),
    common_id = c(
      "anc1", "anc4", "delivery", "pnc1", "pnc1",  # Both PNC variants map to pnc1
      "iron_anc",
      "bcg", "penta1", "penta2", "penta3",
      "penta1", "penta2", "penta3",  # ch_vacc_c_dp1..dp3 (DPT)
      "measles1", "measles2",
      "rota1", "rota2",
      "polio1", "polio2", "polio3",
      "fully_immunized", "polio1",
      "iptp1", "iptp2", "iptp3",
      # cm_pnmr_c_nsb is the NUMBER of stillbirths in the sample, not a rate
      # (was "stillbirth" until 2026 Nov 19); the rate is cm_pnmr_c_sbr.
      "imr", "nmr", "stillbirth_count",
      "stillbirth_rate", "u5mr",
      # NOTE: this table is POSITIONAL — common_id[i] pairs with dhs_id[i].
      # Keep both vectors exactly the same length, one entry per line-group.
      # fe_frty_w_npg is the UNWEIGHTED NUMBER OF WOMEN INTERVIEWED, not the female
      # population of reproductive age. It must not share a name with the UNWPP
      # population estimate (sample counts run 27-42k; the population runs 36k-57M).
      "women_interviewed", "crudebr", "total_fertility_rate",
      # fp_srcm_w_tot is the TOTAL of the modern-method source distribution (always
      # ~100%). It is not mCPR and must not be called "fp".
      "fp_source_total",
      "micronutrient", "deworming", "vitamina", "ors_zinc"
    ),
    stringsAsFactors = FALSE
  )
}

# ========================================
# DHS DATA CLEANING
# ========================================

# Haiti: DHS reports the Ouest département as two regions, "Metropolitan area"
# and "Rest of West". Pool them into one "Ouest" row per survey, indicator and
# breakdown, weighting each part by its weighted denominator (women or children
# it represents). This gives the Ouest value exactly. Where either part has no
# denominator, no Ouest row is made. The two part rows are dropped.
combine_haiti_ouest <- function(df) {
  parts <- c("Metropolitan area", "Rest of West")
  needed <- c("CountryName", "CharacteristicLabel", "SurveyId", "IndicatorId",
              "Value", "DenominatorWeighted")
  if (!all(needed %in% names(df))) return(df)
  is_part <- df$CountryName %in% "Haiti" & df$CharacteristicLabel %in% parts
  if (!any(is_part)) return(df)

  group_cols <- intersect(c("SurveyId", "IndicatorId", "ByVariableId", "IsPreferred"), names(df))
  pooled <- df[is_part, ] %>%
    mutate(
      v = suppressWarnings(as.numeric(Value)),
      w = suppressWarnings(as.numeric(DenominatorWeighted))
    ) %>%
    group_by(across(all_of(group_cols))) %>%
    filter(n_distinct(CharacteristicLabel) == 2, n() == 2,
           all(!is.na(v)), all(!is.na(w) & w > 0)) %>%
    summarise(pooled_value = round(sum(v * w) / sum(w), 1),
              pooled_w = sum(w), .groups = "drop")

  # One "Rest of West" row per group carries the other columns over
  new_rows <- df[is_part & df$CharacteristicLabel == "Rest of West", ] %>%
    inner_join(pooled, by = group_cols) %>%
    mutate(CharacteristicLabel = "Ouest",
           Value = pooled_value,
           DenominatorWeighted = pooled_w) %>%
    select(-pooled_value, -pooled_w)
  for (col in intersect(c("CILow", "CIHigh", "DenominatorUnweighted", "DataId"), names(new_rows))) {
    new_rows[[col]] <- NA
  }

  message("Haiti: pooled Metropolitan area + Rest of West into ", nrow(new_rows), " Ouest values")
  bind_rows(df[!is_part, ], new_rows)
}

clean_dhs_data <- function(df, apply_fastr_standardization = TRUE) {
  if(nrow(df) == 0) return(data.frame())

  df <- combine_haiti_ouest(df)

  # Debug: Check available columns
  message("DHS columns available: ", paste(names(df), collapse = ", "))

  mapping <- get_indicator_mapping()

  # Define which indicators are percentages (should be converted to decimals)
  percentage_indicators <- c(
    "anc1", "anc4", "delivery", "pnc1", "iron_anc",
    "bcg", "penta1", "penta2", "penta3", "measles1", "measles2",
    "rota1", "rota2", "polio1", "polio2", "polio3",
    "fully_immunized",
    "iptp1", "iptp2", "iptp3",
    "contraceptive_modern", "contraceptive_any", "unmet_need",
    "deworming", "vitamina", "ors_zinc", "micronutrient"
  )

  # Define rate indicators
  rate_indicators <- c("imr", "nmr", "u5mr", "stillbirth_rate", "crudebr", "total_fertility_rate")

  # Define number indicators
  number_indicators <- c("stillbirth_count")

  # Define survey count indicators
  survey_count_indicators <- c("women_repro_age")

  cleaned_data <- df %>%
    filter(!is.na(Value), IsPreferred == 1) %>%
    mutate(indicator_id = tolower(IndicatorId)) %>%
    left_join(mapping, by = c("indicator_id" = "original_id")) %>%
    # NEW: Auto-generate common_id for indicators not in mapping
    rowwise() %>%
    mutate(
      indicator_label = if("Label" %in% names(df)) Label else NA_character_,
      common_id = if(is.na(common_id)) {
        get_or_generate_common_id(IndicatorId, indicator_label, "DHS")
      } else {
        common_id
      }
    ) %>%
    ungroup() %>%
    mutate(
      # Convert percentages to decimals
      cleaned_value = ifelse(common_id %in% percentage_indicators, Value / 100, Value),
      # Classify indicator types
      indicator_type = case_when(
        common_id %in% percentage_indicators ~ "percent",
        common_id %in% rate_indicators ~ "rate",
        common_id %in% number_indicators ~ "number",
        common_id %in% survey_count_indicators ~ "survey_count",
        TRUE ~ "other"
      ),
      # Determine if this row is subnational based on its characteristics
      is_row_subnational = case_when(
        # If CharacteristicCategory exists and indicates geographic data
        !is.na(CharacteristicCategory) &
          tolower(CharacteristicCategory) %in% c("region", "province", "state", "administrative region") ~ TRUE,
        # Otherwise, check CharacteristicLabel for geographic patterns
        !is.na(CharacteristicLabel) & CharacteristicLabel != "Total" ~ {
          label_lower <- tolower(CharacteristicLabel)
          # Geographic patterns
          has_geo <- grepl("region|province|state|district|ashanti|central|northern|southern|eastern|western|volta|brong|upper", label_lower)
          # Non-geographic patterns that indicate national/demographic disaggregation
          has_non_geo <- grepl("^[0-9]|total|male|female|primary|secondary|urban|rural|poorest|richest|lowest|highest", label_lower)
          # Only subnational if has geographic terms AND no demographic terms
          has_geo & !has_non_geo
        },
        # Default to national
        TRUE ~ FALSE
      ),
      # Set admin_area_2 based on row-level determination
      admin_area_2 = if_else(
        is_row_subnational,
        str_trim(str_remove(CharacteristicLabel, "^\\.*\\s*")),  # Clean up subnational area names
        "NATIONAL"  # National data
      ),
      # Set source based on row-level determination
      # DHS Program survey type from the API (DHS, MIS = Malaria Indicator Survey,
      # AIS = AIDS Indicator Survey, ...). Only true DHS surveys are labelled "DHS".
      program_type = if ("SurveyType" %in% names(df)) coalesce(na_if(as.character(SurveyType), ""), "DHS") else "DHS",
      source_type = paste(program_type, if_else(is_row_subnational, "Sub-national", "National"))
    ) %>%
    transmute(
      admin_area_1 = CountryName,
      admin_area_2 = admin_area_2,
      year = as.integer(SurveyYear),
      indicator_id = as.character(IndicatorId),           # Ensure string type
      indicator_common_id = as.character(common_id),      # Ensure string type
      indicator_type = indicator_type,
      survey_value = cleaned_value,
      source = source_type,  # Use row-level determination
      source_detail = as.character(SurveyId),
      survey_type = "household",
      country_name = CountryName,
      iso2_code = countrycode(CountryName, "country.name", "iso2c", warn = FALSE),
      iso3_code = countrycode(CountryName, "country.name", "iso3c", warn = FALSE)
    )

  # Log summary of data types
  national_count <- sum(cleaned_data$admin_area_2 == "NATIONAL", na.rm = TRUE)
  subnational_count <- sum(cleaned_data$admin_area_2 != "NATIONAL", na.rm = TRUE)
  message("DHS cleaning completed: ", national_count, " national records, ", subnational_count, " subnational records")

  # Apply Senegal-specific year-based province name standardization
  # Handles administrative boundary changes over time (2005 reorganization)
  cleaned_data <- cleaned_data %>%
    mutate(
      admin_area_2 = str_squish(admin_area_2),
      admin_area_2 = case_when(
        # Senegal provinces with year-based naming (2005 boundary changes)
        admin_area_2 == "Kaolack (2005)" & as.numeric(year) <= 2005 ~ "DRS Kaolack",
        admin_area_2 == "Kolda (2005)" & as.numeric(year) <= 2005 ~ "DRS Kolda",
        admin_area_2 == "Tambacounda (2005)" & as.numeric(year) <= 2005 ~ "DRS Tambacounda",
        admin_area_2 == "Kaolack (2010)" & as.numeric(year) > 2005 ~ "DRS Kaolack",
        admin_area_2 == "Kolda (2010)" & as.numeric(year) > 2005 ~ "DRS Kolda",
        admin_area_2 == "Tambacounda (2010)" & as.numeric(year) > 2005 ~ "DRS Tambacounda",
        # Kenya legacy provinces (pre-2013 devolution): "Central", "Coast", "Eastern",
        # "North Eastern", "Nyanza", "Rift Valley", "Western" span multiple counties
        # and cannot be harmonised to the post-devolution 47-county DHIS2 backbone.
        # Drop by setting to NA — filtered out a few lines below.
        # ("Nairobi" is intentionally not in this list: it has stable boundaries and
        # is mapped to "Nairobi County" by get_province_name_mappings().)
        admin_area_1 == "Kenya" & admin_area_2 %in% c(
          "Central", "Coast", "Eastern", "North Eastern",
          "Nyanza", "Rift Valley", "Western"
        ) ~ NA_character_,
        # Malawi: not mapped to admin_area_2 — DHIS2 uses 5 zones (Central East, Central
        # West, North, South East, South West Zone), a structure that doesn't match
        # DHS regions or districts. Subnational rows fall through unmapped and get
        # dropped downstream by name-matching against the backbone. Only the country-
        # name remap ("Malawi" → "MOH MALAWI Govt") is configured.
        #
        # Uganda: DHIS2 backbone uses 15 sub-regions. DHS region reporting changes
        # by round, so guard with year (cf. Senegal above):
        #  - 1988/1995/2000 (year < 2006): only 4 broad regions (Central/Eastern/
        #    Northern/Western) — drop all subnational, keep national only.
        #  - 2006/2011/2016 (year >= 2006): keep rows whose name matches one of the
        #    15 sub-regions; map "Bugisu/Elgon" -> "Bugisu"; drop coarse/overlapping
        #    regions (East Central, South West, Greater Kampala, Islands, etc.).
        admin_area_1 == "Uganda" & admin_area_2 == "Bugisu/Elgon" &
          as.numeric(year) >= 2006 ~ "Bugisu",
        admin_area_1 == "Uganda" & admin_area_2 != "NATIONAL" &
          as.numeric(year) < 2006 ~ NA_character_,
        admin_area_1 == "Uganda" & admin_area_2 != "NATIONAL" &
          !(admin_area_2 %in% c(
            "Acholi", "Ankole", "Bugisu", "Bukedi", "Bunyoro", "Busoga",
            "Kampala", "Karamoja", "Kigezi", "Lango", "North Buganda",
            "South Buganda", "Teso", "Tooro", "West Nile"
          )) ~ NA_character_,
        TRUE ~ admin_area_2
      )
    ) %>%
    # Drop rows marked for removal by the case_when above (e.g. Kenya legacy provinces)
    filter(!is.na(admin_area_2)) %>%
    # Dedupe on the natural key. DHS returns the same area twice when it appears
    # at multiple LevelRanks (e.g. Kenya 2014 Nairobi is both LevelRank=1 province
    # and LevelRank=2 county with identical values). Identical rows after mapping
    # collapse here.
    distinct(admin_area_1, admin_area_2, year, indicator_id, source_detail,
             .keep_all = TRUE) %>%
    # Penta: newer surveys report both pentavalent (PT) and DPT (DP) codes, with identical
    # values. Keep the pentavalent row when both exist; older surveys only have DPT.
    group_by(admin_area_1, admin_area_2, year, indicator_common_id, source_detail) %>%
    filter(!(grepl("^CH_VACC_C_DP[123]$", toupper(indicator_id)) &
             any(grepl("^CH_VACC_C_PT[123]$", toupper(indicator_id))))) %>%
    ungroup()

  # Apply FASTR name standardization
  cleaned_data <- apply_fastr_name_standardization(cleaned_data, apply_standardization = apply_fastr_standardization)

  return(cleaned_data)
}

# ========================================
# UNICEF DATA CLEANING
# ========================================

clean_unicef_data <- function(df, selected_countries = NULL, apply_fastr_standardization = TRUE) {
  if(nrow(df) == 0) return(data.frame())

  # Debug: Check what columns we actually have
  message("UNICEF columns available: ", paste(names(df), collapse = ", "))

  # Debug: Check what countries are actually in the data
  if("REF_AREA" %in% names(df)) {
    available_countries <- unique(df$REF_AREA)
    message("Countries available in MICS data: ", paste(sort(available_countries), collapse = ", "))
  }

  # Define percentage indicators (coverage indicators that should be converted to decimals)
  percentage_indicators <- c("anc1", "anc4", "delivery", "pnc1", "bcg", "penta1", "penta3",
                             "measles1", "measles2", "hepb", "hib3", "ors", "ors_zinc",
                             "contraceptive_modern", "contraceptive_any", "unmet_need",
                             "fp_demand_satisfied")

  # Define rate indicators (mortality rates that stay as-is)
  rate_indicators <- c("imr", "nmr", "u5mr", "mmr")

  # Define population estimate indicators
  population_indicators <- c("popgrowth", "poptot", "popu5", "womenrepage", "totu1pop", "totu5pop", "livebirth")

  # Country filtering is now done at fetch time, so just process the data
  cleaned_data <- df %>%
    filter(SEX %in% c("_T", NA)) %>%  # Keep totals only
    filter(!is.na(OBS_VALUE)) %>%
    mutate(
      year = as.integer(TIME_PERIOD),
      admin_area_1_iso = REF_AREA,
      indicator_id = INDICATOR,
      indicator_label = if("INDICATOR_LABEL" %in% names(df)) INDICATOR_LABEL else INDICATOR,
      # UNICEF observation status (OBS_STATUS): E = estimated, MD = modelled, PRED = predicted
      # (modelled values, e.g. WUENIC); RP = reported, RA = reanalysed (surveys, censuses, admin data)
      obs_status = if("OBS_STATUS" %in% names(df)) as.character(OBS_STATUS) else NA_character_
    ) %>%
    # Calculate value - check if UNIT_MULTIPLIER exists first
    mutate(
      value = if("UNIT_MULTIPLIER" %in% names(df)) {
        case_when(
          !is.na(UNIT_MULTIPLIER) & UNIT_MULTIPLIER == "3" ~ as.numeric(OBS_VALUE) * 1000,
          TRUE ~ as.numeric(OBS_VALUE)
        )
      } else {
        as.numeric(OBS_VALUE)
      }
    ) %>%
    filter(!is.na(value)) %>%
    # Use rowwise for auto-generation fallback
    rowwise() %>%
    mutate(
      indicator_common_id = case_when(
        # Mortality
        indicator_id == "CME_MRM0" ~ "nmr",          # Neonatal mortality rate
        indicator_id == "CME_MRY0" ~ "imr",          # Infant mortality rate
        indicator_id == "CME_MRY0T4" ~ "u5mr",       # Under-five mortality rate (0-4 years)

        # Population estimates
        indicator_id == "DM_POP_GRT" ~ "popgrowth",  # Population growth rate
        indicator_id == "DM_POP_TOT" ~ "poptot",     # Total population
        indicator_id == "DM_POP_U5" ~ "popu5",       # Under-5 population

        # Immunization
        indicator_id == "IM_BCG" ~ "bcg",            # BCG vaccine
        indicator_id == "IM_HEPBB" ~ "hepb",         # Hepatitis B
        indicator_id == "IM_HPV" ~ "hpv",            # HPV vaccine
        indicator_id == "IM_HIB3" ~ "hib3",          # Hib3
        indicator_id == "IM_DTP1" ~ "penta1",        # DTP1 (Penta1)
        indicator_id == "IM_DTP3" ~ "penta3",        # DTP3 (Penta3)
        indicator_id == "IM_MCV1" ~ "measles1",      # Measles/MCV1
        indicator_id == "IM_MCV2" ~ "measles2",      # Measles/MCV2

        # Maternal and newborn care
        indicator_id == "MNCH_ANC1" ~ "anc1",        # ANC1
        indicator_id == "MNCH_ANC4" ~ "anc4",        # ANC4+
        indicator_id == "MNCH_INSTDEL" ~ "delivery", # Institutional delivery
        indicator_id == "MNCH_PNCMOM" ~ "pnc1",      # PNC (mother)
        indicator_id == "MNCH_IPTP" ~ "iptp3",       # IPTp3+ doses
        indicator_id == "MNCH_MMR" ~ "mmr",          # Maternal mortality ratio

        # Diarrhoea treatment
        indicator_id == "MNCH_ORS" ~ "ors",          # ORS only
        indicator_id == "MNCH_ORSZINC" ~ "ors_zinc",  # ORS and Zinc

        # Family planning and nutrition
        # "fp" is a RETIRED name — it used to hold FP_SRCM_W_TOT, a distribution total
        # that is always 100%. Demand-satisfied is its own concept; name it as such.
        indicator_id == "MNCH_DEMAND_FP" ~ "fp_demand_satisfied",

        # Fallback: use auto-generation
        TRUE ~ get_or_generate_common_id(indicator_id, indicator_label, "UNICEF")
      )
    ) %>%
    ungroup() %>%
    mutate(
      # Convert country codes to names, with special handling for Côte d'Ivoire
      admin_area_1 = case_when(
        admin_area_1_iso == "CIV" ~ "Côte d'Ivoire",
        admin_area_1_iso == "COT" ~ "Côte d'Ivoire",  # Alternative code
        admin_area_1_iso == "384" ~ "Côte d'Ivoire",  # Numeric code
        admin_area_1_iso == "COD" ~ "République Démocratique du Congo",
        TRUE ~ countrycode(admin_area_1_iso, "iso3c", "country.name", warn = FALSE)
      ),
      # Convert percentages to decimals
      survey_value = case_when(
        indicator_common_id %in% percentage_indicators ~ value / 100,
        TRUE ~ value
      ),
      # Classify indicator types
      indicator_type = case_when(
        indicator_common_id %in% percentage_indicators ~ "percent",
        indicator_common_id %in% rate_indicators ~ "rate",
        indicator_common_id %in% population_indicators ~ "population_estimate",
        TRUE ~ "other"
      )
    ) %>%
    # Remove rows where country name conversion failed (resulted in NA)
    filter(!is.na(admin_area_1)) %>%
    transmute(
      admin_area_1 = admin_area_1,
      admin_area_2 = "NATIONAL",
      year = year,
      indicator_id = as.character(indicator_id),          # Ensure string type
      indicator_common_id = as.character(indicator_common_id), # Ensure string type
      indicator_type = indicator_type,
      survey_value = survey_value,
      # Intelligently categorize based on DATA_SOURCE field from UNICEF API
      source = case_when(
        grepl("MICS|Multiple Indicator|grappes à indicateurs", DATA_SOURCE, ignore.case = TRUE) ~ "MICS",
        grepl("DHS|Demographic.*Health|Démographique et de Santé", DATA_SOURCE, ignore.case = TRUE) ~ "DHS",
        grepl("WHO/UNICEF.*immunization|WUENIC", DATA_SOURCE, ignore.case = TRUE) ~ "WUENIC",
        grepl("UN_IGME|IGME", DATA_SOURCE, ignore.case = TRUE) ~ "UN IGME",
        grepl("World Population Prospects", DATA_SOURCE, ignore.case = TRUE) ~ "UNWPP",
        TRUE ~ "UNICEF Other"
      ),
      source_detail = as.character(DATA_SOURCE),
      # Classify survey type. A modelled status from UNICEF (E = estimated, MD = modelled,
      # PRED = predicted, and their combined codes) always means "modeled", even when the
      # DATA_SOURCE text names a survey (e.g. a UNICEF estimate derived from MICS). Otherwise the
      # DATA_SOURCE text decides, as before. "Reported" (RP/RA) is NOT used to mean household:
      # it also covers censuses, ministry records and WHO reported figures.
      survey_type = case_when(
        obs_status %in% c("E", "MD", "PRED", "EP", "BE", "DE", "BEP") ~ "modeled",
        grepl("MICS|Multiple Indicator|grappes à indicateurs", DATA_SOURCE, ignore.case = TRUE) ~ "household",
        grepl("DHS|Demographic.*Health|Démographique et de Santé", DATA_SOURCE, ignore.case = TRUE) ~ "household",
        grepl("WHO/UNICEF|WUENIC|UN_IGME|IGME|World Population Prospects", DATA_SOURCE, ignore.case = TRUE) ~ "modeled",
        TRUE ~ "other"
      ),
      country_name = admin_area_1,
      iso2_code = admin_area_1_iso,  # MICS REF_AREA provides ISO2 or ISO3 codes
      iso3_code = ifelse(
        nchar(admin_area_1_iso) == 3,
        admin_area_1_iso,  # Already ISO3 (e.g., "CAF")
        countrycode(admin_area_1_iso, "iso2c", "iso3c", warn = FALSE)
      )
    )

  # Apply FASTR name standardization
  cleaned_data <- apply_fastr_name_standardization(cleaned_data, apply_standardization = apply_fastr_standardization)

  # Apply Ethiopian calendar conversion (MICS/UNICEF data is in Gregorian)
  cleaned_data <- apply_ethiopian_calendar_conversion(cleaned_data)

  message("UNICEF data cleaning completed. Final records: ", nrow(cleaned_data))
  return(cleaned_data)
}

# ========================================
# MICS WUENIC DATA CLEANING
# ========================================

# ---------------------------------------------------------------------------
# REMOVED 2026 Jul 14: the xlsx-based WUENIC/MICS path.
#
#   fetch_mics_wuenic_countries()  (was here)
#   fetch_wuenic_mics_data()       (was here)
#   clean_mics_wuenic_data()       (was in cleaning_functions.R)
#
# They read assets/survey-data_wuenic2024rev.xlsx, a spreadsheet that is long gone.
# Nothing called them and the UI never exposed them. WUENIC/MICS comes from the
# UNICEF SDMX API: fetch_unicef_data() -> clean_unicef_data().
#
# clean_mics_wuenic_data() was also one of THREE call sites for
# apply_ethiopian_calendar_conversion(), which had no idempotency guard — removing it
# shrinks the surface for double-converting Ethiopian years.
# ---------------------------------------------------------------------------


# ========================================
# UNWPP DATA CLEANING
# ========================================

clean_unwpp_data <- function(df, apply_fastr_standardization = TRUE) {
  if (nrow(df) == 0) return(data.frame())

  # Debug: Check what columns and indicator values we actually have
  message("UNWPP columns available: ", paste(names(df), collapse = ", "))
  if("indicator_id" %in% names(df)) {
    message("Unique indicator_id values: ", paste(unique(df$indicator_id), collapse = ", "))
  }
  if("indicatorDisplayName" %in% names(df)) {
    message("Unique indicatorDisplayName values: ", paste(unique(df$indicatorDisplayName), collapse = ", "))
  }

  # Base filtering like your legacy code
  base <- df %>%
    filter(
      variant == "Median",
      !is.na(value)
    )

  message("Base records after median variant filter: ", nrow(base))

  # Crude birth rate - use indicator_id instead of indicatorDisplayName
  # Indicator 55 = Crude birth rate
  crudebr <- base %>%
    filter(indicator_id == "55") %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "crudebr",
      indicator_type = "rate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Crude birth rate",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )
  
  message("Crude birth rate records: ", nrow(crudebr))

  # Total population (all ages) - requires "Both sexes"
  # Indicator 49 = Total population by sex
  poptot <- base %>%
    filter(
      indicator_id == "49",
      sex == "Both sexes"
    ) %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "poptot",
      indicator_type = "population_estimate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Total population",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )
  
  message("Total population records: ", nrow(poptot))

  # Female population 15–49 - requires Female sex and 15-49 age
  # Indicator 41 = Female population of reproductive age (15-49 years)
  womenrepage <- base %>%
    filter(
      indicator_id == "41",
      sex %in% c("Female", NA),
      ageLabel == "15-49"
    ) %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "womenrepage",
      indicator_type = "population_estimate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Female reproductive age population",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )
  
  message("Women reproductive age records: ", nrow(womenrepage))

  # Infant mortality rate - requires "Both sexes"
  # Indicator 22 = Infant mortality rate (IMR)
  imr <- base %>%
    filter(
      indicator_id == "22",
      sex == "Both sexes"
    ) %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "imr",
      indicator_type = "rate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Infant mortality rate",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )
  
  message("Infant mortality rate records: ", nrow(imr))

  # Under-five mortality rate - requires "Both sexes"
  # Indicator 24 = Under-five mortality rate (U5MR)
  u5mr <- base %>%
    filter(
      indicator_id == "24",
      sex == "Both sexes"
    ) %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "u5mr",
      indicator_type = "rate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Under-five mortality rate",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )
  
  message("Under-five mortality rate records: ", nrow(u5mr))

  # mCPR (modern contraceptive prevalence) - requires specific category
  # Indicator 2 = CP Modern (modern contraceptive prevalence rate)
  mcpr <- base %>%
    filter(
      indicator_id == "2",
      category == "All women"
    ) %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "mcpr",
      indicator_type = "percent",
      survey_value = as.numeric(value) / 100,  # Convert to decimal
      source = "UNWPP",
      source_detail = "UNWPP - Modern contraceptive prevalence",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )
  
  message("Modern contraceptive prevalence records: ", nrow(mcpr))

  # Total number of live births.
  # CORRECTED 2026 Jul 14: this used `indicator_id == "48"`, which is
  # "Total demand for family planning (Number)" — not births. The old comment admitted
  # the id was a guess ("may not have a standard ID"). The grepl never fired either:
  # no UNWPP indicator has "live birth" in its name. Verified against the live API,
  # the correct id is 57 = "Total births by sex". No rows were ever written under the
  # wrong id (livebirth has 0 rows in both databases), so nothing needs repairing.
  # `sex == "Both sexes"` is REQUIRED: id 57 is "Total births BY SEX" and returns three
  # rows per country-year (Male, Female, Both sexes). Without this filter it would emit
  # all three — e.g. Kenya 2020 as 733,210 / 717,512 / 1,450,722 — tripling the rows and
  # leaving the value to chance. Every other indicator block here filters sex the same way.
  livebirth <- base %>%
    filter(
      indicator_id == "57",
      sex == "Both sexes"
    ) %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "livebirth",
      indicator_type = "population_estimate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Live births",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )
  
  message("Live birth records: ", nrow(livebirth))
  
  # U1: age = 0 (calculated from age-disaggregated data)
  # Indicator 47 should provide annual population by age
  # If not available, this will return empty dataframe
  totu1pop_data <- base %>%
    filter(
      indicator_id == "47" | grepl("Annual population.*age", indicatorDisplayName, ignore.case = TRUE),
      ageLabel == "0",
      sex == "Both sexes"
    )

  if(nrow(totu1pop_data) > 0) {
    totu1pop <- totu1pop_data %>%
      group_by(country, country_name, timeLabel) %>%
      summarise(value = sum(value), .groups = "drop") %>%
      mutate(
        admin_area_1 = case_when(
          country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
          country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
          TRUE ~ country_name
        ),
        admin_area_2 = "NATIONAL",
        year = as.integer(timeLabel),
        indicator_id = "Annual population age 0",
        indicator_common_id = "totu1pop",
        indicator_type = "population_estimate",
        survey_value = as.numeric(value),
        source = "UNWPP",
        source_detail = "UNWPP - Under-1 population",
        survey_type = "modeled",
        iso2_code = country,  # country is ISO2 from fetch function
        iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
      )
  } else {
    totu1pop <- data.frame()
  }
  
  message("Under-1 population records: ", nrow(totu1pop))
  
  # U5: ages 0–4 (calculated from age-disaggregated data)
  # Indicator 46 provides under-5 population directly, or calculate from age data
  # First try indicator 46 (direct U5 population)
  # Indicator 46 has every 5-year age group for both sexes, males and females:
  # keep only the 0-4 group, both sexes (summing all rows gave about twice the
  # total population). Keep the median variant when the API returns several.
  totu5pop_direct <- base %>%
    filter(indicator_id == "46", ageLabel == "0-4", sex == "Both sexes")
  if ("variant" %in% names(totu5pop_direct) && any(totu5pop_direct$variant == "Median")) {
    totu5pop_direct <- totu5pop_direct %>% filter(variant == "Median")
  }

  if(nrow(totu5pop_direct) > 0) {
    totu5pop_data <- totu5pop_direct
  } else {
    # Fall back to calculating from age-disaggregated data
    totu5pop_data <- base %>%
      filter(
        indicator_id == "47" | grepl("Annual population.*age", indicatorDisplayName, ignore.case = TRUE),
        ageLabel %in% as.character(0:4),
        sex == "Both sexes"
      )
  }

  if(nrow(totu5pop_data) > 0) {
    totu5pop <- totu5pop_data %>%
      group_by(country, country_name, timeLabel) %>%
      summarise(value = sum(value), .groups = "drop") %>%
      mutate(
        admin_area_1 = case_when(
          country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
          country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
          TRUE ~ country_name
        ),
        admin_area_2 = "NATIONAL",
        year = as.integer(timeLabel),
        indicator_id = "Annual population age 0-4",
        indicator_common_id = "totu5pop",
        indicator_type = "population_estimate",
        survey_value = as.numeric(value),
        source = "UNWPP",
        source_detail = "UNWPP - Under-5 population",
        survey_type = "modeled",
        iso2_code = country,  # country is ISO2 from fetch function
        iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
      )
  } else {
    totu5pop <- data.frame()
  }
  
  message("Under-5 population records: ", nrow(totu5pop))

  # Life Expectancy at Birth - Both sexes
  # Indicator 61 = Life expectancy at birth
  lifeexp <- base %>%
    filter(
      indicator_id == "61",
      sex == "Both sexes"
    ) %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "lifeexp",
      indicator_type = "rate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Life expectancy at birth",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )

  message("Life expectancy records: ", nrow(lifeexp))

  # Total Fertility Rate - Female only
  # Indicator 19 = Total fertility (children per woman)
  tfr <- base %>%
    filter(indicator_id == "19") %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "total_fertility_rate",
      indicator_type = "rate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Total fertility rate",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )

  message("Total fertility rate records: ", nrow(tfr))

  # Median Age of Population - Both sexes
  # Indicator 67 = Median age of the population
  medianage <- base %>%
    filter(
      indicator_id == "67",
      sex == "Both sexes"
    ) %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "medianage",
      indicator_type = "other",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Median age of population",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )

  message("Median age records: ", nrow(medianage))

  # Adult Mortality (15-50) - Both sexes
  # Indicator 62 = Probability of dying between age 15 and age 50
  adultmort <- base %>%
    filter(
      indicator_id == "62",
      sex == "Both sexes"
    ) %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "adultmort",
      indicator_type = "rate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Adult mortality rate (15-50)",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )

  message("Adult mortality records: ", nrow(adultmort))

  # Child Dependency Ratio - Both sexes
  # Indicator 83 = Child dependency ratio
  childdep <- base %>%
    filter(
      indicator_id == "83",
      sex == "Both sexes"
    ) %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "childdep",
      indicator_type = "rate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Child dependency ratio",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )

  message("Child dependency records: ", nrow(childdep))

  # Old-Age Dependency Ratio - Both sexes
  # Indicator 84 = Old-age dependency ratio
  olddep <- base %>%
    filter(
      indicator_id == "84",
      sex == "Both sexes"
    ) %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "olddep",
      indicator_type = "rate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Old-age dependency ratio",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )

  message("Old-age dependency records: ", nrow(olddep))

  # Total Dependency Ratio - Both sexes
  # Indicator 86 = Total dependency ratio
  totdep <- base %>%
    filter(
      indicator_id == "86",
      sex == "Both sexes"
    ) %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "totdep",
      indicator_type = "rate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Total dependency ratio",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )

  message("Total dependency records: ", nrow(totdep))

  # Sex Ratio of Total Population
  # Indicator 72 = Sex ratio of the total population
  sexratio <- base %>%
    filter(indicator_id == "72") %>%
    mutate(
      admin_area_1 = case_when(
        country_name == "Côte d'Ivoire" ~ "Côte d'Ivoire",
        country_name == "République Démocratique du Congo" ~ "République Démocratique du Congo",
        TRUE ~ country_name
      ),
      admin_area_2 = "NATIONAL",
      year = as.integer(timeLabel),
      indicator_id = indicatorDisplayName,
      indicator_common_id = "sexratio",
      indicator_type = "rate",
      survey_value = as.numeric(value),
      source = "UNWPP",
      source_detail = "UNWPP - Sex ratio of total population",
      survey_type = "modeled",
      iso2_code = country,
      iso3_code = countrycode(country, "iso2c", "iso3c", warn = FALSE)
    )

  message("Sex ratio records: ", nrow(sexratio))

  # Combine all indicators and select standard columns
  all_indicators <- list(crudebr, poptot, womenrepage, imr, u5mr, mcpr, livebirth, totu1pop, totu5pop,
                        lifeexp, tfr, medianage, adultmort, childdep, olddep, totdep, sexratio)
  non_empty <- all_indicators[sapply(all_indicators, nrow) > 0]
  
  if(length(non_empty) > 0) {
    final_cleaned <- bind_rows(non_empty) %>%
      select(
        admin_area_1, admin_area_2, year,
        indicator_id, indicator_common_id, indicator_type,
        survey_value, source, source_detail, survey_type,
        country_name, iso2_code, iso3_code
      )
  } else {
    final_cleaned <- data.frame()
  }
  
  # Apply FASTR name standardization
  final_cleaned <- apply_fastr_name_standardization(final_cleaned, apply_standardization = apply_fastr_standardization)

  # Apply Ethiopian calendar conversion (UNWPP data is in Gregorian)
  final_cleaned <- apply_ethiopian_calendar_conversion(final_cleaned)

  message("UNWPP cleaning completed. Final records: ", nrow(final_cleaned))
  message("Available indicators: ", paste(unique(final_cleaned$indicator_common_id), collapse = ", "))

  return(final_cleaned)
}

# ========================================
# MAIN CLEANING DISPATCHER - SIMPLIFIED
# ========================================

clean_survey_data <- function(raw_data, data_source, selected_countries = NULL, apply_fastr_standardization = TRUE) {
  if(data_source == "dhs") {
    return(clean_dhs_data(raw_data, apply_fastr_standardization = apply_fastr_standardization))
  } else if(data_source == "unicef") {
    return(clean_unicef_data(raw_data, selected_countries, apply_fastr_standardization = apply_fastr_standardization))
  } else if(data_source == "unwpp") {
    return(clean_unwpp_data(raw_data, apply_fastr_standardization = apply_fastr_standardization))
  } else {
    message("Unknown data source: ", data_source)
    return(data.frame())
  }
}

# ========================================
# FASTR NAME STANDARDIZATION FUNCTIONS
# ========================================

#' Load DHIS2 country reference data (if available)
#' @param file_path Path to DHIS2 countries CSV
#' @return Data frame of DHIS2 country names, or NULL if file doesn't exist
load_dhis2_country_reference <- function(file_path = "assets/dhis2_countries.csv") {
  if (file.exists(file_path)) {
    tryCatch({
      ref <- read.csv(file_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
      message("Loaded DHIS2 country reference: ", nrow(ref), " countries")
      return(ref)
    }, error = function(e) {
      warning("Could not load DHIS2 country reference: ", e$message)
      return(NULL)
    })
  }
  return(NULL)
}

#' Load DHIS2 province reference data (if available)
#' @param file_path Path to DHIS2 provinces CSV
#' @return Data frame of DHIS2 province names, or NULL if file doesn't exist
load_dhis2_province_reference <- function(file_path = "assets/dhis2_provinces.csv") {
  if (file.exists(file_path)) {
    tryCatch({
      ref <- read.csv(file_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
      message("Loaded DHIS2 province reference: ", nrow(ref), " provinces")
      return(ref)
    }, error = function(e) {
      warning("Could not load DHIS2 province reference: ", e$message)
      return(NULL)
    })
  }
  return(NULL)
}

#' Get country name mappings (hardcoded fallback)
#' @param use_dhis2 Try to use DHIS2 reference data first
#' @return Named vector of country name mappings
get_country_name_mappings <- function(use_dhis2 = TRUE) {

  # Try to load DHIS2 reference first
  if (use_dhis2) {
    dhis2_ref <- load_dhis2_country_reference()
    if (!is.null(dhis2_ref) && nrow(dhis2_ref) > 0) {
      # Convert DHIS2 reference to named vector
      # Assuming you want to map TO dhis2_name as the standard
      message("Using DHIS2 country names as standard")
      # For now, just return the hardcoded mappings
      # You can customize this to use DHIS2 data
    }
  }

  # Fallback to hardcoded mappings
  c(
    "Guinea" = "Guinée",
    "Nigeria" = "ng Federal Government",
    "Somalia" = "Federal Govt of Somalia",
    "Ethiopia" = "Federal Ministry Of Health",
    "Cote d'Ivoire" = "Côte d'Ivoire",
    "SierraLeone" = "Sierra Leone",
    "Cameroon" = "Ministere de la Sante Publique",
    "DRC" = "République Démocratique du Congo",
    "Senegal" = "Sénégal",
    "Central African Republic" = "République centrafricaine",
    "Mauritania" = "Mauritanie",
    "Chad" = "TCHAD",
    "Madagascar" = "MADAGASCAR",
    "Malawi" = "MOH MALAWI Govt",
    "Mozambique" = "MOÇAMBIQUE",
    "Uganda" = "MOH - Uganda",
    "Zimbabwe" = "Zimbabwe Ministry of Health"
  )
}

get_province_name_mappings <- function() {
  list(
    # Zimbabwe provinces (after country name is fixed to "Zimbabwe Ministry of Health")
    # DHS region labels -> DHIS2 backbone admin_area_2. The DHIS2/HMIS names carry a
    # 2-letter org-unit prefix (e.g. "bu Bulawayo Metropolitan Province"), so survey
    # names must include it to join against the HMIS coverage data (same convention
    # as Nigeria's "ab Abia State"). Region names are stable across all DHS surveys
    # (1994-2015) — no boundary changes, no year-suffixing. Two metro provinces are
    # renamed: DHS "Bulawayo" -> "bu Bulawayo Metropolitan Province"; DHS "Harare
    # Chitungwiza" -> "ha Harare Metropolitan Province" (the province officially
    # covers Harare + Chitungwiza + Epworth).
    "Zimbabwe Ministry of Health" = c(
      "Bulawayo"            = "bu Bulawayo Metropolitan Province",
      "Harare Chitungwiza"  = "ha Harare Metropolitan Province",
      "Manicaland"          = "ma Manicaland Province",
      "Mashonaland Central" = "mc Mashonaland Central Province",
      "Mashonaland East"    = "me Mashonaland East Province",
      "Mashonaland West"    = "mw Mashonaland West Province",
      "Masvingo"            = "mv Masvingo Province",
      "Matabeleland North"  = "mn Matabeleland North Province",
      "Matabeleland South"  = "ms Matabeleland South Province",
      "Midlands"            = "mi Midlands Province"
    ),

    # Mozambique provinces (after country name is fixed to "MOÇAMBIQUE")
    # DHS region labels -> DHIS2 backbone admin_area_2 (uppercase, accent-stripped)
    "MOÇAMBIQUE" = c(
      "Cabo Delgado"     = "CABO DELGADO",
      "Gaza"             = "GAZA",
      "Inhambane"        = "INHAMBANE",
      "Manica"           = "MANICA",
      "Maputo Cidade"    = "MAPUTO CIDADE",
      "Maputo Provincia" = "MAPUTO PROVINCIA",
      "Nampula"          = "NAMPULA",
      "Niassa"           = "NIASSA",
      "Sofala"           = "SOFALA",
      "Tete"             = "TETE",
      "Zambézia"         = "ZAMBEZIA"
    ),

    # Senegal provinces (after country name is fixed to "Sénégal")
    "Sénégal" = c(
      "Dakar" = "DRS Dakar",
      "Kaolack" = "DRS Kaolack",
      "Matam" = "DRS Matam",
      "Fatick" = "DRS Fatick",
      "Ziguinchor" = "DRS Ziguinchor",
      "Saint Louis" = "DRS Saint-Louis",
      "Sédhiou" = "DRS Sedhiou",
      "Diourbel" = "DRS Diourbel",
      "Tambacounda" = "DRS Tambacounda",
      "Kolda" = "DRS Kolda",
      "Louga" = "DRS Louga",
      "Thiès" = "DRS Thies",
      "Kédougou" = "DRS Kedougou",
      "Kaffrine" = "DRS Kaffrine"
    ),

    # Nigeria provinces (after country name is fixed to "ng Federal Government")
    "ng Federal Government" = c(
      "Abia"        = "ab Abia State",
      "Adamawa"     = "ad Adamawa State",
      "Akwa Ibom"   = "ak Akwa-Ibom State",
      "Anambra"     = "an Anambra state",
      "Bauchi"      = "ba Bauchi State",
      "Benue"       = "be Benue State",
      "Borno"       = "bo Borno State",
      "Bayelsa"     = "by Bayelsa State",
      "Cross River" = "cr Cross River State",
      "Delta"       = "de Delta State",
      "Ebonyi"      = "eb Ebonyi State",
      "Edo"         = "ed Edo State",
      "Ekiti"       = "ek Ekiti State",
      "Enugu"       = "en Enugu State",
      "FCT Abuja"   = "fc Federal Capital Territory",
      "Gombe"       = "go Gombe State",
      "Imo"         = "im Imo State",
      "Jigawa"      = "ji Jigawa State",
      "Kaduna"      = "kd Kaduna State",
      "Kebbi"       = "ke Kebbi State",
      "Kano"        = "kn Kano State",
      "Kogi"        = "ko Kogi State",
      "Katsina"     = "kt Katsina State",
      "Kwara"       = "kw Kwara State",
      "Lagos"       = "la Lagos State",
      "Nasarawa"    = "na Nasarawa State",
      "Niger"       = "ni Niger State",
      "Ogun"        = "og Ogun State",
      "Ondo"        = "on Ondo State",
      "Osun"        = "os Osun State",
      "Oyo"         = "oy Oyo State",
      "Plateau"     = "pl Plateau State",
      "Rivers"      = "ri Rivers State",
      "Sokoto"      = "so Sokoto State",
      "Taraba"      = "ta Taraba State",
      "Yobe"        = "yo Yobe State",
      "Zamfara"     = "za Zamfara State",
      "North Central" = "North Central Zone",
      "North East" =  "North East Zone",
      "North West" = "North West Zone",
      "South East" = "South East Zone",
      "South South" = "South South Zone",
      "South West" = "South West Zone"
    ),

    # Guinea provinces (after country name is fixed to "Guinée")
    "Guinée" = c(
      "Conakry"     = "DSV Conakry",
      "Faranah"     = "IRS Faranah",
      "Kankan"      = "IRS Kankan",
      "Kindia"      = "IRS Kindia",
      "Mamou"       = "IRS Mamou",
      "Boké"        = "IRS Boké",
      "Labé"        = "IRS Labé",
      "N'Zérékoré"  = "IRS N'zérékoré"
    ),

    # Liberia provinces
    "Liberia" = c(
      "River Cess" = "Rivercess",
      "Montserrado incl. Monrovia" = "Montserrado"
    ),

    # Kenya counties (after country name stays as "Kenya")
    # DHS 2014/2022 returns 46 counties with ".." prefix (stripped by clean_dhs_data
    # line 237) plus Nairobi without prefix, and 7 legacy provinces (Central, Coast,
    # Eastern, North Eastern, Nyanza, Rift Valley, Western) which span multiple
    # counties and are dropped further below. Nairobi has stable boundaries pre-
    # and post-devolution so the same mapping works for all survey years.
    "Kenya" = c(
      "Baringo"         = "Baringo County",
      "Bomet"           = "Bomet County",
      "Bungoma"         = "Bungoma County",
      "Busia"           = "Busia County",
      "Elgeyo Marakwet" = "Elgeyo Marakwet County",
      "Embu"            = "Embu County",
      "Garissa"         = "Garissa County",
      "Homa Bay"        = "Homa Bay County",
      "Isiolo"          = "Isiolo County",
      "Kajiado"         = "Kajiado County",
      "Kakamega"        = "Kakamega County",
      "Kericho"         = "Kericho County",
      "Kiambu"          = "Kiambu County",
      "Kilifi"          = "Kilifi County",
      "Kirinyaga"       = "Kirinyaga County",
      "Kisii"           = "Kisii County",
      "Kisumu"          = "Kisumu County",
      "Kitui"           = "Kitui County",
      "Kwale"           = "Kwale County",
      "Laikipia"        = "Laikipia County",
      "Lamu"            = "Lamu County",
      "Machakos"        = "Machakos County",
      "Makueni"         = "Makueni County",
      "Mandera"         = "Mandera County",
      "Marsabit"        = "Marsabit County",
      "Meru"            = "Meru County",
      "Migori"          = "Migori County",
      "Mombasa"         = "Mombasa County",
      "Murang'a"        = "Muranga County",
      "Nairobi"         = "Nairobi County",
      "Nakuru"          = "Nakuru County",
      "Nandi"           = "Nandi County",
      "Narok"           = "Narok County",
      "Nyamira"         = "Nyamira County",
      "Nyandarua"       = "Nyandarua County",
      "Nyeri"           = "Nyeri County",
      "Samburu"         = "Samburu County",
      "Siaya"           = "Siaya County",
      "Taita Taveta"    = "Taita Taveta County",
      "Tana River"      = "Tana River County",
      "Tharaka-Nithi"   = "Tharaka Nithi County",
      "Trans-Nzoia"     = "Trans Nzoia County",
      "Turkana"         = "Turkana County",
      "Uasin Gishu"     = "Uasin Gishu County",
      "Vihiga"          = "Vihiga County",
      "Wajir"           = "Wajir County",
      "West Pokot"      = "West Pokot County"
    ),

    # Afghanistan provinces
    "Afghanistan" = c(
      "Sar-E-Pul" = "Sar-e-Pul",
      "Herat" = "Hirat",
      "Daykundi" = "Dykundi",
      "Kunarha" = "Kunar"
    ),

    # Cameroon regions (after country name is fixed to "Ministere de la Sante Publique")
    "Ministere de la Sante Publique" = c(
      "Extrême-Nord" = "Region Extreme-Nord",
      "Centre" = "Region Centre",
      "Ouest" = "Region Ouest",
      "Littoral" = "Region Littoral",
      "Est" = "Region Est",
      "Adamaoua" = "Region Adamaoua",
      "Nord Ouest" = "Region Nord-Ouest",
      "Sud Ouest" = "Region Sud-Ouest",
      "Nord" = "Region Nord",
      "Sud" = "Region Sud"
    ),

    # Haiti regions. DHS splits the Ouest département into "Metropolitan area"
    # and "Rest of West"; neither is Ouest on its own. combine_haiti_ouest()
    # (called at the start of clean_dhs_data) pools the two into "Ouest".
    "Haiti" = c(
      "North" = "Nord",
      "South" = "Sud",
      "South-East" = "Sud-Est",
      "Region Centre" = "Centre",
      "North-East" = "Nord-Est",
      "North-West" = "Nord-Ouest"
    ),

    # DRC provinces (after country name is fixed to "République Démocratique du Congo")
    "République Démocratique du Congo" = c(
      "Kinshasa" = "kn Kinshasa Province",
      "Bas-Congo" = "kc Kongo Central Province",
      "Equateur (>= 2015)" = "eq Equateur Province",
      "Nord-Kivu" = "nk Nord Kivu Province",
      "Maniema" = "mn Maniema Province",
      "Sud-Kivu" = "sk Sud Kivu Province",
      "Kasai-Oriental (>= 2015)" = "ke Kasai Oriental Province",
      "Kwango" = "kg Kwango Province",
      "Kwilu" = "kl Kwilu Province",
      "Mai-Ndombe" = "md Maindombe Province",
      "Mongala" = "mg Mongala Province",
      "Nord-Ubangi" = "nu Nord Ubangi Province",
      "Sud-Ubangi" = "su Sud Ubangi Province",
      "Tshuapa" = "tu Tshuapa Province",
      "Bas-Uele" = "bu Bas Uele Province",
      "Haut-Uele" = "hu Haut Uele Province",
      "Ituri" = "it Ituri Province",
      "Tshopo" = "tp Tshopo Province",
      "Haut-Katanga" = "hk Haut Katanga Province",
      "Haut-Lomani" = "hl Haut Lomami Province",
      "Lualaba" = "ll Lualaba Province",
      "Tanganyka" = "tn Tanganyika Province",
      "Lomani" = "lm Lomami Province",
      "Sankuru" = "sn Sankuru Province",
      "Kasai" = "ks Kasai Province",
      "Kasai-Central" = "kr Kasai Central Province"
    ),

    # Sierra Leone districts (after country name is fixed to "Sierra Leone")
    "Sierra Leone" = c(
      "Bo" = "Bo District",
      "Bombali" = "Bombali District",
      "Bonthe" = "Bonthe District",
      "Falaba" = "Falaba District",
      "Kailahun" = "Kailahun District",
      "Kambia" = "Kambia District",
      "Karene" = "Karene District",
      "Kenema" = "Kenema District",
      "Koinadugu" = "Koinadugu District",
      "Kono" = "Kono District",
      "Moyamba" = "Moyamba District",
      "Port Loko" = "Port Loko District",
      "Pujehun" = "Pujehun District",
      "Tonkolili" = "Tonkolili District",
      "Western Rural" = "Western Area Rural District",
      "Western Urban" = "Western Area Urban District"
    ),

    # Central African Republic regions (after country name is fixed to "République centrafricaine")
    "République centrafricaine" = c(
      "RS I"   = "RS 1",
      "RS II"  = "RS 2",
      "RS III" = "RS 3",
      "RS IV"  = "RS 4",
      "RS V"   = "RS 5",
      "Bangui" = "RS 7"
    ),

    # Mauritania wilayas (after country name is fixed to "Mauritanie")
    # DHS 2020 has 14 regions; DHIS2 has 15 wilayas
    # DHS merges Tiris Zemmour + Inchiri into one region
    "Mauritanie" = c(
      "Hodh Echargui"             = "Hodh Chargui",
      "Hodh Gharbi"               = "Hodh El Gharbi",
      "Nouakchott Nord"           = "Nouakchott  Nord",
      "Tiris Zemour et Inchiri"   = "Tiris Zemmour"
    ),

    # Chad provinces (after country name is fixed to "TCHAD")
    # DHS 2014 has 20 province entries (with ".." prefix stripped by cleaning)
    # plus zone aggregations (Zone 2-8) which are left unmapped
    # DHS merges Borkou/Tibesti and Ennedi Est/Ennedi Ouest
    "TCHAD" = c(
      "Barh El Gazal"             = "BAHR EL GHAZAL",
      "Batha"                     = "BATHA",
      "Borkou/Tibesti"            = "BORKOU",
      "Chari Baguirmi"            = "CHARI BAGUIRMI",
      "Ennedi Est/Ennedi Ouest"   = "ENNEDI EST",
      "Guéra"                     = "GUERA",
      "Hadjer-Lamis"              = "HADJER LAMIS",
      "Kanem"                     = "KANEM",
      "Lac"                       = "LAC",
      "Logone Occidental"         = "LOGONE OCCIDENTAL",
      "Logone Oriental"           = "LOGONE ORIENTAL",
      "Mandoul"                   = "MANDOUL",
      "Mayo Kebbi Est"            = "MAYO KEBBI EST",
      "Mayo Kebbi Ouest"          = "MAYO KEBBI OUEST",
      "Moyen Chari"               = "MOYEN CHARI",
      "Ouaddaï"                   = "OUADDAÏ",
      "Salamat"                   = "SALAMAT",
      "Sila"                      = "SILA",
      "Tandjilé"                  = "TANDJILÉ",
      "Wadi Fira"                 = "WADIFIRA",   # DHIS2 has no space
      "N'Djaména 2014"            = "NDJAMENA"
      # N'Djaména 1997 deliberately NOT mapped — it's from an urban/rural
      # sampling frame (TD1997DHS), not the current provincial structure
      # Zone 1-8 (TD2004DHS, TD2014DHS) also left unmapped — these are
      # multi-province aggregations, not individual provinces
    ),

    # Niger regions
    # DHS 1992/1998 have 6 merged regions; DHS 2006/2012 have 8 individual + 6 merged
    # ".." prefix is stripped by clean_dhs_data line 237
    # Merged "Tahoua/Agadez" and "Zinder/Diffa" are NOT mapped — in 2006/2012 the
    # individual regions (Tahoua, Agadez, Zinder, Diffa) exist separately, so mapping
    # the merged labels would double-count. For 1992/1998 (merged-only), these
    # unmatched labels are simply dropped — no subnational data for those old surveys.
    "Niger" = c(
      "Tillabéri"      = "Tillaberi"
    ),

    # Madagascar regions (after country name is fixed to "MADAGASCAR")
    # DHS 2008/2021 has 3 levels: 6 provinces (no dots), 22 regions (..), 2 sub-regions (....)
    # Provinces (Antananarivo, Fianarantsoa, etc.) don't match DHIS2 → naturally dropped
    # Sub-regions ("Analamanga excluding capital", "Antananarivo capital") are NOT mapped
    #   because "..Analamanga" already covers the full region — mapping them would triple-count
    # "Vatovavy Fitovinany" split handled in get_province_split_mappings()
    "MADAGASCAR" = c(
      "Anamoroni'i Mania"             = "Amoron I Mania",
      "Vakinankarata"                 = "Vakinankaratra"
    )
  )
}

# One-to-many province splits: DHS merged region → multiple DHIS2 regions
# Each entry: list(from = "DHS name", to = c("DHIS2 name 1", "DHIS2 name 2"))
# The same survey values are duplicated to each target region
get_province_split_mappings <- function() {
  list(
    "MADAGASCAR" = list(
      list(from = "Vatovavy Fitovinany", to = c("Vatovavy", "Fitovinany"))
    )
  )
}

apply_fastr_name_standardization <- function(data, apply_standardization = TRUE) {
  if (!apply_standardization || nrow(data) == 0) {
    return(data)
  }

  # Track changes for user feedback
  country_changes <- 0
  province_changes <- 0

  # STEP 1: Fix country names FIRST (both admin_area_1 and country_name)
  if("admin_area_1" %in% names(data)) {
    country_fixes <- get_country_name_mappings()
    before_countries <- unique(data$admin_area_1)
    data$admin_area_1 <- dplyr::recode(data$admin_area_1, !!!country_fixes)
    if("country_name" %in% names(data)) {
      data$country_name <- dplyr::recode(data$country_name, !!!country_fixes)
    }
    after_countries <- unique(data$admin_area_1)
    country_changes <- length(setdiff(before_countries, after_countries))

    if(country_changes > 0) {
      changed_countries <- setdiff(before_countries, after_countries)
      message("FASTR Standardization: Fixed ", country_changes, " country name variants: ",
              paste(changed_countries, collapse = ", "))
    }
  }

  # STEP 2: Fix province names by country (after country names are corrected)
  if("admin_area_2" %in% names(data)) {
    province_fixes <- get_province_name_mappings()
    total_province_changes <- 0

    # Get unique countries in the dataset
    countries_in_data <- unique(data$admin_area_1)

    for(country in countries_in_data) {

      # Skip NATIONAL entries
      country_data <- data[data$admin_area_1 == country & data$admin_area_2 != "NATIONAL", ]

      if(nrow(country_data) > 0 && country %in% names(province_fixes)) {

        # Get the province fixes for this specific country
        country_province_fixes <- province_fixes[[country]]

        # Apply fixes only to this country's data
        before_provinces <- unique(country_data$admin_area_2)

        # Apply the fixes
        data$admin_area_2[data$admin_area_1 == country] <-
          dplyr::recode(data$admin_area_2[data$admin_area_1 == country], !!!country_province_fixes)

        # Count changes for this country
        after_provinces <- unique(data$admin_area_2[data$admin_area_1 == country & data$admin_area_2 != "NATIONAL"])
        country_province_changes <- length(setdiff(before_provinces, after_provinces))

        if(country_province_changes > 0) {
          changed_provinces <- setdiff(before_provinces, after_provinces)
          message("FASTR Standardization: Fixed ", country_province_changes, " province names in ", country, ": ",
                  paste(changed_provinces, collapse = ", "))
        }

        total_province_changes <- total_province_changes + country_province_changes
      }
    }

    province_changes <- total_province_changes

    # STEP 2b: Apply one-to-many province splits (duplicate rows)
    split_mappings <- get_province_split_mappings()
    for(country in countries_in_data) {
      if(country %in% names(split_mappings)) {
        for(split in split_mappings[[country]]) {
          mask <- data$admin_area_1 == country & data$admin_area_2 == split$from
          if(any(mask)) {
            rows_to_split <- data[mask, ]
            # Replace original rows with first target
            data$admin_area_2[mask] <- split$to[1]
            # Duplicate rows for remaining targets
            for(target in split$to[-1]) {
              new_rows <- rows_to_split
              new_rows$admin_area_2 <- target
              data <- dplyr::bind_rows(data, new_rows)
            }
            message("FASTR Standardization: Split '", split$from, "' in ", country,
                    " → ", paste(split$to, collapse = " + "),
                    " (", sum(mask), " rows duplicated)")
          }
        }
      }
    }
  }

  if(country_changes > 0 || province_changes > 0) {
    message("FASTR Standardization completed: ", country_changes, " countries, ", province_changes, " provinces standardized")
  }

  # STEP 3: Duplicate detection — warn if same (admin_area_1, admin_area_2, year, indicator_id) appears multiple times
  if(all(c("admin_area_1", "admin_area_2", "year", "indicator_id") %in% names(data))) {
    subnational <- data[data$admin_area_2 != "NATIONAL", ]
    if(nrow(subnational) > 0) {
      dupes <- subnational %>%
        dplyr::group_by(admin_area_1, admin_area_2, year, indicator_id) %>%
        dplyr::filter(dplyr::n() > 1) %>%
        dplyr::ungroup()
      if(nrow(dupes) > 0) {
        dupe_summary <- dupes %>%
          dplyr::distinct(admin_area_1, admin_area_2, year, indicator_id)
        warning("FASTR Standardization: ", nrow(dupe_summary),
                " DUPLICATE entries detected after mapping! Risk of double-counting.\n",
                "  Examples: ", paste(head(paste0(dupe_summary$admin_area_1, "/",
                dupe_summary$admin_area_2, "/", dupe_summary$year, "/",
                dupe_summary$indicator_id), 5), collapse = ", "))
      }
    }
  }

  return(data)
}
