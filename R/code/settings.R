bootstrap_pmgsy_config <- function() {
  if (exists("pmgsy_config", inherits = FALSE)) {
    return(invisible())
  }

  current <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  repeat {
    candidate <- file.path(current, "R", "code", "config.R")
    if (file.exists(candidate)) {
      source(candidate, chdir = FALSE, local = FALSE)
      return(invisible())
    }

    parent <- dirname(current)
    if (identical(parent, current)) {
      stop("Could not locate R/code/config.R from the current working directory.", call. = FALSE)
    }
    current <- parent
  }
}
bootstrap_pmgsy_config()
if (!exists("read_pmgsy_working_aer", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "pmgsy_include.R"), chdir = FALSE)
}

get_pmgsy_context <- function() {
  controls <- c(
    "primary_school",
    "med_center",
    "elect",
    "tdist",
    "irr_share",
    "ln_land",
    "pc01_lit_share",
    "pc01_sc_share",
    "bpl_landed_share",
    "bpl_inc_source_sub_share",
    "bpl_inc_250plus"
  )

  list(
    config = pmgsy_config,
    transport_vars = c("pc11_vd_bus_gov", "pc11_vd_bus_priv", "pc11_vd_taxi", "pc11_vd_vans", "pc11_vd_auto"),
    occupation_vars = c("nco2d_cultiv_share"),
    firms_vars = c("ec13_emp_all_ln"),
    agriculture_vars = c("ndvi_delta_2011_2013_ln", "secc_mech_farm_share", "secc_irr_equip_share", "secc_land_own_share", "pc11_ag_acre_ln", "any_noncerpul"),
    consumption_vars = c("cons_pc_win_ln", "secc_asset_index", "ln_light2011_2013", "secc_inc_5k_plus_share"),
    nobad_firms = quote(in_range(ec13_emp_share, 0, 1)),
    controls = controls,
    balance_vars = c(
      "primary_school",
      "med_center",
      "elect",
      "tdist",
      "irr_share",
      "ln_land",
      "pc01_lit_share",
      "pc01_sc_share"
    ),
    states = c("rj_l", "mp_l", "mp_h", "cg_l", "cg_h", "or_l", "mh_l", "gj_l"),
    statelist = c("rj_l", "mp_l", "mp_h", "cg_l", "cg_h", "or_l", "mh_l", "gj_l"),
    rdbands = c(60, 70, 80, 90, 100, 110),
    mainband = "ik",
    kernel = "tri",
    catch_sample = quote(in_range(secc_pop_ratio, 0.8, 1.2) & !is.na(latitude) & !is.na(longitude)),
    spill_sample = quote((in_range(pc01_pca_tot_p, 400, 600) | in_range(pc01_pca_tot_p, 900, 1100)) & catch_sample),
    spill_out = file.path(pmgsy_config$pmgsy_data, "pmgsy"),
    pc11_pmgsy_states = c("chhattisgarh", "gujarat", "madhyapradesh", "odisha", "rajasthan", "maharashtra"),
    allindia_statenames = c(
      "andhrapradesh", "assam", "bihar", "chhattisgarh", "gujarat", "haryana",
      "himachalpradesh", "jammukashmir", "jharkhand", "karnataka", "kerala",
      "madhyapradesh", "maharashtra", "odisha", "punjab", "rajasthan",
      "tamilnadu", "uttarakhand", "uttarpradesh", "westbengal"
    ),
    ik_band = 84,
    cct_band = 78
  )
}

pmgsy_context <- get_pmgsy_context()
