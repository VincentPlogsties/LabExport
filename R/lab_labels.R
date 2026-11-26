#' Column labels for tables and plots
#'
#' Display labels for standardised column names, used by default in
#' [make_ft()], [line_plot()] and [point_plot()] via [lookup_labels()].
#'
#' Label markup: `_{...}` subscript, `^{...}` superscript, newline =
#' line break (removed in plot axis titles). Non-ASCII characters are
#' written as Unicode escapes in the source (e.g. umlaut a = `u00e4`
#' with a leading backslash) so `R CMD check` stays clean.
#'
#' To override or add labels for a project, append rows -- the last entry
#' per key wins:
#' `dplyr::bind_rows(lab_labels, tibble::tibble(key = "day", label = "Tag"))`.
#' A named character vector (`c(day = "Tag")`) is accepted as well.
#'
#' @format A [tibble::tibble()] with one row per column name:
#' \describe{
#'   \item{group}{Character. Source group: `"samples"`, `"batch"`,
#'     `"analytik"`, `"plots"`.}
#'   \item{key}{Character. Column name as it appears in the data.}
#'   \item{label}{Character. Display label.}
#' }
#' @importFrom tibble tribble
#' @export
lab_labels <- tibble::tribble(
  ~group,     ~key,                         ~label,
  "samples",  "site_name",                  "Ortsname",
  "samples",  "harvest_year",               "Erntejahr",
  "samples",  "sample",                     "Probe",
  "samples",  "sampling type",              "Probenahme",
  "samples",  "biomass",                    "Biomasse",
  "samples",  "Dominante Pflanzarten",      "Dominante\nPflanzenarten",
  "samples",  "type",                       "Typ",
  "samples",  "blende_mm",                  "Blende\n[mm]",
  "samples",  "wassergehalt_perc",          "Wasser-\ngehalt\n[%]",
  "samples",  "variante",                   "Variante",

  "batch",    "day",                        "Prozess-\ndauer",
  "batch",    "days",                        "Prozess-\ndauer",
  "batch",    "biogas_yield_odm_k",         "Y_{B}\n[LN kg oTM^{-1}]",
  "batch",    "methane_yield_odm_k",        "Y_{M}\n[LN kg oTM^{-1}]",
  "batch",    "methane_perc",               "Methan\ngehalt\n[Vol%]",

  "analytik", "analytik_nr",                "Analytik-Nr.",
  "analytik", "datum",                      "Datum",
  "analytik", "site_id",                    "Ort",
  "analytik", "sample_year",                "Jahr",
  "analytik", "probe",                      "Probe",
  "analytik", "probenart",                  "Probenart",
  "analytik", "dm_correction",              "TS-Korrektur",
  "analytik", "ts_perc_fm",                 "TM\n[% FM]",
  "analytik", "ots_perc_fm",                "oTM\n[% FM]",
  "analytik", "ts_k_perc_fm",               "TM_{k}\n[% FM]",
  "analytik", "ots_k_perc_fm",              "oTM_{k}\n[% FM]",
  "analytik", "ots_perc_ts_k",              "oTM\n[% TM_{k}]",
  "analytik", "ph",                         "pH",
  "analytik", "lf_ms_cm",                   "LF\n[mS/cm]",
  "analytik", "pk",                         "PK\n[g MS 100g TM^{-1}]",
  "analytik", "nh4_n_perc_ts_k",            "NH4-N\n[% TM_{k}]",
  "analytik", "nh3_perc_ts_k",              "NH3\n[% TM_{k}]",
  "analytik", "no3_perc_ts_k",              "NO3\n[% TM_{k}]",
  "analytik", "XA_perc_ts_k",               "XA\n[% TM_{k}]",
  "analytik", "XP_perc_ts_k",               "XP\n[% TM_{k}]",
  "analytik", "XL_perc_ts_k",               "XL\n[% TM_{k}]",
  "analytik", "XF_perc_ts_k",               "XF\n[% TM_{k}]",
  "analytik", "ndf_perc_ts_k",              "NDF\n[% TM_{k}]",
  "analytik", "adf_perc_ts_k",              "ADF\n[% TM_{k}]",
  "analytik", "adl_perc_ts_k",              "ADL\n[% TM_{k}]",
  "analytik", "nfc_perc_ts_k",              "NFC\n[% TM_{k}]",
  "analytik", "nfe_perc_ts_k",              "NfE\n[% TM_{k}]",
  "analytik", "hemi_cel_perc_ts_k",         "HCEL\n[% TM_{k}]",
  "analytik", "cel_perc_ts_k",              "CEL\n[% TM_{k}]",
  "analytik", "nitrogen_perc_ts_k",         "Stickstoff\n[% TM_{k}]",
  "analytik", "c_perc_ts_k",                "C\n[% TM_{k}]",
  "analytik", "n_perc_ts_k",                "N\n[% TM_{k}]",
  "analytik", "s_perc_ts_k",                "S\n[% TM_{k}]",
  "analytik", "h_perc_ts_k",                "H\n[% TM_{k}]",
  "analytik", "c_n_rel",                    "C/N",
  "analytik", "es_perc_ts_k",               "ES\n[% TM_{k}]",
  "analytik", "ps_perc_ts_k",               "PS\n[% TM_{k}]",
  "analytik", "bs_perc_ts_k",               "BS\n[% TM_{k}]",
  "analytik", "iso_bs_perc_ts_k",           "i-BS\n[% TM_{k}]",
  "analytik", "iso_vs_perc_ts_k",           "i-VS\n[% TM_{k}]",
  "analytik", "vs_perc_ts_k",               "VSe\n[% TM_{k}]",
  "analytik", "iso_cs_perc_ts_k",           "i-CSe\n[% TM_{k}]",
  "analytik", "cs_perc_ts_k",               "CS\n[% TM_{k}]",
  "analytik", "gc_ges_perc_ts_k",           "\u03a3 GC\n[% TM_{k}]",
  "analytik", "nfs_perc_ts_k",              "NFS\n[% TM_{k}]",
  "analytik", "aa_perc_ts_k",               "AA\n[% TM_{k}]",
  "analytik", "ba_perc_ts_k",               "BA\n[% TM_{k}]",
  "analytik", "ms_perc_ts_k",               "MS\n[% TM_{k}]",
  "analytik", "methanol_perc_ts_k",         "Methanol\n[% TM_{k}]",
  "analytik", "ethanol_perc_ts_k",          "Ethanol\n[% TM_{k}]",
  "analytik", "propanol_perc_ts_k",         "Propanol\n[% TM_{k}]",
  "analytik", "butanol_perc_ts_k",          "Butanol\n[% TM_{k}]",
  "analytik", "alc_perc_ts_k",              "ALK ges.\n[% TM_{k}]",
  "analytik", "alc_c2_c4_perc_ts_k",        "ALK C2\u2013C4\n[% TM_{k}]",
  "analytik", "gluc_wlk_perc_ts_k",         "GLUC WLK\n[% TM_{k}]",
  "analytik", "fruc_wlk_perc_ts_k",         "FRUC WLK\n[% TM_{k}]",
  "analytik", "sac_wlk_perc_ts_k",          "SACC WLK\n[% TM_{k}]",
  "analytik", "inu_wlk_perc_ts_k",          "INU WLK\n[% TM_{k}]",
  "analytik", "zuc_ges_wlk_perc_ts_k",      "WLK\n[% TM_{k}]",
  "analytik", "zuc_ges_wlk_lab_perc_ts_k",  "WLK Labor\n[% TM_{k}]",
  "analytik", "gluc_hplc_perc_ts_k",        "Glucose HPLC\n[% TM_{k}]",
  "analytik", "sacc_hplc_perc_ts_k",        "Saccharose HPLC\n[% TM_{k}]",
  "analytik", "fruc_hplc_perc_ts_k",        "Fructose HPLC\n[% TM_{k}]",
  "analytik", "zuc_ges_hplc_perc_ts_k",     "Zucker ges. HPLC\n[% TM_{k}]",
  "analytik", "zuc_ges_hplc_lab_perc_ts_k", "Zucker ges. HPLC Labor\n[% TM_{k}]",
  "analytik", "staerke_perc_ts_k",          "St\u00e4rke\n[% TM_{k}]",
  "analytik", "qr_es_points",               "Punkte ES",
  "analytik", "qr_bs_points",               "Punkte BS",
  "analytik", "ph_points",                  "Punkte pH",
  "analytik", "quality_points",             "Punkte ges.",
  "analytik", "silage_quality",             "Silagequalit\u00e4t",
  "analytik", "z_pk",                       "Z/PK\n[-]",
  "analytik", "tm_min_perc",                "TM min.\n[%]",
  "analytik", "gaer_koef",                  "VK\n[-]",

  "plots",    "methane_yield_odm_mean",     "Methane yield (L kg^{-1} ODM)",
  "plots",    "methane_yield_odm_k_mean",   "Methane yield (L kg^{-1} ODM)",
  "plots",    "methane_perc_mean",          "CH_{4}-Gehalt [%]"
)
