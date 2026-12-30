# ============================================================
# 02_build_uc_sdtm_ard_V2.R
# GENERIC ULCERATIVE COLITIS SDTM -> GAP + TRACEABILITY + ARD
# ============================================================
#
# Companion to: 01_map_uc_variables_from_sdtm_updated.R
# Updated catalog: 42 canonical FIGARO UC VOIs (36 clinical, 6 non-endpoint).
# Original SDTM-based ARD grain and multi-value concatenation are retained.
# This is not the separate Slim ARD conflict-resolution stage.
#
# V2 improvements:
#   1) MASTER VISIT GRID comes from SV whenever SV is available.
#      It no longer depends on the few variables already mapped.
#   2) Mapping classification uses evidence tiers instead of accepting only
#      exact code matches.
#   3) Strong text candidates are NOT automatically extracted merely because
#      SCORE is high. A generic semantic validator checks whether the target
#      description and SDTM label share meaningful clinical terms.
#   4) Ambiguous/derived-looking endpoints remain REVIEW_REQUIRED.
#   5) Manual reviewed overrides remain available per study.
#   6) Traceability records WHY each mapping was accepted.
#
# REQUIRED INPUTS:
#   - 03_mapping_candidates_automatic.csv
#   - 04_mapping_overview_best_candidate.csv
#   - SDTM XPT directory for the current UC study
#
# OUTPUTS:
#   01_gap_analysis.csv
#   02_traceability_summary.csv
#   03_traceability_long.csv
#   04_duplicate_review.csv
#   05_<study>_SDTM_based_ARD.csv
#   06_mapping_used_for_ARD.csv
#   07_mapping_review_queue.csv
#   08_mapping_decisions.csv
#   09_visit_grid_qc.csv
#   10_ard_column_dictionary.csv
#   11_traceability_excluded_from_ARD.csv
# ============================================================

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(purrr)
  library(stringr)
  library(tidyr)
  library(readr)
  library(tibble)
})

# ============================================================
# 1. CONFIGURATION
# ============================================================

# Set the same study ID, SDTM directory and output root in both scripts.
# Either edit these defaults or use Sys.setenv(...) before source().
study_id <- Sys.getenv("UC_STUDY_ID", unset = "FIGARO_UC301")
sdtm_dir <- Sys.getenv("UC_SDTM_DIR", unset =
  "/domino/datasets/local/clinical-trial-data/SHP647UC301-FIGARO-UC-1/clinical/rawdata/shp647_301")
output_root <- Sys.getenv("UC_OUTPUT_ROOT", unset = "/mnt")
if (!dir.exists(output_root) || file.access(output_root, 2) != 0) {
  output_root <- getwd()
}
safe_study_id <- str_replace_all(study_id, "[^A-Za-z0-9_-]+", "_")
mapping_dir <- file.path(output_root, paste0(safe_study_id, "_uc_mapping_output"))

output_dir <- file.path(output_root, paste0(safe_study_id, "_uc_ard_output_V2"))
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
manifest_file <- file.path(mapping_dir, "00_mapping_run_manifest.csv")
candidate_file <- file.path(mapping_dir, "03_mapping_candidates_automatic.csv")
overview_file <- file.path(mapping_dir, "04_mapping_overview_best_candidate.csv")

if (!dir.exists(sdtm_dir)) stop("SDTM folder does not exist: ", sdtm_dir)
required <- c(manifest_file, candidate_file, overview_file)
if (!all(file.exists(required))) {
  stop("Run updated Script 01 first for this study. Missing: ",
       paste(required[!file.exists(required)], collapse = ", "))
}
manifest <- read_csv(manifest_file, col_types = cols(.default = col_character()))
if (nrow(manifest) != 1L || !identical(manifest$STUDY_ID, study_id) ||
    !identical(manifest$SDTM_DIR, normalizePath(sdtm_dir)) ||
    !identical(manifest$CATALOG_VERSION, "FIGARO_UC_42")) {
  stop("Scanner outputs do not match this study, SDTM path, or catalog. Re-run Script 01.")
}
if (as.integer(manifest$N_XPT_READ_FAILED) > 0L) {
  warning("Scanner reported unreadable XPT files; mapping coverage may be incomplete.")
}

# ============================================================
# 2. READ SCANNER OUTPUTS
# ============================================================

candidates <- read_csv(candidate_file, col_types = cols(.default = col_character()))
overview <- read_csv(overview_file, col_types = cols(
  .default = col_character(), AUTO_SCORE = col_double(),
  AUTO_EXACT_CODE_MATCH = col_logical(), AUTO_LEGACY_CODE_MATCH = col_logical(),
  AUTO_AMBIGUOUS = col_logical(), REVIEW_ONLY = col_logical()
))
expected_voi <- c(
  "MAYO", "ENSCORE", "RBSCORE", "SFSCORE", "ENCSCORE", "ENLSCORE", "UCEIS", "BLEED",
  "EROS", "VASC", "CRESP", "HEHL", "HIHL", "ENHL", "CREM", "PMRESP",
  "ARCHCH", "CHRIINF", "EOS", "NEUTLP", "NEUTEP", "CRYPTDES", "ULCER", "CRP",
  "CALP", "CORTBL", "IBDQTOT", "PGSCORE", "MOTEST", "IBREM", "ENNRM", "NANCYHI",
  "RHI", "GBTOT", "GBHI", "GBLO", "TRT", "AGE", "SEX", "RACE",
  "COUNTRY", "ETHNIC"
)
# The overview, including non-matches, is the authoritative catalog at runtime.
if (nrow(overview) != length(expected_voi) || anyDuplicated(overview$PARAMCD) ||
    !setequal(overview$PARAMCD, expected_voi)) {
  stop("Overview does not contain exactly the current 42 UC variables. Re-run Script 01.")
}
voi <- overview %>% select(PARAMCD, DESCRIPTION, TARGET_KIND)
overview <- overview %>% arrange(match(PARAMCD, expected_voi))

# ============================================================
# 3. GENERIC SEMANTIC HELPERS
# ============================================================

norm <- function(x) {
  x %>%
    as.character() %>%
    coalesce("") %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9]+", " ") %>%
    str_squish()
}

# Generic stopwords / analysis qualifiers that should not dominate a match.
stop_tokens <- c(
  "primary","secondary","estimand","approach","score","total","final",
  "change","baseline","week","visit","index","value","result","results",
  "crohn","crohns","disease","activity","assessment","clinical",
  "patient","reported","outcome","subscore","status","reading","read"
)

tokens <- function(x) {
  z <- unlist(str_split(norm(x), " "))
  z <- unique(z[nchar(z) >= 3])
  setdiff(z, stop_tokens)
}

semantic_overlap <- function(description, label) {
  a <- tokens(description)
  b <- tokens(label)
  if (length(a) == 0 || length(b) == 0) return(0)
  length(intersect(a, b)) / length(a)
}

clean_label <- function(code, label) {
  label <- coalesce(label, "")
  instrument <- str_match(label, "^([A-Za-z0-9]+)[-:]\\s*")[, 2]
  if (length(instrument) == 1L && !is.na(instrument) && !is.na(code) &&
      startsWith(toupper(code), toupper(instrument))) {
    label <- str_remove(label, "^[A-Za-z0-9]+[-:]\\s*")
  }
  label
}
same_meaning_tokens <- function(param, description, label, code) {
  label <- clean_label(code, label)
  # Laboratory units are validated on each actual record below; strip only
  # parenthesized suffixes when comparing the analyte names.
  if (param %in% c("CRP", "CALP", "EOS")) {
    description <- str_remove(description, "\\s*\\([^()]*\\)\\s*$")
    label <- str_remove(label, "\\s*\\([^()]*\\)\\s*$")
  }
  a <- tokens(description)
  b <- tokens(label)
  if (length(a) > 0L && length(b) > 0L && setequal(a, b)) return(TRUE)
  # Specific full-name or abbreviation variants; not broad substring matches.
  approved_labels <- list(
    UCEIS = c("uceis", "uceis total", "ulcerative colitis endoscopic index of severity"),
    CRP = c("crp", "c reactive protein"),
    CALP = c("faecal calprotectin", "fecal calprotectin"),
    EOS = c("eosinophils", "eosinophil count"),
    RHI = c("robarts histological index", "robarts histopathology index")
  )
  norm(label) %in% approved_labels[[param]]
}

# Terms that commonly signal that a target is an analysis-derived endpoint.
derived_pattern <- regex(
  paste(
    c("response","remission","normalization","healing","improvement",
      "responder","estimand","change from baseline","delta",
      "high activity subscore","low activity subscore",
      "histo endo","mucosal heal","primary ice"),
    collapse="|"
  ),
  ignore_case=TRUE
)

# Preserve planned/actual and period-specific fields separately.
# Standard SDTM DM: ARM/ARMCD/ACTARM/ACTARMCD.
# Period-level fields are retained only if physically present in DM; never inferred.
treatment_columns <- c("ARM", "ARMCD", "ACTARM", "ACTARMCD",
                       "TRT", "TRT01P", "TRT01A", "TRT02P", "TRT02A")

safe_direct_columns <- c("AGE", "SEX", "RACE", "COUNTRY", "ETHNIC")

# ============================================================
# 4. CLASSIFY THE BEST AUTOMATIC CANDIDATE
# ============================================================
# A legacy ARD/ADaM code or a text similarity is not a verified source mapping.
# In particular, CRPP/CALPPP are prior FIGARO ARD PARAMCDs, not verified SDTM TESTCDs.
# REVIEW_ONLY is explicit because removing ICE/estimand suffixes from target
# names must not make those endpoints eligible for automatic extraction.

decisions <- overview %>%
  transmute(
    PARAMCD, DESCRIPTION, TARGET_KIND, LEGACY_CODE, FIGARO_SOURCE_HINT, REVIEW_ONLY,
    AUTO_TRIAGE, METADATA_TYPE = AUTO_METADATA_TYPE,
    DATASET = toupper(AUTO_DATASET), CODE_VAR = AUTO_CODE_VAR, CODE = AUTO_CODE,
    LABEL_VAR = AUTO_LABEL_VAR, LABEL = AUTO_LABEL, SCORE = AUTO_SCORE,
    EXACT = coalesce(AUTO_EXACT_CODE_MATCH, FALSE),
    LEGACY_MATCH = coalesce(AUTO_LEGACY_CODE_MATCH, FALSE),
    AMBIGUOUS = coalesce(AUTO_AMBIGUOUS, FALSE),
    AVAILABLE_COLUMNS = AUTO_AVAILABLE_COLUMNS
  ) %>%
  rowwise() %>%
  mutate(
    SEMANTIC_OVERLAP = semantic_overlap(DESCRIPTION, clean_label(CODE, LABEL)),
    SEMANTIC_MATCH = same_meaning_tokens(PARAMCD, DESCRIPTION, LABEL, CODE),
    DERIVED_LIKE = str_detect(DESCRIPTION, derived_pattern) |
      PARAMCD %in% c("CRESP", "CREM", "PMRESP", "CORTBL", "IBREM", "ENNRM"),
    SOURCE_ANALYSIS_LIKE = str_detect(coalesce(LABEL, ""), derived_pattern) |
      str_detect(norm(LABEL), "\\b(change|baseline|imputed|adjusted|derived)\\b"),
    DECISION = case_when(
      PARAMCD == "TRT" & METADATA_TYPE == "COLUMN" & DATASET == "DM" ~ "DIRECT_COLUMN",
      PARAMCD %in% safe_direct_columns & EXACT &
        METADATA_TYPE == "COLUMN" & DATASET == "DM" ~ "DIRECT_COLUMN",
      AUTO_TRIAGE == "NO_AUTOMATIC_CANDIDATE" | is.na(DATASET) ~ "NOT_IDENTIFIED",
      DERIVED_LIKE ~ "DERIVABLE_OR_REVIEW",
      REVIEW_ONLY | AMBIGUOUS | LEGACY_MATCH | SOURCE_ANALYSIS_LIKE ~ "REVIEW_REQUIRED",
      EXACT & METADATA_TYPE == "TEST" & SEMANTIC_MATCH ~ "OBSERVED_CONFIRMED",
      AUTO_TRIAGE == "STRONG_TEXT_CANDIDATE" & METADATA_TYPE == "TEST" &
        SCORE >= 0.75 & SEMANTIC_MATCH ~ "OBSERVED_CONFIRMED",
      TRUE ~ "REVIEW_REQUIRED"
    ),
    DECISION_REASON = case_when(
      DECISION == "DIRECT_COLUMN" & PARAMCD == "TRT" ~
        "Retain available native DM planned/actual treatment columns separately.",
      DECISION == "DIRECT_COLUMN" ~ "Exact standard DM demographic column.",
      DECISION == "NOT_IDENTIFIED" ~ "No automatic candidate identified; not proof of absence.",
      DECISION == "DERIVABLE_OR_REVIEW" ~
        "Analysis-derived endpoint; requires study-specific definitions and review.",
      REVIEW_ONLY ~ "Target requires study-specific confirmation before extraction.",
      AMBIGUOUS ~ "Multiple equally plausible source candidates; review required.",
      LEGACY_MATCH ~ "Legacy analysis code; equivalence to the canonical observed target not verified.",
      SOURCE_ANALYSIS_LIKE ~ "Source label suggests an analysis-specific result; review required.",
      DECISION == "OBSERVED_CONFIRMED" & EXACT ~
        "Unique exact TESTCD/code match with consistent clinical label.",
      DECISION == "OBSERVED_CONFIRMED" ~
        "Unique strong TEST candidate with matching informative label tokens.",
      TRUE ~ "Candidate retained for manual clinical/programming review."
    )
  ) %>%
  ungroup()

# ============================================================
# 5. OPTIONAL STUDY-SPECIFIC REVIEWED OVERRIDES
# ============================================================
# Populate ONLY after reviewing SDTM metadata and source records. Example:
# reviewed_overrides <- tribble(
#   ~PARAMCD, ~METADATA_TYPE, ~DATASET, ~CODE_VAR, ~CODE, ~LABEL, ~DECISION, ~DECISION_REASON,
#   "MAYO", "TEST", "QSMS", "QSTESTCD", "MS0107", "Total Mayo Score",
#   "OBSERVED_CONFIRMED", "Reviewed total Mayo source for this study."
# )
# Example above is illustrative, not an automatically applied mapping.
# SUPP/event-based derivations are intentionally not extracted by this engine.
reviewed_overrides <- tibble(
  PARAMCD = character(), METADATA_TYPE = character(), DATASET = character(),
  CODE_VAR = character(), CODE = character(), LABEL = character(),
  DECISION = character(), DECISION_REASON = character()
)

if (nrow(reviewed_overrides) > 0) {
  if (anyDuplicated(reviewed_overrides$PARAMCD) ||
      any(!reviewed_overrides$PARAMCD %in% voi$PARAMCD)) {
    stop("Reviewed overrides must have unique canonical UC PARAMCDs.")
  }
  accepted <- reviewed_overrides %>% filter(DECISION == "OBSERVED_CONFIRMED")
  if (nrow(accepted) > 0L &&
      any(is.na(accepted$METADATA_TYPE) | accepted$METADATA_TYPE != "TEST" |
          is.na(accepted$CODE_VAR) | !str_detect(accepted$CODE_VAR, "TESTCD$") |
          is.na(accepted$CODE) | is.na(accepted$DATASET))) {
    stop("An observed override requires TEST metadata and an explicit TESTCD column/source code.")
  }
  if (any(!reviewed_overrides$DECISION %in%
          c("OBSERVED_CONFIRMED", "REVIEW_REQUIRED", "DERIVABLE_OR_REVIEW", "NOT_IDENTIFIED"))) {
    stop("Unsupported reviewed override decision; DM columns are resolved automatically.")
  }
  for (i in seq_len(nrow(reviewed_overrides))) {
    p <- reviewed_overrides$PARAMCD[i]
    j <- match(p, decisions$PARAMCD)
    if (decisions$TARGET_KIND[j] != "CLINICAL") stop("Overrides are for clinical targets only: ", p)
    for (field in c("METADATA_TYPE", "DATASET", "CODE_VAR", "CODE", "LABEL",
                    "DECISION", "DECISION_REASON")) {
      decisions[[field]][j] <- reviewed_overrides[[field]][i]
    }
    decisions$DATASET[j] <- toupper(decisions$DATASET[j])
    decisions$AUTO_TRIAGE[j] <- paste0(decisions$AUTO_TRIAGE[j], " | REVIEWED_OVERRIDE")
    decisions$LABEL_VAR[j] <- str_replace(decisions$CODE_VAR[j], "TESTCD$", "TEST")
  }
}

write_csv(decisions, file.path(output_dir, "08_mapping_decisions.csv"), na="")

# ============================================================
# 6. READ SDTM XPT FILES
# ============================================================

xpt_files <- list.files(sdtm_dir, pattern="\\.xpt$", full.names=TRUE, ignore.case=TRUE)
if (length(xpt_files) == 0) stop("No XPT files found.")

xpt_lookup <- setNames(
  xpt_files,
  toupper(tools::file_path_sans_ext(basename(xpt_files)))
)

safe_read <- function(path) {
  tryCatch({
    df <- read_xpt(path)
    names(df) <- toupper(names(df))
    df
  }, error=function(e) {
    warning("Could not read ", basename(path), ": ", conditionMessage(e))
    NULL
  })
}

needed <- decisions %>%
  filter(DECISION %in% c("OBSERVED_CONFIRMED","DIRECT_COLUMN")) %>%
  pull(DATASET) %>%
  na.omit() %>%
  unique()

# SV is now explicitly required for the master visit grid; DM for demographics.
needed <- unique(c(needed, "SV", "DM"))
if (anyDuplicated(names(xpt_lookup))) stop("Duplicate XPT dataset names found.")
available <- intersect(needed, names(xpt_lookup))

sdtm <- map(available, ~safe_read(xpt_lookup[[.x]]))
names(sdtm) <- available
sdtm <- compact(sdtm)

# ============================================================
# 7. MASTER VISIT GRID - V2
# ============================================================

if ("SV" %in% names(sdtm)) {
  sv <- sdtm[["SV"]]
  if (!"USUBJID" %in% names(sv)) stop("SV exists but has no USUBJID.")

  visit_grid <- sv %>%
    transmute(
      USUBJID = na_if(str_trim(as.character(USUBJID)), ""),
      AVISIT = if ("VISIT" %in% names(sv)) na_if(str_trim(as.character(VISIT)), "") else NA_character_,
      AVISITN = if ("VISITNUM" %in% names(sv))
        suppressWarnings(as.numeric(VISITNUM)) else NA_real_
    ) %>%
    filter(!is.na(USUBJID), USUBJID != "") %>%
    distinct()

  visit_grid_source <- "SV"

} else {
  warning("SV not available. Visit grid will be constructed from accepted observed TEST records.")
  visit_grid <- tibble(USUBJID=character(), AVISIT=character(), AVISITN=numeric())
  visit_grid_source <- "OBSERVED_TEST_FALLBACK"
}

# ============================================================
# 8. RESULT EXTRACTION HELPERS
# ============================================================

collapse_unique <- function(x, sep=" | ") {
  x <- as.character(x)
  x <- x[!is.na(x) & x != ""]
  if (length(x)==0) return(NA_character_)
  paste(unique(x), collapse=sep)
}

empty_trace <- tibble(
  USUBJID = character(), AVISIT = character(), AVISITN = double(), PARAMCD = character(),
  DESCRIPTION = character(), VALUE = character(), UNIT = character(),
  SOURCE_DATASET = character(), SOURCE_CODE_VAR = character(), SOURCE_CODE = character(),
  SOURCE_TEST = character(), SOURCE_VALUE_VAR = character(), SOURCE_SEQ = character(),
  SOURCE_DTC = character(), MAPPING_REASON = character()
)

extract_test <- function(paramcd, description, dataset, code_var, code, decision_reason, df) {
  nms <- names(df)
  if (!"USUBJID" %in% nms || is.na(code_var) || !code_var %in% nms ||
      !str_detect(code_var, "TESTCD$")) return(empty_trace)
  # Derive result/sequence/date names from the actual TESTCD column, not
  # the filename (e.g. QSMS file can contain QSTESTCD and QSSTRESN).
  prefix <- str_remove(code_var, "TESTCD$")
  test <- paste0(prefix, "TEST")
  numv <- paste0(prefix, "STRESN")
  charv <- paste0(prefix, "STRESC")
  origv <- paste0(prefix, "ORRES")
  z <- df %>% filter(as.character(.data[[code_var]]) == code)
  if (nrow(z) == 0) return(empty_trace)

  get_col <- function(nm) {
    if (nm %in% nms) {
      na_if(str_trim(as.character(z[[nm]])), "")
    } else {
      rep(NA_character_, nrow(z))
    }
  }
  val_num <- get_col(numv)
  val_char <- get_col(charv)
  val_orig <- get_col(origv)
  value <- coalesce(val_num, val_char, val_orig)
  source_value <- case_when(!is.na(val_num) ~ numv, !is.na(val_char) ~ charv,
                            !is.na(val_orig) ~ origv, TRUE ~ NA_character_)
  unit <- if_else(source_value == origv, get_col(paste0(prefix, "ORRESU")),
                  get_col(paste0(prefix, "STRESU")))
  tibble(
    USUBJID = get_col("USUBJID"),
    AVISIT = get_col("VISIT"),
    AVISITN = suppressWarnings(as.numeric(get_col("VISITNUM"))),
    PARAMCD = paramcd, DESCRIPTION = description, VALUE = value, UNIT = unit,
    SOURCE_DATASET = dataset, SOURCE_CODE_VAR = code_var, SOURCE_CODE = get_col(code_var),
    SOURCE_TEST = get_col(test), SOURCE_VALUE_VAR = source_value,
    SOURCE_SEQ = get_col(paste0(prefix, "SEQ")), SOURCE_DTC = get_col(paste0(prefix, "DTC")),
    MAPPING_REASON = decision_reason
  ) %>% filter(!is.na(VALUE), !is.na(USUBJID))
}

# ============================================================
# 9. EXTRACT ACCEPTED OBSERVED TEST MAPPINGS
# ============================================================

test_map <- decisions %>%
  filter(DECISION=="OBSERVED_CONFIRMED", METADATA_TYPE=="TEST",
         !is.na(DATASET), !is.na(CODE))

trace_long <- bind_rows(empty_trace, pmap_dfr(
  test_map %>% select(PARAMCD, DESCRIPTION, DATASET, CODE_VAR, CODE, DECISION_REASON),
  function(PARAMCD, DESCRIPTION, DATASET, CODE_VAR, CODE, DECISION_REASON) {
    ds <- toupper(DATASET)
    if (!ds %in% names(sdtm)) return(empty_trace)
    extract_test(PARAMCD, DESCRIPTION, ds, CODE_VAR, CODE, DECISION_REASON, sdtm[[ds]])
  }
))

# SV fallback only if needed. No artificial visit labels are generated.
if (nrow(visit_grid) == 0L && nrow(trace_long) > 0L) {
  visit_grid <- trace_long %>% distinct(USUBJID, AVISIT, AVISITN)
  visit_grid_source <- "OBSERVED_TEST_FALLBACK"
}

# Retain source values in traceability even when they cannot be put into the ARD.
# Laboratory units are checked, not converted. Unknown units, percentages and
# other non-matching units are flagged. Review the exclusions before use.
normalize_unit <- function(x) {
  x <- str_to_lower(str_replace_all(coalesce(x, ""), "\\s+", ""))
  x <- str_replace_all(x, fixed("×"), "x")
  str_remove(x, "^x")
}
check_unit <- function(param, unit) {
  u <- normalize_unit(unit)
  case_when(
    param == "CRP" ~ u == "mg/l",
    param == "CALP" ~ u == "mg/kg",
    param == "EOS" ~ u %in% c("10^9/l", "10e9/l", "10**9/l", "10⁹/l", "10^9/liter",
                              "10^9/litre", "10e9/lit", "10^9/lit"),
    TRUE ~ TRUE
  )
}
keys <- c("USUBJID", "AVISIT", "AVISITN")
unit_review <- trace_long %>%
  filter(!check_unit(PARAMCD, UNIT)) %>% mutate(EXCLUSION_REASON = "UNIT_NOT_CONFIRMED")
unit_ok <- trace_long %>% filter(check_unit(PARAMCD, UNIT))
off_grid <- unit_ok %>%
  anti_join(visit_grid, by = keys) %>%
  mutate(EXCLUSION_REASON = "NOT_ON_VISIT_GRID")
excluded_trace <- bind_rows(unit_review, off_grid)
ard_trace <- unit_ok %>% semi_join(visit_grid, by = keys)

write_csv(excluded_trace, file.path(output_dir, "11_traceability_excluded_from_ARD.csv"), na = "")
if (nrow(excluded_trace) > 0L) {
  warning(nrow(excluded_trace), " traceability records excluded from ARD; see QC file 11.")
}

# ============================================================
# 10. SUBJECT-LEVEL DIRECT COLUMNS FROM DM
# ============================================================

direct_params <- decisions %>% filter(DECISION == "DIRECT_COLUMN") %>% pull(PARAMCD)
subject_cols <- tibble(USUBJID = unique(visit_grid$USUBJID))
direct_map <- tibble(PARAMCD = character(), ARD_COLUMN = character())

if ("DM" %in% names(sdtm)) {
  dm <- sdtm[["DM"]]
  if ("USUBJID" %in% names(dm)) {
    direct_fields <- intersect(setdiff(direct_params, "TRT"), names(dm))
    trt_fields <- if ("TRT" %in% direct_params) {
      intersect(treatment_columns, names(dm))
    } else {
      character()
    }
    direct_map <- bind_rows(
      tibble(PARAMCD = direct_fields, ARD_COLUMN = direct_fields),
      tibble(PARAMCD = rep("TRT", length(trt_fields)), ARD_COLUMN = trt_fields)
    )
    wanted <- unique(c("USUBJID", direct_map$ARD_COLUMN))
    subject_cols <- dm %>%
      select(all_of(wanted)) %>%
      mutate(across(everything(), ~na_if(str_trim(as.character(.x)), ""))) %>%
      filter(!is.na(USUBJID)) %>% distinct()
    if (anyDuplicated(subject_cols$USUBJID)) {
      stop("Conflicting subject-level DM values; review duplicate USUBJID before building an ARD.")
    }
  }
}

# ============================================================
# 11. TRACEABILITY + DUPLICATE REVIEW
# ============================================================

trace_summary <- if (nrow(trace_long)>0) {
  trace_long %>%
    group_by(PARAMCD,DESCRIPTION,SOURCE_DATASET,SOURCE_CODE_VAR,
             SOURCE_CODE,SOURCE_TEST,SOURCE_VALUE_VAR,MAPPING_REASON) %>%
    summarise(
      N_RECORDS=n(),
      N_SUBJECTS=n_distinct(USUBJID),
      N_VISITS=n_distinct(AVISIT[!is.na(AVISIT)&AVISIT!=""]),
      UNITS=collapse_unique(UNIT),
      VISITS=collapse_unique(AVISIT),
      .groups="drop"
    )
} else tibble(PARAMCD=character(), DESCRIPTION=character(), SOURCE_DATASET=character(),
              SOURCE_CODE_VAR=character(), SOURCE_CODE=character(), SOURCE_TEST=character(),
              SOURCE_VALUE_VAR=character(), MAPPING_REASON=character(), N_RECORDS=integer(),
              N_SUBJECTS=integer(), N_VISITS=integer(), UNITS=character(), VISITS=character())

write_csv(trace_summary,file.path(output_dir,"02_traceability_summary.csv"),na="")
write_csv(trace_long,file.path(output_dir,"03_traceability_long.csv"),na="")

duplicate_review <- if (nrow(trace_long)>0) {
  trace_long %>%
    group_by(USUBJID,AVISIT,AVISITN,PARAMCD) %>%
    summarise(
      N_RECORDS=n(),
      N_UNIQUE_VALUES=n_distinct(VALUE),
      VALUES=collapse_unique(VALUE),
      SOURCE_DATASETS=collapse_unique(SOURCE_DATASET),
      SOURCE_SEQS=collapse_unique(SOURCE_SEQ),
      SOURCE_DTCS=collapse_unique(SOURCE_DTC),
      .groups="drop"
    ) %>%
    filter(N_RECORDS>1 | N_UNIQUE_VALUES>1) %>%
    arrange(PARAMCD,USUBJID,AVISITN,AVISIT)
} else tibble(USUBJID=character(), AVISIT=character(), AVISITN=double(), PARAMCD=character(),
              N_RECORDS=integer(), N_UNIQUE_VALUES=integer(), VALUES=character(),
              SOURCE_DATASETS=character(), SOURCE_SEQS=character(), SOURCE_DTCS=character())

write_csv(duplicate_review,file.path(output_dir,"04_duplicate_review.csv"),na="")

# ============================================================
# 12. BUILD ARD ON THE SV MASTER GRID
# ============================================================

# ---- ARD column naming convention -------------------------------------------
# Clinical result columns are named:
#   <DATA_SOURCE>_PARAMCD_<PARAMCD>_<AVAL|AVALC>
#
# Examples:
#   QSMS_PARAMCD_MAYO_AVAL
#   QSMS_PARAMCD_RBSCORE_AVAL
#   MI_PARAMCD_ARCHCH_AVALC
#
# AVAL  = all non-missing extracted values for that PARAMCD are numeric.
# AVALC = at least one non-missing extracted value is character/non-numeric.
#
# SOURCE_DATASET is used as DATA_SOURCE. This preserves traceability back to
# the SDTM domain/source used for the mapping.

is_numeric_text <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & x != ""]
  if (length(x) == 0) return(FALSE)
  parsed <- suppressWarnings(as.numeric(x))
  all(!is.na(parsed))
}

ard_name_dict <- if (nrow(ard_trace) > 0) {
  ard_trace %>%
    group_by(PARAMCD) %>%
    summarise(
      DATA_SOURCE = collapse_unique(SOURCE_DATASET, sep = "_"),
      RESULT_TYPE = if_else(is_numeric_text(VALUE), "AVAL", "AVALC"),
      .groups = "drop"
    ) %>%
    mutate(
      ARD_COLUMN = paste0(DATA_SOURCE, "_PARAMCD_", PARAMCD, "_", RESULT_TYPE)
    )
} else {
  tibble(
    PARAMCD=character(), DATA_SOURCE=character(),
    RESULT_TYPE=character(), ARD_COLUMN=character()
  )
}

ard_values <- if (nrow(ard_trace)>0) {
  ard_trace %>%
    left_join(ard_name_dict %>% select(PARAMCD, ARD_COLUMN), by="PARAMCD") %>%
    group_by(USUBJID,AVISIT,AVISITN,ARD_COLUMN) %>%
    summarise(VALUE=collapse_unique(VALUE),.groups="drop") %>%
    pivot_wider(
      id_cols=c(USUBJID,AVISIT,AVISITN),
      names_from=ARD_COLUMN,
      values_from=VALUE
    )
} else visit_grid

ard <- visit_grid %>%
  left_join(ard_values,by=c("USUBJID","AVISIT","AVISITN")) %>%
  left_join(subject_cols,by="USUBJID")

# Keep structural/direct subject-level fields with their native SDTM names.
# Clinical result columns use the DATA_SOURCE_PARAMCD_PARAMCD_AVAL/AVALC rule.
if ("subject_id" %in% voi$PARAMCD) ard$subject_id <- ard$USUBJID
if ("VISIT" %in% voi$PARAMCD) ard$VISIT <- ard$AVISIT
if ("VISITNUM" %in% voi$PARAMCD) ard$VISITNUM <- as.character(ard$AVISITN)

clinical_cols <- ard_name_dict$ARD_COLUMN
direct_cols <- intersect(direct_map$ARD_COLUMN, names(ard))
extra_structural <- intersect(c("subject_id","VISIT","VISITNUM"), names(ard))

ard <- ard %>%
  select(
    USUBJID, AVISIT, AVISITN,
    all_of(clinical_cols),
    all_of(setdiff(direct_cols, "USUBJID")),
    all_of(extra_structural)
  ) %>%
  arrange(USUBJID,AVISITN,AVISIT)

direct_name_dict <- direct_map %>%
  filter(ARD_COLUMN %in% names(ard)) %>%
  group_by(PARAMCD) %>%
  summarise(DATA_SOURCE = "DM", RESULT_TYPE = "DIRECT_COLUMN",
            ARD_COLUMN = collapse_unique(ARD_COLUMN), .groups = "drop")
full_name_dict <- bind_rows(ard_name_dict, direct_name_dict)
write_csv(full_name_dict, file.path(output_dir, "10_ard_column_dictionary.csv"), na = "")

write_csv(
  ard,
  file.path(output_dir,paste0("05_",safe_study_id,"_SDTM_based_ARD.csv")),
  na=""
)

# ============================================================
# 13. GAP ANALYSIS
# ============================================================

obs_stats <- if (nrow(trace_long)>0) {
  trace_long %>%
    group_by(PARAMCD) %>%
    summarise(
      N_RECORDS=n(),
      N_SUBJECTS=n_distinct(USUBJID),
      N_VISITS=n_distinct(AVISIT[!is.na(AVISIT)&AVISIT!=""]),
      OBSERVED_UNITS=collapse_unique(UNIT),
      OBSERVED_VISITS=collapse_unique(AVISIT),
      .groups="drop"
    )
} else tibble(
  PARAMCD=character(),N_RECORDS=integer(),N_SUBJECTS=integer(),
  N_VISITS=integer(),OBSERVED_UNITS=character(),OBSERVED_VISITS=character()
)

# Count DM coverage once per target (TRT has several native fields).
# Clinical N_RECORDS counts source records; DM N_RECORDS counts nonmissing ARD rows.
# N_RECORDS_IN_ARD includes eligible source records before duplicate concatenation.
empty_column_stats <- tibble(PARAMCD = character(), COLUMN_NONMISSING_ROWS = integer(),
                             COLUMN_SUBJECTS = integer(), COLUMN_VISITS = integer())
column_stats <- bind_rows(empty_column_stats, map_dfr(direct_params, function(p) {
  cols <- intersect(direct_map$ARD_COLUMN[direct_map$PARAMCD == p], names(ard))
  if (length(cols) == 0L) return(empty_column_stats)
  ok <- Reduce(`|`, lapply(cols, function(nm) {
    x <- as.character(ard[[nm]])
    !is.na(x) & x != ""
  }))
  tibble(PARAMCD = p, COLUMN_NONMISSING_ROWS = sum(ok),
         COLUMN_SUBJECTS = n_distinct(ard$USUBJID[ok]),
         COLUMN_VISITS = n_distinct(ard$AVISIT[ok & !is.na(ard$AVISIT) & ard$AVISIT != ""]))
}))
ard_stats <- ard_trace %>%
  group_by(PARAMCD) %>%
  summarise(N_RECORDS_IN_ARD = n(), N_SUBJECTS_IN_ARD = n_distinct(USUBJID),
            .groups = "drop")
excluded_stats <- excluded_trace %>%
  count(PARAMCD, name = "N_EXCLUDED_FROM_ARD")

gap <- decisions %>%
  left_join(obs_stats,by="PARAMCD") %>%
  left_join(column_stats,by="PARAMCD") %>%
  left_join(ard_stats, by = "PARAMCD") %>%
  left_join(excluded_stats, by = "PARAMCD") %>%
  mutate(
    N_RECORDS=coalesce(N_RECORDS,COLUMN_NONMISSING_ROWS,0L),
    N_SUBJECTS=coalesce(N_SUBJECTS,COLUMN_SUBJECTS,0L),
    N_VISITS=coalesce(N_VISITS,COLUMN_VISITS,0L),
    N_RECORDS_IN_ARD = coalesce(N_RECORDS_IN_ARD, COLUMN_NONMISSING_ROWS, 0L),
    N_SUBJECTS_IN_ARD = coalesce(N_SUBJECTS_IN_ARD, COLUMN_SUBJECTS, 0L),
    N_EXCLUDED_FROM_ARD = coalesce(N_EXCLUDED_FROM_ARD, 0L),
    FINAL_STATUS=case_when(
      DECISION=="OBSERVED_CONFIRMED"&N_RECORDS_IN_ARD>0 ~ "FOUND_OBSERVED",
      DECISION=="OBSERVED_CONFIRMED"&N_RECORDS>0 ~ "MAPPED_VALUES_EXCLUDED_FROM_ARD",
      DECISION=="OBSERVED_CONFIRMED"&N_RECORDS==0 ~ "MAPPED_BUT_NO_VALUES",
      DECISION=="DIRECT_COLUMN"&N_RECORDS>0 ~ "FOUND_DIRECT_COLUMN",
      DECISION=="DIRECT_COLUMN"&N_RECORDS==0 ~ "DIRECT_COLUMN_NO_VALUES",
      DECISION=="ARD_KEY" ~ "ARD_KEY",
      DECISION=="ALIAS_OF_USUBJID" ~ "ALIAS_OF_USUBJID",
      DECISION=="DERIVABLE_OR_REVIEW" ~ "DERIVABLE_OR_REVIEW",
      DECISION=="NOT_IDENTIFIED" ~ "NOT_IDENTIFIED",
      TRUE ~ "REVIEW_REQUIRED"
    )
  ) %>%
  select(
    PARAMCD,DESCRIPTION,FINAL_STATUS,AUTO_TRIAGE,METADATA_TYPE,
    DATASET,CODE_VAR,CODE,LABEL,SCORE,SEMANTIC_OVERLAP,DERIVED_LIKE,
    LEGACY_CODE,FIGARO_SOURCE_HINT,REVIEW_ONLY,AMBIGUOUS,SOURCE_ANALYSIS_LIKE,AVAILABLE_COLUMNS,
    N_SUBJECTS,N_RECORDS,N_VISITS,N_SUBJECTS_IN_ARD,N_RECORDS_IN_ARD,N_EXCLUDED_FROM_ARD,
    OBSERVED_UNITS,OBSERVED_VISITS,
    DECISION_REASON
  )

stopifnot(nrow(gap) == 42L, !anyDuplicated(gap$PARAMCD),
          !anyDuplicated(ard[c("USUBJID", "AVISIT", "AVISITN")]))
write_csv(gap,file.path(output_dir,"01_gap_analysis.csv"),na="")

mapping_used <- gap %>%
  left_join(
    full_name_dict %>% select(PARAMCD, DATA_SOURCE, RESULT_TYPE, ARD_COLUMN),
    by="PARAMCD"
  ) %>%
  mutate(
    INCLUDED_IN_ARD=FINAL_STATUS %in%
      c("FOUND_OBSERVED","FOUND_DIRECT_COLUMN","ARD_KEY","ALIAS_OF_USUBJID")
  )
write_csv(mapping_used,file.path(output_dir,"06_mapping_used_for_ARD.csv"),na="")

review_queue <- gap %>%
  filter(FINAL_STATUS %in%
    c("REVIEW_REQUIRED","DERIVABLE_OR_REVIEW","MAPPED_BUT_NO_VALUES",
      "DIRECT_COLUMN_NO_VALUES","MAPPED_VALUES_EXCLUDED_FROM_ARD","NOT_IDENTIFIED") |
    N_EXCLUDED_FROM_ARD > 0L) %>%
  arrange(desc(SCORE),desc(SEMANTIC_OVERLAP),PARAMCD)
write_csv(review_queue,file.path(output_dir,"07_mapping_review_queue.csv"),na="")

# ============================================================
# 14. VISIT GRID QC
# ============================================================

visit_qc <- visit_grid %>%
  summarise(
    STUDY=study_id,
    GRID_SOURCE=visit_grid_source,
    N_ROWS=n(),
    N_OFF_GRID_TRACE_RECORDS=nrow(off_grid),
    N_UNIT_REVIEW_RECORDS=nrow(unit_review),
    N_SUBJECTS=n_distinct(USUBJID),
    N_VISITS=n_distinct(AVISIT[!is.na(AVISIT)&AVISIT!=""]),
    VISITS=collapse_unique(AVISIT)
  )

write_csv(visit_qc,file.path(output_dir,"09_visit_grid_qc.csv"),na="")

# ============================================================
# 15. CONSOLE SUMMARY
# ============================================================

cat("\n============================================================\n")
cat("UC SDTM -> GAP + TRACEABILITY + ARD V2\n")
cat("============================================================\n")
cat("Study: ",study_id,"\n",sep="")
cat("Visit grid source: ",visit_grid_source,"\n\n",sep="")

print(gap %>% count(FINAL_STATUS,name="N_VARIABLES") %>% arrange(desc(N_VARIABLES)))

cat("\nARD dimensions:\n")
cat("Rows: ",nrow(ard),"\n",sep="")
cat("Columns: ",ncol(ard),"\n",sep="")
cat("Subjects: ",n_distinct(ard$USUBJID),"\n",sep="")

cat("\nAccepted observed TEST variables: ",nrow(test_map),"\n",sep="")
cat("Traceability records: ",nrow(trace_long),"\n",sep="")
cat("Duplicate/multiple-value keys: ",nrow(duplicate_review),"\n",sep="")

cat("\nOutputs:\n")
cat(normalizePath(output_dir),"\n")
cat("  01_gap_analysis.csv\n")
cat("  02_traceability_summary.csv\n")
cat("  03_traceability_long.csv\n")
cat("  04_duplicate_review.csv\n")
cat("  05_",safe_study_id,"_SDTM_based_ARD.csv\n",sep="")
cat("  06_mapping_used_for_ARD.csv\n")
cat("  07_mapping_review_queue.csv\n")
cat("  08_mapping_decisions.csv\n")
cat("  09_visit_grid_qc.csv\n")
cat("  10_ard_column_dictionary.csv\n")
cat("  11_traceability_excluded_from_ARD.csv\n")
