# example8

> # ============================================================
> # 01_map_uc_variables_from_sdtm - UPDATED UC CANDIDATE SCANNER
> # ============================================================
> # Catalog: 42 VOIs from FIGARO UC301 and UC302 (identical lists).
> # Legacy ARD/ADaM suffix codes are discovery hints, NOT proof of SDTM TESTCD.
> # Text matching is discovery only; no analysis-derived endpoint is calculated.
> # This script produces BOTH candidate and overview files required by Script 02.
> 
> suppressPackageStartupMessages({
+   library(haven)
+   library(dplyr)
+   library(purrr)
+   library(stringr)
+   library(tidyr)
+   library(readr)
+   library(tibble)
+ })
> 
> # ----------------------------
> # 1. CONFIGURATION
> # ----------------------------
> # Set the same study ID, SDTM directory and output root in both scripts.
> # Either edit these defaults or use Sys.setenv(...) before source().
> study_id <- Sys.getenv("UC_STUDY_ID", unset = "FIGARO_UC301")
> sdtm_dir <- Sys.getenv("UC_SDTM_DIR", unset =
+   "/domino/datasets/local/clinical-trial-data/SHP647UC301-FIGARO-UC-1/clinical/rawdata/shp647_301")
> output_root <- Sys.getenv("UC_OUTPUT_ROOT", unset = "/mnt")
> if (!dir.exists(output_root) || file.access(output_root, 2) != 0) {
+   output_root <- getwd()
+ }
> safe_study_id <- str_replace_all(study_id, "[^A-Za-z0-9_-]+", "_")
> mapping_dir <- file.path(output_root, paste0(safe_study_id, "_uc_mapping_output"))
> 
> output_dir <- mapping_dir
> if (!dir.exists(sdtm_dir)) stop("SDTM folder does not exist: ", sdtm_dir)
> dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
> 
> # Optional curated file retained for reference only (not auto-applied).
> # Set UC_MAPPING_CONFIG to a reviewed study-specific CSV, if available.
> mapping_config_file <- Sys.getenv("UC_MAPPING_CONFIG", unset = "")
> 
> # ----------------------------
> # 2. CANONICAL UC CATALOG
> # ----------------------------
> # FIGARO_SOURCE_HINT = source of the previously reported ARD value in FIGARO;
> # it is not a mandatory source or verified SDTM code in another study.
> # REVIEW_ONLY = ambiguous/derived target requiring study-specific confirmation.
> voi <- tribble(
+   ~PARAMCD, ~DESCRIPTION, ~LEGACY_CODE, ~TARGET_KIND, ~FIGARO_SOURCE_HINT, ~REVIEW_ONLY,
+   "MAYO", "Mayo Score", NA_character_, "CLINICAL", "QSMS", FALSE,
+   "ENSCORE", "Endoscopy Final Score", NA_character_, "CLINICAL", NA_character_, TRUE,
+   "RBSCORE", "Rectal Bleeding Score", NA_character_, "CLINICAL", "QSMS", FALSE,
+   "SFSCORE", "Stool Frequency Score", NA_character_, "CLINICAL", "QSMS", FALSE,
+   "ENCSCORE", "Endoscopy Central Score", NA_character_, "CLINICAL", "QSMS", FALSE,
+   "ENLSCORE", "Endoscopy Local Score", NA_character_, "CLINICAL", "QSMS", FALSE,
+   "UCEIS", "Total UCEIS Score", "UCEISP", "CLINICAL", NA_character_, FALSE,
+   "BLEED", "Bleeding", "BLEEDP", "CLINICAL", NA_character_, TRUE,
+   "EROS", "Erosions and Ulcers", "EROSP", "CLINICAL", NA_character_, TRUE,
+   "VASC", "Vascular Pattern", "VASCP", "CLINICAL", NA_character_, TRUE,
+   "CRESP", "Clin Resp", "CRESPP", "CLINICAL", NA_character_, TRUE,
+   "HEHL", "Histo-Endo Mucosal Heal", "HEHLP", "CLINICAL", NA_character_, TRUE,
+   "HIHL", "Histological Healing", NA_character_, "CLINICAL", NA_character_, TRUE,
+   "ENHL", "Endoscopic Healing", "ENHLP", "CLINICAL", NA_character_, TRUE,
+   "CREM", "Clin Remiss", "CREMP", "CLINICAL", NA_character_, TRUE,
+   "PMRESP", "Partial Mayo Resp", "PMRESPP", "CLINICAL", NA_character_, TRUE,
+   "ARCHCH", "Architectural Change (Grade 0)", NA_character_, "CLINICAL", "MI", FALSE,
+   "CHRIINF", "Chronic Inflammatory Infiltrate (Grade 1)", NA_character_, "CLINICAL", "MI", FALSE,
+   "EOS", "Eosinophils (10^9/L)", NA_character_, "CLINICAL", "LB", FALSE,
+   "NEUTLP", "Neutrophils Lamina Propria (Grade 2B)", NA_character_, "CLINICAL", NA_character_, FALSE,
+   "NEUTEP", "Neutrophils Epithelium (Grade 3)", NA_character_, "CLINICAL", "MI", FALSE,
+   "CRYPTDES", "Crypt Destruction (Grade 4)", NA_character_, "CLINICAL", "MI", FALSE,
+   "ULCER", "Erosion or Ulceration (Grade 5)", NA_character_, "CLINICAL", "MI", FALSE,
+   "CRP", "C Reactive Protein (mg/L)", "CRPP", "CLINICAL", "LB", FALSE,
+   "CALP", "Fecal Calprotectin (mg/kg)", "CALPPP", "CLINICAL", "LB", FALSE,
+   "CORTBL", "Induction Baseline Corticosteroid Use", NA_character_, "CLINICAL", NA_character_, TRUE,
+   "IBDQTOT", "IBDQ Total Score", NA_character_, "CLINICAL", NA_character_, FALSE,
+   "PGSCORE", "Physician Global Assessment Score", NA_character_, "CLINICAL", "QSPG", FALSE,
+   "MOTEST", "Modified Mayo Score", NA_character_, "CLINICAL", NA_character_, FALSE,
+   "IBREM", "IBDQ Remission", "IBREMP", "CLINICAL", NA_character_, TRUE,
+   "ENNRM", "Endoscopic Normalization", "ENNRMP", "CLINICAL", NA_character_, TRUE,
+   "NANCYHI", "Nancy Histological Index", NA_character_, "CLINICAL", NA_character_, FALSE,
+   "RHI", "Robarts Histopathology Index", NA_character_, "CLINICAL", "MI", FALSE,
+   "GBTOT", "Geboes total score", NA_character_, "CLINICAL", "MI", FALSE,
+   "GBHI", "Geboes high activity subscore", NA_character_, "CLINICAL", NA_character_, TRUE,
+   "GBLO", "Geboes low activity subscore", NA_character_, "CLINICAL", NA_character_, TRUE,
+   "TRT", "Treatment Arm", NA_character_, "TREATMENT", "DM", FALSE,
+   "AGE", "Age", NA_character_, "DIRECT", "DM", FALSE,
+   "SEX", "Sex", NA_character_, "DIRECT", "DM", FALSE,
+   "RACE", "Race", NA_character_, "DIRECT", "DM", FALSE,
+   "COUNTRY", "Country", NA_character_, "DIRECT", "DM", FALSE,
+   "ETHNIC", "Ethnicity", NA_character_, "DIRECT", "DM", FALSE
+ )
> stopifnot(nrow(voi) == 42L, !anyDuplicated(voi$PARAMCD))
> 
> aliases <- tribble(
+   ~PARAMCD, ~ALIAS,
+   "MAYO", "total mayo",
+   "ENSCORE", "endoscopy outcome",
+   "RBSCORE", "rectal bleeding",
+   "SFSCORE", "stool frequency",
+   "ENCSCORE", "central read endoscopy",
+   "ENCSCORE", "endoscopy central reading",
+   "ENLSCORE", "site entered endoscopy",
+   "ENLSCORE", "endoscopy local reading",
+   "UCEIS", "uceis",
+   "UCEIS", "ulcerative colitis endoscopic index of severity",
+   "UCEIS", "total uceis score",
+   "BLEED", "bleeding",
+   "EROS", "erosion ulcer",
+   "VASC", "vascular pattern",
+   "CRESP", "clinical response responder",
+   "CRESP", "clinical response",
+   "HEHL", "histo endo mucosal heal",
+   "HEHL", "histo endoscopic mucosal healing",
+   "HIHL", "histo healing",
+   "HIHL", "histological healing",
+   "ENHL", "endoscopic healing",
+   "CREM", "clinical remission",
+   "PMRESP", "partial mayo response",
+   "ARCHCH", "architectural change",
+   "CHRIINF", "chronic inflammatory infiltrate",
+   "EOS", "eosinophils",
+   "NEUTLP", "lamina propria neutrophils",
+   "NEUTEP", "neutrophils epithelium",
+   "CRYPTDES", "crypt destruction",
+   "ULCER", "erosion ulceration",
+   "CRP", "c reactive protein crp",
+   "CRP", "c reactive protein",
+   "CRP", "crp",
+   "CALP", "fecal calprotectin calpro",
+   "CALP", "calprotectin",
+   "CALP", "faecal calprotectin",
+   "CALP", "fecal calprotectin",
+   "CORTBL", "corticosteroid",
+   "IBDQTOT", "ibdq",
+   "PGSCORE", "physician global assessment",
+   "MOTEST", "modified mayo",
+   "IBREM", "ibdq remission",
+   "ENNRM", "endoscopic normalization",
+   "NANCYHI", "nancy histological index",
+   "RHI", "robarts histopathology index",
+   "RHI", "robarts histological index",
+   "GBTOT", "total geboes",
+   "GBTOT", "geboes total",
+   "GBTOT", "geboes score",
+   "GBHI", "geboes high activity",
+   "GBLO", "geboes low activity",
+   "TRT", "treatment arm",
+   "TRT", "planned arm",
+   "TRT", "actual arm"
+ )
> 
> # Preserve planned/actual and period-specific fields separately.
> # Standard SDTM DM: ARM/ARMCD/ACTARM/ACTARMCD.
> # Period-level fields are retained only if physically present in DM; never inferred.
> treatment_columns <- c("ARM", "ARMCD", "ACTARM", "ACTARMCD",
+                        "TRT", "TRT01P", "TRT01A", "TRT02P", "TRT02A")
> 
> 
> normalize_text <- function(x) {
+   x <- coalesce(as.character(x), "")
+   x %>% str_to_lower() %>%
+     str_replace_all("[^a-z0-9]+", " ") %>% str_squish()
+ }
> 
> # ----------------------------
> # 3. READ AND INVENTORY SDTM
> # ----------------------------
> # Remove stale completion marker before scanning; Script 02 requires it.
> manifest_file <- file.path(output_dir, "00_mapping_run_manifest.csv")
> if (file.exists(manifest_file)) unlink(manifest_file)
> 
> xpt_files <- list.files(sdtm_dir, pattern = "\.xpt$", full.names = TRUE, ignore.case = TRUE)
Error: '\.' is an unrecognized escape in character string starting ""\."
> if (length(xpt_files) == 0) stop("No XPT files found in: ", sdtm_dir)
Error: object 'xpt_files' not found
> dataset_names <- toupper(tools::file_path_sans_ext(basename(xpt_files)))
Error in basename(xpt_files) : object 'xpt_files' not found
> if (anyDuplicated(dataset_names)) stop("Duplicate XPT dataset names found.")
Error in anyDuplicated(dataset_names) : object 'dataset_names' not found
> 
> safe_read_xpt <- function(path) {
+   tryCatch({
+     df <- read_xpt(path)
+     names(df) <- toupper(names(df))
+     df
+   }, error = function(e) {
+     warning("Could not read ", basename(path), ": ", conditionMessage(e))
+     NULL
+   })
+ }
> sdtm <- set_names(map(xpt_files, safe_read_xpt), dataset_names)
Error in map(xpt_files, safe_read_xpt) : object 'xpt_files' not found
> failed <- names(sdtm)[map_lgl(sdtm, is.null)]
Error: object 'sdtm' not found
> sdtm <- compact(sdtm)
Error in map_lgl(.x, .p, ...) : object 'sdtm' not found
> if (length(sdtm) == 0) stop("No readable XPT datasets.")
Error: object 'sdtm' not found
> 
> inventory <- imap_dfr(sdtm, function(df, nm) {
+   tibble(DATASET = nm, N_ROWS = nrow(df), N_COLS = ncol(df),
+          VARIABLES = paste(names(df), collapse = " | "), READ_STATUS = "READ")
+ })
Error in map2(.x, .y, .f, ...) : object 'sdtm' not found
> if (length(failed) > 0) {
+   inventory <- bind_rows(inventory, tibble(DATASET = failed, READ_STATUS = "READ_FAILED"))
+ }
Error: object 'failed' not found
> write_csv(inventory, file.path(output_dir, "01_sdtm_inventory.csv"), na = "")
Error in is.data.frame(x) : object 'inventory' not found
> 
> # ----------------------------
> # 4. SEARCHABLE METADATA: TEST, SUPP AND DIRECT COLUMN
> # ----------------------------
> empty_metadata <- tibble(
+   METADATA_TYPE = character(), DATASET = character(), CODE_VAR = character(),
+   CODE = character(), LABEL_VAR = character(), LABEL = character()
+ )
> extract_metadata <- function(df, dataset) {
+   nms <- names(df)
+   out <- list()
+   for (tc in nms[str_detect(nms, "TESTCD$")]) {
+     test_var <- str_replace(tc, "TESTCD$", "TEST")
+     out[[length(out) + 1L]] <- tibble(
+       METADATA_TYPE = "TEST", DATASET = dataset, CODE_VAR = tc,
+       CODE = as.character(df[[tc]]),
+       LABEL_VAR = if (test_var %in% nms) test_var else NA_character_,
+       LABEL = if (test_var %in% nms) as.character(df[[test_var]]) else rep(NA_character_, nrow(df))
+     ) %>% filter(!is.na(CODE), str_trim(CODE) != "") %>% distinct()
+   }
+   if (all(c("QNAM", "QLABEL") %in% nms)) {
+     out[[length(out) + 1L]] <- tibble(
+       METADATA_TYPE = "SUPP", DATASET = dataset, CODE_VAR = "QNAM",
+       CODE = as.character(df$QNAM), LABEL_VAR = "QLABEL", LABEL = as.character(df$QLABEL)
+     ) %>% filter(!is.na(CODE), str_trim(CODE) != "") %>% distinct()
+   }
+   if (dataset == "DM") {
+     column_label <- function(nm) {
+       z <- attr(df[[nm]], "label", exact = TRUE)
+       if (is.null(z) || length(z) != 1L || is.na(z)) nm else as.character(z)
+     }
+     out[[length(out) + 1L]] <- tibble(
+       METADATA_TYPE = "COLUMN", DATASET = dataset, CODE_VAR = nms,
+       CODE = nms, LABEL_VAR = NA_character_, LABEL = map_chr(nms, column_label)
+     )
+   }
+   bind_rows(empty_metadata, bind_rows(out))
+ }
> 
> # Remove an instrument prefix only when it is also the start of the source
> # TESTCD (e.g. MS01-Total Mayo Score / MS0107). Retain raw LABEL for audit.
> clean_search_label <- function(code, label) {
+   label <- coalesce(label, "")
+   instrument <- str_match(label, "^([A-Za-z0-9]+)[-:]\\s*")[, 2]
+   matched <- !is.na(instrument) & startsWith(toupper(code), toupper(coalesce(instrument, "")))
+   if_else(matched, str_remove(label, "^[A-Za-z0-9]+[-:]\\s*"), label)
+ }
> metadata <- bind_rows(empty_metadata, imap_dfr(sdtm, extract_metadata)) %>%
+   mutate(SEARCH_TEXT = normalize_text(clean_search_label(CODE, LABEL)))
Error in map2(.x, .y, .f, ...) : object 'sdtm' not found
> write_csv(metadata, file.path(output_dir, "02_sdtm_test_metadata.csv"), na = "")
Error in is.data.frame(x) : object 'metadata' not found
> 
> # ----------------------------
> # 5. CANDIDATES AND BEST-CANDIDATE OVERVIEW
> # ----------------------------
> # Score each phrase separately (not one concatenated bag of all aliases).
> # The score is token Dice similarity (precision and recall), not a probability of equivalence.
> token_score <- function(term, candidate) {
+   a <- unique(str_split(term, " ")[[1]])
+   b <- unique(str_split(candidate, " ")[[1]])
+   a <- a[nchar(a) >= 3]
+   b <- b[nchar(b) >= 3]
+   if (length(a) == 0 || length(b) == 0) return(0)
+   2 * length(intersect(a, b)) / (length(a) + length(b))
+ }
> 
> empty_candidates <- tibble(
+   PARAMCD = character(), DESCRIPTION = character(), METADATA_TYPE = character(),
+   DATASET = character(), CODE_VAR = character(), CODE = character(),
+   LABEL_VAR = character(), LABEL = character(), SCORE = double(),
+   EXACT_CODE_MATCH = logical(), LEGACY_CODE_MATCH = logical(),
+   DIRECT_MATCH = logical(), CANDIDATE_RANK = integer()
+ )
> 
> rank_candidates <- function(i) {
+   p <- voi$PARAMCD[[i]]
+   description <- voi$DESCRIPTION[[i]]
+   legacy <- voi$LEGACY_CODE[[i]]
+   kind <- voi$TARGET_KIND[[i]]
+   if (kind %in% c("DIRECT", "TREATMENT")) {
+     wanted <- if (kind == "TREATMENT") treatment_columns else p
+     z <- metadata %>%
+       filter(METADATA_TYPE == "COLUMN", DATASET == "DM", CODE %in% wanted) %>%
+       mutate(SCORE = 1, EXACT_CODE_MATCH = CODE == p,
+              LEGACY_CODE_MATCH = FALSE, DIRECT_MATCH = TRUE,
+              ORDER = match(CODE, wanted)) %>%
+       arrange(ORDER) %>% select(-ORDER)
+   } else {
+     phrases <- unique(normalize_text(c(description, p, aliases$ALIAS[aliases$PARAMCD == p])))
+     z <- metadata %>% filter(METADATA_TYPE %in% c("TEST", "SUPP")) %>%
+       mutate(
+         SCORE = map_dbl(SEARCH_TEXT, function(candidate) {
+           max(map_dbl(phrases, ~token_score(.x, candidate)))
+         }),
+         EXACT_CODE_MATCH = toupper(CODE) == p,
+         LEGACY_CODE_MATCH = !is.na(legacy) & toupper(CODE) == legacy,
+         DIRECT_MATCH = FALSE
+       ) %>%
+       filter(EXACT_CODE_MATCH | LEGACY_CODE_MATCH | SCORE > 0) %>%
+       arrange(desc(EXACT_CODE_MATCH), desc(LEGACY_CODE_MATCH), desc(SCORE),
+               desc(METADATA_TYPE == "TEST"), DATASET, CODE_VAR, CODE, LABEL)
+   }
+   z %>%
+     mutate(PARAMCD = p, DESCRIPTION = description, CANDIDATE_RANK = row_number()) %>%
+     select(all_of(names(empty_candidates)))
+ }
> 
> # Keep full ranked candidates in memory for ambiguity assessment;
> # retain all exact/legacy/direct matches in addition to the top 12 for review.
> all_candidates <- bind_rows(empty_candidates, map_dfr(seq_len(nrow(voi)), rank_candidates))
 Error in filter(., METADATA_TYPE %in% c("TEST", "SUPP")) : 
  object 'metadata' not found > candidates <- all_candidates %>%
+   filter(CANDIDATE_RANK <= 12L | EXACT_CODE_MATCH | LEGACY_CODE_MATCH | DIRECT_MATCH)
Error in filter(., CANDIDATE_RANK <= 12L | EXACT_CODE_MATCH | LEGACY_CODE_MATCH |  : 
  object 'all_candidates' not found
> 
> write_csv(candidates, file.path(output_dir, "03_mapping_candidates_automatic.csv"), na = "")
Error in is.data.frame(x) : object 'candidates' not found
> 
> best <- all_candidates %>%
+   group_by(PARAMCD) %>%
+   mutate(
+     # More than one equally plausible source/label must not be auto-extracted.
+     BEST_TIER = case_when(EXACT_CODE_MATCH ~ 3L, LEGACY_CODE_MATCH ~ 2L, TRUE ~ 1L),
+     TIED_WITH_BEST = BEST_TIER == first(BEST_TIER) &
+       (BEST_TIER > 1L | abs(SCORE - first(SCORE)) < 1e-8),
+     AUTO_AMBIGUOUS = !first(DIRECT_MATCH) & sum(TIED_WITH_BEST) > 1L,
+     AUTO_AVAILABLE_COLUMNS = if (isTRUE(first(DIRECT_MATCH))) paste(CODE, collapse = " | ") else NA_character_
+   ) %>%
+   slice_head(n = 1L) %>%
+   ungroup() %>%
+   transmute(
+     PARAMCD, AUTO_METADATA_TYPE = METADATA_TYPE, AUTO_DATASET = DATASET,
+     AUTO_CODE_VAR = CODE_VAR, AUTO_CODE = CODE, AUTO_LABEL_VAR = LABEL_VAR,
+     AUTO_LABEL = LABEL, AUTO_SCORE = SCORE, AUTO_EXACT_CODE_MATCH = EXACT_CODE_MATCH,
+     AUTO_LEGACY_CODE_MATCH = LEGACY_CODE_MATCH, AUTO_AMBIGUOUS, AUTO_AVAILABLE_COLUMNS,
+     AUTO_TRIAGE = case_when(
+       DIRECT_MATCH ~ "DIRECT_COLUMN_CANDIDATE",
+       EXACT_CODE_MATCH ~ "EXACT_CODE_MATCH",
+       LEGACY_CODE_MATCH ~ "LEGACY_CODE_CANDIDATE",
+       SCORE >= 0.75 & METADATA_TYPE == "TEST" ~ "STRONG_TEXT_CANDIDATE",
+       TRUE ~ "TEXT_CANDIDATE"
+     )
+   )
Error in group_by(., PARAMCD) : object 'all_candidates' not found
> 
> overview <- voi %>%
+   left_join(best, by = "PARAMCD") %>%
+   mutate(
+     AUTO_TRIAGE = coalesce(AUTO_TRIAGE, "NO_AUTOMATIC_CANDIDATE"),
+     AUTO_EXACT_CODE_MATCH = coalesce(AUTO_EXACT_CODE_MATCH, FALSE),
+     AUTO_LEGACY_CODE_MATCH = coalesce(AUTO_LEGACY_CODE_MATCH, FALSE),
+     AUTO_AMBIGUOUS = coalesce(AUTO_AMBIGUOUS, FALSE)
+   )
Error in is.data.frame(y) : object 'best' not found
> stopifnot(nrow(overview) == 42L, !anyDuplicated(overview$PARAMCD))
Error in nrow(overview) : object 'overview' not found
> write_csv(overview, file.path(output_dir, "04_mapping_overview_best_candidate.csv"), na = "")
Error in is.data.frame(x) : object 'overview' not found
> 
> if (nzchar(mapping_config_file)) {
+   if (!file.exists(mapping_config_file)) stop("Curated configuration not found: ", mapping_config_file)
+   curated <- read_csv(mapping_config_file, show_col_types = FALSE)
+   write_csv(curated, file.path(output_dir, "04_mapping_reviewed_current.csv"), na = "")
+   if ("STATUS" %in% names(curated)) {
+     write_csv(count(curated, STATUS, name = "N_VARIABLES"),
+               file.path(output_dir, "05_mapping_status_summary.csv"), na = "")
+   }
+ }
> 
> # Written last: confirms that both required outputs were built for this study.
> write_csv(tibble(
+   STUDY_ID = study_id, SDTM_DIR = normalizePath(sdtm_dir), CATALOG_VERSION = "FIGARO_UC_42",
+   N_VOI = nrow(voi), N_XPT_READ_FAILED = length(failed)
+ ), manifest_file, na = "")
Error in eval_tidy(xs[[j]], mask) : object 'failed' not found
> 
> cat("\nStudy: ", study_id, "\n", sep = "")

Study: FIGARO_UC301
> print(count(overview, AUTO_TRIAGE, name = "N_VARIABLES"))
Error in count(overview, AUTO_TRIAGE, name = "N_VARIABLES") : 
  object 'overview' not found
> cat("\nDone. Mapping output: ", normalizePath(output_dir), "\n", sep = "")

Done. Mapping output: /mnt/FIGARO_UC301_uc_mapping_output


