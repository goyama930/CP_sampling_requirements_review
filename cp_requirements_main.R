# =============================================================================
# How much recording is enough? Requirements for reliably measuring canonical
# proportion from longform child-centered recordings: main-text analyses,
# figures, tables
# =============================================================================
# Set the paths in the "Paths" block below.
# The input data are not distributed with this code (see the paper's data
# availability statement).
#
# Outputs are written under PROJECT_ROOT/05_Output:
#   main_table/Tables     repeatability, correlation, prediction by design
#   final_checks/Tables   accuracy, prediction by visit, tolerances, sample
#   paper/                main-text figures (Figures 1-5) and tables; table files
#                         hold only the tabular part, for \input in the manuscript
# The workspace is saved at the end for cp_requirements_supplement.R.
# Resampling is seeded, so a rerun reproduces the reported values.
# =============================================================================

# ---- Paths -------------------------------------------------------------------
# 1. Output folder and input files
PROJECT_ROOT    <- "path/to/project"                         # outputs go in PROJECT_ROOT/05_Output
ALG_OUTPUT_DIR  <- "path/to/alg_output"                      # <corpus>/.../*_babar.csv and *_sm.csv
SUMMARY_FILE    <- "path/to/all_phonological_measures.csv"   # one row per recording
SCORES_TP1_FILE <- "path/to/participantinfo_tp1.csv"         # LearningtoTalk test scores by visit
SCORES_TP2_FILE <- "path/to/participantinfo_tp2.csv"
SCORES_TP3_FILE <- "path/to/participantinfo_tp3.csv"

# 2. Sleep predictions (*_cds_time.csv), one folder per corpus. Each folder is
# searched recursively, so it can be the corpus's top sleep folder. A corpus can
# have more than one folder if SLEEP_DIRS is written as a list:
# list(Bergelson = c("folder 1", "folder 2"), ...).
SLEEP_DIRS <- c(
  Soundscape = "path/to/Soundscape/sleep",
  FauseyTrio = "path/to/FauseyTrio/sleep",
  VOCEYE     = "path/to/VOCEYE/sleep",
  CougarNH   = "path/to/CougarNH/sleep",
  DavisKean  = "path/to/DavisKean/sleep",
  Bergelson  = "path/to/Bergelson/sleep",
  SanJoaquin = "path/to/SanJoaquin/sleep",
  OPTO       = "path/to/OPTO/sleep")

missing_paths <- c(
  Filter(Negate(dir.exists), c(PROJECT_ROOT = PROJECT_ROOT, ALG_OUTPUT_DIR = ALG_OUTPUT_DIR, unlist(SLEEP_DIRS))),
  Filter(Negate(file.exists), c(SUMMARY_FILE = SUMMARY_FILE, SCORES_TP1_FILE = SCORES_TP1_FILE,
                                SCORES_TP2_FILE = SCORES_TP2_FILE, SCORES_TP3_FILE = SCORES_TP3_FILE)))
if (length(missing_paths))
  stop("Not found (check the Paths block):\n",
       paste0("  ", names(missing_paths), ": ", missing_paths, collapse = "\n"), call. = FALSE)

library(tidyverse)
library(purrr)
library(patchwork)
library(scales)
library(ggbeeswarm)

set.seed(42)

# ---- Settings ----------------------------------------------------------------
SCORE_CORPUS <- "Soundscape"

SCORE_ID_CANDIDATES <- c("child_id","childid","participant_id","participantid",
                         "participant","subject_id","subject","subj","id",
                         "record_id","sub","sub_id")
SCORE_ID_FORCE <- "ResearchID"
USE_MATERNAL_ED  <- TRUE
MATED_SOURCE_COL <- "Maternal_Education_Level"

SCORE_COL_PATTERNS  <- list(gfta_standard = "gfta",
                            ppvt_standard = "ppvt",
                            evt_standard  = "evt")
SCORE_PREFER        <- c("standard","_ss","ss","stand")

TAG_NONPRIMARY_STRATEGY <- TRUE

EXCLUDE_ROMEO_R <- TRUE

TH_CORPORA <- c("Soundscape", "FauseyTrio", "VOCEYE", "CougarNH",
                "DavisKean", "Bergelson", "SanJoaquin", "OPTO")

EXCLUDE_BAD_RECORDINGS <- TRUE
BAD_RECORDINGS <- tibble::tribble(
  ~child_id,          ~recording_id, ~reason,
  "FauseyTrio_I069",  "001104",  "large dead space mid-recording",
  "FauseyTrio_Q876",  "000904",  "dead space from ~40 min to ~11 h",
  "CougarNH_RH29",    "020117",  "mostly empty recording",
  "CougarNH_S1SJ",    "030722",  "audible speech not captured by classifier",
  "Soundscape_081L",  "TP1",     "drops very quiet partway; speech not captured",
  "Soundscape_646L",  "TP1",     "mostly empty after ~3 h",
  "Soundscape_022L",  "TP1",     "mostly empty; recorder likely not in vest",
  "Soundscape_059L",  "TP1",     "audible speech not captured by classifier",
  "Soundscape_630L",  "TP1",     "recorder likely not in vest; nothing audible",
  "DavisKean_1015",   "040002",  "recording ends early",
  "DavisKean_1029",   "040919",  "under 6 h; recorder removed from child",
  "DavisKean_1001",   "040127",  "too quiet; basically empty",
  "DavisKean_1035",   "040529",  "under 6 h plus recording faults"
)

STOP_ON_MISSING_CHILDREN <- TRUE

RECORDING_STRATEGY <- "first"

TARGET_AGE_MONTHS  <- 36

REF_EPSILON     <- 0.10
N_BOOT          <- 500
PASS_TARGET     <- 0.90
CORR_THRESHOLD  <- 0.90

N_VALUES       <- c(10, 25, 50, 75, 100, 150, 200, 300, 500, 750, 1000)

AGE_BREAKS <- c(3, 6, 9, 12, 24, 36, 48, 72)
AGE_LABELS <- c("3-6mo", "6-9mo", "9-12mo", "12-24mo", "24-36mo", "36-48mo", "48-72mo")

APPLY_CP_CORRECTION  <- TRUE
CP_CORRECTION_RECALL <- 0.769
CP_CONTAM_P <- c(FEM = 0.077, MAL = 0.013, OCH = 0.051, OVL = 0.090)
CP_CONTAM_R <- c(FEM = 1.00,  MAL = 1.00,  OCH = 0.80,  OVL = 0.90)
CP_CONTAM_SUBTRACT <- sum(CP_CONTAM_P * CP_CONTAM_R)

output_suffix <- function() {
  if (isTRUE(TAG_NONPRIMARY_STRATEGY) && RECORDING_STRATEGY != "first")
    paste0("_", RECORDING_STRATEGY) else ""
}

save_csv <- function(df, name) {
  fname <- file.path(TABLE_DIR, paste0(name, output_suffix(), ".csv"))
  write_csv(df, fname)
  invisible(fname)
}

CACHE_DIR  <- file.path(PROJECT_ROOT, "05_Output", "cache")
OUTPUT_DIR <- file.path(PROJECT_ROOT, "05_Output", "main_table")
TABLE_DIR  <- file.path(OUTPUT_DIR, "Tables")
for (.d in c(CACHE_DIR, OUTPUT_DIR, TABLE_DIR))
  dir.create(.d, showWarnings = FALSE, recursive = TRUE)
rm(.d)

USE_CACHE  <- TRUE
CACHE_FILE <- file.path(CACHE_DIR, "analysis_inputs.rds")

N_GRID_CONSEC <- c(2, 3, 5, 7, 10, 25, 50, 75, 100, 125, 150, 200, 250, 300,
                   350, 400, 500, 600)
MIN_RATIO     <- 2
MIN_N_CELL    <- 10
N_BOOT_CONSEC <- N_BOOT
SEED_CONSEC   <- 20261006

set.seed(SEED_CONSEC)

if (isTRUE(USE_CACHE) && file.exists(CACHE_FILE)) {
  cat("\nLoading cached inputs from", CACHE_FILE, "\n",
      "(set USE_CACHE <- FALSE to rebuild from the raw files)\n")
  list2env(readRDS(CACHE_FILE), envir = environment())
} else {

# ---- 1. Segment files and canonical labels -----------------------------------
cat("=== SECTION 1: LOADING DATA ===\n")
cat("Strategy:", RECORDING_STRATEGY, "\n\n")

COLS_NEEDED <- c("child_id", "corpus", "CHN_seg_id",
                 "seg_onset_s", "seg_offset_s",
                 "sm_classification", "recording_filename",
                 "manner_classes", "has_phonemes", "n_phonemes")

summary_df <- read_csv(SUMMARY_FILE,
                       show_col_types = FALSE,
                       col_types = cols(child_id = col_character(),
                                        .default  = col_guess()))

summary_th <- summary_df %>%
  filter(corpus %in% TH_CORPORA, DHH == 0) %>%
  mutate(
    recording_id = str_extract(timepoint, "[^_]+$"),
    child_id     = paste(corpus, as.character(child_id), sep = "_")
  )

cat("Summary rows (TH only):", nrow(summary_th), "\n")
cat("Unique TH children in summary:", n_distinct(summary_th$child_id), "\n\n")

if (isTRUE(EXCLUDE_ROMEO_R)) {
  n_all <- n_distinct(summary_th$child_id)
  n_r   <- summary_th %>%
    filter(str_detect(child_id, "^Soundscape_\\d+R$")) %>%
    distinct(child_id) %>% nrow()
  summary_th <- summary_th %>%
    filter(!str_detect(child_id, "^Soundscape_\\d+R$"))
  cat("Excluded Romeo 'R' cohort:", n_r, "Soundscape children dropped |",
      n_distinct(summary_th$child_id), "of", n_all, "TH children retained",
      "(L-only Learning-to-Talk).\n\n")
}

if (!"cbr_lavechin" %in% names(summary_th))
  stop("cbr_lavechin not found in ", basename(SUMMARY_FILE),
       " - this script uses the BabAR CBR, not SM canonical_proportion.")

valid_child_ids <- summary_th %>% distinct(child_id)

load_babar_file <- function(filepath, corpus) {
  tryCatch({
    df <- read_csv(filepath, show_col_types = FALSE,
                   col_select = any_of(c(COLS_NEEDED,
                                         "age_months",
                                         "chronological_age")))
    df %>%
      mutate(
        across(any_of(c("child_id", "CHN_seg_id",
                        "sm_classification", "recording_filename",
                        "manner_classes")),
               as.character),
        across(any_of(c("seg_onset_s", "seg_offset_s",
                        "age_months", "chronological_age",
                        "has_phonemes", "n_phonemes")),
               ~ suppressWarnings(as.numeric(.))),
        recording_id = str_split(basename(filepath), "_")[[1]][2],
        child_id_from_file = str_split(basename(filepath), "_")[[1]][1],
        corpus_label = corpus
      )
  }, error = function(e) {
    cat("  Error reading:", basename(filepath), "\n")
    NULL
  })
}

cat("Finding babar files...\n")
all_babar_files <- map_dfr(TH_CORPORA, function(corp) {
  files <- list.files(file.path(ALG_OUTPUT_DIR, corp),
                      pattern    = "_babar\\.csv$",
                      recursive  = TRUE,
                      full.names = TRUE)
  tibble(corpus = corp, filepath = files)
})

cat("Files found per corpus:\n")
all_babar_files %>% count(corpus) %>% print()
cat("Total:", nrow(all_babar_files), "files\n\n")

cat("Loading files (this may take a few minutes)...\n")

babar_raw <- all_babar_files %>%
  pmap_dfr(~ load_babar_file(..2, ..1)) %>%
  rename(any_of(c(chronological_age = "age_months")))

.valid <- valid_child_ids$child_id
babar_raw <- babar_raw %>%
  mutate(
    .key_infile = paste(corpus_label, as.character(child_id), sep = "_"),
    .key_fname  = paste(corpus_label, as.character(child_id_from_file), sep = "_"),
    .infile_ok  = .key_infile %in% .valid,
    .fname_ok   = .key_fname  %in% .valid,
    .repaired   = !.infile_ok & .fname_ok,
    child_id    = if_else(.repaired, .key_fname, .key_infile)
  )

.rep <- babar_raw %>%
  filter(corpus_label %in% TH_CORPORA) %>%
  group_by(corpus_label) %>%
  summarise(
    segs_repaired      = sum(.repaired),
    children_repaired  = n_distinct(child_id[.repaired]),
    children_unresolved = n_distinct(.key_infile[!.infile_ok & !.fname_ok]),
    .groups = "drop"
  ) %>%
  filter(segs_repaired > 0 | children_unresolved > 0)

.garbage <- sum(!babar_raw$corpus_label %in% TH_CORPORA)
if (.garbage > 0)
  cat("\n  [", .garbage, " rows have a corpus_label outside TH_CORPORA -",
      " malformed-CSV garbage, removed later at Step 1f]\n", sep = "")

if (nrow(.rep) > 0) {
  cat("\nJOIN-KEY REPAIR (in-file child_id did not match; used filename):\n")
  print(as.data.frame(.rep))
  cat("  'children_unresolved' matched NEITHER source - these are dropped.\n")
  cat("  EXPECTED for Soundscape: ~73 = the 71 Romeo (###R) children, which are\n")
  cat("  excluded from summary_th by design and so match neither key, plus the\n")
  cat("  ~2 children present as files but absent from the summary file\n")
  cat("  (244 by filename vs 243 summary rows). Not a problem.\n")
} else {
  cat("\nJOIN-KEY REPAIR: none needed - all in-file child_ids resolved.\n")
}

babar_all <- babar_raw %>%
  select(-.key_infile, -.key_fname, -.infile_ok, -.fname_ok, -.repaired,
         -any_of("child_id_from_file")) %>%
  semi_join(valid_child_ids, by = "child_id")
rm(babar_raw, .valid, .rep)

cat("\nAfter initial load:\n")
cat("Total segments:", nrow(babar_all), "\n")
cat("Unique children:", n_distinct(babar_all$child_id), "\n")
cat("Unique recordings:", n_distinct(
  paste(babar_all$child_id, babar_all$recording_id)), "\n")

load_summary <- babar_all %>%
  group_by(corpus_label) %>%
  summarise(n_children   = n_distinct(child_id),
            n_recordings = n_distinct(paste(child_id, recording_id)),
            .groups = "drop") %>%
  left_join(
    summary_th %>%
      group_by(corpus) %>%
      summarise(expected_children = n_distinct(child_id), .groups = "drop"),
    by = c("corpus_label" = "corpus")
  ) %>%
  mutate(missing = expected_children - n_children)

cat("\nPer-corpus load summary:\n")
print(load_summary)

missing_children <- valid_child_ids %>%
  anti_join(babar_all %>% distinct(child_id), by = "child_id")

if (nrow(missing_children) > 0) {
  cat("\nWarning:", nrow(missing_children),
      "children missing - checking for newly synced files...\n")
  
  missing_by_corpus <- missing_children %>%
    mutate(
      corpus_label = str_extract(child_id, paste(TH_CORPORA, collapse = "|")),
      raw_id       = str_remove(child_id, paste0(corpus_label, "_"))
    )
  
  missing_corpora <- unique(missing_by_corpus$corpus_label)
  
  new_files <- map_dfr(missing_corpora, function(corp) {
    missing_ids <- missing_by_corpus %>%
      filter(corpus_label == corp) %>%
      pull(raw_id)
    
    files <- list.files(file.path(ALG_OUTPUT_DIR, corp),
                        pattern    = "_babar\\.csv$",
                        recursive  = TRUE,
                        full.names = TRUE)
    
    files_filtered <- files[str_detect(files,
                                       paste(missing_ids, collapse = "|"))]
    tibble(corpus = corp, filepath = files_filtered)
  })
  
  if (nrow(new_files) > 0) {
    cat("Found", nrow(new_files), "new files to load...\n")
    
    .valid2 <- valid_child_ids$child_id
    new_babar <- new_files %>%
      pmap_dfr(~ load_babar_file(..2, ..1)) %>%
      rename(any_of(c(chronological_age = "age_months"))) %>%
      mutate(
        .k_in = paste(corpus_label, as.character(child_id), sep = "_"),
        .k_fn = paste(corpus_label, as.character(child_id_from_file), sep = "_"),
        child_id = if_else(!(.k_in %in% .valid2) & (.k_fn %in% .valid2),
                           .k_fn, .k_in)
      ) %>%
      select(-.k_in, -.k_fn, -any_of("child_id_from_file")) %>%
      semi_join(valid_child_ids, by = "child_id")
    rm(.valid2)
    
    babar_all <- bind_rows(babar_all, new_babar)
    cat("Added", n_distinct(new_babar$child_id), "children from top-up\n")
  } else {
    cat("No new files found - these children may not be synced yet.\n")
    cat("Corpora with missing children:", paste(missing_corpora, collapse = ", "), "\n")
  }
  
  cat("\nAfter top-up:\n")
  cat("Unique children:", n_distinct(babar_all$child_id), "\n")
  cat("Still missing:", nrow(missing_children) -
        nrow(missing_children %>%
               semi_join(babar_all %>% distinct(child_id),
                         by = "child_id")), "children\n")
} else {
  cat("\nAll", n_distinct(babar_all$child_id), "expected children loaded\n")
}

.still_missing <- valid_child_ids %>%
  anti_join(babar_all %>% distinct(child_id), by = "child_id")

if (nrow(.still_missing) > 0) {
  .by_corp <- .still_missing %>%
    mutate(corpus = str_extract(child_id, paste(TH_CORPORA, collapse = "|"))) %>%
    count(corpus, name = "missing_children")
  cat("\n", nrow(.still_missing),
      " children in summary_th have NO segments after load + top-up\n", sep = "")
  print(as.data.frame(.by_corp))
  cat("  First 15: ", paste(head(.still_missing$child_id, 15), collapse = ", "),
      "\n", sep = "")
  cat("  Check, in order:\n")
  cat("   1. do _babar.csv files exist for them?\n")
  cat("   2. does the in-file child_id match the filename? (the 100L+ bug)\n")
  if (isTRUE(STOP_ON_MISSING_CHILDREN))
    stop("Unexplained child loss - see the table above. Set ",
         "STOP_ON_MISSING_CHILDREN <- FALSE to proceed anyway.")
} else {
  cat("\nEvery child in summary_th has segments - no silent loss.\n")
}
rm(.still_missing)

n_before <- nrow(babar_all)
babar_all <- babar_all %>%
  filter(sm_classification %in%
           c("Canonical", "Non-Canonical", "Crying", "Laughing", "Junk"))
n_dropped <- n_before - nrow(babar_all)

cat("\nDropped", n_dropped, "rows with invalid sm_classification",
    "(", round(100 * n_dropped / n_before, 4), "% of total)\n")

cat("\nSM classification counts (valid labels only):\n")
babar_all %>%
  count(sm_classification, sort = TRUE) %>%
  print()

cat("All sm_classification labels now valid\n")

if (!"manner_classes" %in% names(babar_all))
  stop("manner_classes missing from babar files - cannot build BabAR CBR. ",
       "Add 'manner_classes' to COLS_NEEDED and confirm it exists in _babar.csv.")

CONSONANT_MANNERS <- c("stop","fricative","affricate","nasal","liquid",
                       "glide","approximant","trill","tap","flap",
                       "lateral","rhotic")
VOWEL_MANNERS     <- c("vowel","diphthong")
cons_alt <- paste(CONSONANT_MANNERS, collapse = "|")
vow_alt  <- paste(VOWEL_MANNERS,     collapse = "|")
CV_REGEX <- sprintf("\\b(?:%s)\\s+(?:%s)\\b|\\b(?:%s)\\s+(?:%s)\\b",
                    cons_alt, vow_alt, vow_alt, cons_alt)

SM_SPEECH <- c("Canonical", "Non-Canonical")

babar_all <- babar_all %>%
  mutate(
    mc_tmp       = str_squish(coalesce(as.character(manner_classes), "")),
    is_canon_tmp = nzchar(mc_tmp) & str_detect(mc_tmp, CV_REGEX),
    sm_speech    = sm_classification %in% SM_SPEECH,
    cp_class     = case_when(
      sm_speech &  is_canon_tmp ~ "Canonical",
      sm_speech & !is_canon_tmp ~ "Non-Canonical",
      TRUE                      ~ "Other"
    )
  ) %>%
  select(-mc_tmp, -is_canon_tmp, -sm_speech)

cat("\nBabAR segment label (cp_class) counts:\n")
babar_all %>% count(cp_class, sort = TRUE) %>% print()
cat("CBR = Canonical / (Canonical + Non-Canonical) SM-speech segments;\n",
    "    denominator keyed on sm_classification, NOT transcription presence.\n")

if (isTRUE(EXCLUDE_BAD_RECORDINGS) && nrow(BAD_RECORDINGS) > 0) {
  
  present <- babar_all %>%
    distinct(child_id, recording_id) %>%
    inner_join(BAD_RECORDINGS %>% select(child_id, recording_id),
               by = c("child_id", "recording_id"))
  
  missing <- BAD_RECORDINGS %>%
    anti_join(present, by = c("child_id", "recording_id"))
  
  if (nrow(missing) > 0) {
    cat("\n", nrow(missing), " listed bad recording(s) NOT FOUND in ",
        "babar_all\n", sep = "")
    print(as.data.frame(missing %>% select(child_id, recording_id)))
    cat("  Check the id convention: child_id is corpus-prefixed and\n")
    cat("  recording_id is the 2nd '_'-delimited token of the babar filename.\n")
    stop("BAD_RECORDINGS contains entries that match no recording. Fix the ",
         "list rather than letting the exclusion silently not happen.")
  }
  
  n_seg_before   <- nrow(babar_all)
  n_rec_before   <- n_distinct(paste(babar_all$child_id, babar_all$recording_id))
  n_child_before <- n_distinct(babar_all$child_id)
  
  babar_all <- babar_all %>%
    anti_join(BAD_RECORDINGS %>% select(child_id, recording_id),
              by = c("child_id", "recording_id"))
  
  n_child_after <- n_distinct(babar_all$child_id)
  
  cat("\n--- 1h. Hand-audited recording exclusions ---\n")
  cat("Dropped", nrow(BAD_RECORDINGS), "recordings (",
      n_seg_before - nrow(babar_all), "segments )\n")
  cat("Recordings:", n_rec_before, "->",
      n_distinct(paste(babar_all$child_id, babar_all$recording_id)), "\n")
  cat("Children  :", n_child_before, "->", n_child_after, "\n")
  
  lost <- setdiff(
    BAD_RECORDINGS$child_id,
    babar_all$child_id
  )
  if (length(lost) > 0) {
    cat("  ", length(lost), " child(ren) removed entirely - the excluded file",
        " was their only recording:\n    ",
        paste(lost, collapse = ", "), "\n", sep = "")
  } else {
    cat("  No child lost entirely; every affected child has another recording,\n")
    cat("  so RECORDING_STRATEGY now selects their next-earliest one.\n")
  }
  
  print(as.data.frame(BAD_RECORDINGS), row.names = FALSE)
  cat("\n  Audit was ONE-SIDED: only recordings failing to reach N* were\n")
  cat("  listened to. Report it that way (see the Section 0 note).\n")
  
  if (length(lost) > 0)
    valid_child_ids <- valid_child_ids %>% filter(!child_id %in% lost)
  
} else {
  cat("\n--- 1h. Hand-audited exclusions SKIPPED",
      "(EXCLUDE_BAD_RECORDINGS = FALSE) ---\n")
}

# ---- 2. One recording per child ----------------------------------------------
cat("\n=== SECTION 2: RECORDING SELECTION (strategy =",
    RECORDING_STRATEGY, ") ===\n")

recording_meta <- babar_all %>%
  filter(cp_class %in% c("Canonical", "Non-Canonical")) %>%
  group_by(child_id, corpus_label, recording_id) %>%
  summarise(
    n_speech_segs = n(),
    .groups = "drop"
  ) %>%
  left_join(
    summary_th %>%
      select(child_id, corpus, recording_id,
             chronological_age, n_hours_with_data,
             recording_hrs, canonical_proportion = cbr_lavechin),
    by = c("child_id", "corpus_label" = "corpus", "recording_id")
  ) %>%
  left_join(
    summary_th %>%
      group_by(child_id) %>%
      slice_min(chronological_age, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      select(child_id, chronological_age_fallback = chronological_age),
    by = "child_id"
  ) %>%
  mutate(
    chronological_age = coalesce(chronological_age,
                                 chronological_age_fallback)
  ) %>%
  select(-chronological_age_fallback)

if (RECORDING_STRATEGY == "first") {
  cat("Selecting earliest recording per child...\n")
  
  selected_recordings <- recording_meta %>%
    group_by(child_id) %>%
    slice_min(chronological_age, n = 1, with_ties = FALSE) %>%
    ungroup()
  
} else if (RECORDING_STRATEGY == "random") {
  cat("Selecting one random recording per child...\n")
  
  selected_recordings <- recording_meta %>%
    group_by(child_id) %>%
    slice_sample(n = 1) %>%
    ungroup()
  
} else if (RECORDING_STRATEGY == "target_age") {
  cat("Selecting recording closest to", TARGET_AGE_MONTHS,
      "months per child...\n")
  
  selected_recordings <- recording_meta %>%
    group_by(child_id) %>%
    slice_min(abs(chronological_age - TARGET_AGE_MONTHS),
              n = 1, with_ties = FALSE) %>%
    ungroup()
  
} else if (RECORDING_STRATEGY == "all_timepoints") {
  cat("Using ALL timepoints as independent observations...\n")
  cat("WARNING: violates independence for Steps 1-2. Use as sensitivity check.\n")
  
  selected_recordings <- recording_meta %>%
    mutate(unit_id = paste(child_id, recording_id, sep = "_")) %>%
    ungroup()
  
  cat("Total recordings (units):", nrow(selected_recordings), "\n")
  cat("Unique children contributing:", n_distinct(selected_recordings$child_id), "\n")
  
} else {
  stop("Unknown RECORDING_STRATEGY: '", RECORDING_STRATEGY,
       "'. Choose 'first', 'random', 'target_age', or 'all_timepoints'.")
}

cat("\nSelected", nrow(selected_recordings), "recordings\n")
cat("Children with multiple timepoints available:\n")
recording_meta %>%
  group_by(child_id) %>%
  summarise(n_recordings = n(), .groups = "drop") %>%
  count(n_recordings) %>%
  rename(recordings_available = n_recordings, n_children = n) %>%
  print()

cat("\nAge distribution of selected recordings:\n")
selected_recordings %>%
  summarise(
    n          = n(),
    mean_age   = round(mean(chronological_age, na.rm = TRUE), 1),
    sd_age     = round(sd(chronological_age, na.rm = TRUE), 1),
    min_age    = min(chronological_age, na.rm = TRUE),
    max_age    = max(chronological_age, na.rm = TRUE),
    median_age = median(chronological_age, na.rm = TRUE)
  ) %>%
  print()

# ---- 3. Full-day CP ----------------------------------------------------------
cat("\n=== SECTION 3: FULL-DAY CP PER ANALYSIS UNIT ===\n")

if (RECORDING_STRATEGY == "all_timepoints") {
  selected_recordings <- selected_recordings %>%
    mutate(analysis_id = paste(child_id, recording_id, sep = "_"))
} else {
  selected_recordings <- selected_recordings %>%
    mutate(analysis_id = child_id)
}

selected_keys <- selected_recordings %>%
  select(child_id, recording_id, analysis_id)

seg_all_selected <- babar_all %>%
  inner_join(selected_keys %>% select(child_id, recording_id),
             by = c("child_id", "recording_id")) %>%
  left_join(selected_keys, by = c("child_id", "recording_id"))

seg_speech <- seg_all_selected %>%
  filter(cp_class %in% c("Canonical", "Non-Canonical"))

cat("Usable segments across selected recordings:",
    nrow(seg_speech), "\n")
cat("Analysis units (children or recordings):",
    n_distinct(seg_speech$analysis_id), "\n")

cp_all <- seg_speech %>%
  group_by(analysis_id, child_id, recording_id) %>%
  summarise(
    n_canonical    = sum(cp_class == "Canonical"),
    n_noncanonical = sum(cp_class == "Non-Canonical"),
    n_speech_segs  = n(),
    cp_all         = n_canonical / n_speech_segs,
    .groups = "drop"
  ) %>%
  left_join(
    selected_recordings %>%
      select(analysis_id, child_id, recording_id,
             chronological_age, corpus_label, n_hours_with_data),
    by = c("analysis_id", "child_id", "recording_id")
  ) %>%
  left_join(
    summary_th %>%
      group_by(child_id) %>%
      slice_min(chronological_age, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      select(child_id, chronological_age_fallback = chronological_age),
    by = "child_id"
  ) %>%
  mutate(
    chronological_age = coalesce(chronological_age,
                                 chronological_age_fallback)
  ) %>%
  select(-chronological_age_fallback) %>%
  mutate(
    age_group = cut(chronological_age,
                    breaks = AGE_BREAKS,
                    labels = AGE_LABELS,
                    right = FALSE, include.lowest = TRUE)
  ) %>%
  arrange(chronological_age)

n_na_age <- sum(is.na(cp_all$chronological_age))
if (n_na_age > 0) {
  cat("Warning:", n_na_age, "analysis units still have no age after fallback join:\n")
  cp_all %>%
    filter(is.na(chronological_age)) %>%
    select(child_id, corpus_label, recording_id) %>%
    print()
} else {
  cat("All analysis units have age assigned\n")
}

unit_label <- ifelse(RECORDING_STRATEGY == "all_timepoints",
                     "recordings", "children")
cat("\nAnalysis units with full-day CP:", nrow(cp_all),
    "(", unit_label, ")\n")
if (RECORDING_STRATEGY == "all_timepoints") {
  cat("Note: non-independent - treating recordings as units\n")
}

cat("\nCALIBRATION - reconstructed CBR (cp_all) vs summary cbr_lavechin:\n")
cp_calib <- cp_all %>%
  left_join(summary_th %>% select(child_id, recording_id, cbr_lavechin),
            by = c("child_id", "recording_id")) %>%
  mutate(diff = cp_all - cbr_lavechin)
cp_calib %>%
  summarise(
    n              = sum(!is.na(diff)),
    mean_diff      = round(mean(diff, na.rm = TRUE), 4),
    max_abs_diff   = round(max(abs(diff), na.rm = TRUE), 4),
    corr           = round(suppressWarnings(stats::cor(
      cp_all, cbr_lavechin, use = "complete.obs")), 4),
    pct_within_pt02 = round(mean(abs(diff) <= 0.02, na.rm = TRUE), 3)
  ) %>%
  print()
md_calib <- mean(cp_calib$diff, na.rm = TRUE)
if (is.finite(md_calib) && abs(md_calib) > 0.05) {
  cat("\n  Warning: Reconstructed CBR differs from cbr_lavechin by",
      round(md_calib, 3), "on average.\n",
      "    The segment-level rule (Section 1g) does NOT match how cbr_lavechin\n",
      "    was built. Adjust CONSONANT_MANNERS / the CV rule / the denominator\n",
      "    before trusting stability and non-inferiority.\n")
} else if (is.finite(md_calib)) {
  cat("  Segment-level CBR tracks cbr_lavechin (mean diff",
      round(md_calib, 3), ") - short-sample CBR is coherent with full-day.\n")
}

cat("\nCP distribution by age group:\n")
cp_all %>%
  group_by(age_group) %>%
  summarise(
    n        = n(),
    mean_cp  = round(mean(cp_all, na.rm = TRUE), 3),
    sd_cp    = round(sd(cp_all, na.rm = TRUE), 3),
    .groups  = "drop"
  ) %>%
  print()

# ---- Sleep windows -----------------------------------------------------------
cat("Loading sleep annotations...\n")
sleep_by_corpus <- lapply(SLEEP_DIRS, function(d) {
  d <- d[!is.na(d) & dir.exists(d)]
  if (!length(d)) return(character(0))
  list.files(d, pattern = "_cds_time\\.csv$", full.names = TRUE, recursive = TRUE)
})
sleep_files <- unlist(sleep_by_corpus, use.names = FALSE)
cat("Sleep files found:", length(sleep_files), "\n")
print(lengths(sleep_by_corpus))
no_sleep <- setdiff(TH_CORPORA, names(sleep_by_corpus)[lengths(sleep_by_corpus) > 0])
if (length(no_sleep))
  warning("No sleep files found for: ", paste(no_sleep, collapse = ", "),
          ". Check SLEEP_DIRS.", immediate. = TRUE)

rec_lookup <- babar_all %>%
  filter(!is.na(recording_filename)) %>%
  distinct(corpus, recording_filename, child_id, recording_id) %>%
  add_count(corpus, recording_filename) %>%
  filter(n == 1) %>%
  select(-n)

sleep_windows <- map_dfr(sleep_files, function(f) {
  tryCatch({
    df <- read_csv(f, show_col_types = FALSE,
                   col_types = cols(.default = col_character())) %>%
      filter(sleep_pred == 1) %>%
      mutate(Start_Timestamp = suppressWarnings(as.numeric(Start_Timestamp)),
             End_Timestamp   = suppressWarnings(as.numeric(End_Timestamp)))
    
    if ("recording_filename" %in% names(df)) {
      df %>%
        select(corpus, recording_filename, Start_Timestamp, End_Timestamp) %>%
        left_join(rec_lookup, by = c("corpus", "recording_filename"),
                  relationship = "many-to-one") %>%
        filter(!is.na(child_id), !is.na(recording_id)) %>%
        mutate(source_file = basename(f))
    } else {
      fname   <- str_remove(basename(f), "_cds_time\\.csv$")
      tp_raw  <- str_extract(fname, "TP\\d+$")
      raw_kid <- str_remove(fname, "TP\\d+$")
      df %>%
        select(Start_Timestamp, End_Timestamp) %>%
        mutate(child_id           = paste("Soundscape", raw_kid, sep = "_"),
               recording_id       = tp_raw,
               recording_filename = NA_character_,
               source_file        = basename(f))
    }
  }, error = function(e) { cat("  Error:", basename(f), "\n"); NULL })
})

sleep_windows <- sleep_windows %>%
  filter(!is.na(Start_Timestamp), !is.na(End_Timestamp),
         !is.na(child_id), !is.na(recording_id))

cat("Sleep windows loaded:", nrow(sleep_windows), "\n")
cat("Children with sleep data:",
    n_distinct(sleep_windows$child_id), "\n")
cat("  by corpus:\n")
print(sleep_windows %>% distinct(child_id, recording_id, source_file) %>%
        mutate(corpus = str_extract(child_id, "^[^_]+")) %>%
        count(corpus, name = "recordings"))
cat("\n")

soundscape_segs <- babar_all %>%
  filter(corpus_label == "Soundscape",
         cp_class %in% c("Canonical", "Non-Canonical")) %>%
  arrange(child_id, recording_id, seg_onset_s)

saveRDS(list(summary_th = summary_th, seg_speech = seg_speech,
             cp_all = cp_all, selected_recordings = selected_recordings,
             sleep_windows = sleep_windows, soundscape_segs = soundscape_segs),
        CACHE_FILE)
cat("\nCached analysis inputs to", CACHE_FILE, "\n")
saveRDS(babar_all %>%
          filter(cp_class %in% c("Canonical", "Non-Canonical")) %>%
          select(child_id, recording_id, cp_class),
        file.path(CACHE_DIR, "all_recordings_segments.rds"))
rm(babar_all); invisible(gc())
}
save_csv(cp_all, "cp_full_day")

cp_all <- cp_all %>%
  mutate(age_group = cut(chronological_age, breaks = AGE_BREAKS,
                         labels = AGE_LABELS, right = FALSE,
                         include.lowest = TRUE))
stopifnot(!anyNA(cp_all$age_group))

boot_cp_n <- function(seg_speech, N) {
  seg_speech %>%
    group_by(analysis_id) %>%
    group_modify(~ {
      n_avail <- nrow(.x)
      if (n_avail < 1) return(tibble(cp_n = NA_real_))
      idx <- sample.int(n_avail, min(N, n_avail), replace = TRUE)
      tibble(cp_n = mean(.x$cp_class[idx] == "Canonical"))
    }) %>%
    ungroup()
}

join_age_fallback <- function(df, summary_src, label = "") {
  exact <- summary_src %>%
    select(child_id, recording_id, chronological_age) %>%
    filter(!is.na(chronological_age)) %>%
    distinct()
  unambiguous <- summary_src %>%
    filter(!is.na(chronological_age)) %>%
    distinct(child_id, chronological_age) %>%
    group_by(child_id) %>%
    filter(n() == 1) %>%
    ungroup() %>%
    rename(age_child_only = chronological_age)
  
  out <- df %>%
    left_join(exact, by = c("child_id", "recording_id")) %>%
    left_join(unambiguous, by = "child_id") %>%
    mutate(
      age_source = case_when(
        !is.na(chronological_age)  ~ "exact",
        !is.na(age_child_only)     ~ "child-level fallback",
        TRUE                       ~ "unresolved"),
      chronological_age = coalesce(chronological_age, age_child_only)
    ) %>%
    select(-age_child_only)
  
  n_ex <- sum(out$age_source == "exact")
  n_fb <- sum(out$age_source == "child-level fallback")
  n_un <- sum(out$age_source == "unresolved")
  cat("  [age join", if (nzchar(label)) paste0(" - ", label) else "", "] exact: ",
      n_ex, " | fallback: ", n_fb, " | unresolved: ", n_un, "\n", sep = "")
  if (n_un > 0) {
    amb <- out %>% filter(age_source == "unresolved") %>% distinct(child_id)
    cat("    ", nrow(amb), " child(ren) unresolved (no recording_id match AND ",
        "more than one age in summary_th) - dropped.\n", sep = "")
    cat("    e.g. ", paste(head(amb$child_id, 6), collapse = ", "), "\n", sep = "")
  }
  out
}

ci_halfwidth <- function(x) {
  (quantile(x, 0.975, na.rm = TRUE) -
     quantile(x, 0.025, na.rm = TRUE)) / 2
}

nstar_continuous <- function(N, hw, eps) {
  ok <- is.finite(N) & is.finite(hw) & N > 0 & hw > 0
  N <- N[ok]; hw <- hw[ok]
  if (length(N) < 2)
    return(tibble(N_star = NA_real_, censored = NA_integer_))
  o <- order(N); N <- N[o]; hw <- hw[o]
  
  if (hw[1] <= eps) return(tibble(N_star = min(N), censored = -1L))
  if (all(hw > eps)) return(tibble(N_star = max(N), censored =  1L))
  
  i  <- which(hw <= eps)[1]
  x1 <- log10(N[i - 1]); x2 <- log10(N[i])
  y1 <- log10(hw[i - 1]); y2 <- log10(hw[i])
  yt <- log10(eps)
  if (!is.finite(y2 - y1) || y2 == y1)
    return(tibble(N_star = N[i], censored = 0L))
  tibble(N_star = 10^(x1 + (yt - y1) * (x2 - x1) / (y2 - y1)), censored = 0L)
}

correct_cp <- function(observed) {
  if (!isTRUE(APPLY_CP_CORRECTION)) return(observed)
  pmin(pmax((observed - CP_CONTAM_SUBTRACT) / CP_CORRECTION_RECALL, 0), 1)
}

pass_summary <- function(df, group_vars) {
  df %>%
    group_by(across(all_of(group_vars))) %>%
    summarise(
      n_children = n(),
      median_hw  = round(median(half_width, na.rm = TRUE), 4),
      p90_hw     = round(quantile(half_width, 0.90, na.rm = TRUE), 4),
      pass_rate  = round(mean(passes, na.rm = TRUE), 3),
      .groups    = "drop"
    )
}

find_star <- function(df, x_var) {
  df %>%
    filter(pass_rate >= PASS_TARGET) %>%
    slice_min(order_by = !!sym(x_var), n = 1)
}

# ---- Test scores and covariates (Soundscape) ---------------------------------
load_score_file <- function(path, tp_label) {
  if (!file.exists(path)) {
    cat("  WARNING score file not found:", path, "\n"); return(NULL)
  }
  raw   <- suppressWarnings(read_csv(path, show_col_types = FALSE,
                                     col_types = cols(.default = col_guess())))
  nm    <- names(raw); lower <- tolower(nm)
  cat("\n[", tp_label, "] ", basename(path), " (", nrow(raw), " rows)\n",
      "   columns: ", paste(nm, collapse = ", "), "\n", sep = "")
  id_col <- NA_character_
  if (nzchar(SCORE_ID_FORCE)) {
    hit <- which(lower == tolower(SCORE_ID_FORCE))
    if (length(hit)) id_col <- nm[hit[1]]
  }
  if (is.na(id_col)) for (cand in SCORE_ID_CANDIDATES) {
    hit <- which(lower == tolower(cand))
    if (length(hit)) { id_col <- nm[hit[1]]; break }
  }
  if (is.na(id_col)) {
    hit <- which(str_detect(lower, "id")); if (length(hit)) id_col <- nm[hit[1]]
  }
  if (is.na(id_col))
    stop("[", tp_label, "] no child-id column found in ", basename(path),
         " - set SCORE_ID_CANDIDATES. Columns: ", paste(nm, collapse = ", "))
  picks <- list()
  for (out_name in names(SCORE_COL_PATTERNS)) {
    cands <- nm[str_detect(lower, tolower(SCORE_COL_PATTERNS[[out_name]]))]
    if (!length(cands)) next
    pref  <- cands[str_detect(tolower(cands),
                              paste(SCORE_PREFER, collapse = "|"))]
    picks[[out_name]] <- if (length(pref)) pref[1] else cands[1]
  }
  cat("   id column: ", id_col, " | scores: ",
      if (length(picks)) paste(names(picks), "<-", unlist(picks),
                               collapse = "; ") else "(none matched)",
      "\n", sep = "")
  out <- raw %>%
    transmute(raw_id_tmp = as.character(.data[[id_col]]),
              !!!setNames(lapply(picks, rlang::sym), names(picks))) %>%
    mutate(child_id = if (nzchar(SCORE_CORPUS))
      paste(SCORE_CORPUS, raw_id_tmp, sep = "_") else raw_id_tmp,
      tp = tp_label) %>%
    select(-raw_id_tmp)
  sc <- intersect(names(SCORE_COL_PATTERNS), names(out))
  out %>% mutate(across(all_of(sc), ~ suppressWarnings(as.numeric(.))))
}

cat("\n--- Loading per-timepoint test scores ---\n")
ss_test_scores <- bind_rows(
  load_score_file(SCORES_TP1_FILE, "TP1"),
  load_score_file(SCORES_TP2_FILE, "TP2"),
  load_score_file(SCORES_TP3_FILE, "TP3")
)
for (oc in names(SCORE_COL_PATTERNS))
  if (!oc %in% names(ss_test_scores)) ss_test_scores[[oc]] <- NA_real_
cat("\nPer-timepoint score rows:", nrow(ss_test_scores),
    "| unique children:", n_distinct(ss_test_scores$child_id), "\n")

ss_cp_meta <- summary_th %>%
  filter(corpus == "Soundscape") %>%
  select(child_id, recording_id, timepoint, chronological_age,
         female, canonical_proportion = cbr_lavechin) %>%
  mutate(recording_id = as.character(recording_id),
         tp = str_extract(timepoint, "TP\\d+"))

soundscape_scores <- ss_cp_meta %>%
  left_join(ss_test_scores, by = c("child_id", "tp"))

n_matched_join <- ss_cp_meta %>%
  semi_join(ss_test_scores, by = c("child_id", "tp")) %>% nrow()
cat("\nCP/meta rows:", nrow(ss_cp_meta),
    "| matched to a score row (child_id+tp):", n_matched_join, "\n")
if (n_matched_join == 0)
  cat("  WARNING no id matches between CP rows and score files - check",
      "SCORE_CORPUS and the id column;\n          the child_id prefixes /",
      "zero-padding likely differ between files and summary.\n")
cat("Non-missing scores by timepoint (after join):\n")
soundscape_scores %>%
  group_by(tp) %>%
  summarise(n = n(),
            across(any_of(c("gfta_standard", "ppvt_standard", "evt_standard")),
                   ~ sum(!is.na(.))),
            .groups = "drop") %>%
  print()

scores_with_cp <- soundscape_scores %>%
  rename(cp_fullday = canonical_proportion) %>%
  mutate(cp_fullday = correct_cp(cp_fullday))

matedu_lookup <- NULL
if (isTRUE(USE_MATERNAL_ED)) {
  read_mated <- function(path, tp) {
    if (!file.exists(path)) { cat("  matEd: file not found:", path, "\n"); return(NULL) }
    r <- suppressWarnings(read_csv(path, show_col_types = FALSE,
                                   col_types = cols(.default = col_guess())))
    idc <- names(r)[tolower(names(r)) == tolower(SCORE_ID_FORCE)][1]
    mec <- names(r)[tolower(names(r)) == tolower(MATED_SOURCE_COL)][1]
    if (is.na(idc) || is.na(mec)) {
      cat("  matEd: id or", MATED_SOURCE_COL, "not found in", basename(path), "\n")
      return(NULL)
    }
    tibble(child_id = if (nzchar(SCORE_CORPUS))
      paste(SCORE_CORPUS, as.character(r[[idc]]), sep = "_")
      else as.character(r[[idc]]),
      maternal_education = suppressWarnings(as.numeric(r[[mec]])),
      tp = tp) %>%
      filter(!is.na(maternal_education))
  }
  mated_tp2 <- read_mated(SCORES_TP2_FILE, "TP2")
  mated_tp3 <- read_mated(SCORES_TP3_FILE, "TP3")
  
  if (!is.null(mated_tp2) && !is.null(mated_tp3)) {
    disagree <- inner_join(mated_tp2 %>% select(child_id, me2 = maternal_education),
                           mated_tp3 %>% select(child_id, me3 = maternal_education),
                           by = "child_id") %>% filter(me2 != me3)
    cat("Maternal-ed TP2/TP3 consistency: ", nrow(disagree),
        " children disagree",
        if (nrow(disagree)) paste0(" (e.g. ",
                                   paste(head(disagree$child_id, 3), collapse = ", "), ")") else "",
        "\n", sep = "")
  }
  
  matedu_lookup <- bind_rows(mated_tp2, mated_tp3) %>%
    arrange(child_id, factor(tp, levels = c("TP2", "TP3"))) %>%
    distinct(child_id, .keep_all = TRUE) %>%
    select(child_id, maternal_education)
  
  cat("Maternal-ed lookup:", nrow(matedu_lookup), "children with a value\n")
  scores_with_cp <- scores_with_cp %>% left_join(matedu_lookup, by = "child_id")
  cat("scores_with_cp rows with maternal_education:",
      sum(!is.na(scores_with_cp$maternal_education)), "/",
      nrow(scores_with_cp), "\n")
} else {
  scores_with_cp$maternal_education <- NA_real_
  cat("USE_MATERNAL_ED = FALSE - reproducing age+gender baseline.\n")
}

# ---- Awake timelines ---------------------------------------------------------
cat("\n", strrep("=", 70), "\n", "AWAKE TIMELINES AND SAMPLING\n",
    strrep("=", 70), "\n", sep = "")

interp_cross_up <- function(N, y, target) {
  ok <- is.finite(N) & is.finite(y) & N > 0
  N <- N[ok]; y <- y[ok]
  if (length(N) < 2) return(NA_real_)
  o <- order(N); N <- N[o]; y <- y[o]
  if (y[1] >= target) return(NA_real_)
  hit <- which(y >= target)
  if (!length(hit)) return(NA_real_)
  i  <- hit[1]
  x1 <- log10(N[i - 1]); x2 <- log10(N[i])
  y1 <- y[i - 1];        y2 <- y[i]
  if (!is.finite(y2 - y1) || y2 == y1) return(N[i])
  10^(x1 + (target - y1) * (x2 - x1) / (y2 - y1))
}
noise_floor_r2 <- function(r2_baseline, n, k_cov) {
  if (is.na(r2_baseline) || is.na(n) || (n - k_cov - 1) <= 0) return(NA_real_)
  (1 - r2_baseline) / (n - k_cov - 1)
}

cat("\n=== C0: segment availability (decides how far N can go) ===\n")

seg_counts <- cp_all %>%
  select(analysis_id, child_id, recording_id, chronological_age, age_group,
         n_speech_segs)

cat("Usable segments per child (selected recording):\n")
print(quantile(seg_counts$n_speech_segs,
               c(0, .01, .025, .05, .10, .25, .50, .75, 1)))

elig_tbl <- tidyr::expand_grid(N = N_GRID_CONSEC, seg_counts) %>%
  mutate(eligible = n_speech_segs >= MIN_RATIO * N) %>%
  group_by(N, age_group) %>%
  summarise(n_eligible = sum(eligible), n_total = n(), .groups = "drop") %>%
  bind_rows(
    tidyr::expand_grid(N = N_GRID_CONSEC, seg_counts) %>%
      mutate(eligible = n_speech_segs >= MIN_RATIO * N) %>%
      group_by(N) %>%
      summarise(n_eligible = sum(eligible), n_total = n(), .groups = "drop") %>%
      mutate(age_group = "All")
  ) %>%
  mutate(label = paste0(n_eligible, "/", n_total)) %>%
  select(N, age_group, label) %>%
  pivot_wider(names_from = age_group, values_from = label)
cat("\nChildren eligible at each N (>= ", MIN_RATIO, " x N usable segments):\n",
    sep = "")
print(as.data.frame(elig_tbl), row.names = FALSE)
save_csv(elig_tbl, "C0_eligibility_by_N")

cat("\n=== C0b: building awake timelines ===\n")

merge_windows <- function(s, e) {
  if (!length(s)) return(list(s = numeric(0), e = numeric(0)))
  o <- order(s); s <- s[o]; e <- e[o]
  ms <- s[1]; me <- e[1]; out_s <- c(); out_e <- c()
  if (length(s) > 1) for (i in 2:length(s)) {
    if (s[i] <= me) { me <- max(me, e[i]) } else {
      out_s <- c(out_s, ms); out_e <- c(out_e, me); ms <- s[i]; me <- e[i]
    }
  }
  list(s = c(out_s, ms), e = c(out_e, me))
}
sleep_before <- function(t, ws, we) {
  if (!length(ws)) return(numeric(length(t)))
  m <- outer(t, we, pmin) - outer(t, ws, pmin)
  m[m < 0] <- 0
  rowSums(m)
}

sw_split <- if (exists("sleep_windows") && nrow(sleep_windows) > 0)
  split(sleep_windows, paste(sleep_windows$child_id, sleep_windows$recording_id,
                             sep = "@@")) else list()

make_timeline <- function(df) {
  df  <- df[order(df$seg_onset_s), ]
  key <- paste(df$child_id[1], df$recording_id[1], sep = "@@")
  w   <- sw_split[[key]]
  mw  <- if (is.null(w)) merge_windows(numeric(0), numeric(0)) else
    merge_windows(w$Start_Timestamp, w$End_Timestamp)
  on  <- df$seg_onset_s
  off <- if ("seg_offset_s" %in% names(df)) df$seg_offset_s else on
  end_t <- max(c(off, on), na.rm = TRUE)
  canon <- df$cp_class == "Canonical"
  list(canon     = canon,
       cs        = c(0, cumsum(canon)),
       onset     = on,
       a_on      = on - sleep_before(on, mw$s, mw$e),
       a_end     = end_t - sleep_before(end_t, mw$s, mw$e),
       wall_end  = end_t,
       n         = length(canon),
       has_sleep = length(mw$s) > 0)
}

onset_check <- seg_speech %>%
  group_by(analysis_id) %>%
  summarise(n = n(), n_na_onset = sum(is.na(seg_onset_s)), .groups = "drop")
# A recording with any segment lacking an onset is excluded. In these data this
# happened only through file-matching errors (a day split across two files, or one
# file attributed to two children; one with an unknown cause), so the segments that
# do have onsets cannot be trusted to belong to that recording either.
bad_onset <- onset_check %>% filter(n_na_onset > 0)
if (nrow(bad_onset) > 0) {
  cat("Recordings with missing segment onsets (excluded; see comment above):\n")
  print(as.data.frame(bad_onset), row.names = FALSE)
}

tl_src <- seg_speech %>%
  filter(!analysis_id %in% bad_onset$analysis_id) %>%
  select(analysis_id, child_id, recording_id, seg_onset_s,
         any_of("seg_offset_s"), cp_class)
tls <- lapply(split(tl_src, tl_src$analysis_id), make_timeline)

units <- seg_counts %>% filter(analysis_id %in% names(tls))
n_with_sleep <- sum(vapply(tls, `[[`, logical(1), "has_sleep"))
cat("Timelines built:", length(tls), "of", nrow(seg_counts), "children |",
    "with sleep windows:", n_with_sleep, "\n")
if (n_with_sleep < 0.9 * length(tls))
  warning("Only ", n_with_sleep, " of ", length(tls), " recordings have sleep windows ",
          "(440 of 473 in the paper). Check SLEEP_DIRS, delete the cache folder, and rerun.",
          immediate. = TRUE)
cat("Awake hours from recording start to last speech: median",
    round(median(vapply(tls, `[[`, numeric(1), "a_end")) / 3600, 2),
    "| 10th pct", round(quantile(vapply(tls, `[[`, numeric(1), "a_end"),
                                 .10) / 3600, 2), "\n")

neff_starts <- vapply(tls, function(tl) {
  ls <- tl$n - 100 + 1
  if (ls < 2) return(NA_real_)
  w <- diff(c(0, tl$a_on[seq_len(ls)]))
  w <- w / sum(w)
  1 / sum(w^2)
}, numeric(1))
cat("\nEffective number of distinct start positions (100-segment window,",
    "time-uniform starts):\n")
print(round(quantile(neff_starts, c(.05, .10, .25, .50, .75, .90), na.rm = TRUE), 1))

draw_random_wr <- function(tl, N, B) {
  m <- matrix(sample.int(tl$n, N * B, replace = TRUE), nrow = N)
  colMeans(matrix(tl$canon[m], nrow = N))
}
draw_random_wor <- function(tl, N, B) {
  vapply(seq_len(B), function(b) mean(tl$canon[sample.int(tl$n, N)]),
         numeric(1))
}

cat("\n", strrep("=", 70), "\n",
    "MAIN TABLE: purpose x recording design\n", strrep("=", 70), "\n", sep = "")

# ---- Main analysis settings --------------------------------------------------
MT_N_GRID       <- N_GRID_CONSEC
MT_SPLIT_K      <- 10
MT_N_GRID_SPLIT <- c(10, 20, 30, 50, 70, 100, 150, 200, 250, 300, 400, 500, 600)
MT_SPLIT5_K     <- 5
MT_N_GRID_SPLIT5 <- MT_N_GRID[MT_N_GRID %% MT_SPLIT5_K == 0]
MT_M_GRID       <- c(5, 10, 15, 20, 30, 45, 60, 90, 120, 150, 180, 240, 300,
                     360, 420, 480, 600, 720)
MT_B            <- N_BOOT_CONSEC
MT_STUDIES      <- 1000
MT_TARGETS      <- c(0.90, 0.95)
MT_RULES        <- c(two_n = 2, enough = 1)
MT_RANK_N_MAX   <- 100
MT_RANK_M_MAX   <- 120
MT_RANK_R       <- 0.90
MT_PRED_N_GRID  <- c(10, 25, 50, 75, 100, 150, 200, 300, 400, 500)
MT_PRED_M_GRID  <- c(10, 15, 20, 30, 45, 60, 90, 120, 180, 240, 300, 420, 600)
MT_PRED_REPS    <- 200
MT_PRED_FRACS   <- c(0.80, 0.90)
MT_TOL          <- 1e-9
MT_SEED         <- 20261017

MT_DESIGN_LABELS <- c(random      = "Random segments (best case)",
                      consecutive = "Continuous, counting segments",
                      split10     = "Split into 10 sessions",
                      timed       = "Continuous, timed",
                      split5      = "Split into 5 sessions",
                      timed5      = "Timed, split into 5 sessions")
MT_PURPOSE_LABELS <- c(ranking     = "Ranking (r >= .90)",
                       onetime     = "One-time screen",
                       consistency = "Individual consistency",
                       prediction  = "Prediction")
MT_COLS <- c(random = "#0072B2", consecutive = "#D55E00", split10 = "#CC79A7",
             timed = "#D55E00", split5 = "#882255", timed5 = "#882255")
MT_LTY  <- c(random = "solid", consecutive = "solid", split10 = "dashed",
             timed = "solid", split5 = "longdash", timed5 = "longdash")
MT_UNIT <- c(random = "segments", consecutive = "segments", split10 = "segments",
             timed = "minutes", split5 = "segments", timed5 = "minutes")
MT_TIMED <- c("timed", "timed5")

set.seed(MT_SEED)

# ---- Draw functions: each returns B samples for one child --------------------
mt_split_draw <- function(tl, g, B, Ks) {
  m <- g %/% Ks
  edges <- floor(seq(0, tl$n, length.out = Ks + 1))
  idx <- matrix(NA_integer_, B, Ks)
  for (b in seq_len(Ks)) {
    lo <- edges[b] + 1L
    ls <- edges[b + 1] - m + 1L
    idx[, b] <- lo - 1L + sample.int(ls - lo + 1L, B, replace = TRUE)
  }
  sums  <- matrix(tl$cs[idx + m] - tl$cs[idx], B, Ks)
  spans <- matrix(tl$a_on[idx + m - 1L] - tl$a_on[idx], B, Ks) / 60
  list(cp = rowSums(sums) / (m * Ks), k = rep(m * Ks, B), span = rowSums(spans))
}
mt_timed_split_draw <- function(tl, g, B, Ks) {
  ms   <- g * 60 / Ks
  slot <- tl$a_end / Ks
  k_tot <- numeric(B); c_tot <- numeric(B)
  for (s in seq_len(Ks)) {
    lo <- (s - 1) * slot; hi <- s * slot
    cand <- which(tl$a_on >= lo & tl$a_on + ms <= hi)
    st <- if (length(cand)) tl$a_on[cand[sample.int(length(cand), B, replace = TRUE)]] else
      rep(lo, B)
    i <- findInterval(st, tl$a_on, left.open = TRUE) + 1L
    j <- findInterval(st + ms, tl$a_on, left.open = TRUE)
    k <- pmax(j - i + 1L, 0L)
    k_tot <- k_tot + k
    c_tot <- c_tot + ifelse(k > 0, tl$cs[pmax(j, 0L) + 1L] - tl$cs[pmin(i, tl$n + 1L)], 0)
  }
  list(cp = ifelse(k_tot > 0, c_tot / k_tot, NA_real_), k = k_tot, span = rep(g, B))
}
mt_draw <- list(
  random = function(tl, g, B) {
    list(cp = draw_random_wr(tl, g, B), k = rep(g, B), span = rep(NA_real_, B))
  },
  consecutive = function(tl, g, B) {
    i <- sample.int(tl$n - g + 1L, B, replace = TRUE)
    list(cp = (tl$cs[i + g] - tl$cs[i]) / g, k = rep(g, B),
         span = (tl$a_on[i + g - 1L] - tl$a_on[i]) / 60)
  },
  split10 = function(tl, g, B) mt_split_draw(tl, g, B, MT_SPLIT_K),
  split5  = function(tl, g, B) mt_split_draw(tl, g, B, MT_SPLIT5_K),
  timed5  = function(tl, g, B) mt_timed_split_draw(tl, g, B, MT_SPLIT5_K),
  timed = function(tl, g, B) {
    Ms <- g * 60
    ok <- which(tl$a_on + Ms <= tl$a_end)
    if (!length(ok)) return(NULL)
    i <- ok[sample.int(length(ok), B, replace = TRUE)]
    j <- findInterval(tl$a_on[i] + Ms, tl$a_on, left.open = TRUE)
    k <- j - i + 1L
    list(cp = (tl$cs[j + 1L] - tl$cs[i]) / k, k = k, span = rep(g, B))
  })

mt_ok <- function(design, tl, g, r) {
  if (design == "timed")
    tl$a_end >= r * g * 60 && any(tl$a_on + g * 60 <= tl$a_end)
  else if (design == "timed5") tl$a_end >= r * g * 60
  else tl$n >= r * g
}
mt_adjust <- c(random = FALSE, consecutive = TRUE, split10 = TRUE, timed = TRUE,
               split5 = TRUE, timed5 = TRUE)
mt_grid <- list(random = MT_N_GRID, consecutive = MT_N_GRID,
                split10 = MT_N_GRID_SPLIT, timed = MT_M_GRID,
                split5 = MT_N_GRID_SPLIT5, timed5 = MT_M_GRID)
stopifnot(all(MT_N_GRID_SPLIT %% MT_SPLIT_K == 0),
          all(MT_N_GRID_SPLIT5 %% MT_SPLIT5_K == 0))

p_day_all <- vapply(tls, function(tl) mean(tl$canon), numeric(1))
rank_ids <- list(
  segments = units$analysis_id[vapply(units$analysis_id, function(a)
    tls[[a]]$n >= 2 * MT_RANK_N_MAX, logical(1))],
  minutes  = units$analysis_id[vapply(units$analysis_id, function(a)
    mt_ok("timed", tls[[a]], MT_RANK_M_MAX, 2), logical(1))])
cat("Ranking samples (same children at every N/M): segments", length(rank_ids$segments),
    "| minutes", length(rank_ids$minutes), "children\n")

# ---- Main loop: one design at a time -----------------------------------------
mt_child <- list(); mt_study <- list(); mt_rank <- list()
for (design in names(MT_DESIGN_LABELS)) {
  cat("\n--", MT_DESIGN_LABELS[[design]], "--\n")
  set.seed(MT_SEED + match(design, names(MT_DESIGN_LABELS)))
  for (g in mt_grid[[design]]) {
    ok <- units$analysis_id[vapply(units$analysis_id, function(a)
      mt_ok(design, tls[[a]], g, 1), logical(1))]
    if (!length(ok)) next
    K <- length(ok)
    CP   <- matrix(NA_real_, K, MT_B)
    HADJ <- matrix(NA, K, MT_B)
    HRAW <- matrix(NA, K, MT_B)
    rows <- vector("list", K)
    for (j in seq_len(K)) {
      tl <- tls[[ok[j]]]
      d  <- mt_draw[[design]](tl, g, MT_B)
      n  <- tl$n
      f  <- if (mt_adjust[[design]])
        ifelse(d$k < n, sqrt(pmax(n - d$k, 0) / max(n - 1, 1)), NA_real_) else
          rep(1, MT_B)
      e  <- d$cp - p_day_all[[ok[j]]]
      CP[j, ]   <- d$cp
      HRAW[j, ] <- abs(e) <= REF_EPSILON + MT_TOL
      HADJ[j, ] <- abs(e / f) <= REF_EPSILON + MT_TOL
      empty <- is.na(d$cp)
      HRAW[j, empty] <- FALSE
      HADJ[j, empty & !is.na(f)] <- FALSE
      mu <- mean(d$cp, na.rm = TRUE)
      cp_adj <- mu + (d$cp - mu) / f
      rows[[j]] <- tibble(
        analysis_id = ok[j], design = design, g = g, n_segs = n,
        awake_min = tl$a_end / 60,
        h_raw  = mean(HRAW[j, ]),
        h_adj  = if (all(is.na(f))) NA_real_ else mean(HADJ[j, ], na.rm = TRUE),
        hw_raw = unname(ci_halfwidth(d$cp)),
        hw_adj = if (sum(!is.na(cp_adj)) < 2) NA_real_ else unname(ci_halfwidth(cp_adj)),
        n_dropped_adj = sum(is.na(f)), n_empty = sum(empty),
        k_median = median(d$k), span_median = median(d$span),
        elig_two_n  = mt_ok(design, tl, g, MT_RULES[["two_n"]]),
        elig_enough = TRUE)
    }
    mt_child[[length(mt_child) + 1]] <- bind_rows(rows)

    elig2 <- vapply(ok, function(a) mt_ok(design, tls[[a]], g, MT_RULES[["two_n"]]),
                    logical(1))
    for (rule in names(MT_RULES)) {
      in_rule <- if (rule == "two_n") elig2 else rep(TRUE, K)
      for (ver in c("adjusted", "raw")) {
        H <- if (ver == "adjusted") HADJ else HRAW
        r_ok <- which(in_rule & rowSums(!is.na(H)) > 0)
        k <- length(r_ok)
        if (!k) next
        pick <- sample.int(MT_B, k * MT_STUDIES, replace = TRUE)
        hits <- matrix(H[cbind(rep(r_ok, MT_STUDIES), pick)], nrow = k)
        pct  <- colMeans(hits, na.rm = TRUE)
        mt_study[[length(mt_study) + 1]] <- tibble(
          design = design, g = g, rule = rule, version = ver, n_children = k,
          study_q05 = unname(quantile(pct, .05)),
          study_q95 = unname(quantile(pct, .95)),
          p_study_ge90 = mean(pct >= .90), p_study_ge95 = mean(pct >= .95))
      }
    }

    unit_type <- MT_UNIT[[design]]
    g_max <- if (unit_type == "minutes") MT_RANK_M_MAX else MT_RANK_N_MAX
    if (g <= g_max) {
      rk <- match(rank_ids[[unit_type]], ok)
      rk <- rk[!is.na(rk)]
      if (length(rk) >= 10) {
        rr <- apply(CP[rk, , drop = FALSE], 2, function(x)
          suppressWarnings(cor(x, p_day_all[ok[rk]], use = "complete.obs")))
        mt_rank[[length(mt_rank) + 1]] <- tibble(
          design = design, g = g, n_children = length(rk),
          r_mean = mean(rr, na.rm = TRUE),
          r_lo = unname(quantile(rr, .025, na.rm = TRUE)),
          r_hi = unname(quantile(rr, .975, na.rm = TRUE)))
      }
    }
    cat("  ", MT_UNIT[[design]], "=", g, "| children:", K, "\n")
  }
}
# ---- Summaries ---------------------------------------------------------------
mt_child <- bind_rows(mt_child) %>%
  left_join(units %>% select(analysis_id, age_group, chronological_age),
            by = "analysis_id")
mt_study <- bind_rows(mt_study)
mt_rank  <- bind_rows(mt_rank)

mt_long <- bind_rows(
  mt_child %>% filter(elig_two_n) %>% mutate(rule = "two_n"),
  mt_child %>% mutate(rule = "enough")) %>%
  select(analysis_id, age_group, design, g, rule, n_segs, k_median, span_median,
         h_raw, h_adj, hw_raw, hw_adj) %>%
  pivot_longer(c(h_raw, h_adj, hw_raw, hw_adj),
               names_to = c(".value", "version"), names_sep = "_") %>%
  mutate(version = recode(version, adj = "adjusted", raw = "raw")) %>%
  filter(!is.na(h))

mt_sum <- mt_long %>%
  group_by(design, g, rule, version) %>%
  summarise(n_children   = n(),
            expected     = mean(h),
            consistent   = mean(hw <= REF_EPSILON + MT_TOL, na.rm = TRUE),
            median_hw    = median(hw, na.rm = TRUE),
            span_p90     = unname(quantile(span_median, .9, na.rm = TRUE)),
            span_median  = median(span_median, na.rm = TRUE),
            k_median     = median(k_median),
            .groups = "drop") %>%
  left_join(mt_study %>% select(-n_children),
            by = c("design", "g", "rule", "version"))

mt_by_age <- mt_long %>%
  group_by(design, g, rule, version, age_group) %>%
  summarise(n_children = n(), expected = mean(h),
            consistent = mean(hw <= REF_EPSILON + MT_TOL, na.rm = TRUE),
            .groups = "drop")

mt_cross <- function(g, y, target) {
  o <- order(g); g <- g[o]; y <- y[o]
  if (!length(g)) return(c(interp = NA_real_, grid = NA_real_))
  hit <- which(y >= target)
  c(interp = if (length(hit) && hit[1] == 1) g[1] else interp_cross_up(g, y, target),
    grid   = if (length(hit)) g[hit[1]] else NA_real_)
}

# ---- Prediction (concurrent TP1) ---------------------------------------------
cat("\n-- Prediction (concurrent TP1) --\n")
pred_dat <- scores_with_cp %>%
  filter(tp == "TP1") %>%
  mutate(age_scaled = scale(chronological_age)[, 1],
         female     = as.numeric(female))
ss_keys <- pred_dat %>% distinct(child_id, recording_id)
ss_src  <- soundscape_segs %>%
  semi_join(ss_keys, by = c("child_id", "recording_id")) %>%
  filter(!is.na(seg_onset_s)) %>%
  mutate(key = paste(child_id, recording_id, sep = "@@"))
ss_tls  <- lapply(split(ss_src, ss_src$key), make_timeline)
pred_dat <- pred_dat %>%
  left_join(tibble(key = names(ss_tls),
                   cp_recon = vapply(ss_tls, function(tl) correct_cp(mean(tl$canon)),
                                     numeric(1))) %>%
              separate(key, c("child_id", "recording_id"), sep = "@@", remove = FALSE),
            by = c("child_id", "recording_id"))
pred_covars <- c("age_scaled", "female",
                 if (isTRUE(USE_MATERNAL_ED) &&
                     "maternal_education" %in% names(pred_dat)) "maternal_education")

r2_fit <- function(X, y) {
  fit <- .lm.fit(cbind(1, X), y)
  1 - sum(fit$residuals^2) / sum((y - mean(y))^2)
}
mt_pred_rows <- list(); mt_pred_refs <- list()
pred_designs <- c("random", "consecutive", "timed")
for (outcome in c("gfta_standard", "ppvt_standard", "evt_standard")) {
  base <- pred_dat %>%
    filter(if_all(all_of(c(outcome, pred_covars, "cp_recon")), ~ !is.na(.)))
  if (nrow(base) < 10) { cat("  [", outcome, "] too few cases\n"); next }
  y  <- base[[outcome]]
  X0 <- as.matrix(base[, pred_covars])
  r2_base  <- r2_fit(X0, y)
  r2_full  <- r2_fit(cbind(X0, scale(base$cp_recon)[, 1]), y) - r2_base
  floor_r2 <- noise_floor_r2(r2_base, nrow(base), length(pred_covars))
  mt_pred_refs[[length(mt_pred_refs) + 1]] <- tibble(
    outcome = outcome, n = nrow(base), fullday_incr_r2 = r2_full,
    noise_floor = floor_r2, has_signal = r2_full > floor_r2)
  tl_list <- ss_tls[base$key]
  for (design in pred_designs) {
    set.seed(MT_SEED + 100 + match(design, pred_designs))
    grid <- if (design == "timed") MT_PRED_M_GRID else MT_PRED_N_GRID
    for (g in grid) {
      full_day <- 0L
      draws <- vapply(tl_list, function(tl) {
        short <- if (design == "timed") !mt_ok("timed", tl, g, 1) else tl$n <= g
        if (short) { full_day <<- full_day + 1L; return(rep(mean(tl$canon), MT_PRED_REPS)) }
        mt_draw[[design]](tl, g, MT_PRED_REPS)$cp
      }, numeric(MT_PRED_REPS))
      inc <- apply(draws, 1, function(x)
        r2_fit(cbind(X0, scale(correct_cp(x))[, 1]), y) - r2_base)
      mt_pred_rows[[length(mt_pred_rows) + 1]] <- tibble(
        outcome = outcome, design = design, g = g, n_model = nrow(base),
        n_full_day = full_day, incr_r2 = mean(inc, na.rm = TRUE),
        r2_lo = unname(quantile(inc, .10, na.rm = TRUE)),
        r2_hi = unname(quantile(inc, .90, na.rm = TRUE)),
        frac_of_fullday = mean(inc, na.rm = TRUE) / r2_full)
    }
  }
  cat("  ", outcome, ": n =", nrow(base), "| full-day incremental R2 =",
      round(r2_full, 4), "| noise floor =", round(floor_r2, 4), "\n")
}
mt_pred      <- bind_rows(mt_pred_rows)
mt_pred_refs <- bind_rows(mt_pred_refs)

cell_txt <- function(val, grid_val, unit, y_at_max, g_max, n_at, purpose,
                     peak_y = NA, peak_g = NA, peak_n = NA) {
  if (is.na(val)) {
    at <- if (purpose == "ranking") sprintf("r = %.2f", floor(100 * y_at_max) / 100) else
      sprintf("%.0f%%", floor(100 * y_at_max + 1e-9))
    txt <- sprintf("%s at %s %s, n=%d", at, g_max, unit, n_at)
    if (!is.na(peak_g) && peak_g != g_max)
      txt <- sprintf("peak %.0f%% at %s %s, n=%d; %s", floor(100 * peak_y + 1e-9), peak_g, unit,
                     peak_n, txt)
    return(sprintf("not reached (%s)", txt))
  }
  sprintf("%.0f %s", val, unit)
}
# ---- Main table --------------------------------------------------------------
mt_table <- list()
add_row <- function(...) mt_table[[length(mt_table) + 1]] <<- tibble(...)

for (design in names(MT_DESIGN_LABELS)) {
  u <- MT_UNIT[[design]]
  rk <- mt_rank %>% filter(design == !!design) %>% arrange(g)
  if (nrow(rk)) {
    cr <- mt_cross(rk$g, rk$r_mean, MT_RANK_R)
    add_row(purpose = "ranking", design = design, rule = "fixed sample",
            version = "raw", criterion = "mean r >= .90", unit = u,
            value = cr[["interp"]], grid_value = cr[["grid"]],
            y_at_max = last(rk$r_mean), g_max = last(rk$g),
            n_at = last(rk$n_children), median_min = NA_real_, p90_min = NA_real_)
  }
  for (rule in names(MT_RULES)) for (ver in c("adjusted", "raw")) {
    s <- mt_sum %>% filter(design == !!design, rule == !!rule, version == !!ver,
                           n_children >= MIN_N_CELL) %>%
      arrange(g)
    if (!nrow(s)) next
    if (design == "random" && ver == "raw") next
    span_at <- function(x, col) {
      if (is.na(x) || all(is.na(s[[col]]))) return(NA_real_)
      ok <- !is.na(s[[col]])
      approx(log10(s$g[ok]), s[[col]][ok], xout = log10(x), rule = 2)$y
    }
    for (tg in MT_TARGETS) {
      cr <- mt_cross(s$g, s$expected, tg)
      add_row(purpose = "onetime", design = design, rule = rule, version = ver,
              criterion = sprintf("expected >= %.0f%% within +/-.10", 100 * tg),
              unit = u, value = cr[["interp"]], grid_value = cr[["grid"]],
              y_at_max = last(s$expected), g_max = last(s$g),
              peak_y = max(s$expected), peak_g = s$g[which.max(s$expected)],
              peak_n = s$n_children[which.max(s$expected)],
              n_at = last(s$n_children),
              median_min = if (u == "segments") span_at(cr[["interp"]], "span_median") else NA_real_,
              p90_min    = if (u == "segments") span_at(cr[["interp"]], "span_p90") else NA_real_)
    }
    cr <- mt_cross(s$g, s$consistent, PASS_TARGET)
    add_row(purpose = "consistency", design = design, rule = rule, version = ver,
            criterion = "90% with half-width <= .10", unit = u,
            value = cr[["interp"]], grid_value = cr[["grid"]],
            y_at_max = last(s$consistent), g_max = last(s$g),
            peak_y = max(s$consistent), peak_g = s$g[which.max(s$consistent)],
            peak_n = s$n_children[which.max(s$consistent)],
            n_at = last(s$n_children),
            median_min = if (u == "segments") span_at(cr[["interp"]], "span_median") else NA_real_,
            p90_min    = if (u == "segments") span_at(cr[["interp"]], "span_p90") else NA_real_)
  }
}
for (outcome in unique(mt_pred$outcome)) for (design in pred_designs) {
  p <- mt_pred %>% filter(outcome == !!outcome, design == !!design) %>% arrange(g)
  sig <- mt_pred_refs$has_signal[mt_pred_refs$outcome == outcome]
  for (fr in MT_PRED_FRACS) {
    cr <- if (isTRUE(sig)) mt_cross(p$g, p$frac_of_fullday, fr) else
      c(interp = NA_real_, grid = NA_real_)
    add_row(purpose = "prediction", design = design, rule = outcome,
            version = "raw", criterion = sprintf("%.0f%% of full-day R2", 100 * fr),
            unit = MT_UNIT[[design]], value = cr[["interp"]],
            grid_value = cr[["grid"]], y_at_max = last(p$frac_of_fullday),
            g_max = last(p$g), n_at = last(p$n_model),
            median_min = NA_real_, p90_min = NA_real_)
  }
}
mt_table <- bind_rows(mt_table) %>%
  mutate(cell = mapply(cell_txt, value, grid_value, unit, y_at_max, g_max, n_at, purpose,
                       peak_y, peak_g, peak_n),
         cell = ifelse(!is.na(median_min),
                       sprintf("%s (~%.1f h typical, %.1f h p90)", cell,
                               median_min / 60, p90_min / 60), cell))

mt_headline <- mt_table %>%
  filter((purpose == "ranking") |
         (purpose == "onetime" & rule == "two_n" & version == "adjusted" &
            grepl("90%", criterion)) |
         (purpose == "consistency" & rule == "two_n" & version == "adjusted") |
         (purpose == "prediction" & grepl("80%", criterion))) %>%
  mutate(row = ifelse(purpose == "prediction",
                      paste0("Prediction, ", sub("_standard", "", rule),
                             " (80% of full-day R2)"),
                      MT_PURPOSE_LABELS[purpose]),
         design = MT_DESIGN_LABELS[design]) %>%
  select(row, design, cell) %>%
  pivot_wider(names_from = design, values_from = cell) %>%
  select(row, any_of(unname(MT_DESIGN_LABELS)))

cat("\n", strrep("=", 70), "\nMAIN TABLE (headline: >= 2N / 2M, finite-day adjusted;",
    " one-time screen at 90%; prediction at 80%)\n", strrep("=", 70), "\n", sep = "")
for (i in seq_len(nrow(mt_headline))) {
  cat("\n", mt_headline$row[i], "\n", sep = "")
  for (cn in names(mt_headline)[-1])
    cat("   ", sprintf("%-32s", cn), ifelse(is.na(mt_headline[[cn]][i]), "-",
                                           mt_headline[[cn]][i]), "\n")
}
cat("\nFull table (both eligibility rules, raw and adjusted, 90% and 95% ",
    "one-time targets, 80% and 90% prediction): MT_main_table_long.csv\n", sep = "")

mt_enough <- mt_table %>%
  filter(rule %in% c("two_n", "enough"),
         (purpose == "onetime" & grepl("90%", criterion)) | purpose == "consistency") %>%
  mutate(col = paste0(rule, " / ", version),
         purpose = MT_PURPOSE_LABELS[purpose],
         design = MT_DESIGN_LABELS[design]) %>%
  select(purpose, design, col, cell) %>%
  pivot_wider(names_from = col, values_from = cell) %>%
  select(purpose, design, any_of(c("two_n / adjusted", "enough / adjusted",
                                   "enough / raw", "two_n / raw"))) %>%
  mutate(`enough / raw` = coalesce(`enough / raw`, `enough / adjusted`),
         `two_n / raw`  = coalesce(`two_n / raw`,  `two_n / adjusted`))
cat("\nSENSITIVITY: >= 2N (headline) vs ENOUGH speech (>= N / >= M), one-time ",
    "screen at 90% and individual consistency\n", sep = "")
for (i in seq_len(nrow(mt_enough))) {
  cat("\n", mt_enough$purpose[i], " | ", mt_enough$design[i], "\n", sep = "")
  for (cn in names(mt_enough)[-(1:2)])
    cat("   ", sprintf("%-18s", cn), ifelse(is.na(mt_enough[[cn]][i]), "-",
                                           mt_enough[[cn]][i]), "\n")
}
save_csv(mt_enough, "MT_sensitivity_enough_speech")

mt_age_cross <- mt_by_age %>%
  filter(rule == "two_n", version == "adjusted", n_children >= MIN_N_CELL) %>%
  group_by(design, age_group) %>% arrange(g, .by_group = TRUE) %>%
  summarise(onetime_90  = mt_cross(g, expected, .90)[["interp"]],
            consistency = mt_cross(g, consistent, PASS_TARGET)[["interp"]],
            max_g_shown = max(g), onetime_at_max = last(expected),
            consistent_at_max = last(consistent), n_at_max = last(n_children),
            .groups = "drop") %>%
  mutate(unit = MT_UNIT[design])
cat("\nBy age (>= 2N / 2M, adjusted; cells with n >= ", MIN_N_CELL,
    "; NA = not reached while n >= ", MIN_N_CELL, "):\n", sep = "")
print(as.data.frame(mt_age_cross %>%
                      mutate(across(c(onetime_90, consistency), ~ round(.x)),
                             across(c(onetime_at_max, consistent_at_max), ~ round(.x, 3))) %>%
                      arrange(factor(design, levels = names(MT_DESIGN_LABELS)), age_group)),
      row.names = FALSE)

mt_reach <- mt_by_age %>%
  filter(design == "timed", version == "adjusted", n_children >= MIN_N_CELL) %>%
  group_by(rule, age_group) %>%
  summarise(max_minutes = max(g), n_at_max = n_children[which.max(g)],
            onetime_at_max = expected[which.max(g)],
            consistent_at_max = consistent[which.max(g)], .groups = "drop") %>%
  mutate(across(c(onetime_at_max, consistent_at_max), ~ round(.x, 3)))
cat("\nTimed recordings: longest M with >= ", MIN_N_CELL, " eligible children, by age ",
    "and rule (beyond this the children's awake day is too short):\n", sep = "")
print(as.data.frame(mt_reach %>% arrange(rule, age_group)), row.names = FALSE)
save_csv(mt_reach, "MT_timed_max_minutes_by_age")

mt_timed_diag <- mt_long %>%
  filter(design == "timed") %>%
  group_by(rule, g) %>%
  summarise(n_children     = n_distinct(analysis_id),
            consistent_raw = mean(hw[version == "raw"] <= REF_EPSILON + MT_TOL, na.rm = TRUE),
            consistent_adj = mean(hw[version == "adjusted"] <= REF_EPSILON + MT_TOL, na.rm = TRUE),
            hw_raw_median  = median(hw[version == "raw"], na.rm = TRUE),
            hw_adj_median  = median(hw[version == "adjusted"], na.rm = TRUE),
            share_of_day_median = median((k_median / n_segs)[version == "raw"]),
            share_of_day_p90    = unname(quantile((k_median / n_segs)[version == "raw"], .9)),
            .groups = "drop") %>%
  filter(n_children >= MIN_N_CELL) %>%
  mutate(across(c(consistent_raw:share_of_day_p90), ~ round(.x, 3)))
cat("\nTimed recordings, individual consistency: raw vs adjusted and share of the ",
    "day in one window:\n", sep = "")
print(as.data.frame(mt_timed_diag %>% arrange(rule, g)), row.names = FALSE)
save_csv(mt_timed_diag, "MT_timed_consistency_diagnostic")

chk_rand <- local({
  set.seed(MT_SEED + 999)
  hw <- vapply(units$analysis_id, function(a) {
    tl <- tls[[a]]; unname(ci_halfwidth(draw_random_wr(tl, min(100, tl$n), MT_B)))
  }, numeric(1))
  mean(hw <= REF_EPSILON)
})
cat("\nReproduction check: random segments, all children, N = 100: pass rate",
    round(chk_rand, 3), "(main pipeline .964)\n")
cat("Timed screens dropped from the adjusted results because the screen held",
    "the whole day:", sum(mt_child$n_dropped_adj[mt_child$design == "timed"]),
    "of", sum(mt_child$design == "timed") * MT_B, "\n")

save_csv(mt_child,      "MT_per_child")
save_csv(mt_sum,        "MT_summary_by_grid")
save_csv(mt_by_age,     "MT_summary_by_age")
save_csv(mt_rank,       "MT_ranking_by_grid")
save_csv(mt_pred,       "MT_prediction_by_grid")
save_csv(mt_pred_refs,  "MT_prediction_fullday_refs")
save_csv(mt_table,      "MT_main_table_long")
save_csv(mt_headline,   "MT_main_table_headline")
save_csv(mt_age_cross,  "MT_by_age_nstar")

# ---- Accuracy: one sample per child, 1,000 simulated studies -----------------
AO_DIR    <- file.path(PROJECT_ROOT, "05_Output", "final_checks", "Tables")
MT_TABLES <- file.path(PROJECT_ROOT, "05_Output", "main_table", "Tables")
dir.create(AO_DIR, showWarnings = FALSE, recursive = TRUE)
ao_csv <- function(df, name) { write_csv(df, file.path(AO_DIR, paste0(name, ".csv")))
  cat("  saved", paste0(name, ".csv"), "\n") }

mt_cross <- function(g, y, target) {
  o <- order(g); g <- g[o]; y <- y[o]
  if (!length(g)) return(c(interp = NA_real_, grid = NA_real_))
  hit <- which(y >= target)
  c(interp = if (length(hit) && hit[1] == 1) g[1] else interp_cross_up(g, y, target),
    grid   = if (length(hit)) g[hit[1]] else NA_real_)
}

AO_STUDIES <- 1000
AO_TARGET  <- 0.90
AO_DESIGNS <- c("random", "consecutive", "split5", "timed", "timed5")

cat("\n", strrep("=", 70), "\nACCURACY: ONE SCREEN PER CHILD, ", AO_STUDIES,
    " STUDIES\n", strrep("=", 70), "\n", sep = "")

age_of <- setNames(as.character(units$age_group), units$analysis_id)
ao_rows <- list(); ao_age_rows <- list()
for (design in AO_DESIGNS) {
  set.seed(MT_SEED + 700 + match(design, AO_DESIGNS))
  for (g in mt_grid[[design]]) {
    ok <- units$analysis_id[vapply(units$analysis_id, function(a)
      mt_ok(design, tls[[a]], g, 1), logical(1))]
    if (!length(ok)) next
    H <- matrix(NA, length(ok), AO_STUDIES)
    for (j in seq_along(ok)) {
      tl <- tls[[ok[j]]]
      d  <- mt_draw[[design]](tl, g, AO_STUDIES)
      n  <- tl$n
      f  <- if (mt_adjust[[design]])
        ifelse(d$k < n, sqrt(pmax(n - d$k, 0) / max(n - 1, 1)), NA_real_) else
          rep(1, AO_STUDIES)
      hit <- abs((d$cp - p_day_all[[ok[j]]]) / f) <= REF_EPSILON + MT_TOL
      hit[is.na(d$cp) & !is.na(f)] <- FALSE
      H[j, ] <- hit
    }
    pct <- colMeans(H, na.rm = TRUE)
    ao_rows[[length(ao_rows) + 1]] <- tibble(
      design = design, g = g, unit = MT_UNIT[[design]], n_children = length(ok),
      accuracy = mean(pct), study_q05 = unname(quantile(pct, .05)),
      study_q95 = unname(quantile(pct, .95)), p_study_ge90 = mean(pct >= AO_TARGET))
    for (ag in unique(age_of[ok])) {
      idx <- which(age_of[ok] == ag)
      pa  <- colMeans(H[idx, , drop = FALSE], na.rm = TRUE)
      ao_age_rows[[length(ao_age_rows) + 1]] <- tibble(
        design = design, g = g, age_group = ag, n_children = length(idx),
        accuracy = mean(pa, na.rm = TRUE),
        study_q05 = unname(quantile(pa, .05, na.rm = TRUE)),
        study_q95 = unname(quantile(pa, .95, na.rm = TRUE)))
    }
  }
  cat("  ", MT_DESIGN_LABELS[[design]], "done\n")
}
ao     <- bind_rows(ao_rows)
ao_age <- bind_rows(ao_age_rows)

ao_cross <- ao %>% filter(n_children >= MIN_N_CELL) %>%
  group_by(design, unit) %>% arrange(g, .by_group = TRUE) %>%
  summarise(at90 = mt_cross(g, accuracy, AO_TARGET)[["interp"]],
            peak = max(accuracy), g_max = last(g), .groups = "drop")
ao_cross_age <- ao_age %>% filter(n_children >= MIN_N_CELL) %>%
  group_by(design, age_group) %>% arrange(g, .by_group = TRUE) %>%
  summarise(at90 = mt_cross(g, accuracy, AO_TARGET)[["interp"]],
            at_max = last(accuracy), g_max = last(g), .groups = "drop") %>%
  mutate(unit = MT_UNIT[design])

ao_csv(ao,           "AO_accuracy_one_screen_by_grid")
ao_csv(ao_age,       "AO_accuracy_one_screen_by_age")
ao_csv(ao_cross,     "AO_accuracy_one_screen_crossings")
ao_csv(ao_cross_age, "AO_accuracy_one_screen_crossings_by_age")

# ---- Comparison with the main table ------------------------------------------
fmt_len <- function(x, unit) ifelse(is.na(x), "NR",
  ifelse(unit == "segments", sprintf("%.0f", x),
         ifelse(x < 59.5, sprintf("%.0f min", x), sprintf("%.1f h", x / 60))))
cat("\n-- Overall: length where 90% of children's single screens are accurate --\n")
old_file <- file.path(MT_TABLES, "MT_main_table_long.csv")
old <- if (file.exists(old_file)) read_csv(old_file, show_col_types = FALSE) %>%
  filter(purpose == "onetime", rule == "enough", version == "adjusted",
         grepl("90%", criterion)) %>% select(design, main_table = value) else NULL
out <- ao_cross %>% { if (!is.null(old)) left_join(., old, by = "design") else
  mutate(., main_table = NA_real_) } %>%
  transmute(design, one_screen_studies = fmt_len(at90, unit),
            main_table = fmt_len(main_table, unit),
            peak = sprintf("%.0f%%", 100 * peak))
print(as.data.frame(out), row.names = FALSE)

old_sum_file <- file.path(MT_TABLES, "MT_summary_by_grid.csv")
if (file.exists(old_sum_file)) {
  os <- read_csv(old_sum_file, show_col_types = FALSE) %>%
    filter(rule == "enough", version == "adjusted") %>% select(design, g, old = expected)
  cmp <- ao %>% filter(n_children >= MIN_N_CELL) %>% inner_join(os, by = c("design", "g"))
  cat("Accuracy curve vs main table: largest difference at any tested length",
      sprintf("%.3f", max(abs(cmp$accuracy - cmp$old))), "(expect < .01)\n")
}

cat("\n-- By age: length where 90% of single screens are accurate --\n")
ao_cross_age %>%
  mutate(txt = ifelse(is.na(at90), sprintf("NR (%.0f%%)", floor(100 * at_max)),
                      fmt_len(at90, unit)),
         age_group = factor(age_group, levels = levels(units$age_group))) %>%
  select(age_group, design, txt) %>%
  pivot_wider(names_from = design, values_from = txt) %>%
  arrange(age_group) %>% as.data.frame() %>% print(row.names = FALSE)
cat("\nDone. Outputs in", AO_DIR, "\n")

# ---- Prediction by visit, tighter tolerances, sample reconciliation ----------
FC_DIR <- file.path(PROJECT_ROOT, "05_Output", "final_checks")
FC_TAB <- file.path(FC_DIR, "Tables")
dir.create(FC_TAB, showWarnings = FALSE, recursive = TRUE)
fc_csv  <- function(df, name) { write_csv(df, file.path(FC_TAB, paste0(name, ".csv")))
  cat("  saved", paste0(name, ".csv"), "\n") }

mt_cross <- function(g, y, target) {
  o <- order(g); g <- g[o]; y <- y[o]
  if (!length(g)) return(c(interp = NA_real_, grid = NA_real_))
  hit <- which(y >= target)
  c(interp = if (length(hit) && hit[1] == 1) g[1] else interp_cross_up(g, y, target),
    grid   = if (length(hit)) g[hit[1]] else NA_real_)
}

cat("\n", strrep("=", 70), "\nFINAL CHECKS\n", strrep("=", 70), "\n", sep = "")

cat("\n-- Sample reconciliation --\n")
ids_cp <- unique(cp_all$analysis_id)
ids_tl <- names(tls)
cat("Analysis sample (cp_all):", length(ids_cp), "| timelines used by the main table:",
    length(ids_tl), "\n")
fc_recon <- cp_all %>%
  filter(!analysis_id %in% ids_tl) %>%
  select(any_of(c("analysis_id", "child_id", "recording_id", "corpus_label",
                  "chronological_age", "age_group", "n_speech_segs", "cp_all"))) %>%
  left_join(onset_check, by = "analysis_id") %>%
  mutate(in_seg_counts = analysis_id %in% seg_counts$analysis_id,
         reason = case_when(
           !in_seg_counts ~ "no usable speech segments (not in seg_counts)",
           !is.na(n_na_onset) & n_na_onset > 0 ~
             "segment onsets missing: cannot be put in time order",
           TRUE ~ "other: check by hand"))
extra <- setdiff(ids_tl, ids_cp)
if (nrow(fc_recon)) print(as.data.frame(fc_recon), row.names = FALSE) else
  cat("  none: every analysed child has a timeline\n")
if (length(extra)) cat("  timelines not in cp_all:", paste(extra, collapse = ", "), "\n")
fc_csv(fc_recon, "FC_sample_reconciliation")

cat("\n-- Prediction: concurrent and longitudinal --\n")
FC_ARMS <- list(
  concurrent = list(label = "Concurrent (TP1)", cp_tp = "TP1", out_tp = "TP1",
                    outcomes = c("gfta_standard", "ppvt_standard", "evt_standard")),
  tp1_tp2 = list(label = "TP1 to TP2", cp_tp = "TP1", out_tp = "TP2",
                 outcomes = c("ppvt_standard", "evt_standard")),
  tp1_tp3 = list(label = "TP1 to TP3", cp_tp = "TP1", out_tp = "TP3",
                 outcomes = c("gfta_standard", "evt_standard")),
  tp2_tp3 = list(label = "TP2 to TP3", cp_tp = "TP2", out_tp = "TP3",
                 outcomes = c("gfta_standard", "evt_standard")))
FC_PRED_DESIGNS <- c("random", "consecutive", "timed", "split5", "timed5")
FC_OUT_COLS <- c("gfta_standard", "ppvt_standard", "evt_standard")

r2_fit <- function(X, y) {
  fit <- .lm.fit(cbind(1, X), y)
  1 - sum(fit$residuals^2) / sum((y - mean(y))^2)
}
fc_inc <- function(x, X0, y, r2_base) {
  ok <- !is.na(x)
  if (all(ok)) return(r2_fit(cbind(X0, scale(correct_cp(x))[, 1]), y) - r2_base)
  if (sum(ok) < ncol(X0) + 10) return(NA_real_)
  X0k <- X0[ok, , drop = FALSE]
  r2_fit(cbind(X0k, scale(correct_cp(x[ok]))[, 1]), y[ok]) - r2_fit(X0k, y[ok])
}
fc_short <- function(design, tl, g) {
  if (design == "timed")  return(!mt_ok("timed", tl, g, 1))
  if (design == "timed5") return(!mt_ok("timed5", tl, g, 1))
  tl$n <= g
}

fc_keys <- scores_with_cp %>% filter(tp %in% c("TP1", "TP2")) %>%
  distinct(child_id, recording_id)
fc_src <- soundscape_segs %>%
  semi_join(fc_keys, by = c("child_id", "recording_id")) %>%
  filter(!is.na(seg_onset_s)) %>%
  mutate(key = paste(child_id, recording_id, sep = "@@"))
fc_tls <- lapply(split(fc_src, fc_src$key), make_timeline)
fc_recon_cp <- tibble(key = names(fc_tls),
                      cp_recon = vapply(fc_tls, function(tl) correct_cp(mean(tl$canon)),
                                        numeric(1))) %>%
  separate(key, c("child_id", "recording_id"), sep = "@@", remove = FALSE)
cat("Soundscape timelines (TP1 and TP2 recordings):", length(fc_tls), "\n")

fc_pred_rows <- list(); fc_pred_refs <- list()
for (arm in names(FC_ARMS)) {
  A  <- FC_ARMS[[arm]]
  ai <- match(arm, names(FC_ARMS)) - 1L
  pr <- scores_with_cp %>%
    filter(tp == A$cp_tp) %>%
    mutate(age_scaled = scale(chronological_age)[, 1],
           female     = as.numeric(female))
  if (A$out_tp != A$cp_tp) {
    outc <- ss_test_scores %>% filter(tp == A$out_tp) %>%
      select(child_id, any_of(A$outcomes)) %>%
      distinct(child_id, .keep_all = TRUE)
    pr <- pr %>% select(-any_of(FC_OUT_COLS)) %>% inner_join(outc, by = "child_id")
  }
  pr <- pr %>% left_join(fc_recon_cp, by = c("child_id", "recording_id"))
  covars <- c("age_scaled", "female",
              if (isTRUE(USE_MATERNAL_ED) && "maternal_education" %in% names(pr))
                "maternal_education")
  for (outcome in A$outcomes) {
    if (!outcome %in% names(pr)) { cat("  [", arm, outcome, "] no scores\n"); next }
    base <- pr %>% filter(if_all(all_of(c(outcome, covars, "cp_recon")), ~ !is.na(.)))
    if (nrow(base) < 20) { cat("  [", arm, outcome, "] too few cases:", nrow(base), "\n"); next }
    y  <- base[[outcome]]
    X0 <- as.matrix(base[, covars])
    r2_base  <- r2_fit(X0, y)
    r2_full  <- r2_fit(cbind(X0, scale(base$cp_recon)[, 1]), y) - r2_base
    floor_r2 <- noise_floor_r2(r2_base, nrow(base), length(covars))
    fc_pred_refs[[length(fc_pred_refs) + 1]] <- tibble(
      arm = arm, arm_label = A$label, outcome = outcome, n = nrow(base),
      mean_age_at_cp = mean(base$chronological_age),
      min_age_at_cp = min(base$chronological_age),
      max_age_at_cp = max(base$chronological_age),
      r_fullday = cor(base$cp_recon, y),
      fullday_incr_r2 = r2_full, noise_floor = floor_r2,
      has_signal = r2_full > floor_r2)
    tl_list <- fc_tls[base$key]
    for (design in FC_PRED_DESIGNS) {
      set.seed(MT_SEED + 100 + 10L * ai + match(design, FC_PRED_DESIGNS))
      grid <- if (MT_UNIT[[design]] == "minutes") MT_PRED_M_GRID else MT_PRED_N_GRID
      for (g in grid) {
        full_day <- 0L
        draws <- vapply(tl_list, function(tl) {
          if (fc_short(design, tl, g)) {
            full_day <<- full_day + 1L
            return(rep(mean(tl$canon), MT_PRED_REPS))
          }
          mt_draw[[design]](tl, g, MT_PRED_REPS)$cp
        }, numeric(MT_PRED_REPS))
        inc <- apply(draws, 1, fc_inc, X0 = X0, y = y, r2_base = r2_base)
        fc_pred_rows[[length(fc_pred_rows) + 1]] <- tibble(
          arm = arm, outcome = outcome, design = design, g = g,
          unit = MT_UNIT[[design]], n_model = nrow(base), n_full_day = full_day,
          mean_empty = mean(rowSums(is.na(draws))),
          incr_r2 = mean(inc, na.rm = TRUE),
          r_sample = mean(apply(draws, 1, function(cp) suppressWarnings(
            cor(cp, y, use = "complete.obs"))), na.rm = TRUE),
          r2_lo = unname(quantile(inc, .10, na.rm = TRUE)),
          r2_hi = unname(quantile(inc, .90, na.rm = TRUE)),
          frac_of_fullday = mean(inc, na.rm = TRUE) / r2_full)
      }
    }
    cat(sprintf("  %-10s %-14s n = %3d | r = %.2f | full-day incremental R2 = %.3f | floor = %.3f%s\n",
                arm, outcome, nrow(base), cor(base$cp_recon, y), r2_full, floor_r2,
                if (r2_full > floor_r2) "" else "  (below noise floor: not interpreted)"))
  }
}
fc_pred      <- bind_rows(fc_pred_rows)
fc_pred_refs <- bind_rows(fc_pred_refs)

fc_pred_cross <- fc_pred %>%
  left_join(fc_pred_refs %>% select(arm, outcome, has_signal), by = c("arm", "outcome")) %>%
  group_by(arm, outcome, design, unit) %>% arrange(g, .by_group = TRUE) %>%
  summarise(has_signal = first(has_signal),
            at80 = if (first(has_signal)) mt_cross(g, frac_of_fullday, .80)[["interp"]] else NA_real_,
            at90 = if (first(has_signal)) mt_cross(g, frac_of_fullday, .90)[["interp"]] else NA_real_,
            frac_at_max = last(frac_of_fullday), g_max = last(g), .groups = "drop")

fc_csv(fc_pred,       "FC_prediction_by_grid")
fc_csv(fc_pred_refs,  "FC_prediction_fullday_refs")
fc_csv(fc_pred_cross, "FC_prediction_crossings")

cat("\n-- Accuracy at stricter tolerances (enough-speech rule, adjusted) --\n")
FC_EPS <- c(0.03, 0.05, 0.10)
FC_ACC_DESIGNS <- c("random", "consecutive", "split5", "timed", "timed5")
fc_acc_rows <- list()
for (design in FC_ACC_DESIGNS) {
  set.seed(MT_SEED + 500 + match(design, FC_ACC_DESIGNS))
  for (g in mt_grid[[design]]) {
    ok <- units$analysis_id[vapply(units$analysis_id, function(a)
      mt_ok(design, tls[[a]], g, 1), logical(1))]
    if (!length(ok)) next
    H <- matrix(NA_real_, length(ok), length(FC_EPS))
    for (j in seq_along(ok)) {
      tl <- tls[[ok[j]]]
      d  <- mt_draw[[design]](tl, g, MT_B)
      n  <- tl$n
      f  <- if (mt_adjust[[design]])
        ifelse(d$k < n, sqrt(pmax(n - d$k, 0) / max(n - 1, 1)), NA_real_) else rep(1, MT_B)
      e  <- (d$cp - p_day_all[[ok[j]]]) / f
      empty <- is.na(d$cp)
      for (q in seq_along(FC_EPS)) {
        hit <- abs(e) <= FC_EPS[q] + MT_TOL
        hit[empty & !is.na(f)] <- FALSE
        H[j, q] <- if (all(is.na(f))) NA_real_ else mean(hit, na.rm = TRUE)
      }
    }
    fc_acc_rows[[length(fc_acc_rows) + 1]] <- tibble(
      analysis_id = rep(ok, length(FC_EPS)), design = design, g = g,
      eps = rep(FC_EPS, each = length(ok)), h = as.vector(H))
  }
  cat("  ", MT_DESIGN_LABELS[[design]], "done\n")
}
fc_acc <- bind_rows(fc_acc_rows) %>% filter(!is.na(h)) %>%
  left_join(units %>% select(analysis_id, age_group), by = "analysis_id")
fc_acc_sum <- fc_acc %>% group_by(design, g, eps) %>%
  summarise(n_children = n(), expected = mean(h), .groups = "drop")
fc_acc_age <- fc_acc %>% group_by(design, g, eps, age_group) %>%
  summarise(n_children = n(), expected = mean(h), .groups = "drop")
fc_acc_cross <- fc_acc_sum %>% filter(n_children >= MIN_N_CELL) %>%
  group_by(design, eps) %>% arrange(g, .by_group = TRUE) %>%
  summarise(at90 = mt_cross(g, expected, .90)[["interp"]],
            peak = max(expected), g_at_peak = g[which.max(expected)],
            g_max = last(g), .groups = "drop") %>%
  mutate(unit = MT_UNIT[design])
fc_csv(fc_acc_sum,   "FC_accuracy_epsilon_by_grid")
fc_csv(fc_acc_age,   "FC_accuracy_epsilon_by_age")
fc_csv(fc_acc_cross, "FC_accuracy_epsilon_crossings")

cat("\n-- Checks --\n")
mt_pred_old <- file.path(MT_TABLES, "MT_prediction_by_grid.csv")
if (file.exists(mt_pred_old)) {
  old <- read_csv(mt_pred_old, show_col_types = FALSE)
  cmp <- fc_pred %>% filter(arm == "concurrent") %>%
    inner_join(old %>% select(outcome, design, g, old = frac_of_fullday),
               by = c("outcome", "design", "g"))
  cat("Concurrent prediction vs main table:", nrow(cmp), "matching rows; largest difference",
      signif(max(abs(cmp$frac_of_fullday - cmp$old)), 3), "(expect 0)\n")
}
mt_sum_old <- file.path(MT_TABLES, "MT_summary_by_grid.csv")
if (file.exists(mt_sum_old)) {
  old <- read_csv(mt_sum_old, show_col_types = FALSE) %>%
    filter(rule == "enough", version == "adjusted")
  cmp <- fc_acc_sum %>% filter(eps == 0.10, n_children >= MIN_N_CELL) %>%
    inner_join(old %>% select(design, g, old = expected), by = c("design", "g"))
  cat("Accuracy at +/- .10 vs main table (enough, adjusted): largest difference",
      sprintf("%.3f", max(abs(cmp$expected - cmp$old))),
      "(expect < .02: different random draws)\n")
}

cat("\n-- Summary: prediction (shortest length keeping 80% of the full-day signal) --\n")
fc_pred_cross %>%
  mutate(txt = case_when(!has_signal ~ "no full-day signal",
                         is.na(at80) ~ sprintf("NR (%.0f%% at %s)", 100 * frac_at_max, g_max),
                         TRUE ~ sprintf("%.0f", at80))) %>%
  select(arm, outcome, design, txt) %>%
  pivot_wider(names_from = design, values_from = txt) %>%
  as.data.frame() %>% print(row.names = FALSE)
cat("(segments for random / consecutive / split5; awake minutes for timed / timed5)\n")

cat("\n-- Summary: accuracy, shortest length with 90% of screens within tolerance --\n")
fc_acc_cross %>%
  mutate(txt = ifelse(is.na(at90), sprintf("NR (peak %.0f%%)", floor(100 * peak)),
                      sprintf("%.0f", at90))) %>%
  select(design, eps, txt) %>%
  pivot_wider(names_from = eps, names_prefix = "eps_", values_from = txt) %>%
  as.data.frame() %>% print(row.names = FALSE)
cat("\nDone. Outputs in", FC_DIR, "\n")

# ---- Sample descriptives (Tables 1 and 2) ------------------------------------
SD_DIR <- file.path(PROJECT_ROOT, "05_Output", "final_checks", "Tables")
dir.create(SD_DIR, showWarnings = FALSE, recursive = TRUE)
sd_csv <- function(df, name) { write_csv(df, file.path(SD_DIR, paste0(name, ".csv")))
  cat("  saved", paste0(name, ".csv"), "\n") }
pr  <- function(df) print(as.data.frame(df), row.names = FALSE)
num <- function(x) suppressWarnings(as.numeric(x))
norm_id <- function(x) toupper(sub("^0+(?=.)", "", gsub("[^A-Za-z0-9]", "", as.character(x)), perl = TRUE))

cat("\n", strrep("=", 70), "\nSAMPLE DESCRIPTIVES\n", strrep("=", 70), "\n", sep = "")

# ---- 1. Analytic sample and file index ---------------------------------------
ids <- units$analysis_id
sel <- selected_recordings
if (!"analysis_id" %in% names(sel)) sel$analysis_id <- sel$child_id
sel <- sel %>% filter(analysis_id %in% ids) %>%
  mutate(age_group = units$age_group[match(analysis_id, units$analysis_id)],
         awake_h   = vapply(tls[analysis_id], function(t) t$a_end, numeric(1)) / 3600,
         usable    = vapply(tls[analysis_id], function(t) t$n, numeric(1)),
         raw_id    = str_remove(child_id, paste0("^", corpus_label, "_")))
cat("Analytic sample:", nrow(sel), "children\n")

if (!exists("idx") || !all(c("path", "raw_id", "rec") %in% names(idx))) {
  cat("Indexing _babar.csv files...\n")
  idx <- map_dfr(unique(sel$corpus_label), function(corp) {
    fs <- list.files(file.path(ALG_OUTPUT_DIR, corp), pattern = "_babar\\.csv$",
                     recursive = TRUE, full.names = TRUE)
    b  <- basename(fs)
    tibble(corpus_label = corp, path = fs,
           raw_id = str_split_fixed(b, "_", 3)[, 1],
           rec    = str_split_fixed(b, "_", 3)[, 2])
  })
}
idx <- idx %>% mutate(k_id = norm_id(raw_id), k_rec = norm_id(rec))

# ---- 2. Match each selected recording to its file ----------------------------
m <- sel %>% select(analysis_id, child_id, corpus_label, raw_id, recording_id) %>%
  mutate(k_id = norm_id(raw_id), k_rec = norm_id(recording_id))
t1 <- m %>% inner_join(idx %>% select(corpus_label, k_id, k_rec, path),
                       by = c("corpus_label", "k_id", "k_rec"), relationship = "many-to-many") %>%
  distinct(analysis_id, .keep_all = TRUE) %>% mutate(how = "id+recording")
one <- idx %>% group_by(corpus_label, k_id) %>% filter(n() == 1) %>% ungroup()
t2 <- m %>% filter(!analysis_id %in% t1$analysis_id) %>%
  inner_join(one %>% select(corpus_label, k_id, path), by = c("corpus_label", "k_id")) %>%
  mutate(how = "only file")
t3 <- tibble()
left <- setdiff(m$analysis_id, c(t1$analysis_id, t2$analysis_id))
if (length(left) && exists("seg_speech") && "recording_filename" %in% names(seg_speech)) {
  rf <- seg_speech %>% filter(analysis_id %in% left, !is.na(recording_filename)) %>%
    distinct(analysis_id, recording_filename) %>% distinct(analysis_id, .keep_all = TRUE)
  cand <- idx %>% filter(corpus_label %in% m$corpus_label[m$analysis_id %in% left])
  cat("Reading recording_filename from", nrow(cand), "candidate files...\n")
  cand$rf <- vapply(cand$path, function(p) tryCatch({
    x <- read_csv(p, n_max = 1, show_col_types = FALSE,
                  col_select = any_of("recording_filename"),
                  col_types = cols(.default = col_character()))
    if (nrow(x) && "recording_filename" %in% names(x)) x$recording_filename[1] else NA_character_
  }, error = function(e) NA_character_), character(1))
  t3 <- m %>% inner_join(rf, by = "analysis_id") %>%
    inner_join(cand %>% filter(!is.na(rf)) %>% select(corpus_label, rf, path),
               by = c("corpus_label", "recording_filename" = "rf")) %>%
    distinct(analysis_id, .keep_all = TRUE) %>% mutate(how = "recording_filename") %>%
    select(-recording_filename)
}
matched <- bind_rows(t1, t2, t3) %>% distinct(analysis_id, .keep_all = TRUE)
cat("\n-- File matching --\n")
pr(matched %>% count(corpus_label, how))
unm <- m %>% filter(!analysis_id %in% matched$analysis_id)
cat("Still unmatched:", nrow(unm), "\n")
if (nrow(unm)) for (corp in unique(unm$corpus_label)) {
  cat("  ", corp, ": selected ids e.g.",
      paste(head(paste(unm$raw_id, unm$recording_id)[unm$corpus_label == corp], 4), collapse = ", "),
      "| files e.g.", paste(head(basename(idx$path[idx$corpus_label == corp]), 4), collapse = ", "), "\n")
}

# ---- 3. Read babar + sm file for each matched recording ----------------------
META <- c("gender", "language_input", "maternal_education", "family_income",
          "race", "ethnicity", "recording_hrs")
read_rec <- function(bp) {
  b <- suppressWarnings(read_csv(bp, show_col_types = FALSE,
         col_select = any_of(c("seg_duration_s", "seg_onset_s", "seg_offset_s", META)),
         col_types = cols(.default = col_character())))
  nb <- nrow(b)
  d1 <- if ("seg_duration_s" %in% names(b)) num(b$seg_duration_s) else rep(NA_real_, nb)
  d2 <- if (all(c("seg_onset_s", "seg_offset_s") %in% names(b)))
    num(b$seg_offset_s) - num(b$seg_onset_s) else rep(NA_real_, nb)
  sp <- sub("_babar\\.csv$", "_sm.csv", bp)
  s  <- if (file.exists(sp)) tryCatch(suppressWarnings(read_csv(sp, show_col_types = FALSE,
          col_select = any_of(c("CHN_seg_id", "seg_duration_s")),
          col_types = cols(.default = col_character()))), error = function(e) NULL) else NULL
  if (!is.null(s) && "CHN_seg_id" %in% names(s)) {
    s1 <- s[!duplicated(s$CHN_seg_id), , drop = FALSE]
    sd <- if ("seg_duration_s" %in% names(s1)) num(s1$seg_duration_s) else rep(NA_real_, nrow(s1))
    sm_segs <- nrow(s1)
  } else { sd <- numeric(0); sm_segs <- NA_integer_ }
  bind_cols(b %>% slice(1) %>% select(any_of(META)), tibble(
    babar_rows = nb,
    b_na  = sum(is.na(d1)), b_lt1 = sum(d1 < 1, na.rm = TRUE), b_gt5 = sum(d1 > 5, na.rm = TRUE),
    b_med = median(d1, na.rm = TRUE),
    b2_lt1 = sum(d2 < 1, na.rm = TRUE), b2_gt5 = sum(d2 > 5, na.rm = TRUE),
    b2_med = median(d2, na.rm = TRUE),
    sm_file = !is.null(s), sm_segs = sm_segs,
    sm_lt1 = sum(sd < 1, na.rm = TRUE), sm_gt5 = sum(sd > 5, na.rm = TRUE),
    sm_med = if (length(sd)) median(sd, na.rm = TRUE) else NA_real_))
}
cat("\nReading", nrow(matched), "babar + sm files...\n")
info <- map_dfr(seq_len(nrow(matched)), function(i) {
  if (i %% 25 == 0) cat("  ", i, "of", nrow(matched), "\n")
  tryCatch(read_rec(matched$path[i]), error = function(e) tibble(babar_rows = NA_integer_)) %>%
    mutate(analysis_id = matched$analysis_id[i], .before = 1)
})

d <- sel %>% left_join(info, by = "analysis_id", suffix = c("", ".file"))
.col <- function(nm) if (nm %in% names(d)) num(d[[nm]]) else rep(NA_real_, nrow(d))
summ_first <- summary_th %>% group_by(child_id) %>%
  slice_min(chronological_age, n = 1, with_ties = FALSE) %>% ungroup() %>%
  transmute(child_id, rec_hrs_summary = num(recording_hrs))
d <- d %>% left_join(summ_first, by = "child_id")
d$rec_hrs <- coalesce(.col("recording_hrs"), .col("recording_hrs.file"), d$rec_hrs_summary)
d$sex <- case_when(toupper(substr(as.character(d$gender), 1, 1)) %in% c("F") ~ "F",
                   toupper(substr(as.character(d$gender), 1, 1)) %in% c("M") ~ "M",
                   TRUE ~ NA_character_)
n_summ <- summary_th %>% group_by(child_id) %>%
  summarise(n_recs = n_distinct(timepoint),
            age_span = max(chronological_age, na.rm = TRUE) - min(chronological_age, na.rm = TRUE),
            .groups = "drop")
d <- d %>% left_join(n_summ, by = "child_id") %>%
  mutate(n_recs = coalesce(n_recs, 1L), age_span = coalesce(age_span, 0))

# ---- 4. Durations: were segments limited to 1-5 s? ---------------------------
cat("\n-- Segment durations by corpus (% of segments) --\n")
dur <- d %>% group_by(corpus_label) %>% summarise(
  babar_rows   = sum(babar_rows, na.rm = TRUE),
  b_pct_na     = round(100 * sum(b_na, na.rm = TRUE) / babar_rows, 1),
  b_pct_lt1    = round(100 * sum(b_lt1, na.rm = TRUE) / babar_rows, 1),
  b_pct_gt5    = round(100 * sum(b_gt5, na.rm = TRUE) / babar_rows, 1),
  b_med        = round(median(b_med, na.rm = TRUE), 2),
  on_off_lt1   = round(100 * sum(b2_lt1, na.rm = TRUE) / babar_rows, 1),
  on_off_gt5   = round(100 * sum(b2_gt5, na.rm = TRUE) / babar_rows, 1),
  on_off_med   = round(median(b2_med, na.rm = TRUE), 2),
  sm_files     = sum(sm_file, na.rm = TRUE),
  sm_segs      = sum(sm_segs, na.rm = TRUE),
  sm_pct_lt1   = round(100 * sum(sm_lt1, na.rm = TRUE) / sm_segs, 1),
  sm_pct_gt5   = round(100 * sum(sm_gt5, na.rm = TRUE) / sm_segs, 1),
  sm_med       = round(median(sm_med, na.rm = TRUE), 2), .groups = "drop")
pr(dur); sd_csv(dur, "SD_durations_by_corpus")

# ---- 5. Tables by corpus and age ---------------------------------------------
q <- function(x, p) unname(quantile(x, p, na.rm = TRUE))
iqr <- function(x, f = "%.0f") sprintf(paste0(f, "-", f), q(x, .25), q(x, .75))
summ <- function(df) df %>% summarise(
  n_children   = n(),
  age_M_range  = sprintf("%.1f (%.0f-%.0f)", mean(chronological_age), min(chronological_age), max(chronological_age)),
  multi_recs   = sprintf("%d (%.0f%%)", sum(n_recs >= 2), 100 * mean(n_recs >= 2)),
  multi_span1  = sum(n_recs >= 2 & age_span >= 1),
  rec_hrs_na   = sum(is.na(rec_hrs)),
  chn_na       = sum(is.na(sm_segs)),
  pct_kept     = round(100 * sum(usable[!is.na(sm_segs)]) / sum(sm_segs, na.rm = TRUE), 1),
  female       = sprintf("%d of %d", sum(sex == "F", na.rm = TRUE), sum(!is.na(sex))),
  rec_hrs_md   = sprintf("%.1f (%s)", median(rec_hrs, na.rm = TRUE), iqr(rec_hrs, "%.1f")),
  awake_h_md   = sprintf("%.1f (%s)", median(awake_h), iqr(awake_h, "%.1f")),
  chn_segs_md  = sprintf("%.0f (%s)", median(sm_segs, na.rm = TRUE), iqr(sm_segs)),
  usable_md    = sprintf("%.0f (%s)", median(usable), iqr(usable)),
  .groups = "drop")
by_corpus <- bind_rows(d %>% group_by(group = corpus_label) %>% summ(),
                       d %>% mutate(group = "All") %>% group_by(group) %>% summ())
by_age <- bind_rows(d %>% group_by(group = as.character(age_group)) %>% summ(),
                    d %>% mutate(group = "All") %>% group_by(group) %>% summ()) %>%
  mutate(group = factor(group, levels = c(AGE_LABELS, "All"))) %>% arrange(group)
cat("\n-- By corpus: median (IQR); chn_segs = CHN segments sent to the classifier --\n"); pr(by_corpus)
cat("\n-- By age group --\n"); pr(by_age)
sd_csv(by_corpus, "SD_by_corpus"); sd_csv(by_age, "SD_by_age")

cat("\n-- Multiple recordings (summary file) --\n")
cat("Children with >= 2 recordings:", sum(d$n_recs >= 2), "of", nrow(d),
    sprintf("(%.1f%%)", 100 * mean(d$n_recs >= 2)), "\n")
cat("  ... at least 1 month apart:", sum(d$n_recs >= 2 & d$age_span >= 1),
    sprintf("(%.1f%%)", 100 * mean(d$n_recs >= 2 & d$age_span >= 1)), "\n")
cat("  ... span among those 1+ month apart: median",
    round(median(d$age_span[d$n_recs >= 2 & d$age_span >= 1]), 1), "months, range",
    paste(round(range(d$age_span[d$n_recs >= 2 & d$age_span >= 1]), 1), collapse = "-"), "\n")
pr(d %>% count(n_recs) %>% mutate(pct = round(100 * n / sum(n), 1)))

# ---- 6. Demographics for the corpora that were unmatched before --------------
cat("\n-- Demographics now available for SanJoaquin, OPTO, VOCEYE --\n")
for (cc in intersect(c("gender", "language_input", "maternal_education",
                       "family_income", "race", "ethnicity"), names(d))) {
  cat("\n", cc, "\n", sep = "")
  pr(d %>% filter(corpus_label %in% c("SanJoaquin", "OPTO", "VOCEYE")) %>%
       mutate(v = ifelse(is.na(.data[[cc]]) | .data[[cc]] %in% c("", "NA"), "missing",
                         as.character(.data[[cc]]))) %>%
       count(corpus_label, v))
}
sd_csv(d %>% select(analysis_id, corpus_label, age_group, chronological_age, any_of(META),
                    sex, rec_hrs, awake_h, sm_segs, usable, n_recs, age_span),
       "SD_per_child")
cat("\nDone. Outputs in", SD_DIR, "\n")

# ---- Figures and tables for the main text ------------------------------------
suppressPackageStartupMessages(library(stringr))
MT_DIR  <- file.path(PROJECT_ROOT, "05_Output", "main_table", "Tables")
FC_DIR  <- file.path(PROJECT_ROOT, "05_Output", "final_checks", "Tables")
CP_FILE <- file.path(MT_DIR, "cp_full_day.csv")
OUT_DIR <- file.path(PROJECT_ROOT, "05_Output", "paper")
FIG_DIR <- file.path(OUT_DIR, "Figures"); TAB_DIR <- file.path(OUT_DIR, "Tables")
dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TAB_DIR, recursive = TRUE, showWarnings = FALSE)

MIN_N  <- 10
TARGET <- 0.90
RULE   <- "enough"
CORR_A <- 0.2118; CORR_B <- 0.769

# ---- Read --------------------------------------------------------------------
rd <- function(dir, f) {
  p <- file.path(dir, f)
  if (!file.exists(p)) stop("Missing input: ", p)
  read_csv(p, show_col_types = FALSE)
}
sumg <- rd(MT_DIR, "MT_summary_by_grid.csv")
suma <- rd(MT_DIR, "MT_summary_by_age.csv")
rnk  <- rd(MT_DIR, "MT_ranking_by_grid.csv")
tab  <- rd(MT_DIR, "MT_main_table_long.csv")
pcd  <- rd(MT_DIR, "MT_per_child.csv")
ao   <- rd(FC_DIR, "AO_accuracy_one_screen_by_grid.csv")
aoa  <- rd(FC_DIR, "AO_accuracy_one_screen_by_age.csv")
fcp  <- rd(FC_DIR, "FC_prediction_by_grid.csv")
fcr  <- rd(FC_DIR, "FC_prediction_fullday_refs.csv")
epsg <- rd(FC_DIR, "FC_accuracy_epsilon_by_grid.csv")
sdv  <- rd(FC_DIR, "SD_per_child.csv")
cpd  <- read_csv(CP_FILE, show_col_types = FALSE)

kids <- pcd %>% distinct(analysis_id, n_segs, awake_min, chronological_age, age_group)
stopifnot(!anyDuplicated(kids$analysis_id))
N_KIDS <- nrow(kids)
cat("Children in the analytic sample:", N_KIDS, "\n")

# ---- Labels, colours, helpers ------------------------------------------------
AGE_KEYS <- c("3-6mo", "6-9mo", "9-12mo", "12-24mo", "24-36mo", "36-48mo", "48-72mo")
AGE_LAB  <- setNames(gsub("-", "–", sub("mo$", "", AGE_KEYS)), AGE_KEYS)
AGE_N    <- table(factor(kids$age_group, levels = AGE_KEYS))
AGE_TICK <- setNames(paste0(AGE_LAB, "\nn = ", AGE_N), AGE_KEYS)
AGE_STRIP <- setNames(paste0(AGE_LAB, " mo\nn = ", AGE_N), AGE_KEYS)

SPREAD <- c(random = "Random segments (best case)", split5 = "Five sessions",
            consecutive = "One stretch", timed = "One stretch", timed5 = "Five sessions",
            split10 = "Ten sessions")
COL <- c("Random segments (best case)" = "#0072B2", "Five sessions" = "#882255",
         "One stretch" = "#D55E00", "Ten sessions" = "#CC79A7")
UNIT_OF <- c(random = "segments", split5 = "segments", consecutive = "segments",
             split10 = "segments", timed = "minutes", timed5 = "minutes")
SEG_DES <- c("random", "split5", "consecutive"); TIM_DES <- c("timed5", "timed")
STD <- c(accuracy = "Accuracy", repeatability = "Repeatability",
         correlation = "Correlation (r ≥ .90)")

fmt_n    <- function(x) ifelse(is.na(x), NA_character_,
                               formatC(round(x), format = "d", big.mark = ","))
fmt_time <- function(m) ifelse(is.na(m), NA_character_,
                               ifelse(m < 59.5, sprintf("%.0f min", m),
                                      sprintf("%.1f h", m / 60)))
fmt_val  <- function(x, unit) if (unit == "segments") fmt_n(x) else fmt_time(x)
pct_fl   <- function(y) sprintf("%.0f%%", floor(100 * y + 1e-9))

cross <- function(g, y, target = TARGET) {
  ok <- is.finite(g) & is.finite(y); g <- g[ok]; y <- y[ok]
  o <- order(g); g <- g[o]; y <- y[o]
  hit <- which(y >= target)
  if (!length(hit)) return(NA_real_)
  i <- hit[1]
  if (i == 1 || y[i] == y[i - 1]) return(g[i])
  x1 <- log10(g[i - 1]); x2 <- log10(g[i])
  10^(x1 + (target - y[i - 1]) * (x2 - x1) / (y[i] - y[i - 1]))
}
span_at <- function(des, N, col = "span_median") {
  s <- sumg %>% filter(design == des, rule == RULE, version == "adjusted",
                       n_children >= MIN_N, !is.na(.data[[col]])) %>% arrange(g)
  if (is.na(N) || nrow(s) < 2) return(NA_real_)
  approx(log10(s$g), s[[col]], xout = log10(N), rule = 2)$y
}

theme_paper <- function(base = 8) {
  theme_minimal(base_size = base, base_family = "sans") +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "grey92", linewidth = 0.25),
          axis.line  = element_line(colour = "grey30", linewidth = 0.3),
          axis.ticks = element_line(colour = "grey30", linewidth = 0.3),
          axis.ticks.length = unit(2, "pt"),
          axis.text  = element_text(colour = "grey20", size = base - 0.5),
          axis.title = element_text(colour = "grey10", size = base),
          plot.title = element_text(face = "bold", size = base + 0.5, hjust = 0,
                                    margin = margin(b = 1)),
          plot.subtitle = element_text(colour = "grey35", size = base - 1,
                                       margin = margin(b = 4)),
          strip.text = element_text(face = "bold", size = base - 0.5, hjust = 0),
          legend.position = "bottom", legend.justification = "center",
          legend.title = element_blank(), legend.text = element_text(size = base - 0.5),
          legend.key.width = unit(14, "pt"), legend.key.height = unit(8, "pt"),
          legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(2, "pt"),
          plot.tag = element_text(face = "bold", size = base + 2),
          plot.margin = margin(3, 6, 3, 3))
}
target_line <- function(y = TARGET, lab = "90%", x, right = FALSE) list(
  geom_hline(yintercept = y, linetype = "22", colour = "grey45", linewidth = 0.35),
  annotate("text", x = x, y = y, label = lab, hjust = if (right) 1 else 0,
           vjust = if (right) 1.5 else -0.45,
           size = 2.3, colour = "grey40"))
cross_marks <- function(d, y = TARGET) list(
  geom_segment(data = d, aes(x = x, xend = x, y = -Inf, yend = y, colour = spread),
               linewidth = 0.45, alpha = 0.7, show.legend = FALSE),
  geom_point(data = d, aes(x = x, y = y, colour = spread), size = 1.6, shape = 21,
             fill = "white", stroke = 0.8, show.legend = FALSE))

pdf_dev <- if (capabilities("cairo")) cairo_pdf else pdf
save_fig <- function(p, name, w, h) {
  ggsave(file.path(FIG_DIR, paste0(name, ".pdf")), p, width = w, height = h, device = pdf_dev)
  ggsave(file.path(FIG_DIR, paste0(name, ".png")), p, width = w, height = h, dpi = 600,
         bg = "white")
  cat("Saved", name, "\n")
}
X_SEG <- list(breaks = c(3, 10, 30, 100, 300), labels = waiver(),
              title = "Segments (log scale)")
X_MIN <- list(breaks = c(5, 30, 120, 600),
              labels = c("5 min", "30 min", "2 h", "10 h"),
              title = "Awake recording time (log scale)")
col_lim <- function(designs) intersect(names(COL), unique(SPREAD[designs]))
x_of <- function(designs) if (all(UNIT_OF[designs] == "segments")) X_SEG else X_MIN

curve_acc <- function(designs) ao %>%
  filter(design %in% designs, n_children >= MIN_N) %>%
  transmute(design, g, n_children, y = accuracy, lo = study_q05, hi = study_q95)
curve_rep <- function(designs) sumg %>%
  filter(design %in% designs, rule == RULE, version == "adjusted", n_children >= MIN_N) %>%
  transmute(design, g, n_children, y = consistent, lo = NA_real_, hi = NA_real_)
curve_cor <- function(designs) rnk %>%
  filter(design %in% designs) %>%
  transmute(design, g, n_children, y = r_mean, lo = r_lo, hi = r_hi)
CURVE <- list(accuracy = curve_acc, repeatability = curve_rep, correlation = curve_cor)

ALL_DES <- c(SEG_DES, TIM_DES)
heads <- expand_grid(standard = names(STD), design = ALL_DES) %>%
  rowwise() %>%
  mutate(d = list(CURVE[[standard]](design)),
         value = cross(d$g, d$y, TARGET),
         peak = if (nrow(d)) max(d$y) else NA_real_,
         g_max = if (nrow(d)) max(d$g) else NA_real_,
         unit = UNIT_OF[[design]],
         t_med = if (unit == "segments" && design != "random") span_at(design, value) else NA_real_,
         t_p90 = if (unit == "segments" && design != "random")
           span_at(design, value, "span_p90") else NA_real_) %>%
  ungroup() %>% select(-d)

cat("\n-- Headline values (compare with Table 2 and the Results text) --\n")
print(as.data.frame(heads %>% mutate(
  value = ifelse(unit == "segments", fmt_n(value), fmt_time(value)),
  typical = fmt_time(t_med), p90 = fmt_time(t_p90)) %>%
    select(standard, design, value, typical, p90)), row.names = FALSE)
chk <- tab %>% filter(rule == RULE, version == "adjusted", purpose == "consistency") %>%
  select(design, mt = value) %>%
  inner_join(heads %>% filter(standard == "repeatability") %>% select(design, value),
             by = "design")
cat("Repeatability vs MT_main_table_long, largest relative difference:",
    sprintf("%.3f", max(abs(chk$value / chk$mt - 1), na.rm = TRUE)), "(expect ~0)\n")

set.seed(11)
f1_day <- 10
centres <- sort(runif(16, 0.2, f1_day - 0.2))
segs <- sort(c(unlist(lapply(centres, function(c0)
  c0 + cumsum(rexp(rpois(1, 22) + 4, 1 / 0.012)))), runif(45, 0, f1_day)))
segs <- segs[segs > 0 & segs < f1_day]
ns <- length(segs); fifth <- f1_day / 5
pick_run <- function(lo_t, hi_t, k) {
  cand <- which(segs >= lo_t & segs < hi_t); cand <- cand[cand <= max(cand) - k + 1]
  s <- cand[ceiling(length(cand) * 0.35)]; s:(s + k - 1)
}
pick_win <- function(lo_t, hi_t, len) {
  cand <- which(segs >= lo_t & segs + len <= hi_t); s <- segs[cand[ceiling(length(cand) * 0.4)]]
  c(s, s + len)
}
N_ill <- 60
f1_lab <- c("Whole day (reference)", "Random segments (best case)", "Five sessions",
            "One stretch", "Five sessions", "One stretch")
sel <- list(seq_len(ns), sort(sample(ns, N_ill)),
            unlist(lapply(0:4, function(b) pick_run(b * fifth, (b + 1) * fifth, N_ill / 5))),
            pick_run(0, f1_day, N_ill), NULL, NULL)
win5 <- do.call(rbind, lapply(0:4, function(b) pick_win(b * fifth, (b + 1) * fifth, 0.5)))
win1 <- pick_win(0, f1_day, 2.5)
sel[[5]] <- which(rowSums(sapply(seq_len(nrow(win5)), function(r)
  segs >= win5[r, 1] & segs < win5[r, 2])) > 0)
sel[[6]] <- which(segs >= win1[1] & segs < win1[2])
yrow <- c(6.7, 5.3, 3.7, 4.5, 1.5, 2.3)
row_col <- c("grey20", COL[["Random segments (best case)"]], COL[["Five sessions"]],
             COL[["One stretch"]], COL[["Five sessions"]], COL[["One stretch"]])
tick <- do.call(rbind, lapply(1:6, function(r) tibble(
  row = r, y = yrow[r], t = segs, on = seq_len(ns) %in% sel[[r]]))) %>%
  mutate(col = ifelse(on, row_col[row], "grey82"), h = ifelse(on, 0.26, 0.16))
wins <- bind_rows(tibble(y = yrow[5], x0 = win5[, 1], x1 = win5[, 2], r = 5),
                  tibble(y = yrow[6], x0 = win1[1], x1 = win1[2], r = 6)) %>%
  mutate(col = row_col[r])
p1 <- ggplot() +
  geom_vline(xintercept = fifth * 1:4, colour = "grey85", linewidth = 0.3, linetype = "22") +
  geom_rect(data = wins, aes(xmin = x0, xmax = x1, ymin = y - 0.27, ymax = y + 0.27,
                             fill = I(col)), alpha = 0.13, colour = NA) +
  geom_segment(data = tick %>% arrange(on),
               aes(x = t, xend = t, y = y - h, yend = y + h, colour = I(col)),
               linewidth = 0.45) +
  annotate("text", x = -0.15, y = yrow, label = f1_lab, hjust = 1, size = 4,
           fontface = "bold", colour = "black") +
  annotate("text", x = -6.7, y = c(5.95, 2.95), hjust = 0, size = 4.4, fontface = "bold",
           colour = "black",
           label = c("Counting: stop after N segments", "Timer: stop after M minutes")) +
  annotate("text", x = fifth * (0:4) + fifth / 2, y = 7.2, size = 3.6, fontface = "bold",
           colour = "grey40", label = paste("Fifth", 1:5)) +
  annotate("segment", x = 0, xend = f1_day, y = 1.1, yend = 1.1, colour = "black",
           linewidth = 0.5) +
  scale_x_continuous(breaks = seq(0, 10, 2), limits = c(-6.7, f1_day + 0.25), expand = c(0, 0),
                     labels = function(x) ifelse(x >= 0, x, "")) +
  scale_y_continuous(limits = c(1.1, 7.4), expand = c(0, 0)) +
  labs(x = "Awake time since the recording started (hours)", y = NULL) +
  theme_paper(14) +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
        axis.line.y = element_blank(), panel.grid.major = element_blank(),
        axis.line.x = element_blank(), axis.ticks.x = element_line(colour = "black", linewidth = 0.5),
        axis.text.x = element_text(face = "bold", size = 13, colour = "black"),
        axis.title.x = element_text(face = "bold", size = 14, colour = "black", hjust = 0.95))
save_fig(p1, "Fig1_sampling_methods", w = 6.5, h = 4.6)

# ---- Figure 2: full-day CP and vocalization rate by age group ----------------
f2a <- sdv %>% select(analysis_id, age_group, usable, awake_h) %>%
  left_join(cpd %>% select(analysis_id, cp_all), by = "analysis_id") %>%
  mutate(rate = usable / awake_h, x = match(age_group, AGE_KEYS))
f2a_g <- f2a %>% group_by(x) %>%
  summarise(cp = mean(cp_all), rate = median(rate), .groups = "drop")
f2a_x <- scale_x_continuous(breaks = seq_along(AGE_KEYS), labels = AGE_LAB[AGE_KEYS],
                            limits = c(0.5, length(AGE_KEYS) + 0.5), expand = c(0, 0))
f2a_dots <- function(yv) geom_quasirandom(aes(x, {{ yv }}, group = x), width = 0.3, size = 1.6,
                                          alpha = 0.45, colour = "grey45", stroke = 0)
f2a_bars <- function(yv) geom_segment(data = f2a_g, aes(x = x - 0.38, xend = x + 0.38,
                                                        y = {{ yv }}, yend = {{ yv }}),
                                      colour = "black", linewidth = 1.6)
f2a_theme <- theme_paper(13) +
  theme(panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold", size = 14, hjust = 0, margin = margin(b = 6)),
        axis.title = element_text(face = "bold", size = 13, colour = "black"),
        axis.text = element_text(face = "bold", size = 12, colour = "black"),
        axis.line = element_line(colour = "black", linewidth = 0.5),
        axis.ticks = element_line(colour = "black", linewidth = 0.5),
        plot.tag = element_text(face = "bold", size = 16))
p2a <- ggplot(f2a) +
  geom_hline(yintercept = 0.5, linetype = "dashed", colour = "black", linewidth = 0.8) +
  f2a_dots(cp_all) + f2a_bars(cp) + f2a_x +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, .25),
                     labels = function(x) sub("^0", "", sprintf("%.2f", x))) +
  labs(title = "Full-day CP", x = "Age group (months)", y = "CP (uncorrected)") + f2a_theme
p2b <- ggplot(f2a) + f2a_dots(rate) + f2a_bars(rate) + f2a_x +
  scale_y_continuous(limits = c(0, NA), breaks = seq(0, 300, 50),
                     expand = expansion(mult = c(0, 0.03))) +
  labs(title = "Vocalization rate", x = "Age group (months)",
       y = "Segments per hour") + f2a_theme
save_fig((p2a / p2b) + plot_annotation(tag_levels = "A"), "Fig2_cp_age", w = 7.5, h = 7.5)

MAIN_SEG <- c("split5", "consecutive")

OUT_LAB <- c(gfta_standard = "GFTA-2", ppvt_standard = "PPVT-4", evt_standard = "EVT-2")
ARM_LAB <- c(concurrent = "TP1", tp1_tp2 = "TP1→TP2", tp1_tp3 = "TP1→TP3",
             tp2_tp3 = "TP2→TP3")
cells <- fcr %>% filter(has_signal) %>%
  mutate(cell = paste0(OUT_LAB[outcome], ", ", ARM_LAB[arm], " (n = ", n, ")"),
         when = ifelse(arm == "concurrent", "Outcome at the same visit",
                       "Outcome 1–2 years later"))
cat("\nPrediction cells with signal:", nrow(cells), "(excluded:",
    paste(with(fcr %>% filter(!has_signal), paste(OUT_LAB[outcome], ARM_LAB[arm])),
          collapse = ", "), ")\n")
pdat <- fcp %>% inner_join(cells %>% select(arm, outcome, cell, when, fullday_incr_r2, r_fullday),
                           by = c("arm", "outcome")) %>%
  mutate(spread = factor(SPREAD[design], levels = names(COL)),
         when = factor(when, levels = c("Outcome at the same visit",
                                        "Outcome 1–2 years later")))
pmed <- pdat %>% group_by(when, design, spread, g, unit) %>%
  summarise(frac = mean(frac_of_fullday, na.rm = TRUE), k = n(), .groups = "drop") %>%
  mutate(x = ifelse(unit == "minutes", g / 60, g),
         frac = pmin(frac, 1))
cat("Fig3 means above 100% (capped in the figure):\n")
print(as.data.frame(pdat %>% group_by(when, design, g) %>%
  summarise(frac = mean(frac_of_fullday, na.rm = TRUE), .groups = "drop") %>%
  filter(frac > 1) %>% mutate(frac = round(100 * frac))), row.names = FALSE)
# reminder of how much a whole recording holds, for the cohort in these models
ltt <- sdv %>% filter(corpus_label == "Soundscape")
pred_panel <- function(designs, xlab, xmax, by, ttl) {
  ggplot(pmed %>% filter(design %in% designs), aes(x, frac, colour = spread)) +
    geom_hline(yintercept = c(0.8, 0.9), linetype = "dashed", colour = "black", linewidth = 0.7) +
    annotate("text", x = xmax * 0.01, y = 0.8, label = "80%", hjust = 0, vjust = -0.3,
             size = 4.2, fontface = "bold", colour = "black") +
    annotate("text", x = xmax * 0.01, y = 0.9, label = "90%", hjust = 0, vjust = -0.3,
             size = 4.2, fontface = "bold", colour = "black") +
    geom_hline(yintercept = 1, colour = "grey55", linewidth = 0.6) +
    geom_line(linewidth = 1.4) + geom_point(size = 2.4) +
    facet_wrap(~ when, ncol = 1) +
    scale_colour_manual(values = COL, limits = c("Five sessions", "One stretch")) +
    scale_x_continuous(limits = c(0, xmax), breaks = seq(0, xmax, by), expand = c(0.01, 0)) +
    scale_y_continuous(breaks = c(0, .25, .5, 1), labels = percent_format(1)) +
    coord_cartesian(ylim = c(0, 1.03)) +
    labs(title = ttl, x = xlab, y = "Share of full-day predictive signal") +
    theme_paper(base = 13) +
    theme(panel.grid.minor.x = element_blank(),
          plot.title = element_text(face = "bold", size = 14, hjust = 0, margin = margin(b = 6)),
          axis.text = element_text(face = "bold", size = 12, colour = "black"),
          axis.title = element_text(face = "bold", size = 13, colour = "black"),
          axis.line = element_line(colour = "black", linewidth = 0.5),
          axis.ticks = element_line(colour = "black", linewidth = 0.5),
          legend.text = element_text(face = "bold", size = 13),
          legend.key.width = unit(28, "pt"),
          strip.text = element_text(face = "bold", size = 13, hjust = 0),
          panel.spacing.y = unit(14, "pt"), plot.tag = element_text(face = "bold", size = 16))
}
p3 <- (pred_panel(MAIN_SEG, sprintf("Segments\n(whole recording: %s on average)",
                                    fmt_n(mean(ltt$usable))), 500, 100, "Counting") |
         pred_panel(TIM_DES, sprintf("Awake recording time (hours)\n(whole recording: %.1f on average)",
                                     mean(ltt$awake_h)), 10, 2, "Timer") +
         theme(axis.title.y = element_blank())) +
  plot_layout(guides = "collect") + plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom")
save_fig(p3, "Fig3_prediction", w = 7.5, h = 8)

curve_lin <- function(designs, std, ttl, ylab, xmax = 12) {
  d <- CURVE[[std]](designs) %>%
    mutate(spread = factor(SPREAD[design], levels = names(COL)), x = g / 60)
  xc <- d %>% group_by(design, spread) %>%
    summarise(xm = cross(g, y), .groups = "drop") %>% filter(!is.na(xm)) %>%
    mutate(x = xm / 60, lab = fmt_time(xm))
  ggplot(d, aes(x, y, colour = spread)) +
    geom_hline(yintercept = TARGET, linetype = "dashed", colour = "black", linewidth = 0.7) +
    annotate("text", x = xmax, y = TARGET, label = "90%", hjust = 1, vjust = 1.5, size = 4.4,
             fontface = "bold", colour = "black") +
    geom_segment(data = xc, aes(x = x, xend = x, y = -Inf, yend = TARGET), linewidth = 1.1,
                 linetype = "22", show.legend = FALSE) +
    geom_point(data = xc, aes(x = x, y = TARGET), size = 3.4, shape = 21, fill = "white",
               stroke = 1.4, show.legend = FALSE) +
    geom_label(data = xc, aes(x = x, y = 0.08, label = lab), size = 4.4, fontface = "bold",
               fill = "white", label.size = 0, label.padding = unit(2, "pt"),
               show.legend = FALSE) +
    geom_line(linewidth = 1.4) + geom_point(size = 2.2) +
    scale_colour_manual(values = COL, limits = col_lim(designs)) +
    scale_x_continuous(limits = c(0, xmax), breaks = 0:xmax, expand = c(0.01, 0)) +
    scale_y_continuous(limits = c(0, 1.02), labels = percent_format(1), expand = c(0, 0.01)) +
    labs(title = ttl, x = "Awake recording time (hours)", y = ylab) +
    theme_paper(base = 14) +
    theme(panel.grid.minor.x = element_blank(),
          plot.title = element_text(face = "bold", size = 15, hjust = 0, margin = margin(b = 6)),
          axis.text = element_text(face = "bold", size = 13, colour = "black"),
          axis.title = element_text(face = "bold", size = 14, colour = "black"),
          axis.line = element_line(colour = "black", linewidth = 0.5),
          axis.ticks = element_line(colour = "black", linewidth = 0.5),
          legend.text = element_text(face = "bold", size = 14),
          legend.key.width = unit(28, "pt"), plot.tag = element_text(face = "bold", size = 16))
}
p4 <- (curve_lin(TIM_DES, "accuracy", "Accuracy", "Children with an\naccurate sample") /
         curve_lin(TIM_DES, "repeatability", "Repeatability", "Children with\nrepeatable samples")) +
  plot_layout(guides = "collect") + plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom")
save_fig(p4, "Fig4_recording_method", w = 6.5, h = 7.2)

age_acc <- aoa %>% filter(n_children >= MIN_N) %>% group_by(design, age_group) %>%
  arrange(g, .by_group = TRUE) %>%
  summarise(val = cross(g, accuracy), max_g = max(g), at_max = last(accuracy), .groups = "drop") %>%
  mutate(standard = "accuracy")
age_rep <- suma %>% filter(rule == RULE, version == "adjusted", n_children >= MIN_N) %>%
  group_by(design, age_group) %>% arrange(g, .by_group = TRUE) %>%
  summarise(val = cross(g, consistent), max_g = max(g), at_max = last(consistent),
            .groups = "drop") %>%
  mutate(standard = "repeatability")
ac <- bind_rows(age_acc, age_rep) %>%
  complete(design = ALL_DES, age_group = AGE_KEYS, standard = c("accuracy", "repeatability"))

span_child <- function(g, s, N) {
  o <- order(g); g <- g[o]; s <- s[o]
  if (N <= max(g)) return(approx(g, s, xout = N)$y)
  k <- length(g); if (k < 2) return(NA_real_)
  s[k] + (s[k] - s[k - 1]) / (g[k] - g[k - 1]) * (N - g[k])
}
pc_cons <- pcd %>% filter(design == "consecutive", !is.na(span_median))
f5_kids <- ac %>% filter(design == "consecutive", !is.na(val)) %>%
  rowwise() %>%
  mutate(kids = list(pc_cons %>% filter(age_group == .env$age_group, n_segs >= val) %>%
                       group_by(analysis_id) %>%
                       summarise(mins = span_child(g, span_median, .env$val), .groups = "drop"))) %>%
  ungroup() %>% select(standard, age_group, N = val, kids) %>% unnest(kids) %>%
  mutate(h = mins / 60)
f5_q <- f5_kids %>% group_by(standard, age_group) %>%
  summarise(n = n(), q10 = quantile(h, .1), q25 = quantile(h, .25), q50 = median(h),
            q75 = quantile(h, .75), q90 = quantile(h, .9), N = first(N), .groups = "drop")
F5_COL <- c("Timer, one stretch" = "#D55E00", "Counting, one stretch" = "#F3B79B",
            "Timer, five sessions" = "#882255")
DX_T <- c("Timer, one stretch" = -0.33, "Timer, five sessions" = 0.33)
f5_tim <- ac %>% filter(design %in% TIM_DES) %>%
  transmute(standard, age_group, h = val / 60, nr = !is.na(max_g) & is.na(val), at_max,
            method = ifelse(design == "timed5", "Timer, five sessions", "Timer, one stretch"))
f5_q <- f5_q %>% mutate(n_lab = paste0(n, " of ", AGE_N[age_group]))
BW <- 0.2; TW <- 0.2
f5_nr <- bind_rows(
  f5_tim %>% filter(nr) %>%
    transmute(standard, age_group, dx = DX_T[method], w = TW, col = F5_COL[method],
              lab = paste0("NR\n(", pct_fl(at_max), ")")),
  ac %>% filter(design == "consecutive", is.na(val), !is.na(max_g)) %>%
    transmute(standard, age_group, dx = 0, w = 0.22, col = "grey35",
              lab = paste0("NR\n(", pct_fl(at_max), ")")))
prep5 <- function(d) d %>%
  mutate(standard = factor(STD[standard], levels = STD[1:2]), xa = match(age_group, AGE_KEYS))
f5_q <- prep5(f5_q); f5_tim <- prep5(f5_tim); f5_nr <- prep5(f5_nr)
Y_TOP <- ceiling(max(c(f5_q$q90, f5_tim$h), na.rm = TRUE))
bands <- tibble(xa = seq(1, length(AGE_KEYS), 2))
p5 <- ggplot() +
  geom_rect(data = bands, aes(xmin = xa - 0.5, xmax = xa + 0.5, ymin = -Inf, ymax = Inf),
            fill = "grey95", colour = NA) +
  geom_rect(data = f5_nr, aes(xmin = xa + dx - w, xmax = xa + dx + w, ymin = 0, ymax = Y_TOP),
            fill = "white", colour = f5_nr$col, linetype = "22", linewidth = 0.7) +
  geom_text(data = f5_nr, aes(x = xa + dx, y = Y_TOP / 2, label = lab), colour = f5_nr$col,
            size = 2.8, fontface = "bold", lineheight = 0.9) +
  geom_linerange(data = f5_q, aes(x = xa, ymin = q10, ymax = q90), colour = "black",
                 linewidth = 0.7) +
  geom_rect(data = f5_q, aes(xmin = xa - BW, xmax = xa + BW, ymin = q25, ymax = q75,
                             fill = "Counting, one stretch"),
            colour = "black", linewidth = 0.6) +
  geom_segment(data = f5_q, aes(x = xa - BW, xend = xa + BW, y = q50, yend = q50),
               colour = "black", linewidth = 1.3) +
  geom_text(data = f5_q, aes(x = xa, y = Inf, label = n_lab), vjust = 1.5, size = 3.8,
            fontface = "bold", colour = "black") +
  geom_point(data = f5_tim %>% filter(!is.na(h)),
             aes(x = xa + DX_T[method], y = h, fill = method, colour = method), shape = 22,
             stroke = 0.5, size = 4.2, key_glyph = "rect") +
  facet_wrap(~ standard, ncol = 1) +
  scale_fill_manual(values = F5_COL, limits = names(F5_COL), name = NULL) +
  scale_colour_manual(values = F5_COL, guide = "none") +
  guides(fill = guide_legend(nrow = 1, override.aes = list(colour = c(NA, "black", NA)))) +
  scale_x_continuous(breaks = seq_along(AGE_KEYS), labels = AGE_LAB[AGE_KEYS],
                     limits = c(0.45, length(AGE_KEYS) + 0.55), expand = c(0, 0)) +
  scale_y_continuous(breaks = 0:Y_TOP, limits = c(0, Y_TOP), expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Age (months)", y = "Awake recording time (hours)") +
  theme_paper(14) +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor.y = element_blank(),
        legend.position = "top", legend.box = "vertical", legend.spacing.y = unit(2, "pt"),
        axis.text = element_text(face = "bold", size = 13, colour = "black"),
        axis.title = element_text(face = "bold", size = 14, colour = "black"),
        axis.line = element_line(colour = "black", linewidth = 0.5),
        axis.ticks = element_line(colour = "black", linewidth = 0.5),
        legend.text = element_text(face = "bold", size = 12),
        strip.text = element_text(face = "bold", size = 15, hjust = 0),
        panel.spacing.y = unit(14, "pt"))
save_fig(p5, "Fig5_age", w = 6.5, h = 6.6)
write_csv(f5_q %>% mutate(age = AGE_LAB[age_group]) %>%
            select(standard, age, N, n, n_lab, q10, q25, q50, q75, q90),
          file.path(TAB_DIR, "Fig5_box_quantiles.csv"))

tex_esc <- function(x) {
  x <- gsub("–", "--", x); x <- gsub("±", "$\\\\pm$", x)
  x <- gsub("≥", "$\\\\geq$", x); x <- gsub("→", "$\\\\rightarrow$", x)
  x <- gsub("%", "\\\\%", x); x <- gsub(" h$", " hr", x); x <- gsub(" h;", " hr;", x)
  x <- gsub(" h\\)", " hr)", x); x
}
tabular_only <- function(lines) {
  i <- grep("^\\\\begin\\{tabular", lines)[1]; j <- tail(grep("^\\\\end\\{tabular", lines), 1)
  lines[i:j]
}
write_tex <- function(lines, name) {
  writeLines(tabular_only(lines), file.path(TAB_DIR, paste0(name, ".tex")), useBytes = TRUE)
  cat("Saved", paste0(name, ".tex"), "\n")
}
tex_row <- function(v) paste0(paste(tex_esc(v), collapse = " & "), " \\\\")
T_DES <- c("random", "split5", "consecutive", "timed5", "timed")

# ---- Table 2: recording needed, by standard and design -----------------------
t2_cell <- function(r) {
  if (is.na(r$value)) return(c(paste0("NR (", pct_fl(r$peak), ")"), "", ""))
  c(fmt_val(r$value, r$unit),
    if (!is.na(r$t_med)) fmt_time(r$t_med) else "",
    if (!is.na(r$t_p90)) fmt_time(r$t_p90) else "")
}
T2_LAB <- c(accuracy = "Accuracy", repeatability = "Repeatability",
            correlation = "Correlation ($r \\geq .90$)")
t2 <- lapply(names(STD), function(s) {
  cl <- lapply(T_DES, function(d) t2_cell(heads %>% filter(standard == s, design == d)))
  rbind(c(T2_LAB[[s]], sapply(cl, `[`, 1)),
        c("\\quad Typical child", sapply(cl, `[`, 2)),
        c("\\quad 90th percentile", sapply(cl, `[`, 3)))
})
t2m <- do.call(rbind, t2)
write_csv(as.data.frame(t2m), file.path(TAB_DIR, "Table2_main.csv"))
write_tex(c(
  "\\begin{table}[t]", "\\centering", "\\small",
  "\\caption{Recording needed for a trustworthy CP, by standard and recording design.}",
  "\\label{tab:main}", "\\setlength{\\tabcolsep}{4pt}", "\\begin{tabular}{lccccc}", "\\toprule",
  " & \\multicolumn{3}{c}{Counting: segments needed} & \\multicolumn{2}{c}{Timer: awake time needed} \\\\",
  "\\cmidrule(lr){2-4}\\cmidrule(lr){5-6}",
  "Standard & Random\\textsuperscript{a} & Five sessions & One stretch & Five sessions & One stretch \\\\",
  "\\midrule",
  unlist(lapply(seq(1, nrow(t2m), 3), function(i) c(tex_row(t2m[i, ]), tex_row(t2m[i + 1, ]),
    paste0(tex_row(t2m[i + 2, ]), if (i + 2 < nrow(t2m)) "[3pt]" else "")))),
  "\\bottomrule", "\\end{tabular}", "\\par\\smallskip",
  "\\parbox{\\linewidth}{\\footnotesize\\textit{Note.} Segments are child vocalizations (CHN segments of 1--5 s classified as speech). Accuracy: on average, 90\\% of children have a single sample within $\\pm$.10 of their full-day CP. Repeatability: 90\\% of children have samples from the same day that agree within $\\pm$.10. Correlation: Pearson correlation, across children, between sample CP and full-day CP. Values are interpolated between tested lengths and finite-day adjusted. For counting designs, the indented rows give the awake time a recording runs to collect that many segments, for the typical (median) child and for a child who vocalizes less (90th percentile; 90\\% of children need less time).",
  paste0("Correlation was computed in a fixed sample of ", max(rnk$n_children[rnk$design %in% SEG_DES]),
         " (counting) or ", max(rnk$n_children[rnk$design %in% TIM_DES]),
         " (timer) children. \\textsuperscript{a}Segments drawn at random from across the day: the best case, not a practical recording.}"),
  "\\end{table}"), "Table2_main")

# ---- Table 3: by age group ---------------------------------------------------
t3_cell <- function(d, a, s) {
  r <- ac %>% filter(design == d, age_group == a, standard == s)
  if (!nrow(r) || is.na(r$max_g)) return("--")
  if (is.na(r$val)) return(paste0("NR (", pct_fl(r$at_max), ")"))
  fmt_val(r$val, UNIT_OF[[d]])
}
t3 <- expand_grid(standard = c("accuracy", "repeatability"), age_group = AGE_KEYS) %>%
  rowwise() %>%
  mutate(age = AGE_LAB[[age_group]], n = as.character(AGE_N[[age_group]]),
         cells = list(sapply(T_DES, function(d) t3_cell(d, age_group, standard)))) %>%
  ungroup() %>% unnest_wider(cells)
write_csv(t3, file.path(TAB_DIR, "Table3_age.csv"))
t3_block <- function(s) c(paste0("\\multicolumn{6}{l}{\\textit{", STD[[s]], "}} \\\\"),
  sapply(which(t3$standard == s), function(i) tex_row(unlist(t3[i, c("age", T_DES)]))))
write_tex(c(
  "\\begin{table}[t]", "\\centering", "\\small", "\\caption{Recording needed by age group.}",
  "\\label{tab:age}", "\\setlength{\\tabcolsep}{4pt}", "\\begin{tabular}{lccccc}", "\\toprule",
  " & \\multicolumn{3}{c}{Counting (segments)} & \\multicolumn{2}{c}{Timer (awake time)} \\\\",
  "\\cmidrule(lr){2-4}\\cmidrule(lr){5-6}",
  "Age (months) & Random\\textsuperscript{a} & Five sessions & One stretch & Five sessions & One stretch \\\\",
  "\\midrule", t3_block("accuracy"), "\\midrule", t3_block("repeatability"),
  "\\bottomrule", "\\end{tabular}", "\\par\\smallskip",
  "\\parbox{\\linewidth}{\\footnotesize\\textit{Note.} Children = number of children in the age group, one recording per child; fewer are eligible at the longest lengths. Each age group's own requirement, interpolated between tested lengths and finite-day adjusted. NR = not reached while at least 10 children were eligible (highest percentage reached in parentheses); -- = fewer than 10 eligible children at every length. \\textsuperscript{a}Segments drawn at random from across the day: the best case, not a practical recording.}",
  "\\end{table}"), "Table3_age")

# ---- Prediction table --------------------------------------------------------
at_len <- function(g, f, L) {
  ok <- is.finite(g) & is.finite(f); if (sum(ok) < 2 || is.na(L)) return(NA_real_)
  approx(log10(g[ok]), f[ok], xout = log10(L), rule = 2)$y
}
lens <- heads %>% filter(standard %in% c("accuracy", "repeatability")) %>%
  select(standard, design, value) %>% pivot_wider(names_from = standard, values_from = value)
kept <- pdat %>% group_by(cell, design) %>% arrange(g, .by_group = TRUE) %>%
  summarise(g = list(g), f = list(frac_of_fullday), r2 = list(incr_r2), rs = list(r_sample),
            full = first(fullday_incr_r2), full_r = first(r_fullday), .groups = "drop") %>%
  left_join(lens, by = "design") %>% rowwise() %>%
  mutate(at_acc = at_len(g, f, accuracy), at_rep = at_len(g, f, repeatability),
         r2_acc = at_len(g, r2, accuracy), r2_rep = at_len(g, r2, repeatability),
         r_acc = at_len(g, rs, accuracy), r_rep = at_len(g, rs, repeatability)) %>%
  ungroup() %>% select(cell, design, full, full_r, at_acc, at_rep, r2_acc, r2_rep, r_acc, r_rep)
kept_sum <- kept %>% group_by(design) %>%
  summarise(across(c(at_acc, at_rep, r2_acc, r2_rep, r_acc, r_rep), ~ mean(.x, na.rm = TRUE)),
            full = mean(full), full_r = mean(full_r), .groups = "drop") %>%
  mutate(design = factor(design, levels = T_DES)) %>% arrange(design)
write_csv(kept, file.path(TAB_DIR, "Table_pred_kept_by_cell.csv"))
cat("\n-- Incremental R2 at the required lengths and share of full day (mean across cells) --\n")
print(as.data.frame(kept_sum %>% mutate(across(c(at_acc, at_rep), ~ round(100 * .x)),
                                        across(c(r2_acc, r2_rep, full, r_acc, r_rep, full_r),
                                               ~ round(.x, 3)))),
      row.names = FALSE)
r3 <- function(x) sub("^0\\.", ".", sprintf("%.3f", x))
r2d <- function(x) sub("^(-?)0\\.", "\\1.", sprintf("%.2f", x))
pc <- function(r2, sh) sprintf("%s (%.0f\\%%)", r3(r2), 100 * sh)
DES_LONG <- c(random = "Random segments (best case)", split5 = "Counting, five sessions",
              consecutive = "Counting, one stretch", timed5 = "Timer, five sessions",
              timed = "Timer, one stretch")
# p for the increase in R^2 when CP is added (F test with 1 and n - k - 2 df), recovered from
# the saved noise floor, which equals (1 - R^2 baseline) / (n - k - 1)
k_cov <- if (isTRUE(USE_MATERNAL_ED)) 3 else 2
fcr <- fcr %>% mutate(
  p_incr = pf(fullday_incr_r2 / ((noise_floor * (n - k_cov - 1) - fullday_incr_r2) / (n - k_cov - 2)),
              1, n - k_cov - 2, lower.tail = FALSE))
TP_AGE_YR <- c(TP1 = mean(fcr$mean_age_at_cp[fcr$arm == "concurrent" & fcr$outcome == "ppvt_standard"]),
               TP2 = mean(fcr$mean_age_at_cp[fcr$arm == "tp2_tp3" & fcr$outcome == "evt_standard"]),
               TP3 = 56.9) / 12   # TP3 mean age from the score files (no CP at TP3)
tp_lab <- function(tp) sprintf("%s (%.1f yr)", tp, TP_AGE_YR[tp])
predA <- fcr %>% arrange(!has_signal) %>%
  mutate(lab = paste0(OUT_LAB[outcome],
                      ifelse(!has_signal, "\\textsuperscript{a}",
                             ifelse(p_incr >= .05, "\\textsuperscript{b}", ""))),
                        cp_at = ifelse(arm == "tp2_tp3", "TP2", "TP1"),
                        out_at = c(concurrent = "TP1", tp1_tp2 = "TP2", tp1_tp3 = "TP3",
                                   tp2_tp3 = "TP3")[arm],
                        r = sub("^(-?)0\\.", "\\1.", sprintf("%.2f", r_fullday)),
                        r = sub("^-", "$-$", r),
                        pct = sub("^0\\.", ".", sprintf("%.3f", fullday_incr_r2)),
                        p = ifelse(p_incr < .001, "$<$.001",
                                   sub("^0\\.", ".", sprintf(ifelse(p_incr < .10, "%.3f", "%.2f"), p_incr))))
write_tex(c(
  "\\begin{table}[t]", "\\centering", "\\small",
  "\\caption{Predictive signal of full-day CP, and the share kept by shorter recordings.}",
  "\\label{tab:pred}", "\\begin{tabular}{lllrrrr}", "\\toprule",
  "\\multicolumn{7}{l}{\\textit{A. Full-day CP}} \\\\",
  "Outcome & CP measured & Outcome measured & Children & $r$ & Incremental $R^2$ & $p$ \\\\",
  "\\midrule",
  sapply(seq_len(nrow(predA)), function(i) paste0(paste(
    predA$lab[i], tp_lab(predA$cp_at[i]), tp_lab(predA$out_at[i]), predA$n[i], predA$r[i], predA$pct[i],
    predA$p[i], sep = " & "), " \\\\")),
  "\\bottomrule", "\\end{tabular}", "", "\\medskip", "\\begin{tabular}{lcccc}", "\\toprule",
  paste0("\\multicolumn{5}{l}{\\textit{B. Shorter recordings: mean across ",
         c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine")[nrow(cells)],
         " outcomes}} \\\\"),
  " & \\multicolumn{2}{c}{At the accuracy length} & \\multicolumn{2}{c}{At the repeatability length} \\\\",
  "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
  "Design & $r$ & Incremental $R^2$ & $r$ & Incremental $R^2$ \\\\", "\\midrule",
  paste0("Full day (reference) & ", r2d(kept_sum$full_r[1]), " & ", r3(kept_sum$full[1]), " & ",
         r2d(kept_sum$full_r[1]), " & ", r3(kept_sum$full[1]), " \\\\"),
  sapply(seq_len(nrow(kept_sum)), function(i) with(kept_sum[i, ], paste0(
    DES_LONG[[as.character(design)]], " & ", r2d(r_acc), " & ", pc(r2_acc, at_acc), " & ",
    r2d(r_rep), " & ", pc(r2_rep, at_rep), " \\\\"))),
  "\\bottomrule", "\\end{tabular}", "\\par\\smallskip",
  "\\parbox{\\linewidth}{\\footnotesize\\textit{Note.} Soundscape cohort. Children = children in the model, one recording each. $r$ = correlation between full-day CP and the outcome. Variance explained = increase in $R^2$ when CP is added to age, sex, and maternal education. Panel B uses the lengths in Table~\\ref{tab:main}; values above 100\\% reflect sampling noise around a small full-day effect. \\textsuperscript{b}Full-day increment did not exceed that expected from an uninformative predictor; not included in Panel B or Figure~\\ref{fig:pred}.}",
  "\\end{table}"), "Table_pred")

# ---- Sample and corpus tables -------------------------------------------------
f1 <- function(x) sprintf("%.1f", x)
iqr_txt <- function(x, d = 0) sprintf(paste0("%.", d, "f (%.", d, "f--%.", d, "f)"),
                                      median(x), quantile(x, .25), quantile(x, .75))
msd <- function(x) sprintf("%.2f (%.2f)", mean(x), sd(x))
smp <- sdv %>% select(analysis_id, corpus_label, age_group, chronological_age, sex,
                      rec_hrs, awake_h, sm_segs, usable) %>%
  left_join(cpd %>% select(analysis_id, cp_obs = cp_all), by = "analysis_id") %>%
  mutate(cp_corr = (cp_obs - CORR_A) / CORR_B)
stopifnot(nrow(smp) == N_KIDS, !anyNA(smp$cp_obs))
rng_txt <- function(x, d = 0) sprintf(paste0("%.", d, "f (%.", d, "f--%.", d, "f)"),
                                      median(x), min(x), max(x))
msd_d <- function(x, d = 0) sprintf(paste0("%.", d, "f (%.", d, "f)"), mean(x), sd(x))
t1_row <- function(d, lab) paste0(paste(lab, nrow(d),
  msd_d(d$awake_h, 1), msd_d(d$usable), msd(d$cp_obs), msd(d$cp_corr), sep = " & "), " \\\\")
t1 <- c("\\begin{tabular}{lrrrrr}", "\\toprule",
  " & & & & \\multicolumn{2}{c}{Full-day CP} \\\\", "\\cmidrule(lr){5-6}",
  "Age (months) & $n$ children & Awake hours & Usable segments & Observed & Corrected \\\\", "\\midrule",
  sapply(AGE_KEYS, function(a) t1_row(filter(smp, age_group == a), gsub("-", "--", sub("mo$", "", a)))),
  "\\midrule", t1_row(smp, "All"), "\\bottomrule", "\\end{tabular}")
write_tex(t1, "Table1_sample")

CORP_LAB <- c(Bergelson = "Bergelson/SEEDLings", CougarNH = "CougarNH", DavisKean = "DavisKean",
              FauseyTrio = "FauseyTrio", SanJoaquin = "SanJoaquin", Soundscape = "LearningtoTalk",
              OPTO = "Unpublished 1", VOCEYE = "Unpublished 2")
corp_row <- function(d, lab) paste0(paste(lab, nrow(d),
  sprintf("%.1f (%.0f--%.0f)", mean(d$chronological_age), min(d$chronological_age), max(d$chronological_age)),
  rng_txt(d$rec_hrs, 1), rng_txt(d$awake_h, 1), rng_txt(d$sm_segs), rng_txt(d$usable), sep = " & "), " \\\\")
smp_c <- smp %>% mutate(label = CORP_LAB[corpus_label])
stopifnot(!anyNA(smp_c$label))
t2c <- c("\\begin{tabular}{lrlllll}", "\\toprule",
  "Corpus & $n$ & Age (months) & Recording hours & Awake hours & CHN segments & Usable segments \\\\",
  " & & mean (range) & median (range) & median (range) & median (range) & median (range) \\\\", "\\midrule",
  sapply(unname(CORP_LAB), function(k) corp_row(filter(smp_c, label == k), k)),
  "\\midrule", corp_row(smp_c, "All"), "\\bottomrule", "\\end{tabular}")
write_tex(t2c, "TableS_corpora")

cat("\nDone. Figures in", FIG_DIR, "\nTables in", TAB_DIR, "\n")

save.image(file.path(PROJECT_ROOT, "05_Output", "cp_main_workspace.RData"))
cat("\nMain-text analyses done. Workspace saved for the supplement script.\n")
