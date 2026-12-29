# =============================================================================
# How much recording is enough? Supplemental analyses, figures, and tables
# =============================================================================
# Run after cp_requirements_main.R (the main script's saved workspace is then loaded). Outputs are written
# under PROJECT_ROOT/05_Output (paper/Figures and paper/Tables for the
# supplement figures and tables). The last section writes paper/numbers.tex,
# which holds numbers quoted in the text of the paper and the supplement,
# and compares it and the tables with the submitted versions in the expected/
# folder that sits next to this script.
# =============================================================================

REPO_DIR <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) getwd())
EXPECTED_DIR <- file.path(REPO_DIR, "expected")

if (!exists("mt_split_draw")) {
  PROJECT_ROOT <- "path/to/project"
  suppressPackageStartupMessages({
    library(tidyverse); library(patchwork); library(scales)
  })
  load(file.path(PROJECT_ROOT, "05_Output", "cp_main_workspace.RData"))
}

# ---- Segment lengths by age (S9) ---------------------------------------------
local({
  sdv <- read_csv(file.path(PROJECT_ROOT, "05_Output/final_checks/Tables/SD_per_child.csv"), show_col_types=FALSE)
  s <- seg_speech %>% filter(analysis_id %in% sdv$analysis_id) %>%
    mutate(dur = seg_offset_s - seg_onset_s) %>%
    left_join(sdv %>% select(analysis_id, age_group, usable), by="analysis_id")
  cat("children:", n_distinct(s$analysis_id), " segments:", nrow(s), " dur NA:", sum(is.na(s$dur)), "\n")
  chk <- s %>% count(analysis_id) %>% left_join(sdv %>% select(analysis_id, usable), by="analysis_id")
  cat("segment counts match SD usable:", mean(chk$n == chk$usable), "\n")
  print(table(s$cp_class))
  AG <- c("3-6mo","6-9mo","9-12mo","12-24mo","24-36mo","36-48mo","48-72mo")
  s <- s %>% mutate(age_group = factor(age_group, AG),
                    canon = cp_class == "Canonical",
                    bin = cut(dur, c(0, 1.25, 1.5, 2, 3, Inf), right = FALSE,
                              labels = c("<1.25 s","1.25-1.5","1.5-2","2-3","3-5 s")))
  pc <- s %>% group_by(age_group, analysis_id) %>% summarise(md = median(dur), mn = mean(dur), .groups="drop")
  t1 <- pc %>% group_by(age_group) %>% summarise(n = n(), med_of_child_medians = median(md),
    q25 = quantile(md,.25), q75 = quantile(md,.75), mean_of_child_means = mean(mn), .groups="drop") %>%
    left_join(s %>% group_by(age_group) %>% summarise(pct_ge2 = 100*mean(dur >= 2), pooled_mean = mean(dur), .groups="drop"), by="age_group")
  pcall <- pc %>% summarise(age_group="All", n=n(), med_of_child_medians=median(md), q25=quantile(md,.25), q75=quantile(md,.75), mean_of_child_means=mean(mn)) %>%
    mutate(pct_ge2 = 100*mean(s$dur>=2), pooled_mean = mean(s$dur))
  print(as.data.frame(bind_rows(t1 %>% mutate(age_group=as.character(age_group)), pcall)), digits=3)
  cat("\nCanonical rate by duration bin (pooled segments) and share of segments in each bin\n")
  rt <- s %>% group_by(age_group, bin) %>% summarise(rate = mean(canon), k = n(), .groups="drop") %>%
    group_by(age_group) %>% mutate(share = k/sum(k)) %>% ungroup()
  print(as.data.frame(rt %>% select(-k) %>% pivot_wider(names_from = bin, values_from = c(rate, share))), digits = 2)
  w <- s %>% count(bin) %>% mutate(w = n/sum(n))
  std <- rt %>% left_join(w %>% select(bin, w), by="bin") %>% group_by(age_group) %>%
    summarise(cp_std = sum(rate*w)) %>%
    left_join(s %>% group_by(age_group) %>% summarise(cp_raw = mean(canon)), by="age_group")
  cat("\nPooled CP (observed) vs CP standardized to the overall duration mix\n"); print(as.data.frame(std), digits=3)
  cc <- s %>% group_by(age_group, analysis_id) %>% summarise(md = median(dur), cp = mean(canon), .groups="drop") %>%
    group_by(age_group) %>% summarise(rho = cor(md, cp, method="spearman"))
  cat("\nWithin-age Spearman rho, child's median duration vs CP\n"); print(as.data.frame(cc), digits=2)
  OUT <- file.path(PROJECT_ROOT, "05_Output/final_checks/Tables")
  write_csv(bind_rows(t1 %>% mutate(age_group = as.character(age_group)), pcall), file.path(OUT, "DUR_by_age.csv"))
  write_csv(rt, file.path(OUT, "DUR_canonical_rate_by_bin.csv"))
  write_csv(std, file.path(OUT, "DUR_cp_standardized.csv"))
  cat("\nSaved DUR_*.csv in", OUT, "\n")
})

# ---- Number of sessions: counting in 3, 5, and 10 sessions (S1) --------------
SK_DIR <- file.path(PROJECT_ROOT, "05_Output", "sessions_k", "Tables")
dir.create(SK_DIR, showWarnings = FALSE, recursive = TRUE)

SK_K       <- c(3, 5, 10)
SK_REPS    <- MT_B
SK_STUDIES <- 1000
SK_MIN_N   <- 10
SK_TARGET  <- 0.90
EPS        <- REF_EPSILON + MT_TOL

sk_grid <- function(K) {
  base <- c(2, 3, 5, 7, 10, 25, 50, 75, 100, 125, 150, 200, 250, 300, 350, 400, 500, 600)
  g <- unique(K * round(base / K))
  sort(g[g >= K & g <= 600])
}

sk_cross <- function(g, y, target = SK_TARGET) {
  ok <- is.finite(g) & is.finite(y); g <- g[ok]; y <- y[ok]
  o <- order(g); g <- g[o]; y <- y[o]
  hit <- which(y >= target)
  if (!length(hit)) return(NA_real_)
  i <- hit[1]
  if (i == 1 || y[i] == y[i - 1]) return(g[i])
  x1 <- log10(g[i - 1]); x2 <- log10(g[i])
  10^(x1 + (target - y[i - 1]) * (x2 - x1) / (y[i] - y[i - 1]))
}
fd_factor <- function(k, n) ifelse(k < n, sqrt(pmax(n - k, 0) / max(n - 1, 1)), NA_real_)

cat("\n", strrep("=", 70), "\nSESSIONS: COUNTING IN 3, 5, AND 10 SESSIONS\n",
    strrep("=", 70), "\n", sep = "")

rows <- list()
for (K in SK_K) {
  set.seed(MT_SEED + 900 + K)
  for (g in sk_grid(K)) {
    ok <- names(tls)[vapply(names(tls), function(a) tls[[a]]$n >= g, logical(1))]
    if (length(ok) < SK_MIN_N) next
    H    <- matrix(NA, length(ok), SK_STUDIES)
    rep_ <- rep(NA, length(ok)); span <- rep(NA_real_, length(ok))
    for (j in seq_along(ok)) {
      tl <- tls[[ok[j]]]; n <- tl$n
      d  <- mt_split_draw(tl, g, SK_REPS, K)
      f  <- fd_factor(d$k, n)
      mu <- mean(d$cp)
      cp_adj <- mu + (d$cp - mu) / f
      if (sum(!is.na(cp_adj)) >= 2) rep_[j] <- unname(ci_halfwidth(cp_adj)) <= EPS
      span[j] <- median(d$span)
      d2 <- mt_split_draw(tl, g, SK_STUDIES, K)
      f2 <- fd_factor(d2$k, n)
      H[j, ] <- abs((d2$cp - p_day_all[[ok[j]]]) / f2) <= EPS
    }
    pct <- colMeans(H, na.rm = TRUE)
    rows[[length(rows) + 1]] <- tibble(
      K = K, g = g, n_children = length(ok),
      accuracy = mean(pct, na.rm = TRUE),
      acc_q05 = unname(quantile(pct, .05, na.rm = TRUE)),
      acc_q95 = unname(quantile(pct, .95, na.rm = TRUE)),
      repeatable = mean(rep_, na.rm = TRUE),
      span_median = median(span, na.rm = TRUE),
      span_p90 = unname(quantile(span, .9, na.rm = TRUE)))
  }
  cat("  K =", K, "done\n")
}
sk <- bind_rows(rows)
write_csv(sk, file.path(SK_DIR, "SK_summary_by_grid.csv"))

time_at <- function(s, N, col) {
  if (is.na(N)) return(NA_real_)
  approx(log10(s$g), s[[col]], xout = log10(N), rule = 2)$y
}
cr <- sk %>% group_by(K) %>% arrange(g, .by_group = TRUE) %>%
  group_modify(function(s, key) {
    a <- sk_cross(s$g, s$accuracy); r <- sk_cross(s$g, s$repeatable)
    tibble(acc_segments = a, acc_typical_min = time_at(s, a, "span_median"),
           acc_p90_min = time_at(s, a, "span_p90"), acc_peak = max(s$accuracy),
           rep_segments = r, rep_typical_min = time_at(s, r, "span_median"),
           rep_p90_min = time_at(s, r, "span_p90"), rep_peak = max(s$repeatable),
           session_segments_acc = a / key$K, session_segments_rep = r / key$K)
  }) %>% ungroup()
write_csv(cr, file.path(SK_DIR, "SK_crossings.csv"))

cat("\n-- Segments needed (interpolated), with awake minutes: typical / 90th pct --\n")
print(as.data.frame(cr %>% transmute(
  K, accuracy = round(acc_segments), acc_min = round(acc_typical_min),
  acc_p90_min = round(acc_p90_min), repeatability = round(rep_segments),
  rep_min = round(rep_typical_min), rep_p90_min = round(rep_p90_min),
  per_session_acc = round(session_segments_acc, 1),
  per_session_rep = round(session_segments_rep, 1))), row.names = FALSE)
cat("Saved SK_summary_by_grid.csv and SK_crossings.csv in", SK_DIR, "\n")

# ---- All recordings (S8) -----------------------------------------------------
# Random-segment repeatability (95% bootstrap interval within +/- .10) with each
# child's earliest recording, with all recordings weighted equally by child,
# and with all recordings in a binomial mixed model with a child intercept.
local({
  set.seed(20260916)
  boot_hw <- function(canon, N, B) {
    n <- length(canon)
    if (n < 2) return(NA_real_)
    unname(ci_halfwidth(replicate(B, mean(canon[sample.int(n, min(N, n), replace = TRUE)]))))
  }
  first_rec <- split(seg_speech$cp_class == "Canonical", seg_speech$analysis_id)
  primary <- expand_grid(id = names(first_rec), N = N_VALUES) %>%
    mutate(hw = map2_dbl(id, N, ~ boot_hw(first_rec[[.x]], .y, N_BOOT))) %>%
    group_by(N) %>%
    summarise(pass_rate = mean(hw <= REF_EPSILON, na.rm = TRUE), .groups = "drop") %>%
    mutate(series = "Primary (earliest recording)")

  seg_all <- readRDS(file.path(CACHE_DIR, "all_recordings_segments.rds"))
  units_all <- seg_all %>%
    group_by(child_id, recording_id) %>%
    summarise(canon = list(cp_class == "Canonical"), .groups = "drop") %>%
    join_age_fallback(summary_th, label = "all recordings") %>%
    filter(!is.na(chronological_age))
  hw_all <- expand_grid(units_all %>% select(child_id, recording_id, canon), N = N_VALUES) %>%
    mutate(hw = map2_dbl(canon, N, ~ boot_hw(.x, .y, 300))) %>%
    filter(!is.na(hw)) %>%
    mutate(passes = hw <= REF_EPSILON)

  childwt <- hw_all %>%
    group_by(child_id, N) %>% summarise(p = mean(passes), .groups = "drop") %>%
    group_by(N) %>% summarise(pass_rate = mean(p), .groups = "drop") %>%
    mutate(series = "All recordings, child-weighted")

  fit <- lme4::glmer(passes ~ factor(N) + (1 | child_id), data = hw_all,
                     family = binomial,
                     control = lme4::glmerControl(optimizer = "bobyqa",
                                                  optCtrl = list(maxfun = 2e5)))
  re_sd <- as.data.frame(lme4::VarCorr(fit))$sdcor[1]
  X <- model.matrix(~ factor(N), data.frame(N = sort(unique(hw_all$N))))
  eta <- as.numeric(X %*% lme4::fixef(fit))
  set.seed(2024)
  u <- rnorm(4000, 0, re_sd)
  mixed <- tibble(N = sort(unique(hw_all$N)),
                  pass_rate = vapply(eta, function(e) mean(plogis(e + u)), numeric(1)),
                  series = "All recordings, mixed model")

  curves <- bind_rows(primary, childwt, mixed)
  first_n <- function(d) { hit <- d$N[d$pass_rate >= PASS_TARGET]; if (length(hit)) min(hit) else NA }
  out_dir <- file.path(PROJECT_ROOT, "05_Output", "final_checks", "Tables")
  write_csv(curves, file.path(out_dir, "all_recordings_curves.csv"))
  smry <- tibble(metric = c("n_star_earliest", "n_star_childwt", "n_star_mixed",
                            "re_sd_child", "n_recordings", "n_children"),
                 value = c(first_n(primary), first_n(childwt), first_n(mixed),
                           round(re_sd, 4), n_distinct(paste(hw_all$child_id, hw_all$recording_id)),
                           n_distinct(hw_all$child_id)))
  write_csv(smry, file.path(out_dir, "all_recordings_summary.csv"))
  cat("\nAll recordings:\n"); print(as.data.frame(smry), row.names = FALSE)
})

# ---- Supplement figures and tables -------------------------------------------
cat("\n", strrep("=", 70), "\nSUPPLEMENT\n", strrep("=", 70), "\n", sep = "")

pct0 <- function(y) sprintf("%.0f%%", 100 * y)
cell_val <- function(v, unit, peak) ifelse(is.na(v), paste0("NR (", pct_fl(peak), ")"),
                                           ifelse(unit == "segments", fmt_n(v), fmt_time(v)))
DES_ROW <- c(random = "Random segments (best case)", split5 = "Counting, five sessions",
             consecutive = "Counting, one stretch", timed5 = "Timer, five sessions",
             timed = "Timer, one stretch")
write_tab <- function(lines, name) {
  writeLines(tabular_only(lines), file.path(TAB_DIR, paste0(name, ".tex")), useBytes = TRUE)
  cat("Saved", paste0(name, ".tex"), "\n")
}

elig <- sumg %>% filter(rule %in% c("enough", "two_n"), version == "adjusted",
                        design %in% c("consecutive", "timed")) %>%
  mutate(rule = factor(c(enough = "Enough speech (headline)",
                         two_n = "Twice the sample")[rule],
                       levels = c("Enough speech (headline)", "Twice the sample")))
elig_panel <- function(des, ttl) {
  xs <- x_of(des)
  ggplot(elig %>% filter(design == des), aes(g, n_children, linetype = rule)) +
    geom_hline(yintercept = MIN_N, colour = "grey50", linewidth = 0.3, linetype = "22") +
    geom_line(linewidth = 0.6, colour = "grey15") + geom_point(size = 0.8, colour = "grey15") +
    scale_linetype_manual(values = c("solid", "42"), name = NULL) +
    scale_x_log10(breaks = xs$breaks, labels = xs$labels) +
    scale_y_continuous(limits = c(0, N_KIDS * 1.03), breaks = seq(0, 450, 100)) +
    labs(title = ttl, x = xs$title, y = "Eligible children") + theme_paper()
}
pS1 <- (elig_panel("consecutive", "Counting designs") | elig_panel("timed", "Timer designs")) +
  plot_layout(guides = "collect") + plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom", legend.box = "vertical")
save_fig(pS1, "FigS1_eligible_children", w = 7, h = 3.4)

grid_tab <- sumg %>% filter(rule == RULE, version == "adjusted", design %in% ALL_DES) %>%
  group_by(design) %>% arrange(g, .by_group = TRUE) %>%
  summarise(unit = UNIT_OF[[first(design)]],
            grid = paste(g, collapse = ", "),
            k = n(), last_ok = max(g[n_children >= MIN_N]),
            n_last = n_children[g == max(g[n_children >= MIN_N])], .groups = "drop") %>%
  mutate(design = factor(design, levels = names(DES_ROW))) %>% arrange(design)
write_csv(grid_tab, file.path(TAB_DIR, "TableS1_grid.csv"))
write_tab(c(
  "\\begin{table}[!htbp]", "\\centering", "\\small",
  "\\caption{Tested lengths for each recording design.}", "\\label{tab:grid}",
  "\\begin{tabular}{p{3.2cm}p{7.6cm}p{2.4cm}}", "\\toprule",
  "Design & Tested lengths & Longest with $\\geq$10 children \\\\", "\\midrule",
  sapply(seq_len(nrow(grid_tab)), function(i) with(grid_tab[i, ], paste0(
    DES_ROW[[as.character(design)]], " & ", grid,
    if (unit == "segments") " segments" else " awake minutes", " & ",
    if (unit == "segments") fmt_n(last_ok) else sub(" h$", " hr", fmt_time(last_ok)),
    " (", n_last, ") \\\\"))),
  "\\bottomrule", "\\end{tabular}", "\\par\\smallskip",
  "\\parbox{\\linewidth}{\\footnotesize\\textit{Note.} Last column: longest tested length at which at least 10 children were eligible under the enough-speech rule, with the number of eligible children in parentheses. Lengths beyond it are not reported.}",
  "\\end{table}"), "TableS1_grid")

s2 <- tab %>%
  filter(purpose %in% c("onetime", "consistency"), rule %in% c("enough", "two_n"),
         design %in% ALL_DES, purpose == "consistency" | grepl("90%", criterion)) %>%
  mutate(cell = cell_val(value, unit, coalesce(peak_y, y_at_max)),
         col = paste(rule, version, sep = "_")) %>%
  select(purpose, design, col, cell) %>%
  pivot_wider(names_from = col, values_from = cell) %>%
  mutate(enough_raw = coalesce(enough_raw, enough_adjusted),
         two_n_raw = coalesce(two_n_raw, two_n_adjusted),
         purpose = factor(purpose, levels = c("onetime", "consistency")),
         design = factor(design, levels = names(DES_ROW))) %>%
  arrange(purpose, design)
write_csv(s2, file.path(TAB_DIR, "TableS2_rules.csv"))
s2_block <- function(p, ttl) c(paste0("\\multicolumn{5}{l}{\\textit{", ttl, "}} \\\\"),
  sapply(which(s2$purpose == p), function(i) tex_row(c(DES_ROW[[as.character(s2$design[i])]],
    s2$enough_adjusted[i], s2$enough_raw[i], s2$two_n_adjusted[i], s2$two_n_raw[i]))))
write_tab(c(
  "\\begin{table}[!htbp]", "\\centering", "\\small",
  "\\caption{Recording needed under two eligibility rules, with and without the finite-day adjustment.}",
  "\\label{tab:rules}", "\\begin{tabular}{lllll}", "\\toprule",
  " & \\multicolumn{2}{c}{Enough speech (headline)} & \\multicolumn{2}{c}{Twice the sample} \\\\",
  "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
  "Design & Adjusted & Unadjusted & Adjusted & Unadjusted \\\\", "\\midrule",
  s2_block("onetime", "Accuracy"), "\\midrule", s2_block("consistency", "Repeatability"),
  "\\bottomrule", "\\end{tabular}", "\\par\\smallskip",
  "\\parbox{\\linewidth}{\\footnotesize\\textit{Note.} Enough speech: a child is included at a length when the day contains at least that many segments or awake minutes. Twice the sample: at least twice as many. Random segments are drawn with replacement and need no adjustment. Accuracy here is the average over 500 samples per child, which estimates the same quantity as the 1,000 simulated studies in the main text; the two differ by at most one segment or 0.1 hr. NR = not reached while at least 10 children were eligible (highest percentage reached).}",
  "\\end{table}"), "TableS2_rules")

RULE_LAB <- c(enough = "Enough speech (≥ N / M)", two_n = "Twice the sample (≥ 2N / 2M)")
rule_panel <- function(designs, std_col, ttl) {
  xs <- x_of(designs)
  d <- sumg %>% filter(design %in% designs, version == "adjusted", n_children >= MIN_N,
                       rule %in% names(RULE_LAB)) %>%
    mutate(spread = factor(SPREAD[design], levels = names(COL)),
           rule = factor(RULE_LAB[rule], levels = RULE_LAB), y = .data[[std_col]])
  ggplot(d, aes(g, y, colour = spread, linetype = rule)) +
    geom_hline(yintercept = TARGET, linetype = "22", colour = "grey45", linewidth = 0.3) +
    geom_line(linewidth = 0.55) +
    scale_colour_manual(values = COL, limits = names(COL)[1:3], drop = FALSE, name = NULL) +
    scale_linetype_manual(values = c("solid", "42"), name = NULL) +
    scale_x_log10(breaks = xs$breaks, labels = xs$labels) +
    scale_y_continuous(limits = c(0, 1.02), labels = percent_format(1)) +
    labs(title = ttl, x = xs$title, y = NULL) + theme_paper()
}
pS2 <- (rule_panel(SEG_DES, "expected", "Accuracy, counting") |
          rule_panel(SEG_DES, "consistent", "Repeatability, counting")) /
  (rule_panel(TIM_DES, "expected", "Accuracy, timer") |
     rule_panel(TIM_DES, "consistent", "Repeatability, timer")) +
  plot_layout(guides = "collect") + plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom", legend.box = "vertical")
save_fig(pS2, "FigS2_eligibility_rules", w = 7, h = 5.2)

EPS <- c(0.03, 0.05, 0.10)
EPS_COL <- c("±.03" = "#56B4E9", "±.05" = "#0072B2", "±.10" = "grey15")
eps_lab <- function(e) factor(sprintf("±.%02d", round(100 * e)), levels = names(EPS_COL))
tol_acc <- epsg %>% filter(design %in% ALL_DES, n_children >= MIN_N) %>%
  transmute(design, g, eps, y = expected, standard = "accuracy")
tol_rep <- pcd %>% filter(design %in% ALL_DES, elig_enough) %>%
  group_by(design, g) %>% filter(n() >= MIN_N) %>%
  summarise(across(hw_adj, list(e03 = ~ mean(.x <= .03 + 1e-9, na.rm = TRUE),
                                e05 = ~ mean(.x <= .05 + 1e-9, na.rm = TRUE),
                                e10 = ~ mean(.x <= .10 + 1e-9, na.rm = TRUE))),
            .groups = "drop") %>%
  pivot_longer(starts_with("hw_adj"), names_to = "eps", values_to = "y") %>%
  mutate(eps = c(hw_adj_e03 = .03, hw_adj_e05 = .05, hw_adj_e10 = .10)[eps],
         standard = "repeatability")
chk_rep <- tol_rep %>% filter(eps == .10) %>%
  inner_join(sumg %>% filter(rule == RULE, version == "adjusted") %>% select(design, g, consistent),
             by = c("design", "g"))
cat("Repeatability at .10 from per-child file vs main table, max difference:",
    sprintf("%.4f", max(abs(chk_rep$y - chk_rep$consistent))), "(expect 0)\n")
tol <- bind_rows(tol_acc, tol_rep) %>% mutate(eps = eps_lab(eps))
tol_lab <- function(d) c(random = "Random (best case)", split5 = "Five sessions",
  consecutive = "One stretch", timed5 = "Five sessions", timed = "One stretch")[d]
tol_panel <- function(designs, std) {
  xs <- x_of(designs)
  d <- tol %>% filter(design %in% designs, standard == std) %>%
    mutate(des = factor(tol_lab(design), levels = tol_lab(designs)))
  ggplot(d, aes(g, y, colour = eps)) +
    geom_hline(yintercept = TARGET, linetype = "22", colour = "grey45", linewidth = 0.3) +
    geom_line(linewidth = 0.55) + geom_point(size = 0.5) +
    facet_wrap(~ des, nrow = 1) +
    scale_colour_manual(values = EPS_COL, name = "Tolerance") +
    scale_x_log10(breaks = if (identical(xs, X_SEG)) c(10, 100) else c(15, 60, 240),
                  labels = if (identical(xs, X_SEG)) waiver() else c("15m", "1h", "4h")) +
    scale_y_continuous(limits = c(0, 1.02), labels = percent_format(1)) +
    labs(x = xs$title, y = if (std == "accuracy") "Accurate samples" else "Repeatable children",
         title = paste0(STD[[std]], if (identical(xs, X_SEG)) ", counting" else ", timer")) +
    theme_paper(7.5) + theme(legend.title = element_text(size = 7.5))
}
pS3 <- (tol_panel(SEG_DES, "accuracy") | tol_panel(TIM_DES, "accuracy")) /
  (tol_panel(SEG_DES, "repeatability") | tol_panel(TIM_DES, "repeatability")) +
  plot_layout(guides = "collect", widths = c(3, 2)) + plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom")
save_fig(pS3, "FigS3_tolerances", w = 7.5, h = 5.4)

tol_x <- tol %>% group_by(standard, design, eps) %>% arrange(g, .by_group = TRUE) %>%
  summarise(val = cross(g, y), peak = max(y), .groups = "drop") %>%
  mutate(cell = cell_val(val, UNIT_OF[design], peak),
         design = factor(design, levels = names(DES_ROW))) %>%
  select(standard, design, eps, cell) %>% pivot_wider(names_from = eps, values_from = cell) %>%
  arrange(standard, design)
write_csv(tol_x, file.path(TAB_DIR, "TableS3_tolerances.csv"))
tol_block <- function(s) c(paste0("\\multicolumn{4}{l}{\\textit{", STD[[s]], "}} \\\\"),
  sapply(which(tol_x$standard == s), function(i) tex_row(c(DES_ROW[[as.character(tol_x$design[i])]],
    unlist(tol_x[i, names(EPS_COL)])))))
write_tab(c(
  "\\begin{table}[!htbp]", "\\centering", "\\small",
  "\\caption{Recording needed at three tolerances.}", "\\label{tab:tol}",
  "\\begin{tabular}{llll}", "\\toprule",
  "Design & $\\pm$.03 & $\\pm$.05 & $\\pm$.10 \\\\", "\\midrule",
  tol_block("accuracy"), "\\midrule", tol_block("repeatability"),
  "\\bottomrule", "\\end{tabular}", "\\par\\smallskip",
  "\\parbox{\\linewidth}{\\footnotesize\\textit{Note.} Enough-speech eligibility, finite-day adjusted. Accuracy is the average over 500 samples per child, so the $\\pm$.10 column can differ from the main text and Table~\\ref{tab:rules} by one segment. NR = not reached while at least 10 children were eligible (highest percentage reached).}",
  "\\end{table}"), "TableS3_tolerances")

at_len <- function(std, des, x) {
  d <- CURVE[[std]](des) %>% arrange(g)
  if (is.na(x) || nrow(d) < 2) return(NA_real_)
  approx(log10(d$g), d$y, xout = log10(x), rule = 2)$y
}
cmp <- heads %>% select(standard, design, value, unit) %>%
  pivot_wider(names_from = standard, values_from = value) %>%
  rowwise() %>%
  mutate(acc_at_r = at_len("accuracy", design, correlation),
         rep_at_r = at_len("repeatability", design, correlation),
         r_first = correlation <= min(CURVE$correlation(design)$g) + 1e-9) %>%
  ungroup() %>%
  mutate(times_acc = accuracy / correlation, times_rep = repeatability / correlation,
         design = factor(design, levels = names(DES_ROW))) %>% arrange(design)
write_csv(cmp, file.path(TAB_DIR, "TableS_correlation_vs_individual.csv"))
cat("\nCorrelation vs individual standards (feeds Section S4 text):\n")
print(as.data.frame(cmp %>% transmute(design,
  r90 = ifelse(unit == "segments", fmt_n(correlation), fmt_time(correlation)),
  acc = ifelse(unit == "segments", fmt_n(accuracy), fmt_time(accuracy)),
  rep = ifelse(unit == "segments", fmt_n(repeatability), fmt_time(repeatability)),
  x_acc = sprintf("%.1f", times_acc), x_rep = sprintf("%.1f", times_rep),
  acc_at_r = pct0(acc_at_r), rep_at_r = pct0(rep_at_r), r_first)), row.names = FALSE)

CMP_STD <- c(correlation = "Correlation r = .90 (group)",
             accuracy = "Accuracy (one sample)",
             repeatability = "Repeatability (every sample)")
CMP_COL <- setNames(c("grey55", "#0072B2", "grey10"), CMP_STD)
CMP_SHP <- setNames(c(21, 16, 15), CMP_STD)
CMP_ROW <- c(random = "Random segments\n(best case)", split5 = "Five sessions",
             consecutive = "One stretch", timed5 = "Five sessions", timed = "One stretch")
len_lab <- function(x, unit) ifelse(unit == "segments", fmt_n(x), sub(" h$", " hr", fmt_time(x)))
cmp_long <- cmp %>%
  pivot_longer(c(correlation, accuracy, repeatability), names_to = "standard", values_to = "x") %>%
  mutate(std = factor(CMP_STD[standard], levels = CMP_STD),
         lab = paste0(ifelse(standard == "correlation" & r_first, "≤ ", ""), len_lab(x, unit)),
         row = CMP_ROW[as.character(design)])
len_panel <- function(designs, ttl) {
  xs <- x_of(designs)
  d <- cmp_long %>% filter(design %in% designs) %>%
    mutate(row = factor(row, levels = rev(unique(CMP_ROW[designs]))))
  seg <- d %>% group_by(row) %>% summarise(lo = min(x), hi = max(x), .groups = "drop")
  ggplot(d, aes(x, row)) +
    geom_segment(data = seg, aes(x = lo, xend = hi, y = row, yend = row),
                 colour = "grey80", linewidth = 1.6, lineend = "round") +
    geom_point(aes(colour = std, shape = std), size = 2.4, fill = "white", stroke = 0.9) +
    geom_text(aes(label = lab, colour = std, vjust = ifelse(standard == "repeatability", 2.2, -1.25)),
              size = 2.3, show.legend = FALSE) +
    scale_colour_manual(values = CMP_COL, limits = CMP_STD, name = NULL) +
    scale_shape_manual(values = CMP_SHP, limits = CMP_STD, name = NULL) +
    scale_x_log10(breaks = xs$breaks, labels = xs$labels, expand = expansion(mult = 0.12)) +
    scale_y_discrete(expand = expansion(add = c(0.7, 0.8))) +
    labs(title = ttl, x = sub(" \\(log scale\\)", " needed (log scale)", xs$title), y = NULL) +
    theme_paper(7.5) + theme(panel.grid.major.y = element_blank())
}
at_r <- cmp %>%
  transmute(design, row = paste0(c(segments = "Counting, ", minutes = "Timer, ")[unit],
                                 tolower(gsub("\n", " ", CMP_ROW[as.character(design)]))),
            accuracy = acc_at_r, repeatability = rep_at_r) %>%
  pivot_longer(c(accuracy, repeatability), names_to = "standard", values_to = "y") %>%
  mutate(std = factor(CMP_STD[standard], levels = CMP_STD),
         row = factor(row, levels = rev(unique(row))))
pS4b <- ggplot(at_r, aes(y, row)) +
  geom_vline(xintercept = TARGET, linetype = "22", colour = "grey45", linewidth = 0.3) +
  annotate("text", x = TARGET, y = Inf, label = "90% target", hjust = 1.05, vjust = 1.3,
           size = 2.3, colour = "grey40") +
  geom_segment(data = at_r %>% group_by(row) %>% summarise(lo = min(y), hi = max(y), .groups = "drop"),
               aes(x = lo, xend = hi, y = row, yend = row), inherit.aes = FALSE,
               colour = "grey80", linewidth = 1.6, lineend = "round") +
  geom_point(aes(colour = std, shape = std), size = 2.4, fill = "white", stroke = 0.9) +
  geom_text(aes(label = pct0(y), colour = std), vjust = -1.25, size = 2.3, show.legend = FALSE) +
  scale_colour_manual(values = CMP_COL, limits = CMP_STD, name = NULL) +
  scale_shape_manual(values = CMP_SHP, limits = CMP_STD, name = NULL) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, .25), labels = percent_format(1)) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.9))) +
  labs(title = "At the length where r first reaches .90",
       x = "Accurate samples / repeatable children", y = NULL) +
  theme_paper(7.5) + theme(panel.grid.major.y = element_blank())
pS4 <- (len_panel(SEG_DES, "Counting: segments needed") |
          len_panel(TIM_DES, "Timer: awake time needed")) / pS4b +
  plot_layout(guides = "collect", heights = c(1, 1.1)) + plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom")
save_fig(pS4, "FigS5_correlation_summary", w = 7.2, h = 5.4)

CRV_STD <- c(correlation = "Correlation (mean r)",
             accuracy = "Accuracy (share of samples)",
             repeatability = "Repeatability (share of children)")
CRV_COL <- setNames(c("grey55", "#0072B2", "grey10"), CRV_STD)
CRV_LTY <- setNames(c("42", "solid", "solid"), CRV_STD)
CRV_TTL <- c(random = "Random segments (best case)", split5 = "Five sessions",
             consecutive = "One stretch", timed5 = "Five sessions", timed = "One stretch")
crv <- expand_grid(standard = names(CRV_STD), design = ALL_DES) %>%
  rowwise() %>% mutate(d = list(CURVE[[standard]](design) %>% select(g, y))) %>%
  ungroup() %>% unnest(d) %>%
  mutate(std = factor(CRV_STD[standard], levels = CRV_STD),
         ttl = factor(CRV_TTL[design], levels = unique(CRV_TTL)))
crv_x <- heads %>% filter(!is.na(value)) %>%
  mutate(std = factor(CRV_STD[standard], levels = CRV_STD),
         ttl = factor(CRV_TTL[design], levels = unique(CRV_TTL)),
         first = mapply(function(s, d, v) v <= min(CURVE[[s]](d)$g) + 1e-9, standard, design, value),
         lab = paste0(ifelse(first, "≤ ", ""),
                      ifelse(unit == "segments", fmt_n(value), sub(" h$", " hr", fmt_time(value)))),
         ylab = c(correlation = 0.30, accuracy = 0.18, repeatability = 0.06)[standard],
         hj = ifelse(standard == "repeatability", 1.08, -0.08))
crv_panel <- function(designs, ttl) {
  xs <- x_of(designs)
  ggplot(crv %>% filter(design %in% designs), aes(g, y, colour = std, linetype = std)) +
    geom_hline(yintercept = TARGET, linetype = "22", colour = "grey45", linewidth = 0.3) +
    geom_segment(data = crv_x %>% filter(design %in% designs),
                 aes(x = value, xend = value, y = 0, yend = TARGET, colour = std),
                 linetype = "solid", linewidth = 0.4, alpha = 0.8, show.legend = FALSE) +
    geom_line(linewidth = 0.65) + geom_point(size = 0.7, show.legend = FALSE) +
    geom_label(data = crv_x %>% filter(design %in% designs),
               aes(x = value, y = ylab, label = lab, colour = std, hjust = hj),
               size = 2.3, fill = "white", label.size = 0, label.padding = unit(1, "pt"),
               show.legend = FALSE, inherit.aes = FALSE) +
    facet_wrap(~ ttl, nrow = 1) +
    scale_colour_manual(values = CRV_COL, limits = CRV_STD, name = NULL) +
    scale_linetype_manual(values = CRV_LTY, limits = CRV_STD, name = NULL) +
    scale_x_log10(breaks = xs$breaks, labels = xs$labels) +
    scale_y_continuous(limits = c(0, 1.02), breaks = c(0, .25, .5, .75, .9, 1),
                       labels = c("0", ".25", ".50", ".75", ".90", "1"), expand = c(0, 0.01)) +
    labs(title = ttl, x = xs$title, y = "r, or share meeting the standard") +
    theme_paper(7.5) + theme(legend.key.width = unit(20, "pt"))
}
pS4c <- crv_panel(SEG_DES, "Counting") /
  (crv_panel(TIM_DES, "Timer") + guide_area() + plot_layout(widths = c(2, 1))) +
  plot_layout(guides = "collect") + plot_annotation(tag_levels = "A") &
  theme(legend.position = "right", legend.direction = "vertical")
save_fig(pS4c, "FigS4_curves_by_design", w = 7.5, h = 5.2)

age_curves <- function(designs, ttl) {
  xs <- x_of(designs)
  d <- bind_rows(
    aoa %>% filter(design %in% designs, n_children >= MIN_N) %>%
      transmute(design, g, age_group, y = accuracy, standard = "accuracy"),
    suma %>% filter(design %in% designs, rule == RULE, version == "adjusted",
                    n_children >= MIN_N) %>%
      transmute(design, g, age_group, y = consistent, standard = "repeatability")) %>%
    mutate(spread = factor(SPREAD[design], levels = names(COL)),
           standard = factor(STD[standard], levels = STD[1:2]),
           age = factor(AGE_STRIP[age_group], levels = AGE_STRIP))
  xc <- d %>% group_by(design, spread, standard, age) %>%
    summarise(x = cross(g, y), .groups = "drop") %>% filter(!is.na(x))
  brk <- if (identical(xs, X_SEG)) c(10, 100) else c(15, 60, 240)
  lab <- if (identical(xs, X_SEG)) waiver() else c("15m", "1h", "4h")
  ggplot(d, aes(g, y, colour = spread)) +
    geom_hline(yintercept = TARGET, linetype = "22", colour = "grey45", linewidth = 0.3) +
    cross_marks(xc) +
    geom_line(linewidth = 0.5) + geom_point(size = 0.5) +
    facet_grid(standard ~ age) +
    scale_colour_manual(values = COL, limits = names(COL)[1:3], drop = FALSE) +
    scale_x_log10(breaks = brk, labels = lab) +
    scale_y_continuous(limits = c(0, 1.02), breaks = c(0, .5, .9), labels = percent_format(1),
                       expand = c(0, 0.01)) +
    labs(title = ttl, x = xs$title, y = NULL) + theme_paper(7) +
    theme(strip.text.y = element_text(angle = -90, hjust = 0.5),
          panel.spacing.x = unit(4, "pt"))
}
pS5 <- (age_curves(SEG_DES, "Counting") / age_curves(TIM_DES, "Timer")) +
  plot_layout(guides = "collect") + plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom")
save_fig(pS5, "FigS6_age_curves", w = 7.5, h = 6.6)

s4 <- f5_q %>% arrange(standard, xa) %>%
  transmute(standard, age = AGE_LAB[age_group], N = fmt_n(N), n_lab = sub(" of ", "/", n_lab),
            q25 = fmt_time(60 * q25), q50 = fmt_time(60 * q50), q75 = fmt_time(60 * q75),
            q90 = fmt_time(60 * q90))
write_csv(s4, file.path(TAB_DIR, "TableS4_counting_time_by_age.csv"))
s4_block <- function(s) c(paste0("\\multicolumn{7}{l}{\\textit{", s, "}} \\\\"),
  sapply(which(s4$standard == s), function(i) tex_row(unlist(s4[i, -1]))))
write_tab(c(
  "\\begin{table}[!htbp]", "\\centering", "\\small",
  "\\caption{Awake time a counting recorder in one stretch needs, by age group.}",
  "\\label{tab:counttime}", "\\begin{tabular}{lrrllll}", "\\toprule",
  "Age (months) & Segments & Children & 25th & Median & 75th & 90th \\\\", "\\midrule",
  s4_block("Accuracy"), "\\midrule", s4_block("Repeatability"),
  "\\bottomrule", "\\end{tabular}", "\\par\\smallskip",
  "\\parbox{\\linewidth}{\\footnotesize\\textit{Note.} Segments: the age group's own requirement for one continuous stretch (Table~6 of the main text). Children: children whose day contained at least that many usable segments / all children in the age group. Percentiles are across those children of the median awake time to collect that many consecutive segments. Age groups whose requirement was not reached are omitted.}",
  "\\end{table}"), "TableS4_counting_time_by_age")

pred_cells <- function(designs, ttl) {
  xs <- x_of(designs)
  d <- pdat %>% filter(design %in% designs) %>%
    mutate(cell = factor(cell, levels = cells$cell))
  ggplot(d, aes(g, frac_of_fullday, colour = spread)) +
    geom_hline(yintercept = c(0.8, 0.9), linetype = "22", colour = "grey50", linewidth = 0.3) +
    geom_hline(yintercept = 1, colour = "grey70", linewidth = 0.3) +
    geom_line(linewidth = 0.55) + geom_point(size = 0.7) +
    facet_wrap(~ cell, ncol = 4) +
    scale_colour_manual(values = COL, limits = names(COL)[1:3], drop = FALSE) +
    scale_x_log10(breaks = xs$breaks, labels = xs$labels) +
    scale_y_continuous(breaks = c(0, .5, .8, 1), labels = percent_format(1)) +
    coord_cartesian(ylim = c(-0.1, 1.4)) +
    labs(title = ttl, x = xs$title, y = "Share of full-day predictive signal") +
    theme_paper(7)
}
pS6 <- (pred_cells(SEG_DES, "Counting") / pred_cells(TIM_DES, "Timer")) +
  plot_layout(guides = "collect") + plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom")
save_fig(pS6, "FigS7_prediction_cells", w = 7, h = 7.4)

s5 <- fcr %>% mutate(outcome = OUT_LAB[outcome], cp_at = ifelse(arm == "tp2_tp3", "TP2", "TP1"),
                     out_at = c(concurrent = "TP1", tp1_tp2 = "TP2", tp1_tp3 = "TP3",
                                tp2_tp3 = "TP3")[arm],
                     r = sub("^(-?)0\\.", "\\1.", sprintf("%.2f", r_fullday)),
                     inc = sprintf("%.1f", 100 * fullday_incr_r2),
                     floor = sprintf("%.1f", 100 * noise_floor),
                     mult = sprintf("%.1f", fullday_incr_r2 / noise_floor))
write_csv(s5, file.path(TAB_DIR, "TableS5_prediction_refs.csv"))
write_tab(c(
  "\\begin{table}[!htbp]", "\\centering", "\\small",
  "\\caption{Full-day CP as a predictor, compared with an uninformative predictor.}",
  "\\label{tab:floor}", "\\setlength{\\tabcolsep}{4pt}", "\\begin{tabular}{lllrrrrr}", "\\toprule",
  "Outcome & CP & Outcome & Children & $r$ & Variance explained & Uninformative & Ratio \\\\",
  " & measured & measured & & & by CP (\\%) & predictor (\\%) & \\\\", "\\midrule",
  sapply(seq_len(nrow(s5)), function(i) with(s5[i, ], paste0(paste(
    outcome, cp_at, out_at, n, sub("^-", "$-$", r), inc, floor, mult, sep = " & "), " \\\\"))),
  "\\bottomrule", "\\end{tabular}", "\\par\\smallskip",
  "\\parbox{\\linewidth}{\\footnotesize\\textit{Note.} Variance explained by CP: increase in $R^2$ when corrected full-day CP is added to age, sex, and maternal education. Uninformative predictor: the increase expected from adding a variable unrelated to the outcome, $(1-R^2_{\\text{base}})/(n-k-1)$ with $k = 3$. Ratio: variance explained by CP divided by that expected value. Short recordings were evaluated only where the ratio clearly exceeded 1.}",
  "\\end{table}"), "TableS5_prediction_refs")

s9 <- sdv %>% select(analysis_id, corpus_label, chronological_age, usable, n_recs) %>%
  left_join(cpd %>% select(analysis_id, cp_all), by = "analysis_id") %>%
  mutate(cp_corr = (cp_all - CORR_A) / CORR_B)
# one colour for every child: the figure does not identify corpora (corpus summaries are in the
# corpus table), so no individual child's values can be linked to a corpus
s9_x <- scale_x_continuous(breaks = c(3, 6, 9, 12, 24, 36, 48, 60, 72))
pS7a <- ggplot(s9, aes(chronological_age, usable)) +
  geom_vline(xintercept = c(6, 9, 12, 24, 36, 48), colour = "grey88", linewidth = 0.3) +
  geom_point(size = 1.2, alpha = 0.5, colour = "grey30", stroke = 0) +
  s9_x + scale_y_log10(labels = label_comma()) +
  labs(title = "Usable segments per child", x = "Age at recording (months)",
       y = "Usable segments (log scale)") + theme_paper()
pS7b <- ggplot(s9, aes(chronological_age, cp_corr)) +
  geom_vline(xintercept = c(6, 9, 12, 24, 36, 48), colour = "grey88", linewidth = 0.3) +
  geom_point(size = 1.2, alpha = 0.5, colour = "grey30", stroke = 0) +
  geom_smooth(method = "gam", formula = y ~ s(x, k = 10), colour = "grey5",
              fill = "grey60", linewidth = 0.6) +
  s9_x +
  labs(title = "Full-day CP (corrected)", x = "Age at recording (months)", y = "CP") +
  theme_paper()
pS7 <- (pS7a | pS7b) + plot_annotation(tag_levels = "A")
save_fig(pS7, "FigS8_sample", w = 7.5, h = 3.4)

ed_group <- function(x) {
  x <- tolower(trimws(as.character(x)))
  case_when(is.na(x) | x %in% c("", "na", "unknown", "missing") ~ "NR",
            grepl("currently completing", x) ~ "Some",
            grepl("some high school|less than high", x) ~ "<HS",
            grepl("high school|ged", x) ~ "HS",
            grepl("some college|associate|technical|trade", x) ~ "Some",
            grepl("bachelor|college degree", x) ~ "BA",
            grepl("master|doctor|graduate|advanced|post-bac|phd", x) ~ "Grad",
            TRUE ~ "Other")
}
dem <- sdv %>% mutate(sexg = ifelse(is.na(sex), "NR", sex),
                      ed = ed_group(maternal_education),
                      hisp_src = ifelse(corpus_label == "SanJoaquin", race, ethnicity),
                      hisp = case_when(is.na(hisp_src) | tolower(hisp_src) %in% c("unknown", "na") ~ NA,
                                       grepl("not hispanic", tolower(hisp_src)) ~ FALSE,
                                       grepl("hispanic", tolower(hisp_src)) ~ TRUE,
                                       TRUE ~ FALSE))
cat("\nMaternal education labels not mapped (should be empty):\n")
print(unique(dem$maternal_education[dem$ed == "Other"]))
ED_LEV <- c("<HS", "HS", "Some", "BA", "Grad", "NR")
dem_tab <- dem %>% group_by(corpus = corpus_label) %>%
  summarise(n = n(), F = sum(sexg == "F"), M = sum(sexg == "M"), NRs = sum(sexg == "NR"),
            !!!setNames(lapply(ED_LEV, function(l) rlang::expr(sum(ed == !!l))), paste0("ed_", ED_LEV)),
            hisp = if (all(is.na(hisp))) "NR" else paste0(sum(hisp, na.rm = TRUE), " of ", sum(!is.na(hisp))),
            .groups = "drop") %>%
  mutate(corpus = CORP_LAB[corpus]) %>% arrange(match(corpus, CORP_LAB))
stopifnot(!anyNA(dem_tab$corpus))
dem_all <- dem %>% summarise(corpus = "All", n = n(), F = sum(sexg == "F"), M = sum(sexg == "M"),
                             NRs = sum(sexg == "NR"),
                             !!!setNames(lapply(ED_LEV, function(l) rlang::expr(sum(ed == !!l))),
                                         paste0("ed_", ED_LEV)),
                             hisp = paste0(sum(hisp, na.rm = TRUE), " of ", sum(!is.na(hisp))))
dem_tab <- bind_rows(dem_tab, dem_all)
write_csv(dem_tab, file.path(TAB_DIR, "TableS9_demographics.csv"))
cat("\nDemographics by corpus:\n"); print(as.data.frame(dem_tab))
dem_row <- function(i) paste0(paste(unlist(lapply(dem_tab[i, ], as.character)), collapse = " & "), " \\\\")
write_tab(c(
  "\\begin{table}[!htbp]", "\\centering", "\\footnotesize",
  "\\caption{Child and family characteristics by corpus.}", "\\label{tab:demographics}",
  "\\setlength{\\tabcolsep}{3pt}", "\\begin{tabular}{lrrrrrrrrrrr}", "\\toprule",
  " & & \\multicolumn{3}{c}{Sex} & \\multicolumn{6}{c}{Maternal education} & Hispanic/ \\\\",
  "\\cmidrule(lr){3-5}\\cmidrule(lr){6-11}",
  "Corpus & $n$ & F & M & NR & $<$HS & HS & Some & BA & Grad & NR & Latino \\\\", "\\midrule",
  sapply(seq_len(nrow(dem_tab) - 1), dem_row), "\\midrule", dem_row(nrow(dem_tab)),
  "\\bottomrule", "\\end{tabular}", "\\par\\smallskip",
  "\\parbox{\\linewidth}{\\footnotesize\\textit{Note.} NR = not recorded. Unpublished 1 and 2 are unpublished corpora from our lab. Maternal education was recorded with different categories in each corpus and is grouped here: $<$HS = less than high school; HS = high school diploma or GED; Some = some college, associate's degree, technical or trade school, or a bachelor's degree in progress; BA = bachelor's degree; Grad = master's, doctoral, or professional degree. Hispanic/Latino for SanJoaquin comes from the race item, which included Hispanic/Latino as an option. Family income was recorded in incompatible categories and is not summarized.}",
  "\\end{table}"), "TableS9_demographics")

dur_file <- file.path(PROJECT_ROOT, "05_Output", "final_checks", "Tables", "DUR_by_age.csv")
std_file <- file.path(PROJECT_ROOT, "05_Output", "final_checks", "Tables", "DUR_cp_standardized.csv")
if (file.exists(dur_file) && file.exists(std_file)) {
  du <- read_csv(dur_file, show_col_types = FALSE)
  ds <- read_csv(std_file, show_col_types = FALSE)
  du <- du %>% left_join(ds, by = "age_group") %>%
    mutate(age = gsub("\u2013", "--", ifelse(age_group == "All", "All", AGE_LAB[age_group])),
           md = sprintf("%.2f (%.2f--%.2f)", med_of_child_medians, q25, q75),
           ge2 = sprintf("%.0f", pct_ge2),
           cps = ifelse(is.na(cp_raw), "--", sprintf("%.2f / %.2f", cp_raw, cp_std)))
  write_tab(c(
    "\\begin{table}[!htbp]", "\\centering", "\\small",
    "\\caption{Length of usable segments by age group.}", "\\label{tab:dur}",
    "\\begin{tabular}{lrlrl}", "\\toprule",
    "Age (months) & Children & Median segment & Segments & CP: observed / \\\\",
    " & & length (s) & $\\geq$ 2 s (\\%) & same length mix \\\\",
    "\\midrule",
    sapply(seq_len(nrow(du)), function(i) with(du[i, ], paste0(
      paste(age, n, md, ge2, cps, sep = " & "), " \\\\"))),
    "\\bottomrule", "\\end{tabular}", "\\par\\smallskip",
    "\\parbox{\\linewidth}{\\footnotesize\\textit{Note.} Median length per child: median across children of each child's median segment length, with the interquartile range. Segments are limited to 1--5 s by the processing pipeline. CP (pooled over segments, uncorrected) as observed and recomputed as if every age group had the same mix of segment lengths as all children combined.}",
    "\\end{table}"), "TableS10_durations")
} else cat("Segment-length tables not found; skipped\n")

ar_file <- file.path(PROJECT_ROOT, "05_Output", "final_checks", "Tables", "all_recordings_curves.csv")
if (file.exists(ar_file)) {
  ar <- read_csv(ar_file, show_col_types = FALSE) %>%
    mutate(series = case_when(
      grepl("^Primary", series) ~ "Earliest recording per child",
      grepl("child-weighted", series) ~ "All recordings, each child weighted equally",
      TRUE ~ "All recordings, mixed model with child intercept"),
      series = factor(series, levels = c("Earliest recording per child",
                                         "All recordings, each child weighted equally",
                                         "All recordings, mixed model with child intercept")))
  AR_COL <- c("grey15", "#0072B2", "#D55E00"); AR_LTY <- c("solid", "42", "13")
  pS_ar <- ggplot(ar, aes(N, pass_rate, colour = series, linetype = series, shape = series)) +
    geom_hline(yintercept = TARGET, linetype = "22", colour = "grey45", linewidth = 0.3) +
    geom_line(linewidth = 0.6) + geom_point(size = 1.4) +
    scale_colour_manual(values = AR_COL, name = NULL) +
    scale_linetype_manual(values = AR_LTY, name = NULL) +
    scale_shape_manual(values = c(16, 17, 15), name = NULL) +
    scale_x_log10(breaks = c(10, 25, 50, 100, 250, 500, 1000)) +
    scale_y_continuous(limits = c(0, 1.02), labels = percent_format(1), expand = c(0, 0.01)) +
    labs(x = "Random segments (log scale)", y = "Children meeting the standard") +
    theme_paper() + theme(legend.position = "bottom", legend.direction = "vertical",
                          legend.key.width = unit(22, "pt"))
  save_fig(pS_ar, "FigS_all_recordings", w = 5, h = 3.6)
  cat("\nAll-recordings check, pass rate at 100 segments:\n")
  print(as.data.frame(ar %>% filter(N == 100) %>% select(series, pass_rate)), row.names = FALSE)
} else cat("All-recordings curves not found; skipped\n")

sk_file <- file.path(PROJECT_ROOT, "05_Output", "sessions_k", "Tables", "SK_summary_by_grid.csv")
skc_file <- file.path(PROJECT_ROOT, "05_Output", "sessions_k", "Tables", "SK_crossings.csv")
if (file.exists(sk_file) && file.exists(skc_file)) {
  sk  <- read_csv(sk_file, show_col_types = FALSE)
  skc <- read_csv(skc_file, show_col_types = FALSE)
  SESS_LIM <- c("Random segments (best case)", "Ten sessions", "Five sessions",
                "Three sessions", "One stretch")
  SESS_COL <- c(COL[c("Random segments (best case)", "Ten sessions", "Five sessions")],
                "Three sessions" = "grey40", COL["One stretch"])
  k_lab <- c(`3` = "Three sessions", `5` = "Five sessions", `10` = "Ten sessions")
  sess_curves <- bind_rows(
    sk %>% filter(n_children >= MIN_N) %>%
      transmute(spread = k_lab[as.character(K)], g, accuracy, repeatability = repeatable),
    CURVE$accuracy(c("random", "consecutive")) %>%
      transmute(spread = SPREAD[design], g, accuracy = y) %>%
      left_join(CURVE$repeatability(c("random", "consecutive")) %>%
                  transmute(spread = SPREAD[design], g, repeatability = y),
                by = c("spread", "g"))) %>%
    mutate(spread = factor(spread, levels = SESS_LIM))
  sess_panel <- function(std, ttl, ylab) {
    d <- sess_curves %>% mutate(y = .data[[std]]) %>% filter(!is.na(y))
    xc <- d %>% group_by(spread) %>% arrange(g, .by_group = TRUE) %>%
      summarise(x = cross(g, y), .groups = "drop") %>% filter(!is.na(x)) %>%
      mutate(lab = fmt_n(x))
    ggplot(d, aes(g, y, colour = spread)) +
      geom_hline(yintercept = TARGET, linetype = "22", colour = "grey45", linewidth = 0.3) +
      cross_marks(xc) +
      geom_line(linewidth = 0.6) + geom_point(size = 0.7) +
      geom_label(data = xc, aes(x = x, y = 0.05 + 0.08 * (as.integer(spread) - 1), label = lab,
                                colour = spread),
                 size = 2.3, hjust = -0.08, fill = "white", label.size = 0,
                 label.padding = unit(1, "pt"), show.legend = FALSE) +
      scale_colour_manual(values = SESS_COL[SESS_LIM], limits = SESS_LIM, name = NULL) +
      scale_x_log10(breaks = X_SEG$breaks, labels = X_SEG$labels) +
      scale_y_continuous(limits = c(0, 1.02), labels = percent_format(1), expand = c(0, 0.01)) +
      labs(title = ttl, x = X_SEG$title, y = ylab) + theme_paper()
  }
  pS9 <- (sess_panel("accuracy", "Accuracy", "Accurate samples") |
            sess_panel("repeatability", "Repeatability", "Repeatable children")) +
    plot_layout(guides = "collect") + plot_annotation(tag_levels = "A") &
    theme(legend.position = "bottom")
  save_fig(pS9, "FigS9_sessions", w = 7, h = 3.5)

  hr  <- function(m) sub(" h$", " hr", fmt_time(m))
  cell <- function(v, t, p) paste0(fmt_n(v), ifelse(is.na(t), "", paste0(" (", hr(t), "; ", hr(p), ")")))
  hv <- function(std, des, col) heads[[col]][heads$standard == std & heads$design == des]
  sess_tab <- bind_rows(
    tibble(design = "One stretch", sessions = 1,
           acc = cell(hv("accuracy", "consecutive", "value"), hv("accuracy", "consecutive", "t_med"),
                      hv("accuracy", "consecutive", "t_p90")),
           rep = cell(hv("repeatability", "consecutive", "value"),
                      hv("repeatability", "consecutive", "t_med"),
                      hv("repeatability", "consecutive", "t_p90")),
           per = paste0(fmt_n(hv("accuracy", "consecutive", "value")), " / ",
                        fmt_n(hv("repeatability", "consecutive", "value")))),
    skc %>% arrange(K) %>% transmute(
      design = k_lab[as.character(K)], sessions = K,
      acc = cell(acc_segments, acc_typical_min, acc_p90_min),
      rep = cell(rep_segments, rep_typical_min, rep_p90_min),
      per = paste0(fmt_n(session_segments_acc), " / ", fmt_n(session_segments_rep))),
    tibble(design = "Random segments (best case)", sessions = NA,
           acc = fmt_n(hv("accuracy", "random", "value")),
           rep = fmt_n(hv("repeatability", "random", "value")), per = "--"))
  write_csv(sess_tab, file.path(TAB_DIR, "TableS_sessions.csv"))
  cat("\nNumber of sessions (counting; enough rule, adjusted):\n")
  print(as.data.frame(sess_tab), row.names = FALSE)
  write_tab(c(
    "\\begin{table}[!htbp]", "\\centering", "\\small",
    "\\caption{Segments needed with one stretch and with three, five, and ten sessions (counting recorders).}",
    "\\label{tab:sessions}", "\\setlength{\\tabcolsep}{4pt}", "\\begin{tabular}{llll}", "\\toprule",
    "Design & Accuracy & Repeatability & Segments per session \\\\", "\\midrule",
    sapply(seq_len(nrow(sess_tab)), function(i) tex_row(c(sess_tab$design[i], sess_tab$acc[i],
                                                          sess_tab$rep[i], sess_tab$per[i]))),
    "\\bottomrule", "\\end{tabular}", "\\par\\smallskip",
    "\\parbox{\\linewidth}{\\footnotesize\\textit{Note.} Segments needed for each standard, with the awake time a recording needs to collect them for the typical (median) child and for the 90th-percentile child in parentheses. Segments per session: at the accuracy length / at the repeatability length. Enough-speech eligibility, finite-day adjusted. Three, five, and ten sessions come from a separate simulation with new random draws, so the five-session values differ slightly from Table~4 of the main text; one stretch and random segments are from Table~4. Each session starts at a randomly chosen segment within its share of the child's segments.}",
    "\\end{table}"), "TableS_sessions")
} else cat("Number-of-sessions output not found; skipped\n")

cat("\nSupplement done. Figures in", FIG_DIR, "\nTables in", TAB_DIR, "\n")

# ---- Age-group intervals and sensitivity checks ------------------------------
# Built from the per-child results (MT_per_child): accuracy is each child's
# average over the samples drawn for repeatability, as in Table S2.
EPS_REP <- REF_EPSILON + MT_TOL
pc_mat <- function(des) {
  d <- pcd %>% filter(design == des) %>% select(analysis_id, g, h_adj, hw_adj)
  gs <- sort(unique(d$g)); ids <- sort(unique(d$analysis_id))
  H <- R <- matrix(NA_real_, length(ids), length(gs), dimnames = list(ids, gs))
  ix <- cbind(match(d$analysis_id, ids), match(d$g, gs))
  H[ix] <- d$h_adj
  R[ix] <- ifelse(is.na(d$hw_adj), NA, as.numeric(d$hw_adj <= EPS_REP))
  R[is.na(H)] <- NA
  list(H = H, R = R, g = gs)
}
PCM <- setNames(lapply(ALL_DES, pc_mat), ALL_DES)
req_rows <- function(m, rows) {
  H <- m$H[rows, , drop = FALSE]; R <- m$R[rows, , drop = FALSE]
  n <- colSums(!is.na(H)); ok <- n >= MIN_N
  acc <- colMeans(H, na.rm = TRUE); rep <- colMeans(R, na.rm = TRUE)
  c(accuracy = if (sum(ok) >= 1) cross(m$g[ok], acc[ok]) else NA_real_,
    repeatability = if (sum(ok) >= 1) cross(m$g[ok], rep[ok]) else NA_real_)
}
ids_in <- function(m, ids) which(rownames(m$H) %in% ids)
age_of_id <- setNames(as.character(kids$age_group), kids$analysis_id)

# Bootstrap: resample children within each age group (or pooled group)
if (!exists("N_AGE_BOOT")) N_AGE_BOOT <- 1000
set.seed(MT_SEED + 1200)
boot_req <- function(des, ids) {
  m <- PCM[[des]]; rows <- ids_in(m, ids)
  est <- req_rows(m, rows)
  bs <- replicate(N_AGE_BOOT, req_rows(m, sample(rows, length(rows), replace = TRUE)))
  bs[is.na(bs)] <- Inf
  list(est = est, boot = bs)
}
q_ci <- function(x) unname(quantile(x, c(.025, .975), type = 7))
age_ci <- bind_rows(lapply(ALL_DES, function(des) bind_rows(lapply(AGE_KEYS, function(a) {
  b <- boot_req(des, names(age_of_id)[age_of_id == a])
  tibble(design = des, age_group = a, standard = c("accuracy", "repeatability"),
         est = b$est, lo = apply(b$boot, 1, q_ci)[1, ], hi = apply(b$boot, 1, q_ci)[2, ])
}))))
young_ids <- names(age_of_id)[age_of_id %in% AGE_KEYS[1:4]]
old_ids   <- names(age_of_id)[age_of_id %in% AGE_KEYS[5:7]]
pool_cmp <- bind_rows(lapply(ALL_DES, function(des) {
  by <- boot_req(des, young_ids); bo <- boot_req(des, old_ids)
  dif <- by$boot - bo$boot
  tibble(design = des, standard = c("accuracy", "repeatability"),
         young = by$est, young_lo = apply(by$boot, 1, q_ci)[1, ], young_hi = apply(by$boot, 1, q_ci)[2, ],
         old = bo$est, old_lo = apply(bo$boot, 1, q_ci)[1, ], old_hi = apply(bo$boot, 1, q_ci)[2, ],
         diff_lo = apply(dif, 1, function(x) q_ci(x[!is.nan(x)])[1]),
         diff_hi = apply(dif, 1, function(x) q_ci(x[!is.nan(x)])[2]))
}))
# point estimates as in Table 3 (accuracy there averages 1,000 simulated studies)
age_ci <- age_ci %>%
  left_join(ac %>% select(design, age_group, standard, t3 = val), by = c("design", "age_group", "standard")) %>%
  mutate(est = t3) %>% select(-t3)
write_csv(age_ci, file.path(TAB_DIR, "TableS_age_intervals.csv"))
write_csv(pool_cmp, file.path(TAB_DIR, "TableS_age_pooled.csv"))
cat("\nAge groups, 95% bootstrap intervals (finite-day adjusted, enough-speech rule):\n")
print(as.data.frame(age_ci %>% mutate(across(c(est, lo, hi), ~ round(.x, 1)))), row.names = FALSE)
cat("\nUnder 24 vs 24 months and older (difference, 95% interval):\n")
print(as.data.frame(pool_cmp %>% mutate(across(where(is.numeric), ~ round(.x, 1)))), row.names = FALSE)

ci_f <- function(x, unit) {
  if (is.na(x) || !is.finite(x)) return("NR")
  if (x < 0) return(paste0("$-$", ci_f(-x, unit)))
  if (unit == "segments") fmt_n(x) else sub(" h$", " hr", fmt_time(x))
}
ci_rng <- function(lo, hi, unit, sep = "--") {
  a <- ci_f(lo, unit); b <- ci_f(hi, unit)
  if (sep == "--" && grepl(" (min|hr)$", a) && sub("^.* ", "", a) == sub("^.* ", "", b)) a <- sub(" (min|hr)$", "", a)
  paste0(a, sep, b)
}
ci_txt <- function(est, lo, hi, unit) paste0(ci_f(est, unit), " (", ci_rng(lo, hi, unit), ")")
ci_tab <- age_ci %>% rowwise() %>%
  mutate(cell = ci_txt(est, lo, hi, UNIT_OF[[design]])) %>% ungroup() %>%
  select(standard, age_group, design, cell) %>%
  pivot_wider(names_from = design, values_from = cell) %>%
  mutate(age = AGE_LAB[age_group]) %>% arrange(standard, match(age_group, AGE_KEYS))
ci_block <- function(s) c(paste0("\\multicolumn{6}{l}{\\textit{", STD[[s]], "}} \\\\"),
  sapply(which(ci_tab$standard == s), function(i) tex_row(c(ci_tab$age[i], unlist(ci_tab[i, ALL_DES])))))
write_tab(c("\\begin{table}", "\\begin{tabular}{lccccc}", "\\toprule",
  " & \\multicolumn{3}{c}{Counting (segments)} & \\multicolumn{2}{c}{Timer (awake time)} \\\\",
  "\\cmidrule(lr){2-4}\\cmidrule(lr){5-6}",
  "Age (months) & Random & Five sessions & One stretch & Five sessions & One stretch \\\\", "\\midrule",
  ci_block("accuracy"), "\\midrule", ci_block("repeatability"),
  "\\bottomrule", "\\end{tabular}", "\\end{table}"), "TableS_age_intervals")
pool_tab <- pool_cmp %>% rowwise() %>%
  mutate(y = ci_txt(young, young_lo, young_hi, UNIT_OF[[design]]),
         o = ci_txt(old, old_lo, old_hi, UNIT_OF[[design]]),
         d = ci_rng(diff_lo, diff_hi, UNIT_OF[[design]], " to ")) %>% ungroup()
pool_block <- function(s) c(paste0("\\multicolumn{4}{l}{\\textit{", STD[[s]], "}} \\\\"),
  sapply(ALL_DES, function(d) {
    r <- pool_tab[pool_tab$standard == s & pool_tab$design == d, ]
    tex_row(c(DES_ROW[[d]], r$y, r$o, r$d))
  }))
write_tab(c("\\begin{table}", "\\begin{tabular}{llll}", "\\toprule",
  "Design & Under 24 months & 24 months and older & Difference \\\\", "\\midrule",
  pool_block("accuracy"), "\\midrule", pool_block("repeatability"),
  "\\bottomrule", "\\end{tabular}", "\\end{table}"), "TableS_age_pooled")

# Sensitivity: without recordings lacking sleep windows, and without recordings under 4 hr
ids_nosleep <- names(tls)[!vapply(tls, `[[`, logical(1), "has_sleep")]
ids_short   <- sdv$analysis_id[!is.na(sdv$rec_hrs) & sdv$rec_hrs < 4]
all_ids <- kids$analysis_id
sens <- bind_rows(lapply(ALL_DES, function(des) {
  m <- PCM[[des]]
  tibble(design = des, standard = c("accuracy", "repeatability"),
         all = req_rows(m, ids_in(m, all_ids)),
         no_sleep_out = req_rows(m, ids_in(m, setdiff(all_ids, ids_nosleep))),
         short_out = req_rows(m, ids_in(m, setdiff(all_ids, ids_short))))
}))
sens_age <- bind_rows(lapply(TIM_DES, function(des) bind_rows(lapply(AGE_KEYS, function(a) {
  m <- PCM[[des]]; ids <- names(age_of_id)[age_of_id == a]
  tibble(design = des, age_group = a, standard = c("accuracy", "repeatability"),
         all = req_rows(m, ids_in(m, ids)),
         no_sleep_out = req_rows(m, ids_in(m, setdiff(ids, ids_nosleep))),
         n_removed = sum(ids %in% ids_nosleep))
}))))
write_csv(sens, file.path(TAB_DIR, "TableS_sensitivity_sleep_short.csv"))
write_csv(sens_age, file.path(TAB_DIR, "TableS_sensitivity_sleep_by_age.csv"))
cat("\nSensitivity (", length(ids_nosleep), " recordings without sleep windows; ",
    length(ids_short), " under 4 hr):\n", sep = "")
print(as.data.frame(sens %>% mutate(across(where(is.numeric), ~ round(.x, 1)))), row.names = FALSE)
print(as.data.frame(sens_age %>% mutate(across(c(all, no_sleep_out), ~ round(.x, 1)))), row.names = FALSE)
sens_cell <- function(x, des) if (is.na(x)) "NR" else if (UNIT_OF[[des]] == "segments") fmt_n(x) else sub(" h$", " hr", fmt_time(x))
sens_tab <- sens %>% rowwise() %>%
  mutate(across(c(all, no_sleep_out, short_out), ~ sens_cell(.x, design))) %>% ungroup() %>%
  mutate(design = factor(design, levels = names(DES_ROW))) %>% arrange(standard, design)
sens_block <- function(s) c(paste0("\\multicolumn{4}{l}{\\textit{", STD[[s]], "}} \\\\"),
  sapply(which(sens_tab$standard == s), function(i) tex_row(c(DES_ROW[[as.character(sens_tab$design[i])]],
    sens_tab$all[i], sens_tab$no_sleep_out[i], sens_tab$short_out[i]))))
write_tab(c("\\begin{table}", "\\begin{tabular}{llll}", "\\toprule",
  paste0("Design & All & Excluding ", length(ids_nosleep), " without sleep removal & Excluding ",
         length(ids_short), " under 4 hr \\\\"), "\\midrule",
  sens_block("accuracy"), "\\midrule", sens_block("repeatability"),
  "\\bottomrule", "\\end{tabular}", "\\end{table}"), "TableS_sensitivity")

# ---- Numbers for the manuscript (numbers.tex) --------------------------------
# Every number quoted in the text of the paper and the supplement is written
# here as a LaTeX macro. Add \input{numbers} to the preamble of both documents.
NUM <- list()
put <- function(name, value) {
  stopifnot(grepl("^[A-Za-z]+$", name), length(value) == 1, !is.na(value), !name %in% names(NUM))
  NUM[[name]] <<- gsub("(?<!\\\\)%", "\\\\%", as.character(value), perl = TRUE)
}
fi  <- function(x) formatC(round(x), format = "d", big.mark = ",")
f1n <- function(x) sprintf("%.1f", x)
pc  <- function(x) sprintf("%.0f", 100 * x)
pc1 <- function(x) sprintf("%.1f", 100 * x)
fl  <- function(x) sprintf("%.0f", floor(100 * x + 1e-9))
ft  <- function(m) ifelse(m < 59.5, sprintf("%.0f min", m), sprintf("%.1f hr", m / 60))
p2  <- function(x) sub("^(-?)0\\.", "\\1.", sprintf("%.2f", x))
p3  <- function(x) sub("^(-?)0\\.", "\\1.", sprintf("%.3f", x))
WORDS <- c("zero", "one", "two", "three", "four", "five", "six", "seven", "eight",
           "nine", "ten", "eleven", "twelve", "thirteen", "fourteen", "fifteen",
           "sixteen", "seventeen", "eighteen", "nineteen", "twenty")
word <- function(n) WORDS[n + 1]
Word <- function(n) { w <- word(n); paste0(toupper(substr(w, 1, 1)), substring(w, 2)) }
age_txt <- function(a) gsub("-", "--", sub("mo$", "", a))
fh  <- function(m) { stopifnot(m >= 59.5); sprintf("%.1f", m / 60) }
rng <- function(m, sep = "--") {
  a <- min(m); b <- max(m)
  if (a >= 59.5) paste0(fh(a), sep, fh(b), " hr")
  else if (b < 59.5) sprintf("%.0f%s%.0f min", a, sep, b)
  else paste0(sprintf("%.0f min", a), " to ", fh(b), " hr")
}
hd <- function(std, des) heads %>% filter(standard == std, design == des)

# Settings
put("NStudies", fi(AO_STUDIES))
put("NRepSamples", fi(MT_B))
put("NPredReps", fi(MT_PRED_REPS))
put("MinChildren", MIN_N)
seg_grid <- as.numeric(strsplit(grid_tab$grid[grid_tab$design == "consecutive"], ", ")[[1]])
min_grid <- as.numeric(strsplit(grid_tab$grid[grid_tab$design == "timed"], ", ")[[1]])
put("GridSegMin", min(seg_grid)); put("GridSegMax", max(seg_grid))
put("GridMinMin", min(min_grid)); put("GridMinMax", max(min_grid))

# Sample
put("NChildren", N_KIDS)
put("NCorpora", n_distinct(sdv$corpus_label)); put("NCorporaWord", word(n_distinct(sdv$corpus_label)))
put("AgeMin", sprintf("%.0f", min(sdv$chronological_age)))
put("AgeMax", sprintf("%.0f", max(sdv$chronological_age)))
put("AgeMean", f1n(mean(sdv$chronological_age))); put("AgeSD", f1n(sd(sdv$chronological_age)))
put("NSexKnown", sum(!is.na(sdv$sex)))
put("NFemale", sum(sdv$sex == "F", na.rm = TRUE))
put("PctFemale", pc(mean(sdv$sex == "F", na.rm = TRUE)))
put("NEdKnown", dem_all$n - dem_all$ed_NR)
put("NEdBA", dem_all$ed_BA + dem_all$ed_Grad)
put("PctEdBA", pc((dem_all$ed_BA + dem_all$ed_Grad) / (dem_all$n - dem_all$ed_NR)))
put("NMultiRec", sum(sdv$n_recs >= 2))
put("PctMultiRec", pc1(mean(sdv$n_recs >= 2)))
fu <- sdv$age_span[!is.na(sdv$age_span) & sdv$age_span >= 1]
put("NFollowed", length(fu))
put("PctFollowed", pc1(length(fu) / N_KIDS))
put("FollowSpanMed", sprintf("%.0f", median(fu)))
put("FollowSpanMean", f1n(mean(fu))); put("FollowSpanSD", f1n(sd(fu)))
put("NMultiSameMonth", sum(sdv$n_recs >= 2 & !is.na(sdv$age_span) & sdv$age_span < 1))
put("FollowSpanMin", sprintf("%.0f", min(fu)))
put("FollowSpanMax", sprintf("%.0f", max(fu)))
put("NBeforeExcl", n_child_before)
put("NAfterAudit", n_child_after)
put("NAuditLost", length(lost)); put("NAuditLostWord", word(length(lost)))
put("NTimestampExcl", n_child_after - N_KIDS)
put("NTimestampExclWord", word(n_child_after - N_KIDS))
put("NTimestampExclWordCap", Word(n_child_after - N_KIDS))
no_on <- onset_check %>% filter(n_na_onset > 0) %>% mutate(p = 100 * n_na_onset / n)
put("NoOnsetPctMin", sprintf("%.0f", min(no_on$p))); put("NoOnsetPctMax", sprintf("%.0f", max(no_on$p)))
put("NAuditExcl", nrow(BAD_RECORDINGS))
put("NAuditExclWordCap", Word(nrow(BAD_RECORDINGS)))
n_repl <- n_distinct(BAD_RECORDINGS$child_id) - length(lost)
put("NReplaced", n_repl); put("NReplacedWordCap", Word(n_repl))
repl_low <- sdv %>% filter(analysis_id %in% setdiff(BAD_RECORDINGS$child_id, lost), usable < 100)
put("NReplacedLow", nrow(repl_low)); put("NReplacedLowWordCap", Word(nrow(repl_low)))
AGE_N2 <- table(factor(sdv$age_group, levels = AGE_KEYS))
put("NTwelveTwentyFour", AGE_N2[["12-24mo"]])
put("NTwelveTwentyFourTopCorpus", max(table(sdv$corpus_label[sdv$age_group == "12-24mo"])))
small <- AGE_N2[c("3-6mo", "9-12mo", "12-24mo")]
put("NSmallGroupsMin", min(small)); put("NSmallGroupsMax", max(small))
sc_age <- sdv$chronological_age[sdv$corpus_label == "Soundscape"]
put("SoundscapeAgeMin", sprintf("%.0f", min(sc_age)))
put("SoundscapeAgeMax", sprintf("%.0f", max(sc_age)))

# Recordings and segments
put("PctFullSixteen", pc(mean(sdv$rec_hrs >= 16)))
put("MeanRecHours", f1n(mean(sdv$rec_hrs)))
put("SDRecHours", f1n(sd(sdv$rec_hrs))); put("MinRecHours", f1n(min(sdv$rec_hrs))); put("MaxRecHours", sprintf("%.0f", max(sdv$rec_hrs)))
put("MedAwakeHours", f1n(median(sdv$awake_h)))
put("MeanAwakeHours", f1n(mean(sdv$awake_h))); put("SDAwakeHours", f1n(sd(sdv$awake_h)))
put("MinAwakeHours", f1n(min(sdv$awake_h))); put("MaxAwakeHours", f1n(max(sdv$awake_h)))
put("NCHN", fi(sum(sdv$sm_segs)))
put("NUsable", fi(sum(sdv$usable)))
put("PctUsable", pc1(sum(sdv$usable) / sum(sdv$sm_segs)))
put("PctCHNDropped", pc1(1 - sum(sdv$usable) / sum(sdv$sm_segs)))
use_age <- sdv %>% group_by(age_group) %>% summarise(p = sum(usable) / sum(sm_segs))
put("PctUsableYoungest", pc(use_age$p[use_age$age_group == "3-6mo"]))
put("PctUsableOldest", pc(use_age$p[use_age$age_group == "48-72mo"]))
use_y <- use_age$p[use_age$age_group %in% AGE_KEYS[1:4]]; use_o <- use_age$p[use_age$age_group %in% AGE_KEYS[5:7]]
put("PctUsableYoungMin", pc(min(use_y))); put("PctUsableYoungMax", pc(max(use_y)))
put("PctUsableOldMin", pc(min(use_o))); put("PctUsableOldMax", pc(max(use_o)))
rate <- sdv %>% group_by(age_group) %>% summarise(r = median(usable) / median(awake_h))
put("RateYoung", sprintf("%.0f", round(rate$r[rate$age_group == "3-6mo"], -1)))
put("RateOld", sprintf("%.0f", floor(min(rate$r[rate$age_group %in% AGE_KEYS[5:7]]) / 10) * 10))
cp_age <- sdv %>% select(analysis_id, age_group) %>% left_join(cpd %>% select(analysis_id, cp_all), by = "analysis_id") %>%
  group_by(age_group) %>% summarise(m = mean(cp_all))
cpi <- cp_age$m[cp_age$age_group %in% AGE_KEYS[1:3]]; cpo <- cp_age$m[cp_age$age_group %in% AGE_KEYS[5:7]]
put("CPInfMin", p2(min(cpi))); put("CPInfMax", p2(max(cpi)))
put("CPOldMin", p2(min(cpo))); put("CPOldMax", p2(max(cpo)))
neg <- cpd %>% filter(analysis_id %in% sdv$analysis_id, (cp_all - CORR_A) / CORR_B < 0)
put("NNegCorrected", nrow(neg))

# Sleep
segs_k <- seg_speech %>% filter(analysis_id %in% sdv$analysis_id)
rec_k  <- segs_k %>% distinct(analysis_id, child_id, recording_id)
n_win  <- nrow(semi_join(rec_k, sleep_windows, by = c("child_id", "recording_id")))
in_sleep <- segs_k %>% select(analysis_id, child_id, recording_id, corpus_label, seg_onset_s) %>%
  inner_join(sleep_windows %>% select(child_id, recording_id, Start_Timestamp, End_Timestamp),
             by = c("child_id", "recording_id"), relationship = "many-to-many") %>%
  filter(seg_onset_s >= Start_Timestamp, seg_onset_s < End_Timestamp) %>%
  distinct(analysis_id, seg_onset_s, .keep_all = TRUE)
sl_corp <- in_sleep %>% count(corpus_label) %>% left_join(segs_k %>% count(corpus_label, name = "tot"), by = "corpus_label")
put("NSegsInSleep", fi(nrow(in_sleep)))
put("PctSegsInSleep", sprintf("%.2f", 100 * nrow(in_sleep) / nrow(segs_k)))
put("PctSegsInSleepMaxCorpus", sprintf("%.1f", ceiling(1000 * max(sl_corp$n / sl_corp$tot)) / 10))
put("NSleepAligned", n_win); put("NSleepUnaligned", nrow(rec_k) - n_win)
sleep_file_recs <- map_dfr(sleep_files, function(f) {
  df <- read_csv(f, show_col_types = FALSE, col_types = cols(.default = col_character()))
  if ("recording_filename" %in% names(df)) {
    df %>% distinct(corpus, recording_filename) %>%
      inner_join(rec_lookup, by = c("corpus", "recording_filename")) %>% distinct(child_id, recording_id)
  } else {
    fname <- str_remove(basename(f), "_cds_time\\.csv$")
    tibble(child_id = paste("Soundscape", str_remove(fname, "TP\\d+$"), sep = "_"),
           recording_id = str_extract(fname, "TP\\d+$"))
  }
}) %>% distinct()
rec_nowin <- anti_join(rec_k, sleep_windows, by = c("child_id", "recording_id"))
n_zero <- nrow(semi_join(rec_nowin, sleep_file_recs, by = c("child_id", "recording_id")))
put("NSleepZeroPred", n_zero); put("NSleepNoFile", nrow(rec_nowin) - n_zero)
put("NSleepNoFileWord", word(nrow(rec_nowin) - n_zero))

# Untranscribed speech segments (counted as noncanonical)
untr <- segs_k %>% mutate(u = !nzchar(trimws(coalesce(as.character(manner_classes), "")))) %>%
  left_join(sdv %>% select(analysis_id, age_group), by = "analysis_id")
put("PctUntranscribed", pc1(mean(untr$u)))
put("PctUntranscribedOld", pc(mean(untr$u[untr$age_group %in% AGE_KEYS[5:7]])))

# Main requirements (Table 4)
DN <- c(random = "Rand", split5 = "FiveSeg", consecutive = "OneSeg", timed5 = "FiveTimer", timed = "OneTimer")
SN <- c(accuracy = "Acc", repeatability = "Rep", correlation = "Corr")
for (i in seq_len(nrow(heads))) {
  r <- heads[i, ]; nm <- paste0(SN[[r$standard]], DN[[r$design]])
  put(nm, if (r$unit == "segments") fi(r$value) else ft(r$value))
  if (r$unit == "minutes" && r$value >= 59.5) put(paste0(nm, "Num"), fh(r$value))
  if (!is.na(r$t_med)) {
    put(paste0(nm, "Typ"), ft(r$t_med)); put(paste0(nm, "Pninety"), ft(r$t_p90))
    if (r$t_med >= 59.5) put(paste0(nm, "TypNum"), fh(r$t_med))
  }
}
put("AccFiveTimerSession", sprintf("%.0f", round(hd("accuracy", "timed5")$value / 5 / 5) * 5))
put("RepFiveOfOneTimer", sprintf("%.0f", round(100 * hd("repeatability", "timed5")$value / hd("repeatability", "timed")$value / 10) * 10))
rat <- function(std, des) sprintf("%.1f", hd(std, des)$value / hd(std, "random")$value)
put("RatioOneRandAcc", rat("accuracy", "consecutive")); put("RatioOneRandRep", rat("repeatability", "consecutive"))
put("RatioFiveRandAcc", rat("accuracy", "split5")); put("RatioFiveRandRep", rat("repeatability", "split5"))
put("CorrGroupSeg", max(rnk$n_children[rnk$design %in% SEG_DES]))
put("CorrGroupTimer", max(rnk$n_children[rnk$design %in% TIM_DES]))
put("AccAtCorrMin", pc(min(cmp$acc_at_r))); put("AccAtCorrMax", pc(max(cmp$acc_at_r)))
put("RepAtCorrMin", pc(min(cmp$rep_at_r))); put("RepAtCorrMax", pc(max(cmp$rep_at_r)))
put("AccAtCorrOneSeg", pc(cmp$acc_at_r[cmp$design == "consecutive"]))
put("RepAtCorrOneSeg", pc(cmp$rep_at_r[cmp$design == "consecutive"]))
cmp_r <- cmp %>% filter(!r_first)   # ratios are not defined where r was already .90 at the shortest length
put("TimesAccMin", sprintf("%.0f", min(cmp_r$times_acc))); put("TimesAccMax", sprintf("%.0f", max(cmp_r$times_acc)))
put("TimesRepMin", sprintf("%.0f", min(cmp_r$times_rep))); put("TimesRepMax", sprintf("%.0f", max(cmp_r$times_rep)))

# Tolerances (Table S3)
tolv <- function(std, des, e) sub(" h$", " hr", tol_x[[2 + match(e, c(.03, .05, .10))]][tol_x$standard == std & tol_x$design == des])
put("TolThreeAccRand", tolv("accuracy", "random", .03))
put("TolFiveAccFiveSeg", tolv("accuracy", "split5", .05))
put("TolFiveAccFiveTimer", tolv("accuracy", "timed5", .05))
put("TolFiveRepFiveTimer", tolv("repeatability", "timed5", .05))
put("TolFiveRepOneTimer", tolv("repeatability", "timed", .05))

# Eligibility rules (Table S2)
s2v <- function(p, des, col) sub(" h$", " hr", s2[[col]][s2$purpose == p & s2$design == des])
put("RepFiveSegTwoN", s2v("consistency", "split5", "two_n_adjusted"))
put("RepOneSegTwoN", s2v("consistency", "consecutive", "two_n_adjusted"))
put("RepOneSegTwoNPeak", sub("^NR \\((\\d+)\\\\?%\\)$", "\\1", s2v("consistency", "consecutive", "two_n_adjusted")))
put("RepOneTimerTwoNPeak", sub("^NR \\((\\d+)\\\\?%\\)$", "\\1", s2v("consistency", "timed", "two_n_adjusted")))
inf_max <- suma %>% filter(age_group == "3-6mo", version == "adjusted", n_children >= MIN_N,
                           design %in% c("consecutive", "timed")) %>%
  group_by(design, rule) %>% summarise(g = max(g), .groups = "drop")
im <- function(des, rl) inf_max$g[inf_max$design == des & inf_max$rule == rl]
put("InfMaxSegEnough", im("consecutive", "enough")); put("InfMaxSegTwoN", im("consecutive", "two_n"))
put("InfMaxMinEnough", sprintf("%.0f", im("timed", "enough") / 60)); put("InfMaxMinTwoN", sprintf("%.0f", im("timed", "two_n") / 60))

# Grid eligibility at the longest lengths (S1)
put("EligSegLongMin", min(grid_tab$n_last[grid_tab$design %in% SEG_DES]))
put("EligSegLongMax", max(grid_tab$n_last[grid_tab$design %in% SEG_DES]))
put("EligMinLongMin", min(grid_tab$n_last[grid_tab$design %in% TIM_DES]))
put("EligMinLongMax", max(grid_tab$n_last[grid_tab$design %in% TIM_DES]))
put("GridMinMaxHours", sprintf("%.0f", max(min_grid) / 60))

# By age (Table 6)
acv <- function(std, des, a) ac$val[ac$standard == std & ac$design == des & ac$age_group == a]
acp <- function(std, des, a) ac$at_max[ac$standard == std & ac$design == des & ac$age_group == a]
rng_t <- function(std, des, ages) { v <- sapply(ages, function(a) acv(std, des, a)); c(ft(min(v)), ft(max(v))) }
AG_YOUNG <- AGE_KEYS[1:4]; AG_OLD <- AGE_KEYS[5:7]
for (k in seq_along(AGE_KEYS)) {
  a <- AGE_KEYS[k]; tag <- c("ThreeSix", "SixNine", "NineTwelve", "TwelveTwentyFour",
                             "TwentyFourThirtySix", "ThirtySixFortyEight", "FortyEightSeventyTwo")[k]
  put(paste0("AgeAccFiveTimer", tag), ft(acv("accuracy", "timed5", a)))
}
v <- rng_t("accuracy", "timed5", AG_YOUNG); put("AgeAccFiveTimerYoungMin", v[1]); put("AgeAccFiveTimerYoungMax", v[2])
v <- rng_t("accuracy", "timed5", AGE_KEYS[1:3]); put("AgeAccFiveTimerInfMin", v[1]); put("AgeAccFiveTimerInfMax", v[2])
v <- rng_t("accuracy", "timed5", AGE_KEYS[5:6]); put("AgeAccFiveTimerMidMin", v[1]); put("AgeAccFiveTimerMidMax", v[2])
v <- rng_t("accuracy", "timed5", AG_OLD); put("AgeAccFiveTimerOldMin", v[1]); put("AgeAccFiveTimerOldMax", v[2])
v <- rng_t("accuracy", "timed", AG_OLD); put("AgeAccOneTimerOldMin", v[1]); put("AgeAccOneTimerOldMax", v[2])
v <- rng_t("accuracy", "timed", AG_YOUNG); put("AgeAccOneTimerYoungMin", v[1]); put("AgeAccOneTimerYoungMax", v[2])
v <- rng_t("repeatability", "timed5", AG_OLD); put("AgeRepFiveTimerOldMin", v[1]); put("AgeRepFiveTimerOldMax", v[2])
v <- rng_t("repeatability", "timed5", AG_YOUNG); put("AgeRepFiveTimerYoungMin", v[1]); put("AgeRepFiveTimerYoungMax", v[2])
ages_v <- function(std, des, ages) sapply(ages, function(a) acv(std, des, a))
put("AgeAccFiveTimerOldRange", rng(ages_v("accuracy", "timed5", AG_OLD)))
put("AgeAccFiveTimerYoungAllRange", rng(ages_v("accuracy", "timed5", AG_YOUNG)))
put("AgeAccFiveTimerYoungRange", rng(ages_v("accuracy", "timed5", AG_YOUNG)))
put("AgeAccFiveTimerInfRange", rng(ages_v("accuracy", "timed5", AGE_KEYS[1:3])))
put("AgeAccFiveTimerMidRange", rng(ages_v("accuracy", "timed5", AGE_KEYS[5:6])))
put("AgeAccOneTimerOldRange", rng(ages_v("accuracy", "timed", AG_OLD)))
put("AgeAccOneTimerYoungRange", rng(ages_v("accuracy", "timed", AG_YOUNG)))
put("AgeRepFiveTimerOldRange", rng(ages_v("repeatability", "timed5", AG_OLD), " to "))
put("AgeRepFiveTimerYoungRange", rng(ages_v("repeatability", "timed5", AG_YOUNG), " to "))
put("AgeAccRandTwelveTwentyFour", fi(acv("accuracy", "random", "12-24mo")))
put("AgeAccOneSegTwelveTwentyFourPeak", fl(acp("accuracy", "consecutive", "12-24mo")))
put("AgeAccOneSegThreeSix", fi(acv("accuracy", "consecutive", "3-6mo")))
put("AgeRepOneSegThreeSix", fi(acv("repeatability", "consecutive", "3-6mo")))
rr <- sapply(AGE_KEYS[1:4], function(a) acv("repeatability", "random", a))
ro <- sapply(AG_OLD, function(a) acv("repeatability", "random", a))
put("AgeRepRandInfMin", fi(min(rr))); put("AgeRepRandInfMax", fi(max(rr)))
put("AgeRepRandOldMin", fi(min(ro))); put("AgeRepRandOldMax", fi(max(ro)))
ratio <- sapply(AGE_KEYS, function(a) acv("accuracy", "consecutive", a) / acv("accuracy", "random", a))
put("AgeOneOverRandMin", sprintf("%.1f", min(ratio, na.rm = TRUE)))
put("AgeOneOverRandMax", sprintf("%.1f", max(ratio, na.rm = TRUE)))
put("AgeOneOverRandInfMin", sprintf("%.1f", min(ratio[AGE_KEYS[1:3]], na.rm = TRUE)))
put("AgeOneOverRandInfMax", sprintf("%.1f", max(ratio[AGE_KEYS[1:3]], na.rm = TRUE)))
put("AgeOneOverRandLateMin", sprintf("%.1f", min(ratio[AGE_KEYS[4:7]], na.rm = TRUE)))
put("AgeOneOverRandLateMax", sprintf("%.1f", max(ratio[AGE_KEYS[4:7]], na.rm = TRUE)))
q36 <- f5_q %>% filter(standard == "Accuracy", age_group == "3-6mo")
put("PctThreeSixShort", pc(1 - q36$n / AGE_N2[["3-6mo"]]))
put("FigAgeExN", q36$n); put("FigAgeExTotal", AGE_N2[["3-6mo"]])

# Counting time by age (Table S5)
qq <- function(std, ages, col) f5_q[[col]][f5_q$standard == std & f5_q$age_group %in% ages]
put("CtAccOldMin", ft(60 * min(qq("Accuracy", AG_OLD, "q50")))); put("CtAccOldMax", ft(60 * max(qq("Accuracy", AG_OLD, "q50"))))
put("CtRepOldMin", f1n(min(qq("Repeatability", AG_OLD, "q50")))); put("CtRepOldMax", ft(60 * max(qq("Repeatability", AG_OLD, "q50"))))
put("CtAccInfMin", f1n(min(qq("Accuracy", AGE_KEYS[1:3], "q50")))); put("CtAccInfMax", ft(60 * max(qq("Accuracy", AGE_KEYS[1:3], "q50"))))
put("CtAccOldRange", rng(60 * qq("Accuracy", AG_OLD, "q50"), " to "))
put("CtRepOldRange", rng(60 * qq("Repeatability", AG_OLD, "q50"), " to "))
put("CtAccInfRange", rng(60 * qq("Accuracy", AGE_KEYS[1:3], "q50"), " to "))
put("CtRepInf", sprintf("%.0f", mean(qq("Repeatability", AGE_KEYS[1:3], "q50"))))
top <- function(std) f5_q %>% filter(standard == std) %>% slice_max(q90, n = 1)
put("CtAccPninetyMax", ft(60 * top("Accuracy")$q90)); put("CtAccPninetyAge", age_txt(top("Accuracy")$age_group))
put("CtRepPninetyMax", ft(60 * top("Repeatability")$q90)); put("CtRepPninetyAge", age_txt(top("Repeatability")$age_group))

# Prediction (Table 5)
fr <- function(arm, out) fcr[fcr$arm == arm & fcr$outcome == out, ]
put("PredGFTAConc", pc1(fr("concurrent", "gfta_standard")$fullday_incr_r2))
put("PredPPVTConc", pc1(fr("concurrent", "ppvt_standard")$fullday_incr_r2))
put("PredEVTConc", pc1(fr("concurrent", "evt_standard")$fullday_incr_r2))
later <- fcr %>% filter(arm != "concurrent", has_signal)
put("PredLaterMin", pc1(min(later$fullday_incr_r2))); put("PredLaterMax", pc1(max(later$fullday_incr_r2)))
put("PredNoSignalR", p2(fcr$r_fullday[!fcr$has_signal]))
sig <- fcr %>% filter(has_signal) %>% mutate(ratio = fullday_incr_r2 / noise_floor)
put("PredRatioMin", sprintf("%.0f", min(sig$ratio))); put("PredRatioMax", sprintf("%.0f", max(sig$ratio)))
put("PredRatioSmallest", sprintf("%.1f", min(sig$ratio)))
put("PredIncrMin", sprintf("%.0f", 100 * min(sig$fullday_incr_r2))); put("PredIncrMax", sprintf("%.0f", 100 * max(sig$fullday_incr_r2)))
put("PredNMin", sprintf("%.0f", round(min(sig$n), -1))); put("PredNMax", sprintf("%.0f", round(max(sig$n), -1)))
small3 <- sort(sig$fullday_incr_r2)[1:3]
put("PredSmallIncrMin", pc1(min(small3))); put("PredSmallIncrMax", pc1(max(small3)))
put("TPOneAge", f1n(fcr$mean_age_at_cp[fcr$arm == "concurrent" & fcr$outcome == "ppvt_standard"]))
put("TPTwoAge", f1n(fcr$mean_age_at_cp[fcr$arm == "tp2_tp3" & fcr$outcome == "evt_standard"]))
put("TPOneAgeRound", sprintf("%.0f", fcr$mean_age_at_cp[fcr$arm == "concurrent" & fcr$outcome == "ppvt_standard"]))
ltt <- sdv %>% filter(corpus_label == "Soundscape")   # cohort in the prediction models (first visit)
put("PredSegsMean", formatC(round(mean(ltt$usable)), format = "d", big.mark = ","))
put("PredAwakeMean", sprintf("%.1f", mean(ltt$awake_h)))
put("KeptAcc", sprintf("%.0f", round(median(kept_sum$at_acc) * 10) * 10))
put("KeptRep", sprintf("%.0f", round(median(kept_sum$at_rep) * 10) * 10))
put("PanelBAccMin", pc1(min(kept_sum$r2_acc))); put("PanelBAccMax", pc1(max(kept_sum$r2_acc)))
put("PanelBAccShareMin", pc(min(kept_sum$at_acc))); put("PanelBAccShareMax", pc(max(kept_sum$at_acc)))
put("PanelBRepMin", pc1(min(kept_sum$r2_rep))); put("PanelBRepMax", pc1(max(kept_sum$r2_rep)))
put("PanelBRepShareMin", pc(min(kept_sum$at_rep))); put("PanelBRepShareMax", pc(max(kept_sum$at_rep)))
flagged <- fcr %>% filter(has_signal, p_incr >= .05) %>% arrange(p_incr)
put("PredFlagP", if (nrow(flagged) > 0) p3(flagged$p_incr[1]) else "--")
put("PredFlagRatio", if (nrow(flagged) > 0) sprintf("%.1f", flagged$fullday_incr_r2[1] / flagged$noise_floor[1]) else "--")
put("PredFlagPTwo", if (nrow(flagged) > 1) p3(flagged$p_incr[2]) else "--")
put("PredFlagRatioTwo", if (nrow(flagged) > 1) sprintf("%.1f", flagged$fullday_incr_r2[2] / flagged$noise_floor[2]) else "--")
hour <- pdat %>% filter(g == 60, design %in% c("timed5", "timed")) %>% group_by(design) %>%
  summarise(m = median(frac_of_fullday), .groups = "drop")
put("KeptHourFive", pc(hour$m[hour$design == "timed5"])); put("KeptHourOne", pc(hour$m[hour$design == "timed"]))

# Number of sessions (S1)
skr <- function(k, col) skc[[col]][skc$K == k]
for (k in c(3, 5, 10)) {
  tag <- c(`3` = "Three", `5` = "Five", `10` = "Ten")[[as.character(k)]]
  put(paste0("SessAcc", tag), fi(skr(k, "acc_segments"))); put(paste0("SessRep", tag), fi(skr(k, "rep_segments")))
  put(paste0("SessPer", tag), fi(skr(k, "session_segments_acc")))
}
put("SessMinThree", sprintf("%.0f", round(skr(3, "acc_typical_min") / 3 / 5) * 5))
put("SessMinFive", sprintf("%.0f", skr(5, "acc_typical_min") / 5))
put("SessMinTen", sprintf("%.0f", ceiling(skr(10, "acc_typical_min") / 10)))

# Segment durations (S9)
dua <- du %>% filter(age_group != "All")
put("DurMedYoungest", sprintf("%.2f", dua$med_of_child_medians[dua$age_group == "3-6mo"]))
put("DurMedOtherMin", sprintf("%.2f", min(dua$med_of_child_medians[dua$age_group != "3-6mo"])))
put("DurMedOtherMax", sprintf("%.2f", max(dua$med_of_child_medians[dua$age_group != "3-6mo"])))
put("DurMedMin", f1n(min(dua$med_of_child_medians))); put("DurMedMax", f1n(max(dua$med_of_child_medians)))
put("DurLongMin", sprintf("%.0f", min(dua$pct_ge2))); put("DurLongMax", sprintf("%.0f", max(dua$pct_ge2)))
put("DurStdMaxDiff", p2(max(abs(ds$cp_std - ds$cp_raw))))
# Segments per awake hour: median across children within each age group
rt <- sdv %>% group_by(age_group) %>% summarise(r = median(usable / awake_h), .groups = "drop")
put("RateYoungest", sprintf("%.0f", rt$r[rt$age_group == "3-6mo"]))
put("NSecondLang", word(sum(grepl(";", sdv$language_input))))
old_r <- rt$r[rt$age_group %in% c("24-36mo", "36-48mo", "48-72mo")]
put("RateOldMin", sprintf("%.0f", min(old_r))); put("RateOldMax", sprintf("%.0f", max(old_r)))

# Age comparisons (bootstrap intervals) and sensitivity checks
ftx <- function(m) if (is.na(m) || !is.finite(m)) "NR" else if (m < 0) paste0("$-$", ft(-m)) else ft(m)
for (s in c("accuracy", "repeatability")) {
  r <- pool_cmp[pool_cmp$design == "timed5" & pool_cmp$standard == s, ]
  tag <- paste0("Pool", c(accuracy = "Acc", repeatability = "Rep")[[s]], "FiveTimer")
  put(paste0(tag, "Young"), ftx(r$young)); put(paste0(tag, "YoungLo"), ftx(r$young_lo)); put(paste0(tag, "YoungHi"), ftx(r$young_hi))
  put(paste0(tag, "Old"), ftx(r$old)); put(paste0(tag, "OldLo"), ftx(r$old_lo)); put(paste0(tag, "OldHi"), ftx(r$old_hi))
  put(paste0(tag, "DiffLo"), ftx(r$diff_lo)); put(paste0(tag, "DiffHi"), ftx(r$diff_hi))
}
put("NAgeBoot", fi(N_AGE_BOOT))
put("NUnderTwo", sum(AGE_N2[AGE_KEYS[1:4]])); put("NOverTwo", sum(AGE_N2[AGE_KEYS[5:7]]))
pr <- pool_cmp[pool_cmp$design == "random" & pool_cmp$standard == "accuracy", ]
put("PoolAccRandRatio", sprintf("%.1f", pr$young / pr$old))
max_abs <- function(a, b) { d <- abs(a - b); if (all(is.na(d))) NA_real_ else max(d, na.rm = TRUE) }
seg_rows <- sens$design %in% SEG_DES; tim_rows <- sens$design %in% TIM_DES
put("NNoSleepWin", length(ids_nosleep)); put("NShortRec", length(ids_short))
put("NShortRecWord", word(length(ids_short)))
put("SensSleepMaxSeg", sprintf("%.0f", max_abs(sens$all[seg_rows], sens$no_sleep_out[seg_rows])))
put("SensSleepMaxMin", sprintf("%.0f", max_abs(sens$all[tim_rows], sens$no_sleep_out[tim_rows])))
put("SensShortMaxSeg", sprintf("%.0f", max_abs(sens$all[seg_rows], sens$short_out[seg_rows])))
put("SensShortMaxMin", sprintf("%.0f", max_abs(sens$all[tim_rows], sens$short_out[tim_rows])))
put("SensSleepAgeMaxMin", sprintf("%.0f", max_abs(sens_age$all, sens_age$no_sleep_out)))
# Age at each visit: range for the children in the prediction models
tp1 <- fcr[fcr$arm == "concurrent" & fcr$outcome == "ppvt_standard", ]
tp2 <- fcr[fcr$arm == "tp2_tp3" & fcr$outcome == "evt_standard", ]
put("TPOneAgeMin", sprintf("%.0f", tp1$min_age_at_cp)); put("TPOneAgeMax", sprintf("%.0f", tp1$max_age_at_cp))
put("TPTwoAgeMin", sprintf("%.0f", tp2$min_age_at_cp)); put("TPTwoAgeMax", sprintf("%.0f", tp2$max_age_at_cp))

# All-recordings check (S8)
ar_dir <- file.path(PROJECT_ROOT, "05_Output", "final_checks", "Tables")
ar_s <- read_csv(file.path(ar_dir, "all_recordings_summary.csv"), show_col_types = FALSE)
ar_c <- read_csv(file.path(ar_dir, "all_recordings_curves.csv"), show_col_types = FALSE)
arv <- function(m) ar_s$value[ar_s$metric == m]
ar_n <- max(arv("n_star_earliest"), arv("n_star_childwt"), arv("n_star_mixed"))
ar_at <- function(s) ar_c$pass_rate[ar_c$N == ar_n & grepl(s, ar_c$series)]
put("AllRecNRec", fi(arv("n_recordings"))); put("AllRecNChildren", fi(arv("n_children")))
put("AllRecFirstN", fi(ar_n))
put("AllRecPctEarliest", pc(ar_at("^Primary"))); put("AllRecPctChild", pc(ar_at("child-weighted")))
put("AllRecPctMixed", pc(ar_at("mixed model"))); put("AllRecSD", sprintf("%.2f", arv("re_sd_child")))

# Values from earlier analyses, not produced by this code
FIXED <- c(
  # Recording-quality audit: decisions made by listening (reasons coded by hand)
  NAuditedWordCap = "Seventeen", NAuditedWord = "seventeen", NAuditRetainedWord = "four",
  AuditNoSignal = "5", AuditShort = "3", AuditNotWorn = "2", AuditMislabeled = "3",
  AuditMislabeledWord = "three",
  # Sleep classifier check against existing LearningtoTalk sleep scores
  SleepValRecs = "10", SleepValIntervals = "1,920", SleepValHours = "160", SleepValPctSleep = "32",
  SleepValAgree = "99.0", SleepValKappa = ".98", SleepValMin = "95.3", SleepValMax = "100",
  SleepValBoth = "612", SleepValSleepIntervals = "620",
  # Third visit mean age (outcome visit; not in the prediction tables)
  TPThreeAge = "56.9", TPThreeAgeMin = "51", TPThreeAgeMax = "66")
for (nm in names(FIXED)) put(nm, FIXED[[nm]])

# Standardized coefficient of full-day CP for concurrent GFTA-2, with the covariates
bA <- FC_ARMS[["concurrent"]]
bpr <- scores_with_cp %>% filter(tp == bA$cp_tp) %>%
  mutate(age_scaled = scale(chronological_age)[, 1], female = as.numeric(female)) %>%
  left_join(fc_recon_cp, by = c("child_id", "recording_id"))
bcov <- c("age_scaled", "female",
          if (isTRUE(USE_MATERNAL_ED) && "maternal_education" %in% names(bpr)) "maternal_education")
bdat <- bpr %>% filter(if_all(all_of(c("gfta_standard", bcov, "cp_recon")), ~ !is.na(.)))
bfit <- lm(scale(bdat$gfta_standard)[, 1] ~ as.matrix(bdat[, bcov]) + scale(bdat$cp_recon)[, 1])
put("BetaGFTA", sub("^0", "", sprintf("%.2f", tail(coef(bfit), 1))))

lines <- c("% Generated by cp_requirements_supplement.R. Do not edit by hand.",
           sprintf("\\newcommand{\\%s}{%s}", names(NUM), unlist(NUM)))
writeLines(lines, file.path(OUT_DIR, "numbers.tex"), useBytes = TRUE)
cat("Wrote", length(NUM), "macros to", file.path(OUT_DIR, "numbers.tex"), "\n")

# ---- Compare with the submitted numbers and tables ---------------------------
read_macros <- function(f) {
  x <- grep("^\\\\newcommand", readLines(f, warn = FALSE), value = TRUE)
  setNames(sub("^\\\\newcommand\\{\\\\[^}]+\\}\\{(.*)\\}$", "\\1", x),
           sub("^\\\\newcommand\\{\\\\([^}]+)\\}.*", "\\1", x))
}
exp_num <- file.path(EXPECTED_DIR, "numbers.tex")
if (file.exists(exp_num)) {
  old <- read_macros(exp_num)
  new <- read_macros(file.path(OUT_DIR, "numbers.tex"))
  both <- intersect(names(old), names(new))
  diffs <- tibble(macro = both, expected = old[both], new = new[both]) %>%
    filter(expected != new)
  cat("\nCompared", length(both), "numbers with", exp_num, "\n")
  if (length(setdiff(names(old), names(new))))
    cat("Missing from this run:", paste(setdiff(names(old), names(new)), collapse = ", "), "\n")
  if (nrow(diffs)) {
    cat(nrow(diffs), "differ:\n"); print(as.data.frame(diffs), row.names = FALSE)
  } else cat("All numbers match.\n")
  exp_tabs <- list.files(file.path(EXPECTED_DIR, "Tables"), pattern = "\\.tex$")
  same <- vapply(exp_tabs, function(f) {
    nf <- file.path(TAB_DIR, f)
    file.exists(nf) && identical(readLines(nf, warn = FALSE),
                                 readLines(file.path(EXPECTED_DIR, "Tables", f), warn = FALSE))
  }, logical(1))
  cat("Tables identical to the submitted versions:", sum(same), "of", length(same), "\n")
  if (any(!same)) cat("Differ:", paste(exp_tabs[!same], collapse = ", "), "\n")
} else cat("\n", exp_num, "not found; comparison skipped\n")

# R and package versions used for this run
writeLines(capture.output(sessionInfo()), file.path(PROJECT_ROOT, "05_Output", "session_info.txt"))
cat("Saved session_info.txt in", file.path(PROJECT_ROOT, "05_Output"), "\n")
