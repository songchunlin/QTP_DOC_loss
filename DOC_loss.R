# ==============================================================================
# Analytical and statistical workflow (no plotting/formatting code) for:
#   Song et al. "Seasonal Dynamics of Photochemical and Biological Dissolved
#   Organic Carbon Degradation in Alpine Permafrost Streams"
#   (Environmental Science & Technology)
#
# Required R packages: tidyverse
# Inputs:
#   Data/DOC_change.csv
#   Data/FT/2024_{Spring,Summer}_{Bio,Photo,BioPhoto}_{T0,T28}.csv
# ==============================================================================

suppressPackageStartupMessages(library(tidyverse))

site_csv <- "Data/DOC_change.csv"
ft_dir   <- "Data/FT"

# ==============================================================================
# 1. SITE-LEVEL DATA & DYNAMIC PARAFAC RELATIVE SHARES (n = 6 SITES)
# ==============================================================================
site_df <- readr::read_csv(site_csv, show_col_types = FALSE) %>%
  mutate(
    Incubation_days = as.numeric(Incubation_days),
    Fmax_C1 = as.numeric(Fmax_C1),
    Fmax_C2 = as.numeric(Fmax_C2),
    Fmax_C3 = as.numeric(Fmax_C3),
    # Recompute PARAFAC shares (%) from Fmax; Autumn reports C1 & C2 only (C3 = NA)
    RA_C1 = if_else(Season == "Autumn",
                    100 * Fmax_C1 / (Fmax_C1 + Fmax_C2),
                    100 * Fmax_C1 / (Fmax_C1 + Fmax_C2 + Fmax_C3)),
    RA_C2 = if_else(Season == "Autumn",
                    100 * Fmax_C2 / (Fmax_C1 + Fmax_C2),
                    100 * Fmax_C2 / (Fmax_C1 + Fmax_C2 + Fmax_C3)),
    RA_C3 = if_else(Season == "Autumn",
                    NA_real_,
                    100 * Fmax_C3 / (Fmax_C1 + Fmax_C2 + Fmax_C3))
  )

metrics <- c("DOC", "SUVA254", "SR", "FI", "HIX", "BIX",
             "Fmax_C1", "Fmax_C2", "Fmax_C3", "RA_C1", "RA_C2", "RA_C3")

# ==============================================================================
# 2. PAIRED SITE-LEVEL STATISTICAL TESTS (Table S5 & Table S7)
# ==============================================================================
# 2a. Endpoint vs. initial (T0 -> T_end) paired t-test & exact Wilcoxon test
site_changes <- purrr::map_dfr(metrics, function(m) {
  site_df %>%
    filter(!is.na(.data[[m]])) %>%
    group_by(Experiment, Season, Site) %>%
    summarise(
      Day_end = max(Incubation_days),
      v0      = .data[[m]][which.min(Incubation_days)],
      vN      = .data[[m]][which.max(Incubation_days)],
      pct     = 100 * (vN - v0) / v0,
      .groups = "drop"
    ) %>%
    mutate(Metric = m)
})

stats_t0_tend <- site_changes %>%
  group_by(Metric, Experiment, Season, Day_end) %>%
  summarise(
    n          = n(),
    pct_mean   = mean(pct),
    pct_sd     = sd(pct),
    p_paired_t = t.test(vN, v0, paired = TRUE)$p.value,
    p_wilcox   = wilcox.test(vN, v0, paired = TRUE, exact = TRUE)$p.value,
    .groups    = "drop"
  )

# 2b. Seasonal contrast: Spring vs. Summer Day-28 %Change (paired across sites)
stats_spr_vs_sum <- site_changes %>%
  filter(Experiment %in% c("Bio", "Photo", "Bio-Photo"),
         Season %in% c("Spring", "Summer"), Day_end == 28) %>%
  select(Metric, Experiment, Site, Season, pct) %>%
  pivot_wider(names_from = Season, values_from = pct) %>%
  group_by(Metric, Experiment) %>%
  summarise(
    p_paired_t = t.test(Summer, Spring, paired = TRUE)$p.value,
    p_wilcox   = wilcox.test(Summer, Spring, paired = TRUE, exact = TRUE)$p.value,
    .groups    = "drop"
  )

# 2c. Within-season between-treatment Holm-adjusted paired t-tests (Day 28)
exp_pairs <- list(c("Bio", "Photo"), c("Bio", "Bio-Photo"), c("Photo", "Bio-Photo"))

stats_between_trt <- purrr::map_dfr(c("Spring", "Summer"), function(seas) {
  purrr::map_dfr(metrics, function(m) {
    sub <- site_changes %>%
      filter(Season == seas, Metric == m,
             Experiment %in% c("Bio", "Photo", "Bio-Photo"), Day_end == 28)
    if (nrow(sub) == 0) return(tibble())
    w <- sub %>% select(Site, Experiment, pct) %>%
      pivot_wider(names_from = Experiment, values_from = pct)
    raw_p <- purrr::map_dbl(exp_pairs, ~ t.test(w[[.x[2]]], w[[.x[1]]], paired = TRUE)$p.value)
    tibble(
      Season     = seas,
      Metric     = m,
      Comparison = purrr::map_chr(exp_pairs, paste, collapse = " vs "),
      p_raw      = raw_p,
      p_holm     = p.adjust(raw_p, method = "holm")
    )
  })
})

# 2d. Summer Day-3 Lab (Bio-Photo) vs. In Situ (Bio-Photo_InSitu) paired test
stats_insitu_d3 <- purrr::map_dfr(metrics, function(m) {
  sub <- site_df %>%
    filter(Season == "Summer", Experiment %in% c("Bio-Photo", "Bio-Photo_InSitu"),
           Incubation_days %in% c(0, 3), !is.na(.data[[m]])) %>%
    group_by(Experiment, Site) %>%
    summarise(pct = 100 * (.data[[m]][Incubation_days == 3] - .data[[m]][Incubation_days == 0]) /
                .data[[m]][Incubation_days == 0], .groups = "drop") %>%
    pivot_wider(names_from = Experiment, values_from = pct)
  tibble(
    Metric     = m,
    InSitu_pct = mean(sub$`Bio-Photo_InSitu`),
    Lab_pct    = mean(sub$`Bio-Photo`),
    p_paired_t = t.test(sub$`Bio-Photo_InSitu`, sub$`Bio-Photo`, paired = TRUE)$p.value
  )
})

# ==============================================================================
# 3. FIRST-ORDER DOC DECAY KINETICS & FI-BIX CORRELATIONS (Table S6)
# ==============================================================================
doc_kinetics <- site_df %>%
  filter(!is.na(DOC)) %>%
  group_by(Experiment, Season, Site) %>%
  summarise(
    k_day       = -coef(lm(log(DOC) ~ Incubation_days))[2],
    half_life_d = log(2) / k_day,
    R2          = summary(lm(log(DOC) ~ Incubation_days))$r.squared,
    .groups     = "drop"
  ) %>%
  group_by(Experiment, Season) %>%
  summarise(k_mean = mean(k_day), k_sd = sd(k_day),
            t_half_mean = mean(half_life_d), R2_mean = mean(R2), .groups = "drop")

fi_bix_corr <- site_df %>%
  filter(!is.na(FI), !is.na(BIX)) %>%
  group_by(Experiment, Season) %>%
  summarise(
    n        = n(),
    r_pooled = cor(FI, BIX),
    p_pooled = cor.test(FI, BIX)$p.value,
    slope    = coef(lm(BIX ~ FI))[2],
    .groups  = "drop"
  )

# ==============================================================================
# 4. FT-ICR MS FORMULA PROCESSING & CLASSIFICATION (Tables S1 & S2)
#    Neutral-molecule H1 (= H + 1), clamped AImod >= 0 (Koch & Dittmar 2006/2016),
#    AImod > 0.67 for condensed aromatics (CA), deduplicated sumFormula.
# ==============================================================================
read_ft_H1 <- function(path, max_ppm = Inf) {
  readr::read_csv(path, show_col_types = FALSE) %>%
    mutate(
      Formula   = as.character(sumFormula),
      RI        = as.numeric(relativeintens),
      ObsInt    = as.numeric(ObservedIntens),
      mz        = as.numeric(ObservedM_z),
      abserrPpm = as.numeric(abserrPpm),
      C = as.numeric(C), H1 = as.numeric(H1), O = as.numeric(O),
      N = replace_na(as.numeric(N), 0), S = replace_na(as.numeric(S), 0)
    ) %>%
    filter(abserrPpm <= max_ppm) %>%
    mutate(
      O_C    = O / C,
      H_C    = H1 / C,
      ai_num = 1 + C - 0.5 * O - S - 0.5 * (N + H1),
      ai_den = C - 0.5 * O - N - S,
      AImod  = if_else(ai_num <= 0 | ai_den <= 0, 0, ai_num / ai_den),
      DBE    = 1 + C - 0.5 * H1 + 0.5 * N,
      DBE_C  = DBE / C,
      NOSC   = 4 - ((4 * C + H1 - 3 * N - 2 * O - 2 * S) / C),
      Class  = case_when(N > 0 & S > 0 ~ "CHONS", S > 0 ~ "CHOS", N > 0 ~ "CHON", TRUE ~ "CHO"),
      dom_group = case_when(
        AImod > 0.67                        ~ "CA",
        AImod > 0.50 & AImod <= 0.67        ~ "PPh",
        AImod <= 0.50 & H_C < 1.5           ~ "HUPs",
        H_C >= 1.5 & H_C <= 2.0 & O_C < 0.9 ~ "Aliphatics",
        TRUE                                ~ "Other"
      ),
      dom_group_refined = case_when(
        AImod > 0.67                              ~ "CA",
        AImod > 0.50 & AImod <= 0.67              ~ "PPh",
        AImod >= 0.33 & AImod <= 0.50 & H_C < 1.5 ~ "HUPs_phenolic",
        AImod < 0.33 & H_C < 1.5                  ~ "HUPs_lowAI",
        H_C >= 1.5 & H_C <= 2.0 & O_C < 0.9       ~ "Aliphatics",
        TRUE                                      ~ "Other"
      )
    ) %>%
    arrange(abserrPpm) %>%
    group_by(Formula) %>%
    summarise(
      RI = sum(RI, na.rm = TRUE), ObsInt = sum(ObsInt, na.rm = TRUE),
      across(c(mz, abserrPpm, O_C, H_C, AImod, DBE, DBE_C, NOSC, Class, dom_group, dom_group_refined), first),
      .groups = "drop"
    ) %>%
    mutate(RelInt = 100 * RI / sum(RI, na.rm = TRUE))
}

pairs_ft <- expand_grid(Season = c("Spring", "Summer"), Method = c("Bio", "Photo", "BioPhoto")) %>%
  mutate(
    path_T0  = file.path(ft_dir, sprintf("2024_%s_%s_T0.csv",  Season, Method)),
    path_T28 = file.path(ft_dir, sprintf("2024_%s_%s_T28.csv", Season, Method))
  )

# Intensity-weighted molecular indices per spectrum (All vs. CHO+CHON; Tables S1 & S3)
summarise_spectrum <- function(df, subset_lbl = "All") {
  if (subset_lbl == "CHO+CHON") df <- df %>% filter(Class %in% c("CHO", "CHON"))
  df <- df %>% mutate(w = RI / sum(RI, na.rm = TRUE))
  tibble(
    Subset     = subset_lbl,
    N          = nrow(df),
    med_ppm    = median(df$abserrPpm, na.rm = TRUE),
    H_C        = sum(df$w * df$H_C),
    O_C        = sum(df$w * df$O_C),
    AImod      = sum(df$w * df$AImod),
    DBE        = sum(df$w * df$DBE),
    NOSC       = sum(df$w * df$NOSC),
    Aliphatics = 100 * sum(df$w[df$dom_group == "Aliphatics"]),
    HUPs       = 100 * sum(df$w[df$dom_group == "HUPs"]),
    CHOS_RA    = 100 * sum(df$w[df$Class == "CHOS"])
  )
}

ft_summary <- bind_rows(
  pairs_ft %>% transmute(Season, Method, Time = "T0",  path = path_T0),
  pairs_ft %>% transmute(Season, Method, Time = "T28", path = path_T28)
) %>%
  pmap_dfr(function(Season, Method, Time, path) {
    d <- read_ft_H1(path)
    bind_rows(summarise_spectrum(d, "All"), summarise_spectrum(d, "CHO+CHON")) %>%
      mutate(Season = Season, Method = Method, Time = Time, .before = 1)
  })

# ==============================================================================
# 5. PAIRWISE T0->T28 SHIFTS & CROSS-SEASON CONSISTENCY (Table S4 & Fig. S3)
# ==============================================================================
vk_pairs <- pmap_dfr(pairs_ft, function(Season, Method, path_T0, path_T28) {
  full_join(
    read_ft_H1(path_T0)  %>% rename_with(~ paste0(.x, "_T0"),  -Formula),
    read_ft_H1(path_T28) %>% rename_with(~ paste0(.x, "_T28"), -Formula),
    by = "Formula"
  ) %>%
    mutate(
      Season            = Season, Method = Method,
      RelInt_T0         = replace_na(RelInt_T0, 0),
      RelInt_T28        = replace_na(RelInt_T28, 0),
      present0          = RelInt_T0 > 0,
      present28         = RelInt_T28 > 0,
      norm_pct_change   = if_else(present0, 100 * (RelInt_T28 - RelInt_T0) / RelInt_T0, NA_real_),
      recalcitrant      = present0 & present28 & abs(norm_pct_change) <= 5,
      status = case_when(
        present0 & (!present28 | norm_pct_change <= -50) ~ "Degraded",
        !present0 & present28                            ~ "Produced",
        present0                                         ~ "Retained",
        TRUE                                             ~ "Absent"
      ),
      dom_group_refined = coalesce(dom_group_refined_T0, dom_group_refined_T28),
      DBE               = coalesce(DBE_T0, DBE_T28),
      AImod             = coalesce(AImod_T0, AImod_T28)
    )
})

cross_season_stats <- vk_pairs %>%
  select(Method, Formula, Season, status, dom_group_refined, DBE, AImod) %>%
  pivot_wider(names_from = Season, values_from = status, values_fill = "Absent") %>%
  mutate(
    eligible = Spring %in% c("Degraded", "Retained") & Summer %in% c("Degraded", "Retained"),
    deg_both = Spring == "Degraded" & Summer == "Degraded",
    prd_both = Spring == "Produced" & Summer == "Produced"
  ) %>%
  group_by(Method, dom_group_refined) %>%
  summarise(
    Eligible_N   = sum(eligible),
    Degraded_N   = sum(deg_both),
    Produced_N   = sum(prd_both),
    Mean_DBE     = mean(DBE[deg_both], na.rm = TRUE),
    Mean_AImod   = mean(AImod[deg_both], na.rm = TRUE),
    .groups      = "drop"
  )

# ==============================================================================
# 6. MASS-ERROR SENSITIVITY ANALYSIS (|error| <= 1 ppm; Table S8)
# ==============================================================================
sensitivity_1ppm <- pmap_dfr(pairs_ft, function(Season, Method, path_T0, path_T28) {
  purrr::map_dfr(c(FALSE, TRUE), function(cho_chon) {
    eval_pair <- function(ppm) {
      d0  <- read_ft_H1(path_T0,  max_ppm = ppm)
      d28 <- read_ft_H1(path_T28, max_ppm = ppm)
      if (cho_chon) {
        d0  <- d0  %>% filter(Class %in% c("CHO", "CHON"))
        d28 <- d28 %>% filter(Class %in% c("CHO", "CHON"))
      }
      w0  <- d0$ObsInt  / sum(d0$ObsInt)
      w28 <- d28$ObsInt / sum(d28$ObsInt)
      a0  <- sum(w0[d0$dom_group == "Aliphatics"])
      a28 <- sum(w28[d28$dom_group == "Aliphatics"])
      c(aliph_pct = 100 * (a28 - a0) / a0,
        dNOSC     = sum(w28 * d28$NOSC) - sum(w0 * d0$NOSC))
    }
    o <- eval_pair(Inf); f <- eval_pair(1.0)
    tibble(
      Season = Season, Method = Method,
      Subset = if_else(cho_chon, "CHO+CHON", "All"),
      Aliph_pct_orig = round(o["aliph_pct"], 1), Aliph_pct_1ppm = round(f["aliph_pct"], 1),
      dNOSC_orig     = round(o["dNOSC"], 3),     dNOSC_1ppm     = round(f["dNOSC"], 3)
    )
  })
})
