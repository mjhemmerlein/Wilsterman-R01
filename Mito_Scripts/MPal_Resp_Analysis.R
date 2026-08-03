
library(ggplot2)
library(lme4)
library(car)
library(dplyr)
library(tidyr)
library(readxl)
library(ggrepel)
library(ggpattern)
library(emmeans)
library(purrr)
library(lmerTest)


#### Read in data
MPal = read_xlsx("Raw_Data/Mito_O2K.xlsx", sheet = 4)
MPal = MPal %>%
  select(!Notes)
MPal$Genotype = factor(MPal$Genotype,
                     levels = c("BW", "KN", "KM", "MK", "MB"))
MPal$Treatment = factor(MPal$Treatment,
                      levels = c("Norm", "Hyp"))
MPal$Gen_Treat = paste(MPal$Genotype, MPal$Treatment, sep = "_")
MPal$Gen_Treat = factor(MPal$Gen_Treat, 
                      levels = c(
                        "BW_Norm",
                        "BW_Hyp",
                        "KN_Norm",
                        "KN_Hyp",
                        "KM_Norm",
                        "KM_Hyp",
                        "MB_Norm",
                        "MB_Hyp",
                        "MK_Norm",
                        "MK_Hyp"
                      ))
MPal$trueDate = sub("_..*", "", MPal$Date)
MPal = MPal %>%
  relocate(trueDate, .after = Date) %>%
  relocate(Gen_Treat, .after = Treatment)

MPal = MPal %>%
  rename(BL = Baseline,
         BG = Background) %>%
  mutate(MPal_BLcorrected = MPal - BL,
         D_BLcorrected = D - BL,
         P_BLcorrected = P - BL,
         G_BLcorrected = G - BL, 
         S_BLcorrected = S - BL,
         c_BLcorrected = c - BL)

MPal = MPal %>%
  filter(Genotype %in% c("MB", "KN", "BW"))


#### Quality checks

# Cyt C response
cytC = MPal %>%
  filter(outcome == "JO2")

# If c is negative or less than S; replace with S
enforce_c_minimum <- function(c, S) {
  c[c < 0 | c < S] <- S[c < 0 | c < S]
  return(c)
}

cytC$c_min <- enforce_c_minimum(cytC$c, cytC$S)

cytC <- cytC  %>% 
  mutate(cytc = (c - S) / S,
         cPerCent = cytc*100)

mean(cytC$cytc)
median(cytC$cytc)

ggplot(cytC, aes(x = trueDate, y = cPerCent)) +
  geom_point(aes(color = Genotype)) +
  geom_hline(yintercept = 50, color = "black", linewidth = 1, alpha = 0.5) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1)) +
  labs(title = "Increase in respiration due to Cyt c addition",
       x = "Date",
       y = "Percent Incr")
#ggsave("Mito_Plots/MPal_CytC.png", width = 8, height = 6, dpi = 300)

badPlacenta = cytC[which(cytC$cPerCent >= 50),]
badPlacenta = badPlacenta$Date

# Filter out badPlacenta from CytC
cytC_filtered = cytC %>%
  filter(!Date %in% badPlacenta)

# Check if cytC magnitude differs by genotype
cytc_mod <- lmer(cPerCent ~ Genotype + (1|Animal_ID), data = cytC_filtered)
anova(cytc_mod, type = "III")

plot(resid(cytc_mod))
qqnorm(resid(cytc_mod));qqline(resid(cytc_mod))

cytc_mod <- lmer(log(cPerCent) ~ Genotype + (1|Animal_ID), data = cytC_filtered)
anova(cytc_mod, type = "III")

plot(resid(cytc_mod))
qqnorm(resid(cytc_mod));qqline(resid(cytc_mod))


# Filter out badPlacenta from larger dataset
MPal_filtered = MPal %>%
  filter(!Date %in% badPlacenta)

# Make long data frame
MPal_Resp_Long = MPal_filtered %>%
  filter(outcome == 'JO2') %>%
  pivot_longer(
    cols = BG:c_BLcorrected,
    names_to = "FluxType",
    values_to = "FluxVal"
  ) %>%
  mutate(
    FluxVal_mg = case_when(
      FluxType == "BG" ~ FluxVal, # leave BG out of mg correction
      TRUE ~ FluxVal / mg.ml
    )
  )

MPal_Resp_Long$FluxType = factor(MPal_Resp_Long$FluxType,
                               levels = c("BG", "BL", "MPal", "D", "P","G", "S", "c",
                                          "MPal_BLcorrected",
                                          "D_BLcorrected",
                                          "P_BLcorrected",
                                          "G_BLcorrected",
                                          "S_BLcorrected",
                                          "c_BLcorrected"))

#BG
ggplot(MPal_Resp_Long %>% filter(FluxType == "BG"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected JO2 at BG")

#BL
ggplot(MPal_Resp_Long %>% filter(FluxType == "BL"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected JO2 at BL") 
#ggsave("Mito_Plots/MPal_BL.png", width = 8, height = 6, dpi = 300)

#MPal
ggplot(MPal_Resp_Long %>% filter(FluxType == "MPal"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected, baseline subtracted JO2 at MPal")
#ggsave("Mito_Plots/MPal_MPal.png", width = 8, height = 6, dpi = 300)

#D
ggplot(MPal_Resp_Long %>% filter(FluxType == "D"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected, baseline subtracted JO2 at D")
#ggsave("Mito_Plots/MPal_D.png", width = 8, height = 6, dpi = 300)

#P
ggplot(MPal_Resp_Long %>% filter(FluxType == "P"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected, baseline subtracted JO2 at P")
#ggsave("Mito_Plots/MPal_P.png", width = 8, height = 6, dpi = 300)

#G
ggplot(MPal_Resp_Long %>% filter(FluxType == "G"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected, baseline subtracted JO2 at G")
#ggsave("Mito_Plots/MPal_G.png", width = 8, height = 6, dpi = 300)

#S
ggplot(MPal_Resp_Long %>% filter(FluxType == "S"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected, baseline subtracted JO2 at S")
#ggsave("Mito_Plots/MPal_S.png", width = 8, height = 6, dpi = 300)

#c
ggplot(MPal_Resp_Long %>% filter(FluxType == "c"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected, baseline subtracted JO2 at c")
#ggsave("Mito_Plots/MPal_C.png", width = 8, height = 6, dpi = 300)


#### JO2 across MPal Protocol

my_colors = c(
  "BW" = "#EEB700",
  "KN" = "#654321",
  "KM" = "#CB9B74",
  "MB" = "#2B547E",
  "MK" = "#79BAEC"
)

notCorrected <- c("BG", "BL", "MPal", "D", "P","G", "S", "c")
Corrected = c("MPal_BLcorrected",
              "D_BLcorrected",
              "P_BLcorrected",
              "G_BLcorrected",
              "S_BLcorrected")

# MPDGS Full Protocol Corrected
MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  ggplot(aes(x = Gen_Treat, y = FluxVal_mg)) +
  geom_boxplot(outlier.shape = NA) +
  geom_point(aes(color = Genotype, shape = Treatment), size = 1.5, alpha = 0.6) +
  scale_color_manual(values = my_colors) + 
  theme_bw() +
  facet_wrap(~FluxType) +
  theme(strip.background = element_blank()) +
  labs(title = paste("JO2 Across MPal Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Full_BLCorr.png", width = 8, height = 6, dpi = 300)


MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  ggplot(aes(x = FluxType, y = FluxVal_mg)) +
  geom_boxplot(aes(group = interaction(FluxType, Treatment), color = Genotype),
               position = position_dodge(width = 0.8),
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, 
                 shape = Treatment), 
             size = 2, alpha = 0.8, 
             position = position_jitterdodge(
               jitter.width = 0.15,
               dodge.width = 0.8)) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  facet_wrap(~ Genotype) +
  labs(title = paste("JO2 Across MPal Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Full_BLCorr.png", width = 8, height = 6, dpi = 300)

# Outliers -------

## IQR residuals test
outliers <- MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  group_by(Genotype, Treatment, FluxType) %>%
  mutate(
    Q1 = quantile(FluxVal_mg, 0.25, na.rm = TRUE),
    Q3 = quantile(FluxVal_mg, 0.75, na.rm = TRUE),
    IQR = Q3 - Q1,
    Lower = Q1 - 1.5 * IQR,
    Upper = Q3 + 1.5 * IQR,
    Outlier = FluxVal_mg < Lower | FluxVal_mg > Upper
  ) %>%
  ungroup()

outliers %>%
  filter(Outlier) %>%
  select(Sample, Genotype, Treatment, FluxType, FluxVal_mg) %>%
  distinct(Sample, .keep_all = TRUE)


MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  ggplot(aes(x = FluxType, y = FluxVal_mg)) +
  geom_boxplot(aes(group = interaction(FluxType, Treatment), color = Genotype),
               position = position_dodge(width = 0.8),
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, 
                 shape = Treatment), 
             size = 2, alpha = 0.8, 
             position = position_jitterdodge(
               jitter.width = 0.15,
               dodge.width = 0.8)) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  facet_wrap(~ Genotype) +
  labs(title = paste("JO2 Across MPal Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10)) + 
  geom_text_repel(
    data = outliers %>% filter(Outlier),
    aes(label = Sample),
    show.legend = FALSE
  )

## Model-based outliers 

# Based on 3 standard deviation of residuals
models_by_fluxtype <- MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  group_by(FluxType) %>%
  group_modify(~ {
    m <- lmer(FluxVal_mg ~ Genotype * Treatment + (1 | Animal_ID), data = .x)
    .x$resid_raw <- resid(m)
    .x$resid_std <- scale(resid(m))[, 1]
    .x
  }) %>%
  ungroup() %>%
  mutate(outlier_resid = abs(resid_std) > 3)

# QQ plot
ggplot(models_by_fluxtype, aes(sample = resid_raw)) +
  stat_qq() + stat_qq_line() +
  facet_wrap(~ FluxType)


# Log model-based outliers --------

Log_FluxTypes <- c("S_BLcorrected")

# Raw model
raw_models <- MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  mutate(Response = FluxVal_mg) %>%
  group_by(FluxType) %>%
  group_modify(~ {
    m <- lmer(Response ~ Genotype * Treatment + (1 | Animal_ID), data = .x)
    .x$fitted <- fitted(m)
    .x$resid_raw <- resid(m)
    .x$resid_std <- scale(resid(m))[,1]
    .x
  }) %>%
  ungroup() %>%
  mutate(Model = "Raw FluxVal")


raw_models_by_fluxtype <- raw_models %>%
  group_by(FluxType) %>%
  mutate(outlier_resid = abs(resid_std) > 3)

raw_models_by_fluxtype %>%
  filter(outlier_resid == TRUE)


mixed_models <- MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  filter(!(FluxType %in% Log_FluxTypes & FluxVal_mg <= 0)) %>%
  mutate(
    Response = if_else(
      FluxType %in% Log_FluxTypes,
      log(FluxVal_mg),
      FluxVal_mg
    )
  ) %>%
  group_by(FluxType) %>%
  group_modify(~ {
    m <- lmer(Response ~ Genotype * Treatment + (1 | Animal_ID), data = .x)
    
    .x$fitted <- fitted(m)
    .x$resid_raw <- resid(m)
    .x$resid_std <- as.numeric(scale(resid(m)))
    
    .x
  }) %>%
  ungroup() %>%
  mutate(Model = "Log S BLcorrected")


# Combine
residual_comparison <- bind_rows(raw_models, mixed_models)

# QQ plots side by side
ggplot(residual_comparison, aes(sample = resid_raw)) +
  stat_qq() +
  stat_qq_line() +
  facet_grid(Model ~ FluxType) +
  theme_bw()

mixed_models_by_fluxtype <- mixed_models %>%
  group_by(FluxType) %>%
  mutate(outlier_resid = abs(resid_std) > 3)

mixed_models_by_fluxtype %>%
  filter(outlier_resid == TRUE)




# Outlier removal ------------

MPal_Resp_Long <- MPal_Resp_Long %>%
  filter(
    !(Sample == "D265" & FluxType %in% c("D_BLcorrected", "G_BLcorrected")))


# Filtered full data --------

MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  ggplot(aes(x = FluxType, y = FluxVal_mg)) +
  geom_boxplot(aes(group = interaction(FluxType, Treatment), color = Genotype),
               position = position_dodge(width = 0.85),
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, 
                 shape = Treatment), 
             size = 2, alpha = 0.8, 
             position = position_jitterdodge(
               jitter.width = 0.15,
               dodge.width = 0.85)) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  facet_wrap(~ Genotype) +
  labs(title = paste("JO2 Across MPal Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Full_BLCorr.png", width = 8, height = 6, dpi = 300)



# BW ONLY ---------
MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  filter(Genotype == "BW") %>%
  ggplot(aes(x = FluxType, y = FluxVal_mg)) +
  geom_boxplot(aes(group = interaction(FluxType, Treatment), color = Genotype),
               position = position_dodge(width = 0.85),
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, 
                 shape = Treatment), 
             size = 2, alpha = 0.8, 
             position = position_jitterdodge(
               jitter.width = 0.15,
               dodge.width = 0.85)) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  facet_wrap(~ Genotype) +
  labs(title = paste("JO2 Across MPal Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Full_BLCorr.png", width = 8, height = 6, dpi = 300)

BW_only = MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  filter(Genotype == "BW")

results <- BW_only %>%
  nest(data = -FluxType) %>%
  mutate(
    model = map(data, ~
                  lmer(FluxVal_mg ~ Treatment + (1 | Animal_ID),
                       data = .x)),
    anova = map(model, ~ anova(.x, type = "III")),
    emmeans = map(model, ~
                    contrast(
                      emmeans(.x, ~ Treatment),
                      method = "pairwise",
                      adjust = "BH")))


summary_table <- results %>%
  mutate(
    anova_df = map(anova, ~ as.data.frame(.x))
  ) %>%
  select(FluxType, anova_df) %>%
  unnest(anova_df)

summary_table

walk2(results$model, results$FluxType, ~{
  qqnorm(resid(.x), main = .y)
  qqline(resid(.x))
})


# KN ONLY
MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  filter(Genotype == "KN") %>%
  ggplot(aes(x = FluxType, y = FluxVal_mg)) +
  geom_boxplot(aes(group = interaction(FluxType, Treatment), color = Genotype),
               position = position_dodge(width = 0.85),
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, 
                 shape = Treatment), 
             size = 2, alpha = 0.8, 
             position = position_jitterdodge(
               jitter.width = 0.15,
               dodge.width = 0.85)) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  facet_wrap(~ Genotype) +
  labs(title = paste("JO2 Across MPal Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Full_BLCorr.png", width = 8, height = 6, dpi = 300)

KN_only = MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  filter(Genotype == "KN")

results <- KN_only %>%
  nest(data = -FluxType) %>%
  mutate(
    model = map(data, ~
                  lmer(FluxVal_mg ~ Treatment + (1 | Animal_ID),
                       data = .x)),
    anova = map(model, ~ anova(.x, type = "III")),
    emmeans = map(model, ~
                    contrast(
                      emmeans(.x, ~ Treatment),
                      method = "pairwise",
                      adjust = "BH")))


summary_table <- results %>%
  mutate(
    anova_df = map(anova, ~ as.data.frame(.x))
  ) %>%
  select(FluxType, anova_df) %>%
  unnest(anova_df)

summary_table

walk2(results$model, results$FluxType, ~{
  qqnorm(resid(.x), main = .y)
  qqline(resid(.x))
})


# MB ONLY
MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  filter(Genotype == "MB") %>%
  ggplot(aes(x = FluxType, y = FluxVal_mg)) +
  geom_boxplot(aes(group = interaction(FluxType, Treatment), color = Genotype),
               position = position_dodge(width = 0.85),
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, 
                 shape = Treatment), 
             size = 2, alpha = 0.8, 
             position = position_jitterdodge(
               jitter.width = 0.15,
               dodge.width = 0.85)) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  facet_wrap(~ Genotype) +
  labs(title = paste("JO2 Across MPal Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Full_BLCorr.png", width = 8, height = 6, dpi = 300)

MB_only = MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  filter(Genotype == "MB")

results <- MB_only %>%
  nest(data = -FluxType) %>%
  mutate(
    model = map(data, ~
                  lmer(FluxVal_mg ~ Treatment + (1 | Animal_ID),
                       data = .x)),
    anova = map(model, ~ anova(.x, type = "III")),
    emmeans = map(model, ~
                    contrast(
                      emmeans(.x, ~ Treatment),
                      method = "pairwise",
                      adjust = "BH")))


summary_table <- results %>%
  mutate(
    anova_df = map(anova, ~ as.data.frame(.x))
  ) %>%
  select(FluxType, anova_df) %>%
  unnest(anova_df)

summary_table

walk2(results$model, results$FluxType, ~{
  qqnorm(resid(.x), main = .y)
  qqline(resid(.x))
})



# Side-by-side comparison --------

MPal_Resp_Long = MPal_Resp_Long %>%
  mutate(Gen_Treat_Reorder = factor(Gen_Treat,
                                    levels = c(
                                      "BW_Norm",
                                      "KN_Norm",
                                      "MB_Norm",
                                      "MK_Norm",
                                      "KM_Norm",
                                      "BW_Hyp",
                                      "KN_Hyp",
                                      "MB_Hyp",
                                      "MK_Hyp",
                                      "KM_Hyp"
                                    )),
         FluxType_Treat = paste(FluxType, Treatment, sep = "_"))



MPal_Resp_Long$FluxType_Treat = factor(MPal_Resp_Long$FluxType_Treat,
                                       levels = c("BG_Norm", 
                                                  "BL_Norm", 
                                                  "MPal_Norm", 
                                                  "D_Norm",
                                                  "P_Norm",
                                                  "G_Norm", 
                                                  "S_Norm", 
                                                  "c_Norm",
                                                  "MPal_BLcorrected_Norm",
                                                  "D_BLcorrected_Norm",
                                                  "P_BLcorrected_Norm",
                                                  "G_BLcorrected_Norm",
                                                  "S_BLcorrected_Norm",
                                                  "c_BLcorrected_Norm",
                                                  "BG_Hyp", 
                                                  "BL_Hyp", 
                                                  "MPal_Hyp", 
                                                  "D_Hyp",
                                                  "P_Hyp",
                                                  "G_Hyp", 
                                                  "S_Hyp", 
                                                  "c_Hyp",
                                                  "MPal_BLcorrected_Hyp",
                                                  "D_BLcorrected_Hyp",
                                                  "P_BLcorrected_Hyp",
                                                  "G_BLcorrected_Hyp",
                                                  "S_BLcorrected_Hyp",
                                                  "c_BLcorrected_Hyp"))

MPal_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  ggplot(aes(x = FluxType_Treat, y = FluxVal_mg)) +
  geom_boxplot(aes(group = interaction(Genotype, FluxType_Treat), color = Genotype),
               position = position_dodge(width = 0.85),
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, shape = Treatment),
             size = 2, alpha = 0.8,
             position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.85)) +
  scale_color_manual(values = my_colors) +
  theme_classic() +
  labs(title = "JO2 Across MPal Protocol",
       x = "Genotype",
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust = 1, size = 10))


# Normoxia
# MPal_BLcorrected_Norm
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType_Treat == "MPal_BLcorrected_Norm"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))

# D_BLcorrected_Norm
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType_Treat == "D_BLcorrected_Norm"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))

# P_BLcorrected_Norm
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType_Treat == "P_BLcorrected_Norm"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))

# G_BLcorrected_Norm
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType_Treat == "G_BLcorrected_Norm"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))

# S_BLcorrected_Norm
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType_Treat == "S_BLcorrected_Norm"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))




# Hypoxia
# MPal_BLcorrected_Hyp
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType_Treat == "MPal_BLcorrected_Hyp"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))


# D_BLcorrected_Hyp
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType_Treat == "D_BLcorrected_Hyp"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))

# P_BLcorrected_Hyp
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType_Treat == "P_BLcorrected_Hyp"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))


l <- lmer(log(FluxVal_mg) ~ Genotype + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType_Treat == "P_BLcorrected_Hyp"))
anova(m, type = "III")
contrast(emmeans(l, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))




# G_BLcorrected_Hyp
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType_Treat == "G_BLcorrected_Hyp"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))

# S_BLcorrected_Hyp
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType_Treat == "S_BLcorrected_Hyp"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))




# MPal Leak -----------
MPal_Resp_Long %>%
  filter(FluxType == "MPal_BLcorrected") %>%
  ggplot(aes(x = Gen_Treat, y = FluxVal_mg)) +
  geom_boxplot(aes(color = Genotype),
               fill = NA,
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, shape = Treatment), size = 3, alpha = 0.8) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  labs(title = paste("BL corrected Leak JO2 under Pal"),
       x = "Genotype", 
       y = "O2 Consumption at MPal (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_MP_BLCorr.png", width = 8, height = 6, dpi = 300)


m <- lmer(FluxVal_mg ~ Genotype * Treatment + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType == "MPal_BLcorrected"))

anova(m, type = "III")

contrast(emmeans(m, ~ Genotype * Treatment), method = "pairwise", adjust = "tukey")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))




# MPal Phosphorylation State -------
MPal_Resp_Long %>%
  filter(FluxType == "D_BLcorrected") %>%
  ggplot(aes(x = Gen_Treat, y = FluxVal_mg)) +
  geom_boxplot(aes(color = Genotype),
               fill = NA,
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, shape = Treatment), size = 3, alpha = 0.8) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  labs(title = paste("BL corrected Phosphorylation under Pal"),
       x = "Genotype", 
       y = "O2 Consumption at MPD (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_D_BLCorr.png", width = 8, height = 6, dpi = 300)


m <- lmer(FluxVal_mg ~ Genotype * Treatment + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType == "D_BLcorrected"))

anova(m, type = "III")

contrast(emmeans(m, ~ Genotype * Treatment), method = "pairwise", adjust = "tukey")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))



MPal_Resp_Long %>%
  filter(FluxType == "G_BLcorrected") %>%
  ggplot(aes(x = Gen_Treat, y = FluxVal_mg)) +
  geom_boxplot(aes(color = Genotype),
               fill = NA,
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, shape = Treatment), size = 3, alpha = 0.8) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  labs(title = paste("BL corrected Glutamate under Pyruvate"),
       x = "Genotype", 
       y = "O2 Consumption at MPDG (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_G_BLCorr.png", width = 8, height = 6, dpi = 300)


m <- lmer(log(FluxVal_mg) ~ Genotype * Treatment + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType == "G_BLcorrected"))

anova(m, type = "III")

contrast(emmeans(m, ~ Genotype * Treatment), method = "pairwise", adjust = "tukey")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))


# MPDGS Max Respiration ---------
MPal_Resp_Long %>%
  filter(FluxType == "S_BLcorrected") %>%
  ggplot(aes(x = Gen_Treat, y = FluxVal_mg)) +
  geom_boxplot(aes(color = Genotype),
               fill = NA,
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, shape = Treatment), size = 3, alpha = 0.8) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  labs(title = paste("BL corrected Maximal Pyruvate-stimulated JO2"),
       x = "Genotype", 
       y = "O2 Consumption at MPDGS (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_S_BLCorr.png", width = 8, height = 6, dpi = 300)



m <- lmer(log(FluxVal_mg) ~ Genotype * Treatment + (1|Animal_ID), data = MPal_Resp_Long %>%
            filter(FluxType == "S_BLcorrected"))

anova(m, type = "III")

contrast(emmeans(m, ~ Genotype * Treatment), method = "pairwise", adjust = "tukey")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))










#### Ratios --------

MPal_Resp_Wide <- MPal_Resp_Long %>%
  select(-c(Gen_Treat_Reorder, FluxType_Treat, FluxVal)) %>%
  pivot_wider(
    names_from = FluxType,
    values_from = FluxVal_mg)



MPal_Resp_Ratios = MPal_Resp_Wide %>%
  filter(outcome == "JO2") %>%
  mutate(pyr_boost = (P_BLcorrected - D_BLcorrected) / D_BLcorrected, 
         glut_boost = (G_BLcorrected - P_BLcorrected) / P_BLcorrected,
         glut_OXPHOS = G_BLcorrected / S_BLcorrected,
         pyr_OXPHOS = P_BLcorrected / S_BLcorrected,
         FA_OXPHOS = D_BLcorrected / S_BLcorrected, 
         FA_CC = 1 - (MPal_BLcorrected / D_BLcorrected),
         RCR = S_BLcorrected / MPal_BLcorrected)

# Coupling ratio
ggplot(MPal_Resp_Ratios, aes(x = Gen_Treat, y = FA_CC, fill = Genotype)) +
  geom_boxplot(aes(color = Genotype),
               fill = NA,
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, shape = Treatment), size = 3, alpha = 0.8) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  labs(title = paste("How coupled are mt under FA oxidation"),
       x = "Genotype", 
       y = "1 - MPal / D; BL corrected") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 10)) 
#ggsave("Mito_Plots/MPal_Resp_Coupled.png", width = 8, height = 6, dpi = 300)


ggplot(MPal_Resp_Ratios %>% filter(between(FA_CC, 0, 1)),
       aes(x = Gen_Treat, y = FA_CC, fill = Genotype)) +
  geom_boxplot(
    aes(color = Genotype),
    fill = NA,
    outlier.shape = NA,
    linewidth = 0.7
  ) +
  geom_point(aes(color = Genotype, shape = Treatment), size = 3, alpha = 0.8) +
  scale_color_manual(values = my_colors) +
  theme_classic() +
  labs(
    title = "How coupled are mt under pyruvate oxidation",
    x = "Genotype",
    y = "1 - (MPal / D); BL corrected"
  ) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1, size = 10))


m <- lmer(
  FA_CC ~ Genotype * Treatment + (1 | Animal_ID),
  data = MPal_Resp_Ratios %>% filter(between(FA_CC, 0, 1)))
anova(m, type = "III")

contrast(emmeans(m, ~ Genotype * Treatment), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))


# Max FA OXPHOS
ggplot(MPal_Resp_Ratios, aes(x = Gen_Treat, y = FA_OXPHOS, fill = Genotype)) +
  geom_boxplot(aes(color = Genotype),
               fill = NA,
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, shape = Treatment), size = 3, alpha = 0.8) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  labs(title = paste("What proportion of max OXPHOS is due to FA oxidation"),
       x = "Genotype", 
       y = "D / S; BL corrected") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MPal_Resp_FAOXPHOS.png", width = 8, height = 6, dpi = 300)


m <- lmer(
  FA_OXPHOS ~ Genotype * Treatment + (1 | Animal_ID),
  data = MPal_Resp_Ratios)
anova(m, type = "III")

contrast(emmeans(m, ~ Genotype * Treatment), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))
