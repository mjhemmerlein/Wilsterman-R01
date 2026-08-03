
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

# Read in data -------

MP = read_xlsx("Raw_Data/Mito_O2K.xlsx", sheet = 3)
MP = MP %>%
  select(!Notes)
MP$Genotype = factor(MP$Genotype,
                      levels = c("BW", "KN", "KM", "MK", "MB"))
MP$Treatment = factor(MP$Treatment,
                      levels = c("Norm", "Hyp"))
MP$Gen_Treat = paste(MP$Genotype, MP$Treatment, sep = "_")
MP$Gen_Treat = factor(MP$Gen_Treat, 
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
MP$trueDate = sub("_..*", "", MP$Date)
MP = MP %>%
  relocate(trueDate, .after = Date) %>%
  relocate(Gen_Treat, .after = Treatment)

MP = MP %>%
  rename(BL = Baseline,
         BG = Background) %>%
  mutate(MP_BLcorrected = MP - BL,
         D_BLcorrected = D - BL, 
         G_BLcorrected = G - BL, 
         S_BLcorrected = S - BL,
         c_BLcorrected = c - BL)

MP = MP %>%
  filter(Genotype %in% c("MB", "KN", "BW"))


# Quality check ------

# Cyt C response
cytC = MP %>%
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
  geom_hline(yintercept = 25, color = "black", linewidth = 1, alpha = 0.5) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1)) +
  labs(title = "Increase in respiration due to Cyt c addition",
       x = "Date",
       y = "Percent Incr")

#ggsave("Mito_Plots/MP_CytC.png", width = 8, height = 6, dpi = 300)


badPlacenta = cytC[which(cytC$cPerCent >= 25),]
badPlacenta = badPlacenta$Date


# Filter out badPlacenta from CytC
cytC_filtered = cytC %>%
  filter(!Date %in% badPlacenta)

# Check if cytC magnitude differs by genotype
cytc_mod <- lmer(cPerCent ~ Genotype + (1|Animal_ID), data = cytC_filtered)
anova(cytc_mod, type = "III")

plot(resid(cytc_mod))
qqnorm(resid(cytc_mod));qqline(resid(cytc_mod))





# Filtering --------
# Filter out badPlacenta from larger dataset
MP_filtered = MP %>%
  filter(!Date %in% badPlacenta)

# Make long data frame
MP_Resp_Long = MP_filtered %>%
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

MP_Resp_Long$FluxType = factor(MP_Resp_Long$FluxType,
                               levels = c("BG", "BL", "MP", "D", "G", "S", "c",
                                          "MP_BLcorrected",
                                          "D_BLcorrected",
                                          "G_BLcorrected",
                                          "S_BLcorrected",
                                          "c_BLcorrected"))

#BG
ggplot(MP_Resp_Long %>% filter(FluxType == "BG"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected JO2 at BG")

#BL
ggplot(MP_Resp_Long %>% filter(FluxType == "BL"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected JO2 at BL")
#ggsave("Mito_Plots/MP_BL.png", width = 8, height = 6, dpi = 300)

#MP
ggplot(MP_Resp_Long %>% filter(FluxType == "MP"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected, baseline subtracted JO2 at MP")
#ggsave("Mito_Plots/MP_MP.png", width = 8, height = 6, dpi = 300)

#D
ggplot(MP_Resp_Long %>% filter(FluxType == "D"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected, baseline subtracted JO2 at D")
#ggsave("Mito_Plots/MP_D.png", width = 8, height = 6, dpi = 300)

#G
ggplot(MP_Resp_Long %>% filter(FluxType == "G"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected, baseline subtracted JO2 at G")
#ggsave("Mito_Plots/MP_G.png", width = 8, height = 6, dpi = 300)


#S
ggplot(MP_Resp_Long %>% filter(FluxType == "S"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected, baseline subtracted JO2 at S")
#ggsave("Mito_Plots/MP_S.png", width = 8, height = 6, dpi = 300)

#c
ggplot(MP_Resp_Long %>% filter(FluxType == "c"), aes(x = trueDate, y = FluxVal_mg)) +
  geom_point(position = position_jitterdodge(dodge.width=0.25),
             aes(color = Genotype)) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 6)) +
  labs(title = "Mg corrected, baseline subtracted JO2 at c")
#ggsave("Mito_Plots/MP_C.png", width = 8, height = 6, dpi = 300)



# JO2 across MP Protocol --------

my_colors = c(
  "BW" = "#EEB700",
  "KN" = "#654321",
  "MB" = "#2B547E"
)

notCorrected <- c("BG", "BL", "MP", "D", "G", "S", "c")
Corrected = c("MP_BLcorrected",
              "D_BLcorrected",
              "G_BLcorrected",
              "S_BLcorrected")

# MPDGS Full Protocol Corrected
MP_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
  ggplot(aes(x = Gen_Treat, y = FluxVal_mg)) +
  geom_boxplot(outlier.shape = NA) +
  geom_point(aes(color = Genotype, shape = Treatment), size = 1.5, alpha = 0.6) +
  scale_color_manual(values = my_colors) + 
  theme_bw() +
  facet_wrap(~FluxType) +
  theme(strip.background = element_blank()) +
  labs(title = paste("JO2 Across MP Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Full_BLCorr.png", width = 8, height = 6, dpi = 300)


MP_Resp_Long %>%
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
  labs(title = paste("JO2 Across MP Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Full_BLCorr.png", width = 8, height = 6, dpi = 300)


# Outliers -------

## IQR residuals test
outliers <- MP_Resp_Long %>%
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


MP_Resp_Long %>%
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
  labs(title = paste("JO2 Across MP Protocol"),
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
models_by_fluxtype <- MP_Resp_Long %>%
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
raw_models <- MP_Resp_Long %>%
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

# Mixed model: log only S
mixed_models <- MP_Resp_Long %>%
  filter(FluxType %in% Corrected) %>%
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
    .x$resid_std <- scale(resid(m))[,1]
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

MP_Resp_Long <- MP_Resp_Long %>%
  filter(
      !(Sample == "D244" & FluxType %in% c("G_BLcorrected", "D_BLcorrected")) &
      !(Sample == "D265" & FluxType == "G_BLcorrected") &
      !(Sample == "D076" & FluxType == "S_BLcorrected") &
      !(Sample == "D189" & FluxType == "S_BLcorrected"))



# Filtered full data --------

MP_Resp_Long %>%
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
  labs(title = paste("JO2 Across MP Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Full_BLCorr.png", width = 8, height = 6, dpi = 300)



# BW ONLY --------
MP_Resp_Long %>%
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
               dodge.width =  0.85)) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  facet_wrap(~ Genotype) +
  labs(title = paste("JO2 Across MP Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Full_BLCorr.png", width = 8, height = 6, dpi = 300)

BW_only = MP_Resp_Long %>%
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
MP_Resp_Long %>%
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
  labs(title = paste("JO2 Across MP Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Full_BLCorr.png", width = 8, height = 6, dpi = 300)

KN_only = MP_Resp_Long %>%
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
MP_Resp_Long %>%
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
  labs(title = paste("JO2 Across MP Protocol"),
       x = "Flux State", 
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Full_BLCorr.png", width = 8, height = 6, dpi = 300)

MB_only = MP_Resp_Long %>%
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

MP_Resp_Long = MP_Resp_Long %>%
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



MP_Resp_Long$FluxType_Treat = factor(MP_Resp_Long$FluxType_Treat,
                               levels = c("BG_Norm", 
                                          "BL_Norm", 
                                          "MP_Norm", 
                                          "D_Norm", 
                                          "G_Norm", 
                                          "S_Norm", 
                                          "c_Norm",
                                          "MP_BLcorrected_Norm",
                                          "D_BLcorrected_Norm",
                                          "G_BLcorrected_Norm",
                                          "S_BLcorrected_Norm",
                                          "c_BLcorrected_Norm",
                                          "BG_Hyp", 
                                          "BL_Hyp", 
                                          "MP_Hyp", 
                                          "D_Hyp", 
                                          "G_Hyp", 
                                          "S_Hyp", 
                                          "c_Hyp",
                                          "MP_BLcorrected_Hyp",
                                          "D_BLcorrected_Hyp",
                                          "G_BLcorrected_Hyp",
                                          "S_BLcorrected_Hyp",
                                          "c_BLcorrected_Hyp"
                                          ))

MP_Resp_Long %>%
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
  labs(title = "JO2 Across MP Protocol",
       x = "Genotype",
       y = "O2 Consumption (pmol/mL/mg)") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust = 1, size = 10))


# Normoxia
# MP_BLcorrected_Norm
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MP_Resp_Long %>%
            filter(FluxType_Treat == "MP_BLcorrected_Norm"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))

# D_BLcorrected_Norm
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MP_Resp_Long %>%
            filter(FluxType_Treat == "D_BLcorrected_Norm"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))

# G_BLcorrected_Norm
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MP_Resp_Long %>%
            filter(FluxType_Treat == "G_BLcorrected_Norm"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))


# S_BLcorrected_Norm
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MP_Resp_Long %>%
            filter(FluxType_Treat == "S_BLcorrected_Norm"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))


l <- lmer(log(FluxVal_mg) ~ Genotype + (1|Animal_ID), data = MP_Resp_Long %>%
            filter(FluxType_Treat == "S_BLcorrected_Norm"))
anova(l, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(l))
qqnorm(resid(l));qqline(resid(l))







# Hypoxia
# MP_BLcorrected_Hyp
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MP_Resp_Long %>%
            filter(FluxType_Treat == "MP_BLcorrected_Hyp"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))


# D_BLcorrected_Hyp
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MP_Resp_Long %>%
            filter(FluxType_Treat == "D_BLcorrected_Hyp"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))

# G_BLcorrected_Hyp
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MP_Resp_Long %>%
            filter(FluxType_Treat == "G_BLcorrected_Hyp"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))

# S_BLcorrected_Hyp
m <- lmer(FluxVal_mg ~ Genotype + (1|Animal_ID), data = MP_Resp_Long %>%
            filter(FluxType_Treat == "S_BLcorrected_Hyp"))
anova(m, type = "III")
contrast(emmeans(m, ~ Genotype), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))



#### Ratios ----------


MP_Resp_Wide <- MP_Resp_Long %>%
  select(-c(Gen_Treat_Reorder, FluxType_Treat, FluxVal)) %>%
  pivot_wider(
    names_from = FluxType,
    values_from = FluxVal_mg)



MP_Resp_Ratios = MP_Resp_Wide %>%
  filter(outcome == "JO2") %>%
  mutate(glut_boost = (G_BLcorrected - D_BLcorrected) / D_BLcorrected,
         glut_OXPHOS = G_BLcorrected / S_BLcorrected,
         pyr_OXPHOS = D_BLcorrected / S_BLcorrected, 
         pyr_CC = 1 - (MP_BLcorrected / D_BLcorrected), 
         RCR = S_BLcorrected / MP_BLcorrected)

# Coupling
ggplot(MP_Resp_Ratios, aes(x = Gen_Treat, y = pyr_CC, fill = Genotype)) +
  geom_boxplot(aes(color = Genotype),
               fill = NA,
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, shape = Treatment), size = 3, alpha = 0.8) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  labs(title = paste("How coupled are mt under pyruvate oxidation"),
       x = "Genotype", 
       y = "1 - (MP / D); BL corrected") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_Coupled.png", width = 8, height = 6, dpi = 300)


ggplot(MP_Resp_Ratios %>% filter(between(pyr_CC, 0, 1)),
  aes(x = Gen_Treat, y = pyr_CC, fill = Genotype)) +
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
    y = "1 - (MP / D); BL corrected"
  ) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1, size = 10))


m <- lmer(
  pyr_CC ~ Genotype * Treatment + (1 | Animal_ID),
  data = MP_Resp_Ratios %>% filter(between(pyr_CC, 0, 1)))
anova(m, type = "III")

contrast(emmeans(m, ~ Genotype * Treatment), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))


# Pyruvate OXPHOS
ggplot(MP_Resp_Ratios, aes(x = Gen_Treat, y = pyr_OXPHOS, fill = Genotype)) +
  geom_boxplot(aes(color = Genotype),
               fill = NA,
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, shape = Treatment), size = 3, alpha = 0.8) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  labs(title = paste("What proportion of max OXPHOS is due to pyruvate metabolism"),
       x = "Genotype", 
       y = "D / S; BL corrected") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_PyrOX.png", width = 8, height = 6, dpi = 300)


m <- lmer(
  pyr_OXPHOS ~ Genotype * Treatment + (1 | Animal_ID),
  data = MP_Resp_Ratios)
anova(m, type = "III")

contrast(emmeans(m, ~ Genotype * Treatment), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))


# Glut boost
ggplot(MP_Resp_Ratios, aes(x = Gen_Treat, y = glut_boost, fill = Genotype)) +
  geom_boxplot(aes(color = Genotype),
               fill = NA,
               outlier.shape = NA,
               linewidth = 0.7) +
  geom_point(aes(color = Genotype, shape = Treatment), size = 3, alpha = 0.8) +
  scale_color_manual(values = my_colors) + 
  theme_classic() +
  labs(title = paste("Does glutamate boost pyruvate oxidation"),
       x = "Genotype", 
       y = "G - D / D; BL corrected") +
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust=1, size = 10))
#ggsave("Mito_Plots/MP_Resp_GlutBoost.png", width = 8, height = 6, dpi = 300)

m <- lmer(
  glut_boost ~ Genotype * Treatment + (1 | Animal_ID),
  data = MP_Resp_Ratios)
anova(m, type = "III")

contrast(emmeans(m, ~ Genotype * Treatment), method = "pairwise", adjust = "BH")

plot(resid(m))
qqnorm(resid(m));qqline(resid(m))
