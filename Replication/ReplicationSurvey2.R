# Red and Blue Immigrants Replication

# CONTEXT ----
# This is the replication R file for the second survey.

# ******************** ----
# PACKAGES ----
library(tidyverse)
library(estimatr)
library(gridExtra) 
library(showtext)
library(patchwork)

font_add_google("EB Garamond", "Garamond") 
showtext_auto()

# Cregg Package:
if (!requireNamespace("devtools", quietly = TRUE)) install.packages("devtools")
devtools::install_github("leeper/cregg")
library(cregg)

# ******************** ----
# DATA ----
wide_df <- read.csv("survey2wide.csv")
long_df <- read.csv("survey2long.csv")

# ******************** ----
# Recode ----
long_df$Nationality <- factor(long_df$Nationality, levels = 
  c("Germany", "Mexico", "China", "India", "Philippines", "Nigeria"))
long_df$Gender <- factor(long_df$Gender, levels = 
  c("Most Women", "Most Men"))
long_df$Education <- factor(long_df$Education, levels = 
  c("Most BA+", "Most BA", "Most HS", "Most Less than HS"))
long_df$Language <- factor(long_df$Language, levels = 
  c("Most Fluent English", "Most Proficient English", "Most Limited English", "Most No English"))
long_df$Occupation <- factor(long_df$Occupation, levels = 
  c("Most White-Collar", "Most Blue-Collar", "Most Service Work", "Most Agriculture"))
long_df$Party <- factor(long_df$Party, levels = 
  c("Most Republicans", "Most No Politics", "Most Democrats"))

long_df |> count(Nationality)
long_df |> count(Gender)
long_df |> count(Education)
long_df |> count(Language)
long_df |> count(Occupation)
long_df |> count(Party)

long_df$Condition_Conjoint <- factor(long_df$Condition_Conjoint, levels = c("NoCitizen", "Citizen"))

# ******************** ----
# Subgroup dfs ----
Dem_df <- wide_df |> filter(RespParty == "Democrat")
Rep_df <- wide_df |> filter(RespParty == "Republican")

Dem_df2 <- wide_df |> filter(RespParty2 == "Democrat") # Includes Independent Leaners
Rep_df2 <- wide_df |> filter(RespParty2 == "Republican") # Includes Independent Leaners

Admit_Dem_df <- long_df |> filter(RespParty == "Democrat")
Admit_Rep_df <- long_df |> filter(RespParty == "Republican")

F1 <- DV ~ Nationality + Gender + Education + Language + Occupation + Party 

# ******************** ----
# Figure 7 -----
## Dem ----
Admit_Dem <- amce(Admit_Dem_df, F1, id = ~ ResponseId)
(Admit_Dem_Plot <- plot(Admit_Dem, feature_headers = FALSE) + 
    ggtitle("Panel A: Democratic Respondents") + 
    theme(text = element_text(family = "Garamond")) +
    theme(axis.text.x = element_text(size = 14)) + 
    theme(axis.text.y = element_text(size = 14)) +
    ggplot2::facet_wrap(~feature, ncol = 1L,
                        scales = "free_y", strip.position = "right") + 
    theme(legend.title = element_blank()) +     
    theme(axis.title.x = element_text(size = 16)) +
    theme(strip.text = element_blank()) +
    theme(plot.title = element_text(size = 17, hjust = 0.5)) +
    geom_point(size = 3) +
    guides(colour = 'none') +
    scale_x_continuous(limits = c(-2, 2), breaks = seq(-2, 2, by = 0.5)))

# Check
lm_robust(DV ~ Nationality + Gender + Education + Language + Occupation + Party,
          data = Admit_Dem_df, cluster = ResponseId) |> summary()

## Rep ----
Admit_Rep <- amce(Admit_Rep_df, F1, id = ~ ResponseId)
(Admit_Rep_Plot <- plot(Admit_Rep, feature_headers = FALSE) + 
    ggtitle("Panel B: Republican Respondents") + 
    theme(text = element_text(family = "Garamond")) +
    theme(axis.text.x = element_text(size = 14)) + 
    theme(axis.text.y = element_text(size = 14)) +
    ggplot2::facet_wrap(~feature, ncol = 1L,
                        scales = "free_y", strip.position = "right") + 
    theme(legend.title = element_blank()) +     
    theme(axis.title.x = element_text(size = 16)) +
    theme(strip.text = element_blank()) +
    theme(plot.title = element_text(size = 17, hjust = 0.5)) +
    geom_point(size = 3) +
    guides(colour = 'none') +
    scale_x_continuous(limits = c(-2, 2), breaks = seq(-2, 2, by = 0.5)))

# Check
lm_robust(DV ~ Nationality + Gender + Education + Language + Occupation + Party,
          data = Admit_Rep_df, cluster = ResponseId) |> summary()

## Figure 7 ----
Figure7 <- grid.arrange(Admit_Dem_Plot, Admit_Rep_Plot, ncol = 2)
ggsave("Figure7.png", plot = Figure7, width = 30, height = 22, units = "cm")

# ******************** ----
# Figure 8 ----
## Selection ----
(lm_Choose <- wide_df |> 
   group_by(RespParty) |> 
   do(tidy(lm_robust(
     DV_Choose ~ 1, data = .
   ))))

lm_Choose <- lm_Choose |> filter(!RespParty == "Independent")

lm_Choose$Party <- lm_Choose$RespParty
lm_Choose$Party[lm_Choose$Party == "Republican"] <- "Republican\nRespondents"
lm_Choose$Party[lm_Choose$Party == "Democrat"] <- "Democratic\nRespondents"
lm_Choose$Party <- factor(lm_Choose$Party, levels = c("Republican\nRespondents", "Democratic\nRespondents"))

dodge_width <- 0.4
custom_labels <- c("61%", "53%")

(PercentagePlot <- ggplot(lm_Choose, aes(x = estimate, y = Party)) + 
    geom_errorbarh(aes(xmin = conf.low, xmax = conf.high, color = Party),   
                   height = 0.2, position = position_dodge(width = dodge_width)) +  
    geom_point(aes(color = Party, shape = Party), size = 4, position = position_dodge(width = dodge_width)) +  
    scale_color_manual(values = c("Democratic\nRespondents" = "blue", "Republican\nRespondents" = "red")) +  
    scale_shape_manual(values = c("Democratic\nRespondents" = 16, "Republican\nRespondents" = 15)) +
    theme_minimal() +
    scale_x_continuous(limits = c(0.2, 0.8), breaks = seq(0.2, 0.8, by = 0.2)) +
    geom_text(data = lm_Choose, aes(x = estimate, y = Party, label = custom_labels), 
              position = position_dodge(width = 0.5), vjust = -1.8, hjust = 0.4, size = 5, color = "black",
              family = "Garamond") +
    theme_minimal() +
    labs(x = "Proportion Prioritizing Political Alignment", 
         y = NULL,
         title = "Panel A: Selection Choice") +
    theme(
      text = element_text(family = "Garamond"),
      plot.title = element_text(hjust = 0.5, size = 17),
      axis.text.y = element_text(size = 15), 
      axis.title.y = element_text(size = 16),  
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 16) 
    ) + 
    theme(
      legend.position = "none",
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(colour = "black", fill = NA, size = 1)))

## Rating ----
(lm_Diff <- wide_df |> 
   group_by(RespParty) |> 
   do(tidy(lm_robust(
     DV_Diff ~ 1, data = .
   ))))

lm_Diff <- lm_Diff |> filter(!RespParty == "Independent")

lm_Diff$Party <- lm_Diff$RespParty
lm_Diff$Party[lm_Diff$Party == "Republican"] <- "Republican\nRespondents"
lm_Diff$Party[lm_Diff$Party == "Democrat"] <- "Democratic\nRespondents"
lm_Diff$Party <- factor(lm_Choose$Party, levels = c("Republican\nRespondents", "Democratic\nRespondents"))

(PreferencePlot <- ggplot(lm_Diff, aes(x = estimate, y = Party)) + 
    geom_errorbarh(aes(xmin = conf.low, xmax = conf.high, color = Party),   
                   height = 0.2, position = position_dodge(width = dodge_width)) +  
    geom_point(aes(color = Party, shape = Party), size = 4, position = position_dodge(width = dodge_width)) +  
    scale_color_manual(values = c("Democratic\nRespondents" = "blue", "Republican\nRespondents" = "red")) +  
    scale_shape_manual(values = c("Democratic\nRespondents" = 16, "Republican\nRespondents" = 15)) +  
    theme_minimal() +
    scale_x_continuous(limits = c(-0.5, 1.5), breaks = seq(-0.5, 1.5, by = 0.5)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
    theme_minimal() +
    labs(x = "Rating Advantage", 
         y = NULL,
         title = "Panel B: Rating Advantage") +
    theme(
      text = element_text(family = "Garamond"),
      plot.title = element_text(hjust = 0.5, size = 17),
      axis.text.y = element_text(size = 15), 
      axis.title.y = element_text(size = 16),  
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 16) 
    ) + 
    theme(
      legend.position = "none",
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(colour = "black", fill = NA, size = 1)))

## Figure 8 ----
Figure8 <- grid.arrange(PercentagePlot, PreferencePlot, ncol = 2)
ggsave("Figure8.png", plot = Figure8, width = 30, height = 22, units = "cm")

# ******************** ----
# Figure 9 -----
## Expire -----
(Expire_Descriptive <- wide_df |> 
   group_by(RespParty, Condition_Venezuela) |> 
   do(tidy(lm_robust(
     DV_Expire_Scale2 ~ 1, data = .
   ))))

(lm_Expire_Dem <- as_tibble(broom::tidy(lm_robust(DV_Expire_Scale2 ~ Condition_Venezuela + 
  RespRace + RespGender + RespAge + RespEducation3, data = Dem_df))))
(lm_Expire_Rep <- as_tibble(broom::tidy(lm_robust(DV_Expire_Scale2~ Condition_Venezuela + 
  RespRace + RespGender + RespAge + RespEducation3, data = Rep_df))))

lm_Expire_Dem$Group <- "Democratic\nRespondents"
lm_Expire_Rep$Group <- "Republican\nRespondents"

lm_Expire_All <- bind_rows(lm_Expire_Dem, lm_Expire_Rep)
lm_Expire_All <- lm_Expire_All %>%
  filter(term == "Condition_VenezuelaTreat Venezuela")

lm_Expire_All$Group <- factor(lm_Expire_All$Group, levels = c("Republican\nRespondents", "Democratic\nRespondents"))

(Expire_Plot <- ggplot(lm_Expire_All, aes(x = estimate, y = Group)) + 
    geom_errorbarh(aes(xmin = conf.low, xmax = conf.high, color = Group),   
                   height = 0.2, position = position_dodge(width = dodge_width)) +  
    geom_point(aes(color = Group, shape = Group), size = 4, position = position_dodge(width = dodge_width)) +  
    scale_color_manual(values = c("Democratic\nRespondents" = "blue", "Republican\nRespondents" = "red")) +  
    scale_shape_manual(values = c("Democratic\nRespondents" = 16, "Republican\nRespondents" = 15)) +  
    theme_minimal() +
    scale_x_continuous(limits = c(-0.25, 0.25), breaks = seq(-0.25, 0.25, by = 0.1)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
    theme_minimal() +
    labs(x = "Effect of Information Treatment", 
         y = NULL,
         title = "Panel A: Support for TPS Expiration") +
    theme(
      text = element_text(family = "Garamond"),
      plot.title = element_text(hjust = 0.5, size = 17),
      axis.text.y = element_text(size = 15), 
      axis.title.y = element_text(size = 16),  
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 16) 
    ) + 
    theme(
      legend.position = "none",
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(colour = "black", fill = NA, size = 1)))

## College -----
(lm_College_Dem <- as_tibble(broom::tidy(lm_robust(DV_College ~ Condition_Venezuela +
  RespRace + RespGender + RespAge + RespEducation3, data = Dem_df))))
(lm_College_Rep <- as_tibble(broom::tidy(lm_robust(DV_College ~ Condition_Venezuela + 
  RespRace + RespGender + RespAge + RespEducation3, data = Rep_df))))

lm_College_Dem$Group <- "Democratic\nRespondents"
lm_College_Rep$Group <- "Republican\nRespondents"

lm_College_All <- bind_rows(lm_College_Dem, lm_College_Rep)
lm_College_All <- lm_College_All %>%
  filter(term == "Condition_VenezuelaTreat Venezuela")

lm_College_All$Group <- factor(lm_College_All$Group, levels = c("Republican\nRespondents", "Democratic\nRespondents"))

(College_Plot <- ggplot(lm_College_All, aes(x = estimate, y = Group)) + 
    geom_errorbarh(aes(xmin = conf.low, xmax = conf.high, color = Group),   
                   height = 0.2, position = position_dodge(width = dodge_width)) +  
    geom_point(aes(color = Group, shape = Group), size = 4, position = position_dodge(width = dodge_width)) +  
    scale_color_manual(values = c("Democratic\nRespondents" = "blue", "Republican\nRespondents" = "red")) +  
    scale_shape_manual(values = c("Democratic\nRespondents" = 16, "Republican\nRespondents" = 15)) +  
    theme_minimal() +
    scale_x_continuous(limits = c(-0.25, 0.25), breaks = seq(-0.25, 0.25, by = 0.1)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
    theme_minimal() +
    labs(x = "Effect of Information Treatment", 
         y = NULL,
         title = "Panel B: Support for Financial Aid for College") +
    theme(
      text = element_text(family = "Garamond"),
      plot.title = element_text(hjust = 0.5, size = 17),
      axis.text.y = element_text(size = 15), 
      axis.title.y = element_text(size = 16),  
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 16) 
    ) + 
    theme(
      legend.position = "none",
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(colour = "black", fill = NA, size = 1)))

## Figure 9 -----
Figure9 <- grid.arrange(Expire_Plot, College_Plot, ncol = 2)
ggsave("Figure9.png", plot = Figure9, width = 30, height = 22, units = "cm")

# ******************** ----
# Figure 10 -----
# Descriptive check first:
wide_df |> group_by(RespParty, Condition_Venezuela) |> 
  summarize(N = n(), 
            mean = mean(DV_Legal))

(lm_Legal_Dem <- as_tibble(broom::tidy(lm_robust(DV_Legal ~ Condition_Venezuela 
  + RespRace + RespGender + RespAge + RespEducation3, data = Dem_df))))
(lm_Legal_Rep <- as_tibble(broom::tidy(lm_robust(DV_Legal ~ Condition_Venezuela 
  + RespRace + RespGender + RespAge + RespEducation3, data = Rep_df)))) 

lm_Legal_Dem$Group <- "Democratic\nRespondents"
lm_Legal_Rep$Group <- "Republican\nRespondents"

lm_Legal_All <- bind_rows(lm_Legal_Dem, lm_Legal_Rep)
lm_Legal_All <- lm_Legal_All %>%
  filter(term == "Condition_VenezuelaTreat Venezuela")

lm_Legal_All$Group <- factor(lm_Legal_All$Group, levels = c("Republican\nRespondents", "Democratic\nRespondents"))

(Legality_Plot <- ggplot(lm_Legal_All, aes(x = estimate, y = Group)) + 
    geom_errorbarh(aes(xmin = conf.low, xmax = conf.high, color = Group),   
                   height = 0.2, position = position_dodge(width = dodge_width)) +  
    geom_point(aes(color = Group, shape = Group), size = 4, position = position_dodge(width = dodge_width)) +  
    scale_color_manual(values = c("Democratic\nRespondents" = "blue", "Republican\nRespondents" = "red")) +  
    scale_shape_manual(values = c("Democratic\nRespondents" = 16, "Republican\nRespondents" = 15)) +  
    theme_minimal() +
    scale_x_continuous(limits = c(-0.5, 0.5), breaks = seq(-0.5, 0.5, by = 0.1)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
    theme_minimal() +
    labs(x = "Effect of Information Treatment", 
         y = NULL) +
    theme(
      text = element_text(family = "Garamond"),
      axis.text.y = element_text(size = 15), 
      axis.title.y = element_text(size = 16),  
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 16) 
    ) + 
    theme(
      legend.position = "none",
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(colour = "black", fill = NA, size = 1)))

Figure10 <- grid.arrange(Legality_Plot, ncol = 1)
ggsave("Figure10.png", plot = Figure10, width = 30, height = 22, units = "cm")

# ******************** ----
# Files for Publication ----
## Figure 7 ----
Figure7_eps <- Admit_Dem_Plot + Admit_Rep_Plot +
  plot_layout(ncol = 2) & 
  theme(text = element_text(family = "Garamond"))
ggsave("fig. 7.eps", plot = Figure7_eps, width = 30, height = 22, units = "cm", dpi = 300)

## Figure 8 ----
Figure8_eps <- PercentagePlot + PreferencePlot +
  plot_layout(ncol = 2) & 
  theme(text = element_text(family = "Garamond"))
ggsave("fig. 8.eps", plot = Figure8_eps, width = 30, height = 22, units = "cm", dpi = 300)

## Figure 9 ----
Figure9_eps <- Expire_Plot + College_Plot +
  plot_layout(ncol = 2) & 
  theme(text = element_text(family = "Garamond"))
ggsave("fig. 9.eps", plot = Figure9_eps, width = 30, height = 22, units = "cm", dpi = 300)

## Figure 10 ----
Figure10_eps <- Legality_Plot +
  plot_layout(ncol = 1) & 
  theme(text = element_text(family = "Garamond"))
ggsave("fig. 10.eps", plot = Figure10_eps, width = 30, height = 22, units = "cm", dpi = 300)


# ******************** ----
# Appendix K: Marginal Means ----
## Dem ----
Admit_Dem_MM <- mm(Admit_Dem_df <- Admit_Dem_df, F1, id = ~ ResponseId)
(Admit_Dem_MM_Plot <- plot(Admit_Dem_MM, feature_headers = FALSE) + 
    ggtitle("Panel A: Democratic Respondents") + 
    theme(axis.text.x = element_text(size = 13)) + 
    theme(axis.text.y = element_text(size = 13)) +
    ggplot2::facet_wrap(~feature, ncol = 1L,
                        scales = "free_y", strip.position = "right") + 
    theme(legend.title = element_blank()) +     
    theme(axis.title.x = element_text(size = 12)) +
    theme(strip.text = element_blank()) +
    theme(plot.title = element_text(size = 16, hjust = 0.5)) +
    geom_point(size = 3) +
    guides(colour = 'none') +
    scale_x_continuous(limits = c(2, 6), breaks = seq(2, 6, by = 0.5)))

## Rep ----
Admit_Rep_MM <- mm(Admit_Rep_df, F1, id = ~ ResponseId)
(Admit_Rep_MM_Plot <- plot(Admit_Rep_MM, feature_headers = FALSE) + 
    ggtitle("Panel B: Republican Respondents") + 
    theme(axis.text.x = element_text(size = 13)) + 
    theme(axis.text.y = element_text(size = 13)) +
    ggplot2::facet_wrap(~feature, ncol = 1L,
                        scales = "free_y", strip.position = "right") + 
    theme(legend.title = element_blank()) +     
    theme(axis.title.x = element_text(size = 12)) +
    theme(strip.text = element_blank()) +
    theme(plot.title = element_text(size = 16, hjust = 0.5)) +
    geom_point(size = 3) +
    guides(colour = 'none') +
    scale_x_continuous(limits = c(2, 6), breaks = seq(2, 6, by = 0.5)))

# Appendix K ----
AppendixK <- grid.arrange(Admit_Dem_MM_Plot, Admit_Rep_MM_Plot, ncol = 2)
ggsave("AppendixK.png", plot = AppendixK, width = 30, height = 22, units = "cm")

# ******************** ----
# Appendix L: Citizens vs. Noncitizens ----
CitizenConjoint_df <- long_df |> filter(Condition_Conjoint == "Citizen")
NoCitizenConjoint_df <- long_df |> filter(Condition_Conjoint == "NoCitizen")

CitizenConjoint_Dem_df <- CitizenConjoint_df |> filter(RespParty == "Democrat")
CitizenConjoint_Rep_df <- CitizenConjoint_df |> filter(RespParty == "Republican")

NoCitizenConjoint_Dem_df <- NoCitizenConjoint_df |> filter(RespParty == "Democrat")
NoCitizenConjoint_Rep_df <- NoCitizenConjoint_df |> filter(RespParty == "Republican")

CitizenConjoint_Dem <- amce(CitizenConjoint_Dem_df, F1, id = ~ ResponseId)
NoCitizenConjoint_Dem <- amce(NoCitizenConjoint_Dem_df, F1, id = ~ ResponseId)
CitizenConjoint_Dem_Party <- CitizenConjoint_Dem |> filter(feature == "Party")
NoCitizenConjoint_Dem_Party <- NoCitizenConjoint_Dem |> filter(feature == "Party")

MMCitizenConjoint_Rep <- mm(CitizenConjoint_Rep_df, F1, id = ~ ResponseId)
NoCitizenConjoint_Rep <- amce(NoCitizenConjoint_Rep_df, F1, id = ~ ResponseId)

CitizenConjoint_Rep_df2 <- CitizenConjoint_Rep_df
CitizenConjoint_Rep_df2$Party <- relevel(factor(CitizenConjoint_Rep_df2$Party), ref = "Most Democrats")

NoCitizenConjoint_Rep_df2 <- NoCitizenConjoint_Rep_df
NoCitizenConjoint_Rep_df2$Party <- relevel(factor(NoCitizenConjoint_Rep_df2$Party), ref = "Most Democrats")

CitizenConjoint_Rep2 <- amce(CitizenConjoint_Rep_df2, F1, id = ~ ResponseId)
NoCitizenConjoint_Rep2 <- amce(NoCitizenConjoint_Rep_df2, F1, id = ~ ResponseId)

CitizenConjoint_Rep_Party <- CitizenConjoint_Rep2 |> filter(feature == "Party")
NoCitizenConjoint_Rep_Party <- NoCitizenConjoint_Rep2 |> filter(feature == "Party")

# Remove the "No politics" category" 
# Note this is an optional step.
CitizenConjoint_Dem_Party <- CitizenConjoint_Dem_Party |> filter(level != "Most No Politics")
NoCitizenConjoint_Dem_Party <- NoCitizenConjoint_Dem_Party |> filter(level != "Most No Politics")
CitizenConjoint_Rep_Party <- CitizenConjoint_Rep_Party |> filter(level != "Most No Politics")
NoCitizenConjoint_Rep_Party <- NoCitizenConjoint_Rep_Party |> filter(level != "Most No Politics")

# Re-label categories
CitizenConjoint_Dem_Party$level <- as.character(CitizenConjoint_Dem_Party$level)
NoCitizenConjoint_Dem_Party$level <- as.character(NoCitizenConjoint_Dem_Party$level)
CitizenConjoint_Rep_Party$level <- as.character(CitizenConjoint_Rep_Party$level)
NoCitizenConjoint_Rep_Party$level <- as.character(NoCitizenConjoint_Rep_Party$level)

CitizenConjoint_Dem_Party$level[CitizenConjoint_Dem_Party$level == "Most Democrats"] <- "Politically Aligned Future Citizens"
CitizenConjoint_Dem_Party$level[CitizenConjoint_Dem_Party$level == "Most Republicans"] <- "Politically Misaligned Future Citizens"
NoCitizenConjoint_Dem_Party$level[NoCitizenConjoint_Dem_Party$level == "Most Democrats"] <- "Politically Aligned Future Noncitizens"
NoCitizenConjoint_Dem_Party$level[NoCitizenConjoint_Dem_Party$level == "Most Republicans"] <- "Politically Misaligned Future Noncitizens"
CitizenConjoint_Rep_Party$level[CitizenConjoint_Rep_Party$level == "Most Democrats"] <- "Politically Misaligned Future Citizens"
CitizenConjoint_Rep_Party$level[CitizenConjoint_Rep_Party$level == "Most Republicans"] <- "Politically Aligned Future Citizens"
NoCitizenConjoint_Rep_Party$level[NoCitizenConjoint_Rep_Party$level == "Most Democrats"] <- "Politically Misaligned Future Noncitizens"
NoCitizenConjoint_Rep_Party$level[NoCitizenConjoint_Rep_Party$level == "Most Republicans"] <- "Politically Aligned Future Noncitizens"

CitizenConjoint_Dem_Party$level <- factor(CitizenConjoint_Dem_Party$level, levels = c("Politically Misaligned Future Citizens", "Politically Aligned Future Citizens"))
NoCitizenConjoint_Dem_Party$level <- factor(NoCitizenConjoint_Dem_Party$level, levels = c("Politically Misaligned Future Noncitizens", "Politically Aligned Future Noncitizens"))
CitizenConjoint_Rep_Party$level <- factor(CitizenConjoint_Rep_Party$level, levels = c("Politically Misaligned Future Citizens", "Politically Aligned Future Citizens"))
NoCitizenConjoint_Rep_Party$level <- factor(NoCitizenConjoint_Rep_Party$level, levels = c("Politically Misaligned Future Noncitizens", "Politically Aligned Future Noncitizens"))

custom_labels_conjoint <- c(
  "Politically Misaligned Future Citizens" = "Politically Misaligned\nFuture Citizens",
  "Politically Aligned Future Citizens" = "Politically Aligned\nFuture Citizens"
)

custom_labels_conjoint2 <- c(
  "Politically Aligned Future Noncitizens" = "Politically Aligned\nFuture Noncitizens",
  "Politically Misaligned Future Noncitizens" = "Politically Misaligned\nFuture Noncitizens"
)


## Citizens (Dem) ----
(CitizenConjoint_Dem_Party_Plot <- ggplot(CitizenConjoint_Dem_Party, aes(x = estimate, y = level)) +
   geom_errorbar(aes(xmin = lower, xmax = upper), color = "blue", width = 0.2) + 
   geom_point(size = 3, color = "blue", shape = 16) + 
   facet_wrap(~feature, ncol = 1L, scales = "free_y", strip.position = "right") +
   labs(title = "Panel A1: Democrats Evaluating Future Citizens",
        x = NULL,
        y = NULL) +
   geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
   theme_minimal() +
   theme(
     axis.text.x = element_text(size = 13),
     axis.text.y = element_text(size = 13),
     strip.text = element_blank(),
     plot.title = element_text(size = 16, hjust = 0.5),
   ) +
   theme(
     panel.border = element_rect(colour = "black", fill = NA, size = 1)) +
   scale_x_continuous(limits = c(-2, 2), breaks = seq(-2, 2, by = 0.5)) +
   scale_y_discrete(labels = custom_labels_conjoint))

## Noncitizens (Dem) ----
(NoCitizenConjoint_Dem_Party_Plot <- ggplot(NoCitizenConjoint_Dem_Party, aes(x = estimate, y = level)) +
   geom_errorbar(aes(xmin = lower, xmax = upper), color = "blue", width = 0.2) + 
   geom_point(size = 3, color = "blue", shape = 16) +
   facet_wrap(~feature, ncol = 1L, scales = "free_y", strip.position = "right") +
   labs(title = "Panel A2: Democrats Evaluating Future Noncitizens",
        x = NULL,
        y = NULL) +
   geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
   theme_minimal() +
   theme(
     axis.text.x = element_text(size = 13),
     axis.text.y = element_text(size = 13),
     strip.text = element_blank(),
     plot.title = element_text(size = 16, hjust = 0.5) 
   ) +
   theme(
     panel.border = element_rect(colour = "black", fill = NA, size = 1)) +
   scale_x_continuous(limits = c(-2, 2), breaks = seq(-2, 2, by = 0.5)) +
   scale_y_discrete(labels = custom_labels_conjoint2))

## Citizens (Rep) ----
(CitizenConjoint_Rep_Party_Plot <- ggplot(CitizenConjoint_Rep_Party, aes(x = estimate, y = level)) +
   geom_errorbar(aes(xmin = lower, xmax = upper), color = "red", width = 0.2) +
   geom_point(size = 3, color = "red", shape = 15) +
   facet_wrap(~feature, ncol = 1L, scales = "free_y", strip.position = "right") +
   labs(title = "Panel B1: Republicans Evaluating Future Citizens",
        x = NULL,
        y = NULL) +
   geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
   theme_minimal() +
   theme(
     axis.text.x = element_text(size = 13),
     axis.text.y = element_text(size = 13),
     strip.text = element_blank(),
     plot.title = element_text(size = 16, hjust = 0.5),
   ) +
   theme(
     panel.border = element_rect(colour = "black", fill = NA, size = 1)) +
   scale_x_continuous(limits = c(-2, 2), breaks = seq(-2, 2, by = 0.5)) +
   scale_y_discrete(labels = custom_labels_conjoint))

## Noncitizens (Rep) ----
(NoCitizenConjoint_Rep_Party_Plot <- ggplot(NoCitizenConjoint_Rep_Party, aes(x = estimate, y = level)) +
   geom_errorbar(aes(xmin = lower, xmax = upper), color = "red", width = 0.2) +
   geom_point(size = 3, color = "red", shape = 15) + 
   facet_wrap(~feature, ncol = 1L, scales = "free_y", strip.position = "right") +
   labs(title = "Panel B2: Republican Evaluating Future Noncitizens",
        x = NULL,
        y = NULL) +
   geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
   theme_minimal() +
   theme(
     axis.text.x = element_text(size = 13),
     axis.text.y = element_text(size = 13),
     strip.text = element_blank(),
     plot.title = element_text(size = 16, hjust = 0.5),
   ) +
   theme(
     panel.border = element_rect(colour = "black", fill = NA, size = 1)) +
   scale_x_continuous(limits = c(-2, 2), breaks = seq(-2, 2, by = 0.5)) +
   scale_y_discrete(labels = custom_labels_conjoint2))

## Appendix L ----
AppendixL <- grid.arrange(CitizenConjoint_Dem_Party_Plot, NoCitizenConjoint_Dem_Party_Plot,
                         CitizenConjoint_Rep_Party_Plot, NoCitizenConjoint_Rep_Party_Plot, 
                         ncol = 2, nrow = 2)
ggsave("AppendixL.png", plot = AppendixL, width = 37, height = 22, units = "cm")

# ******************** ----
# Appendix M1: Replicate Figure 8 ----
(lm_Choose <- wide_df |> 
   group_by(RespParty2) |> 
   do(tidy(lm_robust(
     DV_Choose ~ 1, data = .
   ))))

lm_Choose <- lm_Choose |> filter(!RespParty2 == "Independent")

lm_Choose$Party <- lm_Choose$RespParty2
lm_Choose$Party <- factor(lm_Choose$Party, levels = c("Republican", "Democrat"))

dodge_width <- 0.4
custom_labels <- c("61%", "51%")

(AppendixM1A <- ggplot(lm_Choose, aes(x = estimate, y = Party)) + 
    geom_errorbarh(aes(xmin = conf.low, xmax = conf.high, color = Party),   
                   height = 0.2, position = position_dodge(width = dodge_width)) +  
    geom_point(aes(color = Party, shape = Party), size = 4, position = position_dodge(width = dodge_width)) +  
    scale_color_manual(values = c("Democrat" = "blue", "Republican" = "red")) +  
    scale_shape_manual(values = c("Democrat" = 16, "Republican" = 15)) +
    theme_minimal() +
    scale_x_continuous(limits = c(0.2, 0.8), breaks = seq(0.2, 0.8, by = 0.2)) +
    geom_text(data = lm_Choose, aes(x = estimate, y = Party, label = custom_labels), 
              position = position_dodge(width = 0.5), vjust = -1.8, size = 5, color = "black") +
    theme_minimal() +
    labs(x = "Proportion Prioritizing Political Alignment", 
         y = "Respondent Party Identification",
         title = "Panel A: Selection Choice") +
    theme(
      plot.title = element_text(hjust = 0.5, size = 16),
      axis.text.y = element_text(size = 14), 
      axis.title.y = element_text(size = 14),
      axis.text.y.right = element_text(size = 12), 
      axis.title.y.right = element_text(size = 14),
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 14)
    ) + 
    theme(
      legend.position = "none",
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(colour = "black", fill = NA, size = 1)))

## Rating
(lm_Diff <- wide_df |> 
   group_by(RespParty2) |> 
   do(tidy(lm_robust(
     DV_Diff ~ 1, data = .
   ))))

lm_Diff <- lm_Diff |> filter(!RespParty2 == "Independent")

lm_Diff$Party <- lm_Choose$RespParty2
lm_Diff$Party <- factor(lm_Choose$Party, levels = c("Republican", "Democrat"))

(AppendixM1B <- ggplot(lm_Diff, aes(x = estimate, y = Party)) + 
    geom_errorbarh(aes(xmin = conf.low, xmax = conf.high, color = Party),   
                   height = 0.2, position = position_dodge(width = dodge_width)) +  
    geom_point(aes(color = Party, shape = Party), size = 4, position = position_dodge(width = dodge_width)) +  
    scale_color_manual(values = c("Democrat" = "blue", "Republican" = "red")) +  
    scale_shape_manual(values = c("Democrat" = 16, "Republican" = 15)) +  
    theme_minimal() +
    scale_x_continuous(limits = c(-0.5, 1.5), breaks = seq(-0.5, 1.5, by = 0.5)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
    theme_minimal() +
    labs(x = "Rating Advantage", 
         y = NULL,
         title = "Panel B: Rating Advantage") +
    theme(
      plot.title = element_text(hjust = 0.5, size = 16),
      axis.text.y = element_text(size = 14), 
      axis.title.y = element_text(size = 14),  
      axis.text.y.right = element_text(size = 12), 
      axis.title.y.right = element_text(size = 14),
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 14) 
    ) + 
    theme(
      legend.position = "none",
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(colour = "black", fill = NA, size = 1)))

## AppendixM1 ----
AppendixM1 <- grid.arrange(AppendixM1A, AppendixM1B, ncol = 2)
ggsave("AppendixM1.png", plot = AppendixM1, width = 30, height = 22, units = "cm")


# ******************** ----
# Appendix M2: Replicate Figure 9 -----
(lm_Expire_Dem <- as_tibble(broom::tidy(lm_robust(DV_Expire_Scale2 ~ Condition_Venezuela + 
  RespRace + RespGender + RespAge + RespEducation3, data = Dem_df2))))
(lm_Expire_Rep <- as_tibble(broom::tidy(lm_robust(DV_Expire_Scale2~ Condition_Venezuela + 
  RespRace + RespGender + RespAge + RespEducation3, data = Rep_df2))))

lm_Expire_Dem$Group <- "Democrat"
lm_Expire_Rep$Group <- "Republican"

lm_Expire_All <- bind_rows(lm_Expire_Dem, lm_Expire_Rep)
lm_Expire_All <- lm_Expire_All %>%
  filter(term == "Condition_VenezuelaTreat Venezuela")

lm_Expire_All$Group <- factor(lm_Expire_All$Group, levels = c("Republican", "Democrat"))

(M2A <- ggplot(lm_Expire_All, aes(x = estimate, y = Group)) + 
    geom_errorbarh(aes(xmin = conf.low, xmax = conf.high, color = Group),   
                   height = 0.2, position = position_dodge(width = dodge_width)) +  
    geom_point(aes(color = Group, shape = Group), size = 4, position = position_dodge(width = dodge_width)) +  
    scale_color_manual(values = c("Democrat" = "blue", "Republican" = "red")) +  
    scale_shape_manual(values = c("Democrat" = 16, "Republican" = 15)) +  
    theme_minimal() +
    scale_x_continuous(limits = c(-0.25, 0.25), breaks = seq(-0.25, 0.25, by = 0.1)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
    theme_minimal() +
    labs(x = "Effect of Information Treatment", 
         y = NULL,
         title = "Panel A: Support for TPS Expiration") +
    theme(
      plot.title = element_text(hjust = 0.5, size = 16),
      axis.text.y = element_text(size = 14), 
      axis.title.y = element_text(size = 14),  
      axis.text.y.right = element_text(size = 12), 
      axis.title.y.right = element_text(size = 14),
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 14) 
    ) + 
    theme(
      legend.position = "none",
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(colour = "black", fill = NA, size = 1)))

(lm_College_Dem <- as_tibble(broom::tidy(lm_robust(DV_College ~ Condition_Venezuela +
  RespRace + RespGender + RespAge + RespEducation3, data = Dem_df2))))
(lm_College_Rep <- as_tibble(broom::tidy(lm_robust(DV_College ~ Condition_Venezuela + 
  RespRace + RespGender + RespAge + RespEducation3, data = Rep_df2))))

lm_College_Dem$Group <- "Democrat"
lm_College_Rep$Group <- "Republican"

lm_College_All <- bind_rows(lm_College_Dem, lm_College_Rep)
lm_College_All <- lm_College_All %>%
  filter(term == "Condition_VenezuelaTreat Venezuela")

lm_College_All$Group <- factor(lm_College_All$Group, levels = c("Republican", "Democrat"))

(M2B <- ggplot(lm_College_All, aes(x = estimate, y = Group)) + 
    geom_errorbarh(aes(xmin = conf.low, xmax = conf.high, color = Group),   
                   height = 0.2, position = position_dodge(width = dodge_width)) +  
    geom_point(aes(color = Group, shape = Group), size = 4, position = position_dodge(width = dodge_width)) +  
    scale_color_manual(values = c("Democrat" = "blue", "Republican" = "red")) +  
    scale_shape_manual(values = c("Democrat" = 16, "Republican" = 15)) +  
    theme_minimal() +
    scale_x_continuous(limits = c(-0.25, 0.25), breaks = seq(-0.25, 0.25, by = 0.1)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
    theme_minimal() +
    labs(x = "Effect of Information Treatment", 
         y = NULL,
         title = "Panel B: Support for Financial Aid for College") +
    theme(
      plot.title = element_text(hjust = 0.5, size = 16),
      axis.text.y = element_text(size = 14), 
      axis.title.y = element_text(size = 14),  
      axis.text.y.right = element_text(size = 12), 
      axis.title.y.right = element_text(size = 14),
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 14) 
    ) + 
    theme(
      legend.position = "none",
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(colour = "black", fill = NA, size = 1)))

# Appendix M2 -----
AppendixM2 <- grid.arrange(M2A, M2B, ncol = 2)
ggsave("AppendixM2.png", plot = AppendixM2, width = 30, height = 22, units = "cm")

# ******************** ----
# Appendix M3: Replicate Figure 10 -----
(lm_Legal_Dem <- as_tibble(broom::tidy(lm_robust(DV_Legal ~ Condition_Venezuela 
  + RespRace + RespGender + RespAge + RespEducation3, data = Dem_df2))))
(lm_Legal_Rep <- as_tibble(broom::tidy(lm_robust(DV_Legal ~ Condition_Venezuela 
  + RespRace + RespGender + RespAge + RespEducation3, data = Rep_df2)))) 

lm_Legal_Dem$Group <- "Democrat"
lm_Legal_Rep$Group <- "Republican"

lm_Legal_All <- bind_rows(lm_Legal_Dem, lm_Legal_Rep)
lm_Legal_All <- lm_Legal_All %>%
  filter(term == "Condition_VenezuelaTreat Venezuela")

lm_Legal_All$Group <- factor(lm_Legal_All$Group, levels = c("Republican", "Democrat"))

(AppendixM3 <- ggplot(lm_Legal_All, aes(x = estimate, y = Group)) + 
    geom_errorbarh(aes(xmin = conf.low, xmax = conf.high, color = Group),   
                   height = 0.2, position = position_dodge(width = dodge_width)) +  
    geom_point(aes(color = Group, shape = Group), size = 4, position = position_dodge(width = dodge_width)) +  
    scale_color_manual(values = c("Democrat" = "blue", "Republican" = "red")) +  
    scale_shape_manual(values = c("Democrat" = 16, "Republican" = 15)) +  
    theme_minimal() +
    scale_x_continuous(limits = c(-0.5, 0.5), breaks = seq(-0.5, 0.5, by = 0.1)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
    theme_minimal() +
    labs(x = "Effect of Information Treatment", 
         y = NULL,
         title = NULL) +
    theme(
      plot.title = element_text(hjust = 0.5, size = 16),
      axis.text.y = element_text(size = 14), 
      axis.title.y = element_text(size = 14),  
      axis.text.y.right = element_text(size = 12), 
      axis.title.y.right = element_text(size = 14),
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 14) 
    ) + 
    theme(
      legend.position = "none",
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(colour = "black", fill = NA, size = 1)))

# Appendix M3 -----
AppendixM32 <- grid.arrange(AppendixM3, ncol = 1)
ggsave("AppendixM3.png", plot = AppendixM32, width = 30, height = 22, units = "cm")
