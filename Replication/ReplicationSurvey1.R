# Red and Blue Immigrants Replication

# CONTEXT ----
# This is the replication R file for the first survey.

# ******************** ----
# PACKAGES ----
library(tidyverse)
library(estimatr)
library(gridExtra) 
library(openxlsx) 
library(showtext)
library(patchwork)

font_add_google("EB Garamond", "Garamond") 
showtext_auto()

# ******************** ----
# DATA ----
df <- read.csv("survey1.csv")

# ******************** ----
# Subgroup dfs ----
rep_only_df <- df |> filter(RespParty == "Republican")
dem_only_df <- df |> filter(RespParty == "Democrat")

harris_only_df <- df |> filter(Resp2024Vote == "Kamala Harris")
trump_only_df <- df |> filter(Resp2024Vote == "Donald Trump")

culturelib_df <- df |> filter(RespPolicy_Gender2 == "CultureLib")
culturecon_df <- df |> filter(RespPolicy_Gender2 == "CultureCon")

econlib_df <- df |> filter(RespPolicy_Welfare2 == "EconLib")
econcon_df <- df |> filter(RespPolicy_Welfare2 == "EconCon")

rep_only_df$Treatment_Hypo <- factor(rep_only_df$Treatment_Hypo, 
  levels = c("100_D_0_R", "75_D_25_R", "50_D_50_R", "25_D_75_R", "0_D_100_R"))

# ******************** ----
# Figure 2 ----
## Democrat Resp----
group_columns <- c("Party_American2","Party_Immigrant2", "Party_Mexican2", 
                   "Party_Chinese2", "Party_Indian2", "Party_German2",
                   "Party_Cuban2", "Party_Russian2", "Party_Muslim2",
                   "Party_African2", "Party_Border2")

results <- data.frame(
  Group = character(),
  Dem_Mean = numeric(),
  Rep_Mean = numeric(),
  Difference = numeric(),
  Dem_SE = numeric(),
  Rep_SE = numeric(),
  Diff_SE = numeric(),
  Dem_Lower_CI = numeric(),
  Dem_Upper_CI = numeric(),
  Rep_Lower_CI = numeric(),
  Rep_Upper_CI = numeric(),
  Diff_Lower_CI = numeric(),
  Diff_Upper_CI = numeric(),
  stringsAsFactors = FALSE
)

z_value <- 1.96

for (group_col in group_columns) {
  dem_col <- paste0(group_col, "B_Dem")
  rep_col <- paste0(group_col, "B_Rep")
  ind_col <- paste0(group_col, "B_Ind")
  
  dem_only_df <- dem_only_df %>%
    mutate(!!dem_col := ifelse(!!sym(group_col) %in% c(1, 2, 3), 1, 0),
           !!rep_col := ifelse(!!sym(group_col) %in% c(5, 6, 7), 1, 0),
           !!ind_col := ifelse(!!sym(group_col) %in% c(4), 1, 0))
  
  valid_dem_only_df <- dem_only_df %>%
    filter((!!sym(dem_col) == 1) | (!!sym(rep_col) == 1) | (!!sym(ind_col) == 1))
  
  mean_dem <- mean(valid_dem_only_df[[dem_col]], na.rm = TRUE)
  mean_rep <- mean(valid_dem_only_df[[rep_col]], na.rm = TRUE)
  se_dem <- sd(valid_dem_only_df[[dem_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_dem_only_df[[dem_col]])))
  se_rep <- sd(valid_dem_only_df[[rep_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_dem_only_df[[rep_col]])))
  
  difference <- mean_rep - mean_dem 
  se_diff <- sqrt(se_dem^2 + se_rep^2)
  
  dem_lower_ci <- mean_dem - z_value * se_dem
  dem_upper_ci <- mean_dem + z_value * se_dem
  rep_lower_ci <- mean_rep - z_value * se_rep
  rep_upper_ci <- mean_rep + z_value * se_rep
  diff_lower_ci <- difference - z_value * se_diff
  diff_upper_ci <- difference + z_value * se_diff
  
  results <- results %>%
    add_row(Group = group_col,
            Dem_Mean = mean_dem, Rep_Mean = mean_rep, Difference = difference,
            Dem_SE = se_dem, Rep_SE = se_rep, Diff_SE = se_diff,
            Dem_Lower_CI = dem_lower_ci, Dem_Upper_CI = dem_upper_ci,
            Rep_Lower_CI = rep_lower_ci, Rep_Upper_CI = rep_upper_ci,
            Diff_Lower_CI = diff_lower_ci, Diff_Upper_CI = diff_upper_ci)
}

results$Group[results$Group == "Party_American2"] <- "Party_Most\nAmericans2"
results$Group[results$Group == "Party_Immigrant2"] <- "Party_Immigrants\n(in general)2"

results <- results %>%
  arrange(Difference)

# Double-check values are consistent using Mexican as example:
results
total_responses <- sum(!is.na(dem_only_df$Party_Mexican2))
prop_1_2_3 <- sum(dem_only_df$Party_Mexican2 %in% c(1, 2, 3), na.rm = TRUE) / total_responses
prop_5_6_7 <- sum(dem_only_df$Party_Mexican2 %in% c(5, 6, 7), na.rm = TRUE) / total_responses
prop_1_2_3
prop_5_6_7

results <- results %>%
  arrange(rev(Difference)) %>%
  mutate(Group = factor(Group, levels = rev(Group)))

results$Group <- gsub("Party_", "", results$Group)
results$Group <- gsub("2", "", results$Group)

results <- results %>%
  mutate(Dem_Mean2 = -Dem_Mean)

results_melted <- results %>%
  dplyr::select(Group, Rep_Mean, Dem_Mean, Rep_Lower_CI, Rep_Upper_CI, Dem_Lower_CI, Dem_Upper_CI) %>%
  pivot_longer(cols = c(Rep_Mean, Dem_Mean),
               names_to = "variable",
               values_to = "Mean") %>%
  mutate(
    Lower_CI = ifelse(variable == "Rep_Mean", Rep_Lower_CI, Dem_Lower_CI),
    Upper_CI = ifelse(variable == "Rep_Mean", Rep_Upper_CI, Dem_Upper_CI)
  ) %>%
  dplyr::select(Group, variable, Mean, Lower_CI, Upper_CI)

print(results_melted, n = 30)

results_melted$Group <- factor(results_melted$Group, levels = unique(results$Group))

results_melted <- results_melted %>%
  mutate(value = ifelse(variable == "Dem_Mean", -Mean, Mean))
results_melted <- results_melted %>%
  mutate(Lower_CI2 = ifelse(variable == "Dem_Mean", -Lower_CI, Lower_CI))
results_melted <- results_melted %>%
  mutate(Upper_CI2 = ifelse(variable == "Dem_Mean", -Upper_CI, Upper_CI))

republican_label <- "<--- Perceived Democrat" 
democrat_label <- "Perceived Republican --->"

breaks <- scales::rescale(c(0.25, 0.75), from = c(0, 1), to = range(c(-0.8, 0.8)))

custom_labels_dem <- c("52%", "28%", "33%", "39%",
                       "35%", "50%", "25%", "44%",
                       "27%", "50%", "25%", "50%",
                       "20%", "69%", "14%", "68%",
                       "9%", "68%", "9%", "74%",
                       "9%", "77%")  


# Plot
(PerceivedParty_Democrats <- ggplot() +
    geom_bar(data = results_melted, aes(x = Group, y = value, fill = variable), 
             stat = "identity", width = 0.6) +
    geom_errorbar(data = results_melted, aes(x = Group, ymin = Lower_CI2, ymax = Upper_CI2),
                  position = position_dodge(width = 1), width = 0.1) +
    scale_fill_manual(values = c("Rep_Mean" = "red", "Dem_Mean" = "blue"),
                      labels = c("Rep_Mean" = "Republican", "Dem_Mean" = "Democrat")) +
    geom_point(data = results, aes(x = Group, y = Difference), color = "black", size = 4, shape = 18) +
    geom_point(data = results, aes(x = Group, y = Rep_Mean), color = "black", size = 4, shape = 22, fill = "red") +
    geom_point(data = results, aes(x = Group, y = Dem_Mean2), color = "black", size = 4, shape = 21, fill = "blue") +
    geom_line(data = results, aes(x = Group, y = Difference, group = 1), 
              color = "black", linetype = "dashed") +
    labs(title = "Panel A: Democratic Respondents",
         x = NULL,
         y = "Perceived Future Party Affiliation") +
    coord_flip() +
    theme_minimal() +
    scale_y_continuous(limits = c(-0.8, 0.8), 
                       breaks = seq(-0.8, 0.8, by = 0.2),
                       sec.axis = sec_axis(~ ., 
                                           breaks = breaks, 
                                           labels = c(republican_label, democrat_label))) +
    geom_text(data = results_melted, aes(x = Group, y = value, label = custom_labels_dem), 
              position = position_dodge(width = 0.5), vjust = -1.8, size = 5, color = "black", family = "Garamond") +
    theme(axis.text.y = element_text(angle = 0, hjust = 1),
          axis.ticks = element_blank(),  
          legend.position = "none") + 
    theme(
      text = element_text(family = "Garamond"),
      plot.title = element_text(hjust = 0.5, size = 17),
      axis.text.y = element_text(size = 15), 
      axis.text.x = element_text(size = 13),
      axis.title.x = element_text(size = 16)
    ) + 
    geom_hline(yintercept = 0, size = 1, color = "black")) +
  theme(panel.border = element_rect(colour = "black", fill = NA, size = 1))

## Republican Resp ----
group_columns <- c("Party_American2","Party_Immigrant2", "Party_Mexican2", 
                   "Party_Chinese2", "Party_Indian2", "Party_German2",
                   "Party_Cuban2", "Party_Russian2", "Party_Muslim2",
                   "Party_African2", "Party_Border2")

results <- data.frame(
  Group = character(),
  Dem_Mean = numeric(),
  Rep_Mean = numeric(),
  Difference = numeric(),
  Dem_SE = numeric(),
  Rep_SE = numeric(),
  Diff_SE = numeric(),
  Dem_Lower_CI = numeric(),
  Dem_Upper_CI = numeric(),
  Rep_Lower_CI = numeric(),
  Rep_Upper_CI = numeric(),
  Diff_Lower_CI = numeric(),
  Diff_Upper_CI = numeric(),
  stringsAsFactors = FALSE
)

z_value <- 1.96

for (group_col in group_columns) {
  dem_col <- paste0(group_col, "B_Dem")
  rep_col <- paste0(group_col, "B_Rep")
  ind_col <- paste0(group_col, "B_Ind")
  
  rep_only_df <- rep_only_df %>%
    mutate(!!dem_col := ifelse(!!sym(group_col) %in% c(1, 2, 3), 1, 0),
           !!rep_col := ifelse(!!sym(group_col) %in% c(5, 6, 7), 1, 0),
           !!ind_col := ifelse(!!sym(group_col) %in% c(4), 1, 0))
  
  valid_rep_only_df <- rep_only_df %>%
    filter((!!sym(dem_col) == 1) | (!!sym(rep_col) == 1) | (!!sym(ind_col) == 1))
  
  mean_dem <- mean(valid_rep_only_df[[dem_col]], na.rm = TRUE)
  mean_rep <- mean(valid_rep_only_df[[rep_col]], na.rm = TRUE)
  se_dem <- sd(valid_rep_only_df[[dem_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_rep_only_df[[dem_col]])))
  se_rep <- sd(valid_rep_only_df[[rep_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_rep_only_df[[rep_col]])))
  
  difference <- mean_rep - mean_dem 
  se_diff <- sqrt(se_dem^2 + se_rep^2)

  dem_lower_ci <- mean_dem - z_value * se_dem
  dem_upper_ci <- mean_dem + z_value * se_dem
  rep_lower_ci <- mean_rep - z_value * se_rep
  rep_upper_ci <- mean_rep + z_value * se_rep
  diff_lower_ci <- difference - z_value * se_diff
  diff_upper_ci <- difference + z_value * se_diff
  
  results <- results %>%
    add_row(Group = group_col,
            Dem_Mean = mean_dem, Rep_Mean = mean_rep, Difference = difference,
            Dem_SE = se_dem, Rep_SE = se_rep, Diff_SE = se_diff,
            Dem_Lower_CI = dem_lower_ci, Dem_Upper_CI = dem_upper_ci,
            Rep_Lower_CI = rep_lower_ci, Rep_Upper_CI = rep_upper_ci,
            Diff_Lower_CI = diff_lower_ci, Diff_Upper_CI = diff_upper_ci)
}

results$Group[results$Group == "Party_American2"] <- "Party_Most\nAmericans2"
results$Group[results$Group == "Party_Immigrant2"] <- "Party_Immigrants\n(in general)2"

results <- results %>%
  arrange(Difference)

# Double-check values are consistent using Mexican as example:
results
total_responses <- sum(!is.na(rep_only_df$Party_Mexican2))
prop_1_2_3 <- sum(rep_only_df$Party_Mexican2 %in% c(1, 2, 3), na.rm = TRUE) / total_responses
prop_5_6_7 <- sum(rep_only_df$Party_Mexican2 %in% c(5, 6, 7), na.rm = TRUE) / total_responses
prop_1_2_3
prop_5_6_7

results <- results %>%
  arrange(rev(Difference)) %>%
  mutate(Group = factor(Group, levels = rev(Group)))

results$Group <- gsub("Party_", "", results$Group)
results$Group <- gsub("2", "", results$Group)

results <- results %>%
  mutate(Dem_Mean2 = -Dem_Mean)

results_melted <- results %>%
  dplyr::select(Group, Rep_Mean, Dem_Mean, Rep_Lower_CI, Rep_Upper_CI, Dem_Lower_CI, Dem_Upper_CI) %>%
  pivot_longer(cols = c(Rep_Mean, Dem_Mean),
               names_to = "variable",
               values_to = "Mean") %>%
  mutate(
    Lower_CI = ifelse(variable == "Rep_Mean", Rep_Lower_CI, Dem_Lower_CI),
    Upper_CI = ifelse(variable == "Rep_Mean", Rep_Upper_CI, Dem_Upper_CI)
  ) %>%
  dplyr::select(Group, variable, Mean, Lower_CI, Upper_CI)

print(results_melted, n = 30)

results_melted$Group <- factor(results_melted$Group, levels = unique(results$Group))

results_melted <- results_melted %>%
  mutate(value = ifelse(variable == "Dem_Mean", -Mean, Mean))
results_melted <- results_melted %>%
  mutate(Lower_CI2 = ifelse(variable == "Dem_Mean", -Lower_CI, Lower_CI))
results_melted <- results_melted %>%
  mutate(Upper_CI2 = ifelse(variable == "Dem_Mean", -Upper_CI, Upper_CI))

republican_label <- "<--- Perceived Democrat" 
democrat_label <- "Perceived Republican --->"

breaks <- scales::rescale(c(0.25, 0.75), from = c(0, 1), to = range(c(-0.8, 0.8)))

custom_labels_rep <- c("58%", "29%", "52%", "28%",
                       "42%", "27%", "36%", "41%",
                       "35%", "43%", "38%", "47%",
                       "31%", "51%", "30%", "53%",
                       "29%", "59%", "28%", "59%",
                       "25%", "62%")  

# Plot
(PerceivedParty_Republicans <- ggplot() +
    geom_bar(data = results_melted, aes(x = Group, y = value, fill = variable), 
             stat = "identity", width = 0.6) +
    geom_errorbar(data = results_melted, aes(x = Group, ymin = Lower_CI2, ymax = Upper_CI2),
                  position = position_dodge(width = 1), width = 0.1) +
    scale_fill_manual(values = c("Rep_Mean" = "red", "Dem_Mean" = "blue"),
                      labels = c("Rep_Mean" = "Republican", "Dem_Mean" = "Democrat")) +
    geom_point(data = results, aes(x = Group, y = Difference), color = "black", size = 4, shape = 18) +
    geom_point(data = results, aes(x = Group, y = Rep_Mean), color = "black", size = 4, shape = 22, fill = "red") +
    geom_point(data = results, aes(x = Group, y = Dem_Mean2), color = "black", size = 4, shape = 21, fill = "blue") +
    geom_line(data = results, aes(x = Group, y = Difference, group = 1), 
              color = "black", linetype = "dashed") +
    labs(title = "Panel B: Republican Respondents",
         x = NULL,
         y = "Perceived Future Party Affiliation") +
    coord_flip() +
    theme_minimal() +
    scale_y_continuous(limits = c(-0.8, 0.8), 
                       breaks = seq(-0.8, 0.8, by = 0.2),
                       sec.axis = sec_axis(~ ., 
                                           breaks = breaks,
                                           labels = c(republican_label, democrat_label))) +
    geom_text(data = results_melted, aes(x = Group, y = value, label = custom_labels_rep), 
              position = position_dodge(width = 0.5), vjust = -1.8, size = 5, color = "black", family = "Garamond") +
    theme(axis.text.y = element_text(angle = 0, hjust = 1),
          axis.ticks = element_blank(), 
          legend.position = "none") + 
    theme(
      text = element_text(family = "Garamond"),
      plot.title = element_text(hjust = 0.5, size = 17),
      axis.text.y = element_text(size = 15), 
      axis.text.x = element_text(size = 13),
      axis.title.x = element_text(size = 16)
    ) + 
    geom_hline(yintercept = 0, size = 1, color = "black")) +
  theme(panel.border = element_rect(colour = "black", fill = NA, size = 1))

## Figure 2 ----
Figure2 <- grid.arrange(PerceivedParty_Democrats, PerceivedParty_Republicans, ncol = 2)
ggsave("Figure2.png", plot = Figure2, width = 30, height = 22, units = "cm")

# ******************** ----
# Figure 3 ----
## Gender, Full Sample ----
group_columns <- c("Policy_American_Gender", "Policy_Immigrant_Gender", "Policy_Mexican_Gender",
                   "Policy_Chinese_Gender", "Policy_Indian_Gender", "Policy_German_Gender",
                   "Policy_Cuban_Gender", "Policy_Russian_Gender", "Policy_Muslim_Gender",
                   "Policy_African_Gender", "Policy_Border_Gender")

results <- data.frame(
  Group = character(),
  CultureLib_Mean = numeric(),
  CultureCon_Mean = numeric(),
  Difference = numeric(),
  CultureLib_SE = numeric(),
  CultureCon_SE = numeric(),
  Diff_SE = numeric(),
  CultureLib_Lower_CI = numeric(),
  CultureLib_Upper_CI = numeric(),
  CultureCon_Lower_CI = numeric(),
  CultureCon_Upper_CI = numeric(),
  Diff_Lower_CI = numeric(),
  Diff_Upper_CI = numeric(),
  stringsAsFactors = FALSE
)

z_value <- 1.96

for (group_col in group_columns) {
  CultureLib_col <- paste0(group_col, "B_CultureLib")
  CultureCon_col <- paste0(group_col, "B_CultureCon")
  Neither_col <- paste0(group_col, "B_Neither")
  
  df <- df %>%
    mutate(!!CultureLib_col := ifelse(!!sym(group_col) %in% c(1, 2), 1, 0),
           !!CultureCon_col := ifelse(!!sym(group_col) %in% c(4, 5 ), 1, 0),
           !!Neither_col := ifelse(!!sym(group_col) %in% c(3), 1, 0))
  
  valid_df <- df %>%
    filter((!!sym(CultureLib_col) == 1) | (!!sym(CultureCon_col) == 1) | (!!sym(Neither_col) == 1))
  
  mean_CultureLib <- mean(valid_df[[CultureLib_col]], na.rm = TRUE)
  mean_CultureCon <- mean(valid_df[[CultureCon_col]], na.rm = TRUE)
  se_CultureLib <- sd(valid_df[[CultureLib_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_df[[CultureLib_col]])))
  se_CultureCon <- sd(valid_df[[CultureCon_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_df[[CultureCon_col]])))
  
  difference <- mean_CultureCon - mean_CultureLib 
  se_diff <- sqrt(se_CultureLib^2 + se_CultureCon^2)
  
  CultureLib_Lower_CI <- mean_CultureLib - z_value * se_CultureLib
  CultureLib_upper_ci <- mean_CultureLib + z_value * se_CultureLib
  CultureCon_lower_ci <- mean_CultureCon - z_value * se_CultureCon
  CultureCon_upper_ci <- mean_CultureCon + z_value * se_CultureCon
  diff_lower_ci <- difference - z_value * se_diff
  diff_upper_ci <- difference + z_value * se_diff
  
  results <- results %>%
    add_row(Group = group_col,
            CultureLib_Mean = mean_CultureLib, CultureCon_Mean = mean_CultureCon, Difference = difference,
            CultureLib_SE = se_CultureLib, CultureCon_SE = se_CultureCon, Diff_SE = se_diff,
            CultureLib_Lower_CI = CultureLib_Lower_CI, CultureLib_Upper_CI = CultureLib_upper_ci,
            CultureCon_Lower_CI = CultureCon_lower_ci, CultureCon_Upper_CI = CultureCon_upper_ci,
            Diff_Lower_CI = diff_lower_ci, Diff_Upper_CI = diff_upper_ci)
}

results$Group[results$Group == "Policy_American_Gender"] <- "Policy_Most\nAmericans_Gender"
results$Group[results$Group == "Policy_Immigrant_Gender"] <- "Policy_Immigrants\n(in general)_Gender"

results <- results %>%
  arrange(desc(Difference))

df$Policy_Mexican_Gender |> table()

# Check
results
total_responses <- sum(!is.na(df$Policy_Mexican_Gender))
prop_CultureLib <- sum(df$Policy_Mexican_Gender %in% c(1, 2), na.rm = TRUE) / total_responses
prop_CultureCon <- sum(df$Policy_Mexican_Gender %in% c(4, 5), na.rm = TRUE) / total_responses
prop_CultureLib
prop_CultureCon

results <- results %>%
  arrange(rev(desc(Difference)))  %>%
  mutate(Group = factor(Group, levels = rev(Group)))

results$Group <- gsub("Policy_", "", results$Group)
results$Group <- gsub("_Gender", "", results$Group)

results <- results %>%
  mutate(CultureLib_Mean2 = -CultureLib_Mean)

results_melted <- results %>%
  dplyr::select(Group, CultureCon_Mean, CultureLib_Mean, CultureCon_Lower_CI, CultureCon_Upper_CI, CultureLib_Lower_CI, CultureLib_Upper_CI) %>%
  pivot_longer(cols = c(CultureCon_Mean, CultureLib_Mean),
               names_to = "variable",
               values_to = "Mean") %>%
  mutate(
    Lower_CI = ifelse(variable == "CultureCon_Mean", CultureCon_Lower_CI, CultureLib_Lower_CI),
    Upper_CI = ifelse(variable == "CultureCon_Mean", CultureCon_Upper_CI, CultureLib_Upper_CI)
  ) %>%
  dplyr::select(Group, variable, Mean, Lower_CI, Upper_CI)


print(results_melted, n = 30)

results_melted$Group <- factor(results_melted$Group, levels = unique(results$Group))

results_melted <- results_melted %>%
  mutate(value = ifelse(variable == "CultureLib_Mean", -Mean, Mean))
results_melted <- results_melted %>%
  mutate(Lower_CI2 = ifelse(variable == "CultureLib_Mean", -Lower_CI, Lower_CI))
results_melted <- results_melted %>%
  mutate(Upper_CI2 = ifelse(variable == "CultureLib_Mean", -Upper_CI, Upper_CI))

culturalconservative_label <- "<--- Cultural Left-Wing" 
culturalliberal_label <- "Cultural Right-Wing --->"

breaks <- scales::rescale(c(0.25, 0.75), from = c(0, 1), to = range(c(-0.8, 0.8)))

custom_labels_gender <- c("39%", "30%", "42%", "24%",
                          "53%", "17%", "56%", "17%",
                          "55%", "16%", "55%", "15%",
                          "56%", "14%", "58%", "12%",
                          "61%", "13%", "65%", "10%",
                          "72%", "10%") 

# Plot
(GenderIssue_All <- ggplot() +
    geom_bar(data = results_melted, aes(x = Group, y = value, fill = variable), 
             stat = "identity", width = 0.6) +
    geom_errorbar(data = results_melted, aes(x = Group, ymin = Lower_CI2, ymax = Upper_CI2),
                  position = position_dodge(width = 1), width = 0.1) +
    scale_fill_manual(values = c("CultureCon_Mean" = "red", "CultureLib_Mean" = "blue")) +
    geom_point(data = results, aes(x = Group, y = Difference), color = "black", size = 4, shape = 18) +
    geom_point(data = results, aes(x = Group, y = CultureCon_Mean), color = "black", size = 4, shape = 22, fill = "red") +
    geom_point(data = results, aes(x = Group, y = CultureLib_Mean2), color = "black", size = 4, shape = 21, fill = "blue") +
    geom_line(data = results, aes(x = Group, y = Difference, group = 1), 
              color = "black", linetype = "dashed") +
    labs(title = "Panel A: Perceived Cultural Policy",
         x = NULL,
         y = "Perceived Cultural Policy Preference") +
    coord_flip() +
    theme_minimal() +
    scale_y_continuous(limits = c(-0.8, 0.8), 
                       breaks = seq(-0.8, 0.8, by = 0.2),
                       sec.axis = sec_axis(~ ., 
                                           breaks = breaks, 
                                           labels = c(culturalconservative_label, culturalliberal_label))) +
    geom_text(data = results_melted, aes(x = Group, y = value, label = custom_labels_gender), 
              position = position_dodge(width = 0.5), vjust = -1.8, size = 5, color = "black", family = "Garamond") +
    theme(axis.text.y = element_text(angle = 0, hjust = 1),
          axis.ticks = element_blank(),
          legend.position = "none") + 
    theme(
      text = element_text(family = "Garamond"),
      plot.title = element_text(hjust = 0.5, size = 17),
      axis.text.y = element_text(size = 15), 
      axis.text.x = element_text(size = 13),
      axis.title.x = element_text(size = 16)
    ) + 
    geom_hline(yintercept = 0, size = 1, color = "black"))

## Welfare, Full Sample ----
group_columns <- c("Policy_American_Welfare", "Policy_Immigrant_Welfare", "Policy_Mexican_Welfare",
                   "Policy_Chinese_Welfare", "Policy_Indian_Welfare", "Policy_German_Welfare",
                   "Policy_Cuban_Welfare", "Policy_Russian_Welfare", "Policy_Muslim_Welfare",
                   "Policy_African_Welfare", "Policy_Border_Welfare")

results <- data.frame(
  Group = character(),
  EconLib_Mean = numeric(),
  EconCon_Mean = numeric(),
  Difference = numeric(),
  EconLib_SE = numeric(),
  EconCon_SE = numeric(),
  Diff_SE = numeric(),
  EconLib_Lower_CI = numeric(),
  EconLib_Upper_CI = numeric(),
  EconCon_Lower_CI = numeric(),
  EconCon_Upper_CI = numeric(),
  Diff_Lower_CI = numeric(),
  Diff_Upper_CI = numeric(),
  stringsAsFactors = FALSE
)

z_value <- 1.96

for (group_col in group_columns) {
  EconLib_col <- paste0(group_col, "B_EconLib")
  EconCon_col <- paste0(group_col, "B_EconCon")
  Neither_col <- paste0(group_col, "B_Neither")
  
  df <- df %>%
    mutate(!!EconLib_col := ifelse(!!sym(group_col) %in% c(1, 2), 1, 0),
           !!EconCon_col := ifelse(!!sym(group_col) %in% c(4, 5 ), 1, 0),
           !!Neither_col := ifelse(!!sym(group_col) %in% c(3), 1, 0))
  
  valid_df <- df %>%
    filter((!!sym(EconLib_col) == 1) | (!!sym(EconCon_col) == 1) | (!!sym(Neither_col) == 1))
  
  mean_EconLib <- mean(valid_df[[EconLib_col]], na.rm = TRUE)
  mean_EconCon <- mean(valid_df[[EconCon_col]], na.rm = TRUE)
  se_EconLib <- sd(valid_df[[EconLib_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_df[[EconLib_col]])))
  se_EconCon <- sd(valid_df[[EconCon_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_df[[EconCon_col]])))
  
  difference <- mean_EconCon - mean_EconLib
  se_diff <- sqrt(se_EconLib^2 + se_EconCon^2)

  EconLib_Lower_CI <- mean_EconLib - z_value * se_EconLib
  EconLib_upper_ci <- mean_EconLib + z_value * se_EconLib
  EconCon_lower_ci <- mean_EconCon - z_value * se_EconCon
  EconCon_upper_ci <- mean_EconCon + z_value * se_EconCon
  diff_lower_ci <- difference - z_value * se_diff
  diff_upper_ci <- difference + z_value * se_diff
  
  results <- results %>%
    add_row(Group = group_col,
            EconLib_Mean = mean_EconLib, EconCon_Mean = mean_EconCon, Difference = difference,
            EconLib_SE = se_EconLib, EconCon_SE = se_EconCon, Diff_SE = se_diff,
            EconLib_Lower_CI = EconLib_Lower_CI, EconLib_Upper_CI = EconLib_upper_ci,
            EconCon_Lower_CI = EconCon_lower_ci, EconCon_Upper_CI = EconCon_upper_ci,
            Diff_Lower_CI = diff_lower_ci, Diff_Upper_CI = diff_upper_ci)
}

results$Group[results$Group == "Policy_American_Welfare"] <- "Policy_Most\nAmericans_Welfare"
results$Group[results$Group == "Policy_Immigrant_Welfare"] <- "Policy_Immigrants\n(in general)_Welfare"

results <- results %>%
  arrange(Difference)

# Check
results
total_responses <- sum(!is.na(df$Policy_Mexican_Welfare))
prop_EconLib <- sum(df$Policy_Mexican_Welfare %in% c(1, 2), na.rm = TRUE) / total_responses
prop_EconCon <- sum(df$Policy_Mexican_Welfare %in% c(4, 5), na.rm = TRUE) / total_responses
prop_EconCon
prop_EconLib

results <- results %>%
  arrange(rev(Difference)) %>%
  mutate(Group = factor(Group, levels = rev(Group)))

results$Group <- gsub("Policy_", "", results$Group)
results$Group <- gsub("_Welfare", "", results$Group)

results <- results %>%
  mutate(EconLib_Mean2 = -EconLib_Mean)

results_melted <- results %>%
  dplyr::select(Group, EconCon_Mean, EconLib_Mean, EconCon_Lower_CI, EconCon_Upper_CI, EconLib_Lower_CI, EconLib_Upper_CI,) %>%
  pivot_longer(cols = c(EconLib_Mean, EconCon_Mean),
               names_to = "variable",
               values_to = "Mean") %>%
  mutate(
    Lower_CI = ifelse(variable == "EconCon_Mean", EconCon_Lower_CI, EconLib_Lower_CI),
    Upper_CI = ifelse(variable == "EconCon_Mean", EconCon_Upper_CI, EconLib_Upper_CI)
  ) %>%
  dplyr::select(Group, variable, Mean, Lower_CI, Upper_CI)

print(results_melted, n = 30)

results_melted$Group <- factor(results_melted$Group, levels = unique(results$Group))

results_melted <- results_melted %>%
  mutate(value = ifelse(variable == "EconLib_Mean", -Mean, Mean))
results_melted <- results_melted %>%
  mutate(Lower_CI2 = ifelse(variable == "EconLib_Mean", -Lower_CI, Lower_CI))
results_melted <- results_melted %>%
  mutate(Upper_CI2 = ifelse(variable == "EconLib_Mean", -Upper_CI, Upper_CI))

economicconservative_label <- "<--- Economic Left-Wing" 
economicliberal_label <- "Economic Right-Wing --->"

breaks <- scales::rescale(c(0.25, 0.75), from = c(0, 1), to = range(c(-0.8, 0.8)))

custom_labels_welfare <- c("37%", "28%", "37%", "27%",
                           "39%", "25%", "47%", "29%",
                           "46%", "20%", "51%", "16%",
                           "59%", "16%", "69%", "8%",
                           "73%", "7%", "74%", "8%",
                           "74%", "7%")  

# Plot
(WelfareIssue_All <- ggplot() +
    geom_bar(data = results_melted, aes(x = Group, y = value, fill = variable), 
             stat = "identity", width = 0.6) +
    geom_errorbar(data = results_melted, aes(x = Group, ymin = Lower_CI2, ymax = Upper_CI2),
                  position = position_dodge(width = 1), width = 0.1) +
    scale_fill_manual(values = c("EconCon_Mean" = "red", "EconLib_Mean" = "blue")) +
    geom_point(data = results, aes(x = Group, y = Difference), color = "black", size = 4, shape = 18) +
    geom_point(data = results, aes(x = Group, y = EconCon_Mean), color = "black", size = 4, shape = 22, fill = "red") +
    geom_point(data = results, aes(x = Group, y = EconLib_Mean2), color = "black", size = 4, shape = 21, fill = "blue") +
    geom_line(data = results, aes(x = Group, y = Difference, group = 1), 
              color = "black", linetype = "dashed") +
    labs(title = "Panel B: Perceived Economic Policy",
         x = NULL,
         y = "Perceived Economic Policy Preference") +
    coord_flip() +
    theme_minimal() +
    scale_y_continuous(limits = c(-0.8, 0.8), 
                       breaks = seq(-0.8, 0.8, by = 0.2),
                       sec.axis = sec_axis(~ ., 
                                           breaks = breaks,
                                           labels = c(economicconservative_label, economicliberal_label))) +
    geom_text(data = results_melted, aes(x = Group, y = value, label = custom_labels_welfare), 
              position = position_dodge(width = 0.5), vjust = -1.8, size = 5, color = "black", family = "Garamond") +
    theme(axis.text.y = element_text(angle = 0, hjust = 1),
          axis.ticks = element_blank(), 
          legend.position = "none") +  
    theme(
      text = element_text(family = "Garamond"),
      plot.title = element_text(hjust = 0.5, size = 17),
      axis.text.y = element_text(size = 15), 
      axis.text.x = element_text(size = 13),
      axis.title.x = element_text(size = 16)
    ) + 
    geom_hline(yintercept = 0, size = 1, color = "black"))

## Figure 3 ----
Figure3 <- grid.arrange(GenderIssue_All, WelfareIssue_All, ncol = 2)
ggsave("Figure3.png", plot = Figure3, width = 30, height = 22, units = "cm")

# ******************** ----
## Figure 4 ----
calculate_stats <- function(x) {
  n <- sum(!is.na(x)) 
  mean_x <- mean(x, na.rm = TRUE)
  se <- sd(x, na.rm = TRUE) / sqrt(n)
  ci <- se * qt(0.975, df = n - 1) 
  return(c(mean = mean_x, lower = mean_x - ci, upper = mean_x + ci))
}

calculate_stats_subgroup <- function(subset_df) {
  stats <- sapply(subset_df[variables], calculate_stats)
  stats_df <- as.data.frame(t(stats))
  stats_df$variable <- rownames(stats_df)
  rownames(stats_df) <- NULL
  return(stats_df)
}

variables <- c("Admit_Immigrant2", "Admit_Mexican2", 
               "Admit_Chinese2", "Admit_Indian2", "Admit_German2",
               "Admit_Cuban2", "Admit_Russian2", "Admit_Muslim2",
               "Admit_African2", "Admit_Border2")

subgroups <- split(df, df$RespParty)
subgroup_stats <- lapply(subgroups, calculate_stats_subgroup)
combined_stats <- do.call(rbind, lapply(names(subgroup_stats), function(group) {
  subgroup_stats[[group]]$group <- group
  return(subgroup_stats[[group]])
}))

means_df <- data.frame(
  variable = combined_stats$variable,
  mean = combined_stats$mean,
  lower = combined_stats$lower,
  upper = combined_stats$upper,
  group = combined_stats$group
)

means_df$variable[means_df$variable == "Admit_Immigrant2"] <- "Admit_Immigrants\n(in general)2"

means_df$variable <- gsub("Admit_", "", means_df$variable)
means_df$variable <- gsub("2", "", means_df$variable)

democrat_data <- means_df %>% filter(group == "Democrat")
republican_data <- means_df %>% filter(group == "Republican")

democrat_data <- democrat_data %>%
  arrange(mean) %>%
  mutate(variable = factor(variable, levels = unique(variable)))

republican_data <- republican_data %>%
  arrange(mean) %>%
  mutate(variable = factor(variable, levels = unique(variable)))

# Check consistency:
rep_only_df$Admit_Immigrant2 |> mean()
lm(Admit_Immigrant2 ~ 1, data = rep_only_df) |> summary()
lm(Admit_Russian2 ~ 1, data = rep_only_df) |> summary()

dem_only_df$Admit_Immigrant2 |> mean()
lm(Admit_Chinese2 ~ 1, data = dem_only_df) |> summary()
lm(Admit_Indian2 ~ 1, data = dem_only_df) |> summary()

# Democrats
(democrat_plot <- ggplot(democrat_data, aes(x = variable, y = mean)) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  geom_point(aes(x = variable, y = mean), color = "black", size = 4, shape = 21, fill = "blue") +  
  theme_minimal() +
  labs(title = "Panel A: Democratic Respondents",
       x = NULL,
       y = NULL) +
  theme(
    text = element_text(family = "Garamond"),
    legend.position = "bottom",
    legend.box.spacing = unit(0, "cm"), 
    plot.title = element_text(size = 16),
    axis.text.y = element_text(size = 15), 
    axis.text.x = element_text(size = 12),
    axis.title.x = element_text(size = 16),
    panel.border = element_rect(color = "black", fill = NA, size = 1) 
  ) +
  scale_y_continuous(breaks = seq(2, 5.5, by = 1), limits = c(2, 5.5), expand = c(0, 0)) +
  coord_flip())

# Republicans
(republican_plot <- ggplot(republican_data, aes(x = variable, y = mean)) +
    geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
    geom_point(aes(x = variable, y = mean), color = "black", size = 4, shape = 22, fill = "red") + 
    theme_minimal() +
    labs(title = "Panel B: Republican Respondents",
         x = NULL,
         y = "Level of Support to Admit into the United States") +
    theme(
      text = element_text(family = "Garamond"),
      legend.position = "bottom",
      legend.box.spacing = unit(0, "cm"), 
      plot.title = element_text(size = 16),
      axis.text.y = element_text(size = 15), 
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 16),
      panel.border = element_rect(color = "black", fill = NA, size = 1)
    ) +
    scale_y_continuous(breaks = seq(2, 5.5, by = 1), limits = c(2, 5.5), expand = c(0, 0)) +
    coord_flip())

## Figure 4 ----
Figure4 <- grid.arrange(democrat_plot, republican_plot, ncol = 1)
ggsave("Figure4.png", plot = Figure4, width = 22, height = 22, units = "cm")


# ******************** ----
# Table 1 ----
### Democrat ----
y_variables <- c("Admit_Immigrant2", "Admit_Mexican2", "Admit_Chinese2", 
                 "Admit_Indian2", "Admit_German2",
                 "Admit_Cuban2", "Admit_Russian2", "Admit_Muslim2",
                 "Admit_African2", "Admit_Border2")

x_variables <- c("Party_Immigrant3_Alignment", "Party_Mexican3_Alignment", "Party_Chinese3_Alignment",
                 "Party_Indian3_Alignment", "Party_German3_Alignment",
                 "Party_Cuban3_Alignment", "Party_Russian3_Alignment", "Party_Muslim3_Alignment",
                 "Party_African3_Alignment", "Party_Border3_Alignment")

coefficients_df <- data.frame(Y_variable = character(), 
                              X_variable = character(), 
                              Coefficient = numeric(), 
                              Std_Error = numeric(),  
                              P_value = numeric(),
                              T_value = numeric(),
                              stringsAsFactors = FALSE)

for (i in seq_along(y_variables)) {
  lm_result <- lm(formula(paste(y_variables[i], "~", x_variables[i], 
                                "+ RespAge2 + RespGender2 + RespRace2 +
  RespEducation2 + RespGeneration2")), data = dem_only_df)
  
  coefficients <- summary(lm_result)$coefficients
  
  coefficients_df <- rbind(coefficients_df, data.frame(Y_variable = y_variables[i], 
                                                       X_variable = x_variables[i],
                                                       Coefficient = coefficients[2, 1],  
                                                       Std_Error = coefficients[2, 2],    
                                                       P_value = coefficients[2, 4],      
                                                       T_value = coefficients[2, 3]))     
}

Admit_PartyAlign_Dem <- coefficients_df %>%
  mutate(Star = case_when(
    P_value < 0.001 ~ "***",  
    P_value < 0.01  ~ "**",   
    P_value < 0.05  ~ "*",    
    P_value < 0.1   ~ "†",  
    TRUE ~ ""                 
  ))

Admit_PartyAlign_Dem$Y_variable <- gsub("Admit_", "", Admit_PartyAlign_Dem$Y_variable)
Admit_PartyAlign_Dem$Y_variable <- gsub("2", "", Admit_PartyAlign_Dem$Y_variable)
Admit_PartyAlign_Dem$X_variable <- "Party"
Admit_PartyAlign_Dem$Group <- "(1) Democrat"
Admit_PartyAlign_Dem

# Check consistency:
lm(Admit_Immigrant2 ~ Party_Immigrant3_Alignment + RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = dem_only_df) |> summary()

lm(Admit_Russian2 ~ Party_Russian3_Alignment + RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = dem_only_df) |> summary()

### Republican ----
y_variables <- c("Admit_Immigrant2", "Admit_Mexican2", "Admit_Chinese2", 
                 "Admit_Indian2", "Admit_German2",
                 "Admit_Cuban2", "Admit_Russian2", "Admit_Muslim2",
                 "Admit_African2", "Admit_Border2")

x_variables <- c("Party_Immigrant3_Alignment", "Party_Mexican3_Alignment", "Party_Chinese3_Alignment",
                 "Party_Indian3_Alignment", "Party_German3_Alignment",
                 "Party_Cuban3_Alignment", "Party_Russian3_Alignment", "Party_Muslim3_Alignment",
                 "Party_African3_Alignment", "Party_Border3_Alignment")

coefficients_df <- data.frame(Y_variable = character(), 
                              X_variable = character(), 
                              Coefficient = numeric(), 
                              Std_Error = numeric(),   
                              P_value = numeric(),
                              T_value = numeric(),
                              stringsAsFactors = FALSE)

for (i in seq_along(y_variables)) {
  lm_result <- lm(formula(paste(y_variables[i], "~", x_variables[i], 
                                "+ RespAge2 + RespGender2 + RespRace2 +
  RespEducation2 + RespGeneration2")), data = rep_only_df)
  coefficients <- summary(lm_result)$coefficients
  coefficients_df <- rbind(coefficients_df, data.frame(Y_variable = y_variables[i], 
                                                       X_variable = x_variables[i],
                                                       Coefficient = coefficients[2, 1],  
                                                       Std_Error = coefficients[2, 2],    
                                                       P_value = coefficients[2, 4],      
                                                       T_value = coefficients[2, 3])) }    

Admit_PartyAlign_Rep <<- coefficients_df %>%
  mutate(Star = case_when(
    P_value < 0.001 ~ "***",  
    P_value < 0.01  ~ "**",   
    P_value < 0.05  ~ "*",    
    P_value < 0.1   ~ "†",    
    TRUE ~ ""                 
  ))

Admit_PartyAlign_Rep$Y_variable <- gsub("Admit_", "", Admit_PartyAlign_Rep$Y_variable)
Admit_PartyAlign_Rep$Y_variable <- gsub("2", "", Admit_PartyAlign_Rep$Y_variable)
Admit_PartyAlign_Rep$X_variable <- "Party"
Admit_PartyAlign_Rep$Group <- "(2) Republican"
Admit_PartyAlign_Rep

# Check
lm(Admit_Immigrant2 ~ Party_Immigrant3_Alignment + RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = rep_only_df) |> summary()

lm(Admit_Cuban2 ~ Party_Cuban3_Alignment + RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = rep_only_df) |> summary()

### Harris Voter ----
y_variables <- c("Admit_Immigrant2", "Admit_Mexican2", "Admit_Chinese2", 
                 "Admit_Indian2", "Admit_German2",
                 "Admit_Cuban2", "Admit_Russian2", "Admit_Muslim2",
                 "Admit_African2", "Admit_Border2")

x_variables <- c("X2024Vote_Immigrant_Alignment", "X2024Vote_Mexican_Alignment", "X2024Vote_Chinese_Alignment",
                 "X2024Vote_Indian_Alignment", "X2024Vote_German_Alignment",
                 "X2024Vote_Cuban_Alignment", "X2024Vote_Russian_Alignment", "X2024Vote_Muslim_Alignment",
                 "X2024Vote_African_Alignment", "X2024Vote_Border_Alignment")

coefficients_df <- data.frame(Y_variable = character(), 
                              X_variable = character(), 
                              Coefficient = numeric(), 
                              Std_Error = numeric(),  
                              P_value = numeric(),
                              T_value = numeric(),
                              stringsAsFactors = FALSE)

for (i in seq_along(y_variables)) {
  lm_result <- lm(formula(paste(y_variables[i], "~", x_variables[i], 
                                "+ RespAge2 + RespGender2 + RespRace2 +
  RespEducation2 + RespGeneration2")), data = harris_only_df)
  coefficients <- summary(lm_result)$coefficients
  coefficients_df <- rbind(coefficients_df, data.frame(Y_variable = y_variables[i], 
                                                       X_variable = x_variables[i],
                                                       Coefficient = coefficients[2, 1],  
                                                       Std_Error = coefficients[2, 2],    
                                                       P_value = coefficients[2, 4],      
                                                       T_value = coefficients[2, 3]))     
}

Admit_Vote2024Align_Harris <- coefficients_df %>%
  mutate(Star = case_when(
    P_value < 0.001 ~ "***", 
    P_value < 0.01  ~ "**",  
    P_value < 0.05  ~ "*",   
    P_value < 0.1   ~ "†",   
    TRUE ~ ""                
  ))

Admit_Vote2024Align_Harris$Y_variable <- gsub("Admit_", "", Admit_Vote2024Align_Harris$Y_variable)
Admit_Vote2024Align_Harris$Y_variable <- gsub("2", "", Admit_Vote2024Align_Harris$Y_variable)
Admit_Vote2024Align_Harris$X_variable <- "2024 Vote"
Admit_Vote2024Align_Harris$Group <- "(3) Harris Voter"
Admit_Vote2024Align_Harris

# Check
lm(Admit_Immigrant2 ~ X2024Vote_Immigrant_Alignment+ RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = harris_only_df) |> summary()

lm(Admit_Indian2 ~ X2024Vote_Indian_Alignment+ RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = harris_only_df) |> summary()

### Trump Voter ----
y_variables <- c("Admit_Immigrant2", "Admit_Mexican2", "Admit_Chinese2", 
                 "Admit_Indian2", "Admit_German2",
                 "Admit_Cuban2", "Admit_Russian2", "Admit_Muslim2",
                 "Admit_African2", "Admit_Border2")

x_variables <- c("X2024Vote_Immigrant_Alignment", "X2024Vote_Mexican_Alignment", "X2024Vote_Chinese_Alignment",
                 "X2024Vote_Indian_Alignment", "X2024Vote_German_Alignment",
                 "X2024Vote_Cuban_Alignment", "X2024Vote_Russian_Alignment", "X2024Vote_Muslim_Alignment",
                 "X2024Vote_African_Alignment", "X2024Vote_Border_Alignment")

coefficients_df <- data.frame(Y_variable = character(), 
                              X_variable = character(), 
                              Coefficient = numeric(), 
                              Std_Error = numeric(),  
                              P_value = numeric(),
                              T_value = numeric(),
                              stringsAsFactors = FALSE)

for (i in seq_along(y_variables)) {
  lm_result <- lm(formula(paste(y_variables[i], "~", x_variables[i], 
                                "+ RespAge2 + RespGender2 + RespRace2 +
  RespEducation2 + RespGeneration2")), data = trump_only_df)
  coefficients <- summary(lm_result)$coefficients
  coefficients_df <- rbind(coefficients_df, data.frame(Y_variable = y_variables[i], 
                                                       X_variable = x_variables[i],
                                                       Coefficient = coefficients[2, 1],   
                                                       Std_Error = coefficients[2, 2],     
                                                       P_value = coefficients[2, 4],       
                                                       T_value = coefficients[2, 3])) }

Admit_Vote2024Align_Trump <- coefficients_df %>%
  mutate(Star = case_when(
    P_value < 0.001 ~ "***",  
    P_value < 0.01  ~ "**",   
    P_value < 0.05  ~ "*",    
    P_value < 0.1   ~ "†",    
    TRUE ~ ""                 
  ))

Admit_Vote2024Align_Trump$Y_variable <- gsub("Admit_", "", Admit_Vote2024Align_Trump$Y_variable)
Admit_Vote2024Align_Trump$Y_variable <- gsub("2", "", Admit_Vote2024Align_Trump$Y_variable)
Admit_Vote2024Align_Trump$X_variable <- "2024 Vote"
Admit_Vote2024Align_Trump$Group <- "(4) Trump Voter"
Admit_Vote2024Align_Trump

# Check
lm(Admit_Immigrant2 ~ X2024Vote_Immigrant_Alignment + RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = trump_only_df) |> summary()

lm(Admit_Border2 ~ X2024Vote_Border_Alignment + RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = trump_only_df) |> summary()

### Cultural Left-Wing ----
y_variables <- c("Admit_Immigrant2", "Admit_Mexican2", "Admit_Chinese2", 
                 "Admit_Indian2", "Admit_German2",
                 "Admit_Cuban2", "Admit_Russian2", "Admit_Muslim2",
                 "Admit_African2", "Admit_Border2")

x_variables <- c("Policy_Immigrant_Gender2_Alignment", "Policy_Mexican_Gender2_Alignment", "Policy_Chinese_Gender2_Alignment",
                 "Policy_Indian_Gender2_Alignment", "Policy_German_Gender2_Alignment",
                 "Policy_Cuban_Gender2_Alignment", "Policy_Russian_Gender2_Alignment", "Policy_Muslim_Gender2_Alignment",
                 "Policy_African_Gender2_Alignment", "Policy_Border_Gender2_Alignment")

coefficients_df <- data.frame(Y_variable = character(), 
                              X_variable = character(), 
                              Coefficient = numeric(), 
                              Std_Error = numeric(),
                              P_value = numeric(),
                              T_value = numeric(),
                              stringsAsFactors = FALSE)

for (i in seq_along(y_variables)) {
  lm_result <- lm(formula(paste(y_variables[i], "~", x_variables[i], 
                                "+ RespAge2 + RespGender2 + RespRace2 +
  RespEducation2 + RespGeneration2")), data = culturelib_df)
  coefficients <- summary(lm_result)$coefficients
  coefficients_df <- rbind(coefficients_df, data.frame(Y_variable = y_variables[i], 
                                                       X_variable = x_variables[i],
                                                       Coefficient = coefficients[2, 1],  
                                                       Std_Error = coefficients[2, 2],    
                                                       P_value = coefficients[2, 4],      
                                                       T_value = coefficients[2, 3]))     
}

Admit_GenderAlign_CulturalLeft <- coefficients_df %>%
  mutate(Star = case_when(
    P_value < 0.001 ~ "***",   
    P_value < 0.01  ~ "**",    
    P_value < 0.05  ~ "*",     
    P_value < 0.1   ~ "†",     
    TRUE ~ ""                  
  ))

Admit_GenderAlign_CulturalLeft$Y_variable <- gsub("Admit_", "", Admit_GenderAlign_CulturalLeft$Y_variable)
Admit_GenderAlign_CulturalLeft$Y_variable <- gsub("2", "", Admit_GenderAlign_CulturalLeft$Y_variable)
Admit_GenderAlign_CulturalLeft$X_variable <- "Cultural Policy"
Admit_GenderAlign_CulturalLeft$Group <- "(5) Cultural Left"
Admit_GenderAlign_CulturalLeft

# Check
lm(Admit_Immigrant2 ~ Policy_Immigrant_Gender2_Alignment + RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = culturelib_df) |> summary()

lm(Admit_Russian2 ~ Policy_Russian_Gender2_Alignment + RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = culturelib_df) |> summary()

### Cultural Right-Wing ----
y_variables <- c("Admit_Immigrant2", "Admit_Mexican2", "Admit_Chinese2", 
                 "Admit_Indian2", "Admit_German2",
                 "Admit_Cuban2", "Admit_Russian2", "Admit_Muslim2",
                 "Admit_African2", "Admit_Border2")

x_variables <- c("Policy_Immigrant_Gender2_Alignment", "Policy_Mexican_Gender2_Alignment", "Policy_Chinese_Gender2_Alignment",
                 "Policy_Indian_Gender2_Alignment", "Policy_German_Gender2_Alignment",
                 "Policy_Cuban_Gender2_Alignment", "Policy_Russian_Gender2_Alignment", "Policy_Muslim_Gender2_Alignment",
                 "Policy_African_Gender2_Alignment", "Policy_Border_Gender2_Alignment")

coefficients_df <- data.frame(Y_variable = character(), 
                              X_variable = character(), 
                              Coefficient = numeric(), 
                              Std_Error = numeric(),  
                              P_value = numeric(),
                              T_value = numeric(),
                              stringsAsFactors = FALSE)

for (i in seq_along(y_variables)) {
  lm_result <- lm(formula(paste(y_variables[i], "~", x_variables[i], 
                                "+ RespAge2 + RespGender2 + RespRace2 +
  RespEducation2 + RespGeneration2")), data = culturecon_df)
  coefficients <- summary(lm_result)$coefficients
  coefficients_df <- rbind(coefficients_df, data.frame(Y_variable = y_variables[i], 
                                                       X_variable = x_variables[i],
                                                       Coefficient = coefficients[2, 1],   
                                                       Std_Error = coefficients[2, 2],     
                                                       P_value = coefficients[2, 4],       
                                                       T_value = coefficients[2, 3]))      
}

Admit_GenderAlign_CulturalRight <- coefficients_df %>%
  mutate(Star = case_when(
    P_value < 0.001 ~ "***",   
    P_value < 0.01  ~ "**",    
    P_value < 0.05  ~ "*",     
    P_value < 0.1   ~ "†",     
    TRUE ~ ""                  
  ))

Admit_GenderAlign_CulturalRight$Y_variable <- gsub("Admit_", "", Admit_GenderAlign_CulturalRight$Y_variable)
Admit_GenderAlign_CulturalRight$Y_variable <- gsub("2", "", Admit_GenderAlign_CulturalRight$Y_variable)
Admit_GenderAlign_CulturalRight$X_variable <- "Economic Policy"
Admit_GenderAlign_CulturalRight$Group <- "(6) Cultural Right"
Admit_GenderAlign_CulturalRight

# Check
lm(Admit_Immigrant2 ~ Policy_Immigrant_Gender2_Alignment + RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = culturecon_df) |> summary()

lm(Admit_African2 ~ Policy_African_Gender2_Alignment + RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = culturecon_df) |> summary()


### Economic Left-Wing ----
y_variables <- c("Admit_Immigrant2", "Admit_Mexican2", "Admit_Chinese2", 
                 "Admit_Indian2", "Admit_German2",
                 "Admit_Cuban2", "Admit_Russian2", "Admit_Muslim2",
                 "Admit_African2", "Admit_Border2")

x_variables <- c("Policy_Immigrant_Welfare2_Alignment", "Policy_Mexican_Welfare2_Alignment", "Policy_Chinese_Welfare2_Alignment",
                 "Policy_Indian_Welfare2_Alignment", "Policy_German_Welfare2_Alignment",
                 "Policy_Cuban_Welfare2_Alignment", "Policy_Russian_Welfare2_Alignment", "Policy_Muslim_Welfare2_Alignment",
                 "Policy_African_Welfare2_Alignment", "Policy_Border_Welfare2_Alignment")

coefficients_df <- data.frame(Y_variable = character(), 
                              X_variable = character(), 
                              Coefficient = numeric(), 
                              Std_Error = numeric(),  
                              P_value = numeric(),
                              T_value = numeric(),
                              stringsAsFactors = FALSE)

for (i in seq_along(y_variables)) {
  lm_result <- lm(formula(paste(y_variables[i], "~", x_variables[i], 
                                "+ RespAge2 + RespGender2 + RespRace2 +
  RespEducation2 + RespGeneration2")), data = econlib_df)
  coefficients <- summary(lm_result)$coefficients
  coefficients_df <- rbind(coefficients_df, data.frame(Y_variable = y_variables[i], 
                                                       X_variable = x_variables[i],
                                                       Coefficient = coefficients[2, 1],  
                                                       Std_Error = coefficients[2, 2],    
                                                       P_value = coefficients[2, 4],      
                                                       T_value = coefficients[2, 3]))     
}

Admit_WelfareAlign_EconomicLeft <- coefficients_df %>%
  mutate(Star = case_when(
    P_value < 0.001 ~ "***",   
    P_value < 0.01  ~ "**",    
    P_value < 0.05  ~ "*",     
    P_value < 0.1   ~ "†",     
    TRUE ~ ""                  
  ))

Admit_WelfareAlign_EconomicLeft$Y_variable <- gsub("Admit_", "", Admit_WelfareAlign_EconomicLeft$Y_variable)
Admit_WelfareAlign_EconomicLeft$Y_variable <- gsub("2", "", Admit_WelfareAlign_EconomicLeft$Y_variable)
Admit_WelfareAlign_EconomicLeft$X_variable <- "Cultural Policy"
Admit_WelfareAlign_EconomicLeft$Group <- "(7) Economic Left"
Admit_WelfareAlign_EconomicLeft

# Check
lm(Admit_Immigrant2 ~ Policy_Immigrant_Welfare2_Alignment + RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = econlib_df) |> summary()

### Economic Right-Wing ----
y_variables <- c("Admit_Immigrant2", "Admit_Mexican2", "Admit_Chinese2", 
                 "Admit_Indian2", "Admit_German2",
                 "Admit_Cuban2", "Admit_Russian2", "Admit_Muslim2",
                 "Admit_African2", "Admit_Border2")

x_variables <- c("Policy_Immigrant_Welfare2_Alignment", "Policy_Mexican_Welfare2_Alignment", "Policy_Chinese_Welfare2_Alignment",
                 "Policy_Indian_Welfare2_Alignment", "Policy_German_Welfare2_Alignment",
                 "Policy_Cuban_Welfare2_Alignment", "Policy_Russian_Welfare2_Alignment", "Policy_Muslim_Welfare2_Alignment",
                 "Policy_African_Welfare2_Alignment", "Policy_Border_Welfare2_Alignment")

coefficients_df <- data.frame(Y_variable = character(), 
                              X_variable = character(), 
                              Coefficient = numeric(), 
                              Std_Error = numeric(),  
                              P_value = numeric(),
                              T_value = numeric(),
                              stringsAsFactors = FALSE)

for (i in seq_along(y_variables)) {
  lm_result <- lm(formula(paste(y_variables[i], "~", x_variables[i], 
                                "+ RespAge2 + RespGender2 + RespRace2 +
  RespEducation2 + RespGeneration2")), data = econcon_df)
  coefficients <- summary(lm_result)$coefficients
  coefficients_df <- rbind(coefficients_df, data.frame(Y_variable = y_variables[i], 
                                                       X_variable = x_variables[i],
                                                       Coefficient = coefficients[2, 1],   
                                                       Std_Error = coefficients[2, 2],     
                                                       P_value = coefficients[2, 4],       
                                                       T_value = coefficients[2, 3]))      
}

Admit_WelfareAlign_EconomicRight <- coefficients_df %>%
  mutate(Star = case_when(
    P_value < 0.001 ~ "***",   
    P_value < 0.01  ~ "**",    
    P_value < 0.05  ~ "*",     
    P_value < 0.1   ~ "†",     
    TRUE ~ ""                  
  ))

Admit_WelfareAlign_EconomicRight$Y_variable <- gsub("Admit_", "", Admit_WelfareAlign_EconomicRight$Y_variable)
Admit_WelfareAlign_EconomicRight$Y_variable <- gsub("2", "", Admit_WelfareAlign_EconomicRight$Y_variable)
Admit_WelfareAlign_EconomicRight$X_variable <- "Economic Policy"
Admit_WelfareAlign_EconomicRight$Group <- "(8) Economic Right"
Admit_WelfareAlign_EconomicRight

# Check
lm(Admit_Immigrant2 ~ Policy_Immigrant_Welfare2_Alignment + RespAge2 + RespGender2 + RespRace2 +
     RespEducation2 + RespGeneration2, data = econcon_df) |> summary()

Admit_PartyAlign_Dem
Admit_PartyAlign_Rep
Admit_Vote2024Align_Harris
Admit_Vote2024Align_Trump
Admit_GenderAlign_CulturalLeft
Admit_GenderAlign_CulturalRight
Admit_WelfareAlign_EconomicLeft
Admit_WelfareAlign_EconomicRight

combined <- rbind(Admit_PartyAlign_Dem, 
                  Admit_PartyAlign_Rep,
                  Admit_Vote2024Align_Harris,
                  Admit_Vote2024Align_Trump,
                  Admit_GenderAlign_CulturalLeft,
                  Admit_GenderAlign_CulturalRight,
                  Admit_WelfareAlign_EconomicLeft,
                  Admit_WelfareAlign_EconomicRight)

reshaped_table <- combined %>%
  mutate(Coefficient_with_SE = paste0(formatC(Coefficient, format = "f", digits = 2), Star, "\n",
                                      " (", formatC(Std_Error, format = "f", digits = 2), ")"))

## Table 1 ----
setup <- reshaped_table %>%
  dplyr::select(Y_variable, Group, Coefficient_with_SE) %>%
  pivot_wider(names_from = Group, values_from = Coefficient_with_SE)

names(setup)[names(setup) == "Y_variable"] <- ""

wb <- createWorkbook()
addWorksheet(wb, "Table")

header_row_1 <- c("", "Political Party", "Political Party", "2024 Vote", "2024 Vote", "Cultural Policy", "Cultural Policy", "Economic Policy", "Economic Policy")

header_row_2 <- c("", names(setup)[2:9])

writeData(wb, "Table", header_row_1, startRow = 1, colNames = FALSE)
writeData(wb, "Table", header_row_2, startRow = 2, colNames = FALSE)

writeData(wb, "Table", setup, startRow = 3, colNames = FALSE)

mergeCells(wb, "Table", cols = 2:3, rows = 1) 
mergeCells(wb, "Table", cols = 4:5, rows = 1) 
mergeCells(wb, "Table", cols = 6:7, rows = 1) 
mergeCells(wb, "Table", cols = 8:9, rows = 1) 

# Save the workbook to an Excel file
saveWorkbook(wb, "Table1.xlsx", overwrite = TRUE)

# ******************** ----
# Figure 5 ----
## DV ~ T ----
IncImmig_Dem_Party4 <- lm_robust(IncreaseImmig_Real ~ Treatment_Real + RespAge2 + RespGender2 + RespRace2 +
  RespEducation2 + RespGeneration2, data = dem_only_df)
summary(IncImmig_Dem_Party4)
IncImmig_Rep_Party4 <- lm_robust(IncreaseImmig_Real ~ Treatment_Real + RespAge2 + RespGender2 + RespRace2 +
  RespEducation2 + RespGeneration2, data = rep_only_df)
summary(IncImmig_Rep_Party4)

IncImmig_Dem_Party4_df <- as_tibble(broom::tidy(IncImmig_Dem_Party4))
IncImmig_Rep_Party4_df <- as_tibble(broom::tidy(IncImmig_Rep_Party4))

IncImmig_Dem_Party4_df <- IncImmig_Dem_Party4_df %>%
  filter(term %in% c("Treatment_RealDemocrat Treat", "Treatment_RealRepublican Treat"))
IncImmig_Rep_Party4_df <- IncImmig_Rep_Party4_df %>%
  filter(term %in% c("Treatment_RealDemocrat Treat", "Treatment_RealRepublican Treat"))

IncImmig_Dem_Party4_df$Treatment <- NA
IncImmig_Rep_Party4_df$Treatment <- NA
IncImmig_Dem_Party4_df$Treatment[IncImmig_Dem_Party4_df$term == "Treatment_RealDemocrat Treat"] <- "Immigrants are Democrats Prime"
IncImmig_Dem_Party4_df$Treatment[IncImmig_Dem_Party4_df$term == "Treatment_RealRepublican Treat"] <- "Immigrants are Republicans Prime"
IncImmig_Rep_Party4_df$Treatment[IncImmig_Rep_Party4_df$term == "Treatment_RealDemocrat Treat"] <- "Immigrants are Democrats Prime"
IncImmig_Rep_Party4_df$Treatment[IncImmig_Rep_Party4_df$term == "Treatment_RealRepublican Treat"] <- "Immigrants are Republicans Prime"

IncImmig_Dem_Party4_df$RespSubgroup <- "Democrat"
IncImmig_Rep_Party4_df$RespSubgroup <- "Republican"

results_df <- rbind(IncImmig_Dem_Party4_df,
  IncImmig_Rep_Party4_df)

results_df$RespSubgroup <- factor(results_df$RespSubgroup, 
  levels = c("Democrat", "Republican"))
results_df$RespSubgroup |> table()

custom_labels_5A <- c(
  "Immigrants are Democrats Prime" = "Treatment:\nMany Immigrants\nare Democrats",
  "Immigrants are Republicans Prime" = "Treatment:\nMany Immigrants\nare Republicans"
)

# Plot
(EXP_R_INCREASE_plot <- ggplot(results_df, aes(x = Treatment, y = estimate, color = RespSubgroup, shape = RespSubgroup)) +
    geom_point(position = position_dodge(width = 0.5), size = 4) + 
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high), 
                  width = 0.2, 
                  position = position_dodge(width = 0.5)) + 
    labs(
      title = "Panel A: Support for Increasing Immigration",
      x = NULL,
      y = "Effect of Treatment (Baseline: No Information)"
    ) +
    scale_color_manual(values = c(
      "Democrat" = "blue",
      "Republican" = "red"
    ),
    breaks = c(
      "Republican",
      "Democrat"
    )) +
    scale_shape_manual(values = c(
      "Democrat" = 16, 
      "Republican" = 15  
    ),
    breaks = c(
      "Republican",
      "Democrat"
    )) +
    scale_x_discrete(labels = custom_labels_5A) + 
    theme_minimal() +
    scale_y_continuous(breaks = seq(-1, 1, by = 0.25), limits = c(-1, 1), expand = c(0, 0)) +
    coord_flip() +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
    guides(color = guide_legend(title = "Respondent Subgroup"),
           shape = guide_legend(title = "Respondent Subgroup")) +
    theme(
      text = element_text(family = "Garamond"),
      legend.position = "bottom",
      legend.box.spacing = unit(0, "cm"), 
      plot.title = element_text(hjust = 0.5, size = 17),
      axis.text.y = element_text(size = 15), 
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 16),
      legend.text = element_text(size = 15),
      legend.title = element_text(size = 15), 
      panel.border = element_rect(color = "black", fill = NA, size = 1)
    ))

## PR ~ T----
(PercentRep_Dem_Party4 <- dem_only_df |> 
   group_by(Treatment_Real) |> 
   do(tidy(lm_robust(
     Percent_Republican ~ 1, data = .
   ))))

(PercentRep_Rep_Party4 <- rep_only_df |> 
    group_by(Treatment_Real) |> 
    do(tidy(lm_robust(
      Percent_Republican ~ 1, data = .
    ))))

lm(Percent_Republican ~ Treatment_Real, data = dem_only_df) |> summary()
lm(Percent_Republican ~ Treatment_Real, data = rep_only_df) |> summary()

PercentRep_Dem_Party4$Treatment <- NA
PercentRep_Rep_Party4$Treatment <- NA

PercentRep_Dem_Party4$Treatment[PercentRep_Dem_Party4$Treatment_Real == "Control"] <- "Control"
PercentRep_Dem_Party4$Treatment[PercentRep_Dem_Party4$Treatment_Real == "Democrat Treat"] <- "Immigrants are Democrats Prime"
PercentRep_Dem_Party4$Treatment[PercentRep_Dem_Party4$Treatment_Real == "Republican Treat"] <- "Immigrants are Republicans Prime"
PercentRep_Rep_Party4$Treatment[PercentRep_Rep_Party4$Treatment_Real == "Control"] <- "Control"
PercentRep_Rep_Party4$Treatment[PercentRep_Rep_Party4$Treatment_Real == "Democrat Treat"] <- "Immigrants are Democrats Prime"
PercentRep_Rep_Party4$Treatment[PercentRep_Rep_Party4$Treatment_Real == "Republican Treat"] <- "Immigrants are Republicans Prime"

PercentRep_Dem_Party4$RespSubgroup <- "Democrat"
PercentRep_Rep_Party4$RespSubgroup <- "Republican"

results_df <- rbind(PercentRep_Dem_Party4,
  PercentRep_Rep_Party4)

results_df$RespSubgroup <- factor(results_df$RespSubgroup, 
  levels = c("Democrat", "Republican"))
results_df$RespSubgroup |> table()

results_df$Treatment <- factor(results_df$Treatment, levels = 
  c("Immigrants are Democrats Prime", "Immigrants are Republicans Prime", "Control"))
results_df$Treatment |> table()

custom_labels_5B <- c(
  "Immigrants are Democrats Prime" = "Treatment:\nMany Immigrants\nare Democrats",
  "Immigrants are Republicans Prime" = "Treatment:\nMany Immigrants\nare Republicans"
)

# Plot
(EXP_R_PerceivedRepublican_plot <- ggplot(results_df, aes(x = Treatment, y = estimate, color = RespSubgroup, shape = RespSubgroup)) +
    geom_point(position = position_dodge(width = 0.5), size = 4) + 
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high), 
                  width = 0.2, 
                  position = position_dodge(width = 0.5)) + 
    labs(
      title = "Panel B: Perceived Republican Percentage",
      x = NULL,
      y = "Perceived Percentage of Republican Immigrants"
    ) +
    scale_color_manual(values = c(
      "Democrat" = "blue",
      "Republican" = "red"
    ),
    breaks = c(
      "Republican",
      "Democrat"
    )) +
    scale_shape_manual(values = c(
      "Democrat" = 16,
      "Republican" = 15  
    ),
    breaks = c(
      "Republican",
      "Democrat"
    )) +
    scale_x_discrete(labels = custom_labels_5B) +
    theme_minimal() +
    scale_y_continuous(breaks = seq(20, 60, by = 5), limits = c(20, 60), expand = c(0,0)) +
    coord_flip() +
    guides(color = guide_legend(title = "Respondent Subgroup"),
           shape = guide_legend(title = "Respondent Subgroup")) +
    theme(
      text = element_text(family = "Garamond"),
      legend.position = "bottom",
      legend.box.spacing = unit(0, "cm"), 
      plot.title = element_text(hjust = 0.5, size = 17),
      axis.text.y = element_text(size = 15), 
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 16),
      legend.text = element_text(size = 15),
      legend.title = element_text(size = 15), 
      panel.border = element_rect(color = "black", fill = NA, size = 1)
    ))

## Figure 5 ----
Figure5 <- grid.arrange(EXP_R_INCREASE_plot, EXP_R_PerceivedRepublican_plot, ncol = 2)
ggsave("Figure5.png", plot = Figure5, width = 30, height = 22, units = "cm")

# ******************** ----
# Figure 6----
## DV ~ T ----
(AdmitHypo_Dem_Party4 <- dem_only_df |> 
   group_by(Treatment_Hypo) |> 
   do(tidy(lm_robust(
     IncreaseImmig_Hypo ~ 1, data = .
   ))))

(AdmitHypo_Rep_Party4 <- rep_only_df |> 
    group_by(Treatment_Hypo) |> 
    do(tidy(lm_robust(
      IncreaseImmig_Hypo ~ 1, data = .
    ))))

AdmitHypo_Dem_Party4$Treatment <- NA
AdmitHypo_Rep_Party4$Treatment <- NA

AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "0_D_100_R"] <- "100% Republican"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "25_D_75_R"] <- "75% Republican"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "50_D_50_R"] <- "50%-50% Split"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "75_D_25_R"] <- "75% Democrat"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "100_D_0_R"] <- "100% Democrat"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "0_D_100_R"] <- "100% Republican"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "25_D_75_R"] <- "75% Republican"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "50_D_50_R"] <- "50%-50% Split"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "75_D_25_R"] <- "75% Democrat"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "100_D_0_R"] <- "100% Democrat"

AdmitHypo_Dem_Party4$RespSubgroup <- "Democrat"
AdmitHypo_Rep_Party4$RespSubgroup <- "Republican"

results_df <- rbind(AdmitHypo_Dem_Party4,
  AdmitHypo_Rep_Party4)

results_df$RespSubgroup <- factor(results_df$RespSubgroup, 
  levels = c("Democrat", "Republican"))

results_df$Treatment <- factor(results_df$Treatment, levels = 
  c("100% Republican", "75% Republican", "50%-50% Split", "75% Democrat", "100% Democrat"))

## Figure 6 ----
(Hypo_MainDV <- ggplot(results_df, aes(x = Treatment, y = estimate, color = RespSubgroup, shape = RespSubgroup)) +
   geom_point(position = position_dodge(width = 0.5), size = 4) + 
   geom_errorbar(aes(ymin = conf.low, ymax = conf.high), 
                 width = 0.2, 
                 position = position_dodge(width = 0.5)) + 
   labs(
     x = "Compositions of Immigrant Partisanship",
     y = "Support for Immigration"
   ) +
   scale_color_manual(values = c(
     "Democrat" = "blue",
     "Republican" = "red"
   ),
   breaks = c(
     "Republican",
     "Democrat"
   )) +
   scale_shape_manual(values = c(
     "Democrat" = 16,  # Circle
     "Republican" = 15  # Square
   ),
   breaks = c(
     "Republican",
     "Democrat"
   )) +
   theme_minimal() +
   scale_y_continuous(breaks = seq(1, 4, by = 0.5), limits = c(1, 4))+
   coord_flip() +
   guides(color = guide_legend(title = "Respondent Subgroup"),
          shape = guide_legend(title = "Respondent Subgroup")) +
   theme(
     text = element_text(family = "Garamond"),
     legend.position = "bottom",
     legend.box.spacing = unit(0, "cm"), 
     axis.text.y = element_text(size = 15),
     axis.title.y = element_text(size = 16),
     axis.text.x = element_text(size = 12),
     axis.title.x = element_text(size = 16),
     legend.text = element_text(size = 15),
     legend.title = element_text(size = 15), 
     panel.border = element_rect(color = "black", fill = NA, size = 1)
   ))

Figure6 <- grid.arrange(Hypo_MainDV, ncol = 1)
ggsave("Figure6.png", plot = Figure6, width = 30, height = 22, units = "cm")

# ******************** ----
# Files for Publication ----
## Figure 2 ----
Figure2_eps <- PerceivedParty_Democrats + PerceivedParty_Republicans +
  plot_layout(ncol = 2) & 
  theme(text = element_text(family = "Garamond"))
ggsave("fig. 2.eps", plot = Figure2_eps, width = 30, height = 22, units = "cm", dpi = 300)

## Figure 3 ----
Figure3_eps <- GenderIssue_All + WelfareIssue_All +
  plot_layout(ncol = 2) & 
  theme(text = element_text(family = "Garamond"))
ggsave("fig. 3.eps", plot = Figure3_eps, width = 30, height = 22, units = "cm", dpi = 300)

## Figure 4 ----
Figure4_eps <- democrat_plot + republican_plot +
  plot_layout(ncol = 1) & 
  theme(text = element_text(family = "Garamond"))
ggsave("fig. 4.eps", plot = Figure4_eps, width = 30, height = 22, units = "cm", dpi = 300)

Figure4 <- grid.arrange(democrat_plot, republican_plot, ncol = 1)

## Figure 5 ----
Figure5_eps <- EXP_R_INCREASE_plot + EXP_R_PerceivedRepublican_plot +
  plot_layout(ncol = 2) & 
  theme(text = element_text(family = "Garamond"))
ggsave("fig. 5.eps", plot = Figure5_eps, width = 30, height = 22, units = "cm", dpi = 300)

## Figure 6 ----
Figure6_eps <- Hypo_MainDV + 
  plot_layout(ncol = 1) & 
  theme(text = element_text(family = "Garamond"))
ggsave("fig. 6.eps", plot = Figure6_eps, width = 30, height = 22, units = "cm", dpi = 300)


# ******************** ----
# Appendix C: 2024 Vote ----
## Kamala Harris Resp----
group_columns <- c("X2024Vote_American2","X2024Vote_Immigrant2", "X2024Vote_Mexican2", 
                   "X2024Vote_Chinese2", "X2024Vote_Indian2", "X2024Vote_German2",
                   "X2024Vote_Cuban2", "X2024Vote_Russian2", "X2024Vote_Muslim2",
                   "X2024Vote_African2", "X2024Vote_Border2")

results <- data.frame(
  Group = character(),
  harris_Mean = numeric(),
  trump_Mean = numeric(),
  Difference = numeric(),
  harris_SE = numeric(),
  trump_SE = numeric(),
  Diff_SE = numeric(),
  harris_Lower_CI = numeric(),
  harris_Upper_CI = numeric(),
  trump_Lower_CI = numeric(),
  trump_Upper_CI = numeric(),
  Diff_Lower_CI = numeric(),
  Diff_Upper_CI = numeric(),
  stringsAsFactors = FALSE
)

z_value <- 1.96

for (group_col in group_columns) {
  harris_col <- paste0(group_col, "B_Harris")
  trump_col <- paste0(group_col, "B_Trump")
  
  harris_only_df <- harris_only_df %>%
    mutate(!!harris_col := ifelse(!!sym(group_col) == 0, 1, 0),
           !!trump_col := ifelse(!!sym(group_col) == 1, 1, 0))
  
  valid_harris_only_df <- harris_only_df %>%
    filter((!!sym(harris_col) == 1) | (!!sym(trump_col) == 1))
  
  mean_harris <- mean(valid_harris_only_df[[harris_col]], na.rm = TRUE)
  mean_trump <- mean(valid_harris_only_df[[trump_col]], na.rm = TRUE)
  se_harris <- sd(valid_harris_only_df[[harris_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_harris_only_df[[harris_col]])))
  se_trump <- sd(valid_harris_only_df[[trump_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_harris_only_df[[trump_col]])))
  
  difference <- mean_trump - mean_harris 
  se_diff <- sqrt(se_harris^2 + se_trump^2)
  
  harris_lower_ci <- mean_harris - z_value * se_harris
  harris_upper_ci <- mean_harris + z_value * se_harris
  trump_lower_ci <- mean_trump - z_value * se_trump
  trump_upper_ci <- mean_trump + z_value * se_trump
  diff_lower_ci <- difference - z_value * se_diff
  diff_upper_ci <- difference + z_value * se_diff
  
  results <- results %>%
    add_row(Group = group_col,
            harris_Mean = mean_harris, trump_Mean = mean_trump, Difference = difference,
            harris_SE = se_harris, trump_SE = se_trump, Diff_SE = se_diff,
            harris_Lower_CI = harris_lower_ci, harris_Upper_CI = harris_upper_ci,
            trump_Lower_CI = trump_lower_ci, trump_Upper_CI = trump_upper_ci,
            Diff_Lower_CI = diff_lower_ci, Diff_Upper_CI = diff_upper_ci)
}

results$Group[results$Group == "X2024Vote_American2"] <- "X2024Vote_Most\nAmericans2"
results$Group[results$Group == "X2024Vote_Immigrant2"] <- "X2024Vote_Immigrants\n(in general)2"

results <- results %>%
  arrange(Difference)

# Check
results
total_responses <- sum(!is.na(harris_only_df$X2024Vote_Mexican2))
prop_1_2_3 <- sum(harris_only_df$X2024Vote_Mexican2 == 0, na.rm = TRUE) / total_responses
prop_5_6_7 <- sum(harris_only_df$X2024Vote_Mexican2 == 1, na.rm = TRUE) / total_responses
prop_1_2_3
prop_5_6_7

results <- results %>%
  arrange(rev(Difference)) %>%
  mutate(Group = factor(Group, levels = rev(Group)))

results$Group <- gsub("X2024Vote_", "", results$Group)
results$Group <- gsub("2", "", results$Group)

results <- results %>%
  mutate(harris_Mean2 = -harris_Mean)

results_melted <- results %>%
  dplyr::select(Group, trump_Mean, harris_Mean, trump_Lower_CI, trump_Upper_CI, harris_Lower_CI, harris_Upper_CI) %>%
  pivot_longer(cols = c(trump_Mean, harris_Mean),
               names_to = "variable",
               values_to = "Mean") %>%
  mutate(
    Lower_CI = ifelse(variable == "trump_Mean", trump_Lower_CI, harris_Lower_CI),
    Upper_CI = ifelse(variable == "trump_Mean", trump_Upper_CI, harris_Upper_CI)
  ) %>%
  dplyr::select(Group, variable, Mean, Lower_CI, Upper_CI)

print(results_melted, n = 30)

results_melted$Group <- factor(results_melted$Group, levels = unique(results$Group))

results_melted <- results_melted %>%
  mutate(value = ifelse(variable == "harris_Mean", -Mean, Mean))
results_melted <- results_melted %>%
  mutate(Lower_CI2 = ifelse(variable == "harris_Mean", -Lower_CI, Lower_CI))
results_melted <- results_melted %>%
  mutate(Upper_CI2 = ifelse(variable == "harris_Mean", -Upper_CI, Upper_CI))

trump_label <- "<--- Perceived Harris Voter" 
harris_label <- "Perceived Trump Voter --->"

breaks <- scales::rescale(c(0.1, 0.9), from = c(0, 1), to = range(c(-0.8, 0.8)))

custom_labels_harris <- c("60%", "40%", "32%", "68%",
                          "32%", "68%", "31%", "69%",
                          "19%", "81%", "18%", "82%",
                          "12%", "88%", "10%", "90%",
                          "8%", "92%", "7%", "93%",
                          "7%", "93%")  

# Plot
(Perceived2024Vote_Harris <- ggplot() +
    geom_bar(data = results_melted, aes(x = Group, y = value, fill = variable), 
             stat = "identity", alpha = 0.7, width = 0.6) +
    geom_errorbar(data = results_melted, aes(x = Group, ymin = Lower_CI2, ymax = Upper_CI2),
                  position = position_dodge(width = 1), width = 0.1) +
    scale_fill_manual(values = c("trump_Mean" = "red", "harris_Mean" = "blue"),
                      labels = c("trump_Mean" = "Republican", "harris_Mean" = "Democrat")) +
    geom_point(data = results, aes(x = Group, y = Difference), color = "black", size = 4, shape = 18) +
    geom_point(data = results, aes(x = Group, y = trump_Mean), color = "black", size = 4, shape = 22, fill = "red") +
    geom_point(data = results, aes(x = Group, y = harris_Mean2), color = "black", size = 4, shape = 21, fill = "blue") +
    geom_line(data = results, aes(x = Group, y = Difference, group = 1), 
              color = "black", linetype = "dashed") +
    labs(title = "Panel A: Kamala Harris Voters",
         x = NULL,
         y = "Perceived 2024 Vote Preference") +
    coord_flip() +
    theme_minimal() +
    scale_y_continuous(limits = c(-1, 1), 
                       breaks = seq(-1, 1, by = 0.2),
                       sec.axis = sec_axis(~ ., 
                                           breaks = breaks, 
                                           labels = c(trump_label, harris_label))) +
    geom_text(data = results_melted, aes(x = Group, y = value, label = custom_labels_harris), 
              position = position_dodge(width = 0.5), vjust = -1.8, size = 5, color = "black") +
    theme(axis.text.y = element_text(angle = 0, hjust = 1),
          axis.ticks = element_blank(), 
          legend.position = "none") + 
    theme(
      plot.title = element_text(hjust = 0.5, size = 16),
      axis.text.y = element_text(size = 12), 
      axis.title.y = element_text(size = 14),
      axis.text.y.right = element_text(size = 12),  
      axis.title.y.right = element_text(size = 14),
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 14) 
    ) + 
    geom_hline(yintercept = 0, size = 1, color = "black")) +
  theme(panel.border = element_rect(colour = "black", fill = NA, size = 1))

## Republican Resp ----
group_columns <- c("X2024Vote_American2","X2024Vote_Immigrant2", "X2024Vote_Mexican2", 
                   "X2024Vote_Chinese2", "X2024Vote_Indian2", "X2024Vote_German2",
                   "X2024Vote_Cuban2", "X2024Vote_Russian2", "X2024Vote_Muslim2",
                   "X2024Vote_African2", "X2024Vote_Border2")

results <- data.frame(
  Group = character(),
  harris_Mean = numeric(),
  trump_Mean = numeric(),
  Difference = numeric(),
  harris_SE = numeric(),
  trump_SE = numeric(),
  Diff_SE = numeric(),
  harris_Lower_CI = numeric(),
  harris_Upper_CI = numeric(),
  trump_Lower_CI = numeric(),
  trump_Upper_CI = numeric(),
  Diff_Lower_CI = numeric(),
  Diff_Upper_CI = numeric(),
  stringsAsFactors = FALSE
)

z_value <- 1.96

for (group_col in group_columns) {
  harris_col <- paste0(group_col, "B_Harris")
  trump_col <- paste0(group_col, "B_Trump")
  
  trump_only_df <- trump_only_df %>%
    mutate(!!harris_col := ifelse(!!sym(group_col) == 0, 1, 0),
           !!trump_col := ifelse(!!sym(group_col) == 1, 1, 0))
  
  valid_trump_only_df <- trump_only_df %>%
    filter((!!sym(harris_col) == 1) | (!!sym(trump_col) == 1))
  
  mean_harris <- mean(valid_trump_only_df[[harris_col]], na.rm = TRUE)
  mean_trump <- mean(valid_trump_only_df[[trump_col]], na.rm = TRUE)
  se_harris <- sd(valid_trump_only_df[[harris_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_trump_only_df[[harris_col]])))
  se_trump <- sd(valid_trump_only_df[[trump_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_trump_only_df[[trump_col]])))
  
  difference <- mean_trump - mean_harris 
  se_diff <- sqrt(se_harris^2 + se_trump^2)
  
  harris_lower_ci <- mean_harris - z_value * se_harris
  harris_upper_ci <- mean_harris + z_value * se_harris
  trump_lower_ci <- mean_trump - z_value * se_trump
  trump_upper_ci <- mean_trump + z_value * se_trump
  diff_lower_ci <- difference - z_value * se_diff
  diff_upper_ci <- difference + z_value * se_diff
  
  results <- results %>%
    add_row(Group = group_col,
            harris_Mean = mean_harris, trump_Mean = mean_trump, Difference = difference,
            harris_SE = se_harris, trump_SE = se_trump, Diff_SE = se_diff,
            harris_Lower_CI = harris_lower_ci, harris_Upper_CI = harris_upper_ci,
            trump_Lower_CI = trump_lower_ci, trump_Upper_CI = trump_upper_ci,
            Diff_Lower_CI = diff_lower_ci, Diff_Upper_CI = diff_upper_ci)
}

results$Group[results$Group == "X2024Vote_American2"] <- "X2024Vote_Most\nAmericans2"
results$Group[results$Group == "X2024Vote_Immigrant2"] <- "X2024Vote_Immigrants\n(in general)2"

results <- results %>%
  arrange(Difference)

# Check
results
total_responses <- sum(!is.na(trump_only_df$X2024Vote_Mexican2))
prop_1_2_3 <- sum(trump_only_df$X2024Vote_Mexican2 == 1, na.rm = TRUE) / total_responses
prop_5_6_7 <- sum(trump_only_df$X2024Vote_Mexican2 == 0, na.rm = TRUE) / total_responses
prop_1_2_3
prop_5_6_7

results <- results %>%
  arrange(rev(Difference)) %>%
  mutate(Group = factor(Group, levels = rev(Group)))

results$Group <- gsub("X2024Vote_", "", results$Group)
results$Group <- gsub("2", "", results$Group)

results <- results %>%
  mutate(harris_Mean2 = -harris_Mean)

results_melted <- results %>%
  dplyr::select(Group, trump_Mean, harris_Mean, trump_Lower_CI, trump_Upper_CI, harris_Lower_CI, harris_Upper_CI) %>%
  pivot_longer(cols = c(trump_Mean, harris_Mean),
               names_to = "variable",
               values_to = "Mean") %>%
  mutate(
    Lower_CI = ifelse(variable == "trump_Mean", trump_Lower_CI, harris_Lower_CI),
    Upper_CI = ifelse(variable == "trump_Mean", trump_Upper_CI, harris_Upper_CI)
  ) %>%
  dplyr::select(Group, variable, Mean, Lower_CI, Upper_CI)

print(results_melted, n = 30)

results_melted$Group <- factor(results_melted$Group, levels = unique(results$Group))

results_melted <- results_melted %>%
  mutate(value = ifelse(variable == "harris_Mean", -Mean, Mean))
results_melted <- results_melted %>%
  mutate(Lower_CI2 = ifelse(variable == "harris_Mean", -Lower_CI, Lower_CI))
results_melted <- results_melted %>%
  mutate(Upper_CI2 = ifelse(variable == "harris_Mean", -Upper_CI, Upper_CI))

trump_label <- "<--- Perceived Harris Voter" 
harris_label <- "Perceived Trump Voter --->"

breaks <- scales::rescale(c(0.1, 0.9), from = c(0, 1), to = range(c(-0.8, 0.8)))

custom_labels_trump <- c("88%", "12%", "70%", "30%",
                         "70%", "30%", "52%", "48%",
                         "52%", "49%", "49%", "51%",
                         "39%", "61%", "36%", "64%",
                         "35%", "65%", "32%", "68%",
                         "27%", "73%")  

# Plot
(Perceived2024Vote_Trump <- ggplot() +
    geom_bar(data = results_melted, aes(x = Group, y = value, fill = variable), 
             stat = "identity", alpha = 0.7, width = 0.6) +
    geom_errorbar(data = results_melted, aes(x = Group, ymin = Lower_CI2, ymax = Upper_CI2),
                  position = position_dodge(width = 1), width = 0.1) +
    scale_fill_manual(values = c("trump_Mean" = "red", "harris_Mean" = "blue"),
                      labels = c("trump_Mean" = "Republican", "harris_Mean" = "Democrat")) +
    geom_point(data = results, aes(x = Group, y = Difference), color = "black", size = 4, shape = 18) +
    geom_point(data = results, aes(x = Group, y = trump_Mean), color = "black", size = 4, shape = 22, fill = "red") +
    geom_point(data = results, aes(x = Group, y = harris_Mean2), color = "black", size = 4, shape = 21, fill = "blue") +
    geom_line(data = results, aes(x = Group, y = Difference, group = 1), 
              color = "black", linetype = "dashed") +
    labs(title = "Panel B: Donald Trump Voters",
         x = NULL,
         y = "Perceived 2024 Vote Preference") +
    coord_flip() +
    theme_minimal() +
    scale_y_continuous(limits = c(-1, 1), 
                       breaks = seq(-1, 1, by = 0.2),
                       sec.axis = sec_axis(~ ., 
                                           breaks = breaks,  
                                           labels = c(trump_label, harris_label))) +
    geom_text(data = results_melted, aes(x = Group, y = value, label = custom_labels_trump), 
              position = position_dodge(width = 0.5), vjust = -1.8, size = 5, color = "black") +
    theme(axis.text.y = element_text(angle = 0, hjust = 1),
          axis.ticks = element_blank(), 
          legend.position = "none") +  
    theme(
      plot.title = element_text(hjust = 0.5, size = 16),
      axis.text.y = element_text(size = 12),  
      axis.title.y = element_text(size = 14), 
      axis.text.y.right = element_text(size = 12), 
      axis.title.y.right = element_text(size = 14),
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 14) 
    ) + 
    geom_hline(yintercept = 0, size = 1, color = "black")) +
  theme(panel.border = element_rect(colour = "black", fill = NA, size = 1))

## Appendix C ----
AppendixC.Vote2024 <- grid.arrange(Perceived2024Vote_Harris, Perceived2024Vote_Trump, ncol = 2)
ggsave("AppendixC.Vote2024.png", plot = AppendixC.Vote2024, width = 30, height = 22, units = "cm")

# ******************** ----
# Appendix E: Experiment 2 DV as Opposition ----
(AdmitHypo_Dem_Party4 <- dem_only_df |> 
   group_by(Treatment_Hypo) |> 
   do(tidy(lm_robust(
     Decrease_hypo_binary ~ 1, data = .
   ))))

(AdmitHypo_Rep_Party4 <- rep_only_df |> 
    group_by(Treatment_Hypo) |> 
    do(tidy(lm_robust(
      Decrease_hypo_binary ~ 1, data = .
    ))))

AdmitHypo_Dem_Party4$Treatment <- NA
AdmitHypo_Rep_Party4$Treatment <- NA

AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "0_D_100_R"] <- "100% Republican"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "25_D_75_R"] <- "75% Republican"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "50_D_50_R"] <- "50%-50% Split"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "75_D_25_R"] <- "75% Democrat"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "100_D_0_R"] <- "100% Democrat"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "0_D_100_R"] <- "100% Republican"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "25_D_75_R"] <- "75% Republican"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "50_D_50_R"] <- "50%-50% Split"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "75_D_25_R"] <- "75% Democrat"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "100_D_0_R"] <- "100% Democrat"

AdmitHypo_Dem_Party4$RespSubgroup <- "Democrat"
AdmitHypo_Rep_Party4$RespSubgroup <- "Republican"

results_df <- rbind(AdmitHypo_Dem_Party4,
  AdmitHypo_Rep_Party4)

results_df$RespSubgroup <- factor(results_df$RespSubgroup, 
  levels = c("Democrat", "Republican"))

results_df$Treatment <- factor(results_df$Treatment, levels = 
  c("100% Republican", "75% Republican", "50%-50% Split", "75% Democrat", "100% Democrat"))

(Opposition_DV <- ggplot(results_df, aes(x = Treatment, y = estimate, color = RespSubgroup, shape = RespSubgroup)) +
    geom_point(position = position_dodge(width = 0.5), size = 4) + 
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high), 
                  width = 0.2, 
                  position = position_dodge(width = 0.5)) + 
    labs(
      title = NULL,
      x = "Hypothetical Compositions of Immigrant Partisanship",
      y = "Opposition to Immigration"
    ) +
    scale_color_manual(values = c(
      "Democrat" = "blue",
      "Republican" = "red"
    ),
    breaks = c(
      "Republican",
      "Democrat"
    )) +
    scale_shape_manual(values = c(
      "Democrat" = 16, 
      "Republican" = 15  
    ),
    breaks = c(
      "Republican",
      "Democrat"
    )) +
    theme_minimal() +   
    coord_flip() +
    guides(color = guide_legend(title = "Respondent Subgroup"),
           shape = guide_legend(title = "Respondent Subgroup")) +
    theme(
      legend.position = "bottom",
      legend.box.spacing = unit(0, "cm"), 
      plot.title = element_text(hjust = 0.5, size = 20),
      axis.text.y = element_text(size = 12),  
      axis.title.y = element_text(size = 14),  
      axis.text.y.right = element_text(size = 12), 
      axis.title.y.right = element_text(size = 14),
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 14),
      panel.border = element_rect(color = "black", fill = NA, size = 1)
    ))

# Appendix E ----
(AppendixE.Opposition_DV <- Opposition_DV)
AppendixE.Opposition_DV2 <- grid.arrange(AppendixE.Opposition_DV, ncol = 1)
ggsave("AppendixE.Opposition_DV.png", plot = AppendixE.Opposition_DV2, width = 30, height = 22, units = "cm")

# ******************** ----
# Appendix F: Ordering Effects ----
# Constraining sample to only those in the control condition in Experiment 1
ordering_df <- df |> filter(df$Treatment_Real == "Control")
rep_only_ordering_df <- ordering_df |> filter(RespParty == "Republican")
dem_only_ordering_df <- ordering_df |> filter(RespParty == "Democrat")

nrow(ordering_df)
nrow(rep_only_ordering_df)
nrow(dem_only_ordering_df)

# 4 regression outputs
(AdmitHypo_Dem_Party4 <- dem_only_ordering_df |> 
    group_by(Treatment_Hypo) |> 
    do(tidy(lm_robust(
      IncreaseImmig_Hypo ~ 1, data = .
    ))))

(AdmitHypo_Rep_Party4 <- rep_only_ordering_df |> 
    group_by(Treatment_Hypo) |> 
    do(tidy(lm_robust(
      IncreaseImmig_Hypo ~ 1, data = .
    ))))

# Add grouping columns
AdmitHypo_Dem_Party4$Treatment <- NA
AdmitHypo_Rep_Party4$Treatment <- NA

AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "0_D_100_R"] <- "100% Republican"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "25_D_75_R"] <- "75% Republican"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "50_D_50_R"] <- "50%-50% Split"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "75_D_25_R"] <- "75% Democrat"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "100_D_0_R"] <- "100% Democrat"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "0_D_100_R"] <- "100% Republican"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "25_D_75_R"] <- "75% Republican"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "50_D_50_R"] <- "50%-50% Split"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "75_D_25_R"] <- "75% Democrat"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "100_D_0_R"] <- "100% Democrat"

AdmitHypo_Dem_Party4$RespSubgroup <- "Democrat"
AdmitHypo_Rep_Party4$RespSubgroup <- "Republican"

results_df <- rbind(AdmitHypo_Dem_Party4,
  AdmitHypo_Rep_Party4)

results_df$RespSubgroup <- factor(results_df$RespSubgroup, 
  levels = c("Democrat", "Republican"))

results_df$Treatment <- factor(results_df$Treatment, levels = 
  c("100% Republican", "75% Republican", "50%-50% Split", "75% Democrat", "100% Democrat"))

(Ordering <- ggplot(results_df, aes(x = Treatment, y = estimate, color = RespSubgroup, shape = RespSubgroup)) +
    geom_point(position = position_dodge(width = 0.5), size = 4) + 
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high), 
                  width = 0.2, 
                  position = position_dodge(width = 0.5)) + 
    labs(
      x = "Hypothetical Compositions of Immigrant Partisanship",
      y = "Support for Immigration"
    ) +
    scale_color_manual(values = c(
      "Democrat" = "blue",
      "Republican" = "red"
    ),
    breaks = c(
      "Republican",
      "Democrat"
    )) +
    scale_shape_manual(values = c(
      "Democrat" = 16,  
      "Republican" = 15  
    ),
    breaks = c(
      "Republican",
      "Democrat"
    )) +
    theme_minimal() +
    scale_y_continuous(breaks = seq(1, 4, by = 0.5), limits = c(1, 4))+
    coord_flip() +
    guides(color = guide_legend(title = "Respondent Subgroup"),
           shape = guide_legend(title = "Respondent Subgroup")) +
    theme(
      legend.position = "bottom",
      legend.box.spacing = unit(0, "cm"), 
      plot.title = element_text(hjust = 0.5, size = 20),
      axis.text.y = element_text(size = 12), 
      axis.title.y = element_text(size = 14),
      axis.text.y.right = element_text(size = 12),
      axis.title.y.right = element_text(size = 14),
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 14),
      panel.border = element_rect(color = "black", fill = NA, size = 1) 
    ))

# Appendix F ----
(AppendixF.Ordering <- Ordering)
AppendixF.Ordering2 <- grid.arrange(AppendixF.Ordering, ncol = 1)
ggsave("AppendixFOrdering.png", plot = AppendixF.Ordering2, width = 30, height = 22, units = "cm")

# ******************** ----
# Appendix G1: Figure 2 Including Independents ----
rep_plusInd_df <- df |> filter(RespParty2 == "Republican")
dem_plusInd_df <- df |> filter(RespParty2 == "Democrat")
rep_plusInd_df$Treatment_Hypo <- factor(rep_plusInd_df$Treatment_Hypo, 
  levels = c("100_D_0_R", "75_D_25_R", "50_D_50_R", "25_D_75_R", "0_D_100_R"))

## Democrat Resp 
group_columns <- c("Party_American2","Party_Immigrant2", "Party_Mexican2", 
                   "Party_Chinese2", "Party_Indian2", "Party_German2",
                   "Party_Cuban2", "Party_Russian2", "Party_Muslim2",
                   "Party_African2", "Party_Border2")

results <- data.frame(
  Group = character(),
  Dem_Mean = numeric(),
  Rep_Mean = numeric(),
  Difference = numeric(),
  Dem_SE = numeric(),
  Rep_SE = numeric(),
  Diff_SE = numeric(),
  Dem_Lower_CI = numeric(),
  Dem_Upper_CI = numeric(),
  Rep_Lower_CI = numeric(),
  Rep_Upper_CI = numeric(),
  Diff_Lower_CI = numeric(),
  Diff_Upper_CI = numeric(),
  stringsAsFactors = FALSE
)

z_value <- 1.96

for (group_col in group_columns) {
  dem_col <- paste0(group_col, "B_Dem")
  rep_col <- paste0(group_col, "B_Rep")
  ind_col <- paste0(group_col, "B_Ind")
  
  dem_plusInd_df <- dem_plusInd_df %>%
    mutate(!!dem_col := ifelse(!!sym(group_col) %in% c(1, 2, 3), 1, 0),
           !!rep_col := ifelse(!!sym(group_col) %in% c(5, 6, 7), 1, 0),
           !!ind_col := ifelse(!!sym(group_col) %in% c(4), 1, 0))
  
  valid_dem_plusInd_df <- dem_plusInd_df %>%
    filter((!!sym(dem_col) == 1) | (!!sym(rep_col) == 1) | (!!sym(ind_col) == 1))
  
  mean_dem <- mean(valid_dem_plusInd_df[[dem_col]], na.rm = TRUE)
  mean_rep <- mean(valid_dem_plusInd_df[[rep_col]], na.rm = TRUE)
  se_dem <- sd(valid_dem_plusInd_df[[dem_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_dem_plusInd_df[[dem_col]])))
  se_rep <- sd(valid_dem_plusInd_df[[rep_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_dem_plusInd_df[[rep_col]])))
  
  difference <- mean_rep - mean_dem 
  se_diff <- sqrt(se_dem^2 + se_rep^2)
  
  dem_lower_ci <- mean_dem - z_value * se_dem
  dem_upper_ci <- mean_dem + z_value * se_dem
  rep_lower_ci <- mean_rep - z_value * se_rep
  rep_upper_ci <- mean_rep + z_value * se_rep
  diff_lower_ci <- difference - z_value * se_diff
  diff_upper_ci <- difference + z_value * se_diff
  
  results <- results %>%
    add_row(Group = group_col,
            Dem_Mean = mean_dem, Rep_Mean = mean_rep, Difference = difference,
            Dem_SE = se_dem, Rep_SE = se_rep, Diff_SE = se_diff,
            Dem_Lower_CI = dem_lower_ci, Dem_Upper_CI = dem_upper_ci,
            Rep_Lower_CI = rep_lower_ci, Rep_Upper_CI = rep_upper_ci,
            Diff_Lower_CI = diff_lower_ci, Diff_Upper_CI = diff_upper_ci)
}

results$Group[results$Group == "Party_American2"] <- "Party_Most\nAmericans2"
results$Group[results$Group == "Party_Immigrant2"] <- "Party_Immigrants\n(in general)2"

results <- results %>%
  arrange(Difference)

# Check
results
total_responses <- sum(!is.na(dem_plusInd_df$Party_Mexican2))
prop_1_2_3 <- sum(dem_plusInd_df$Party_Mexican2 %in% c(1, 2, 3), na.rm = TRUE) / total_responses
prop_5_6_7 <- sum(dem_plusInd_df$Party_Mexican2 %in% c(5, 6, 7), na.rm = TRUE) / total_responses
prop_1_2_3
prop_5_6_7

results <- results %>%
  arrange(rev(Difference)) %>%
  mutate(Group = factor(Group, levels = rev(Group)))

results$Group <- gsub("Party_", "", results$Group)
results$Group <- gsub("2", "", results$Group)

results <- results %>%
  mutate(Dem_Mean2 = -Dem_Mean)

results_melted <- results %>%
  dplyr::select(Group, Rep_Mean, Dem_Mean, Rep_Lower_CI, Rep_Upper_CI, Dem_Lower_CI, Dem_Upper_CI) %>%
  pivot_longer(cols = c(Rep_Mean, Dem_Mean),
               names_to = "variable",
               values_to = "Mean") %>%
  mutate(
    Lower_CI = ifelse(variable == "Rep_Mean", Rep_Lower_CI, Dem_Lower_CI),
    Upper_CI = ifelse(variable == "Rep_Mean", Rep_Upper_CI, Dem_Upper_CI)
  ) %>%
  dplyr::select(Group, variable, Mean, Lower_CI, Upper_CI)

print(results_melted, n = 30)

results_melted$Group <- factor(results_melted$Group, levels = unique(results$Group))

results_melted <- results_melted %>%
  mutate(value = ifelse(variable == "Dem_Mean", -Mean, Mean))
results_melted <- results_melted %>%
  mutate(Lower_CI2 = ifelse(variable == "Dem_Mean", -Lower_CI, Lower_CI))
results_melted <- results_melted %>%
  mutate(Upper_CI2 = ifelse(variable == "Dem_Mean", -Upper_CI, Upper_CI))

republican_label <- "<--- Perceived Democrat" 
democrat_label <- "Perceived Republican --->"

breaks <- scales::rescale(c(0.25, 0.75), from = c(0, 1), to = range(c(-0.8, 0.8)))

custom_labels_dem <- c("52%", "25%", "33%", "37%",
                       "33%", "47%", "24%", "42%",
                       "28%", "47%", "25%", "48%",
                       "20%", "63%", "13%", "65%",
                       "9%", "66%", "9%", "71%",
                       "10%", "73%")  

# Plot
(PerceivedParty_Democrats_Ind <- ggplot() +
    geom_bar(data = results_melted, aes(x = Group, y = value, fill = variable), 
             stat = "identity", alpha = 0.7, width = 0.6) +
    geom_errorbar(data = results_melted, aes(x = Group, ymin = Lower_CI2, ymax = Upper_CI2),
                  position = position_dodge(width = 1), width = 0.1) +
    scale_fill_manual(values = c("Rep_Mean" = "red", "Dem_Mean" = "blue"),
                      labels = c("Rep_Mean" = "Republican", "Dem_Mean" = "Democrat")) +
    geom_point(data = results, aes(x = Group, y = Difference), color = "black", size = 4, shape = 18) +
    geom_point(data = results, aes(x = Group, y = Rep_Mean), color = "black", size = 4, shape = 22, fill = "red") +
    geom_point(data = results, aes(x = Group, y = Dem_Mean2), color = "black", size = 4, shape = 21, fill = "blue") +
    geom_line(data = results, aes(x = Group, y = Difference, group = 1), 
              color = "black", linetype = "dashed") +
    labs(title = "Panel A: Democratic Respondents",
         x = NULL,
         y = "Perceived Future Party Affiliation") +
    coord_flip() +
    theme_minimal() +
    scale_y_continuous(limits = c(-0.8, 0.8), 
                       breaks = seq(-0.8, 0.8, by = 0.2),
                       sec.axis = sec_axis(~ ., 
                                           breaks = breaks, 
                                           labels = c(republican_label, democrat_label))) +
    geom_text(data = results_melted, aes(x = Group, y = value, label = custom_labels_dem), 
              position = position_dodge(width = 0.5), vjust = -1.8, size = 5, color = "black") +
    theme(axis.text.y = element_text(angle = 0, hjust = 1),
          axis.ticks = element_blank(),  
          legend.position = "none") + 
    theme(
      plot.title = element_text(hjust = 0.5, size = 16),
      axis.text.y = element_text(size = 12), 
      axis.title.y = element_text(size = 14),  
      axis.text.y.right = element_text(size = 12),  
      axis.title.y.right = element_text(size = 14),
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 14) 
    ) + 
    geom_hline(yintercept = 0, size = 1, color = "black")) +
  theme(panel.border = element_rect(colour = "black", fill = NA, size = 1))

## Republican Resp
group_columns <- c("Party_American2","Party_Immigrant2", "Party_Mexican2", 
                   "Party_Chinese2", "Party_Indian2", "Party_German2",
                   "Party_Cuban2", "Party_Russian2", "Party_Muslim2",
                   "Party_African2", "Party_Border2")

results <- data.frame(
  Group = character(),
  Dem_Mean = numeric(),
  Rep_Mean = numeric(),
  Difference = numeric(),
  Dem_SE = numeric(),
  Rep_SE = numeric(),
  Diff_SE = numeric(),
  Dem_Lower_CI = numeric(),
  Dem_Upper_CI = numeric(),
  Rep_Lower_CI = numeric(),
  Rep_Upper_CI = numeric(),
  Diff_Lower_CI = numeric(),
  Diff_Upper_CI = numeric(),
  stringsAsFactors = FALSE
)

z_value <- 1.96

for (group_col in group_columns) {
  dem_col <- paste0(group_col, "B_Dem")
  rep_col <- paste0(group_col, "B_Rep")
  ind_col <- paste0(group_col, "B_Ind")
  
  rep_plusInd_df <- rep_plusInd_df %>%
    mutate(!!dem_col := ifelse(!!sym(group_col) %in% c(1, 2, 3), 1, 0),
           !!rep_col := ifelse(!!sym(group_col) %in% c(5, 6, 7), 1, 0),
           !!ind_col := ifelse(!!sym(group_col) %in% c(4), 1, 0))
  
  valid_rep_plusInd_df <- rep_plusInd_df %>%
    filter((!!sym(dem_col) == 1) | (!!sym(rep_col) == 1) | (!!sym(ind_col) == 1))
  
  mean_dem <- mean(valid_rep_plusInd_df[[dem_col]], na.rm = TRUE)
  mean_rep <- mean(valid_rep_plusInd_df[[rep_col]], na.rm = TRUE)
  se_dem <- sd(valid_rep_plusInd_df[[dem_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_rep_plusInd_df[[dem_col]])))
  se_rep <- sd(valid_rep_plusInd_df[[rep_col]], na.rm = TRUE) / sqrt(sum(!is.na(valid_rep_plusInd_df[[rep_col]])))
  
  difference <- mean_rep - mean_dem 
  se_diff <- sqrt(se_dem^2 + se_rep^2)
  
  dem_lower_ci <- mean_dem - z_value * se_dem
  dem_upper_ci <- mean_dem + z_value * se_dem
  rep_lower_ci <- mean_rep - z_value * se_rep
  rep_upper_ci <- mean_rep + z_value * se_rep
  diff_lower_ci <- difference - z_value * se_diff
  diff_upper_ci <- difference + z_value * se_diff
  
  results <- results %>%
    add_row(Group = group_col,
            Dem_Mean = mean_dem, Rep_Mean = mean_rep, Difference = difference,
            Dem_SE = se_dem, Rep_SE = se_rep, Diff_SE = se_diff,
            Dem_Lower_CI = dem_lower_ci, Dem_Upper_CI = dem_upper_ci,
            Rep_Lower_CI = rep_lower_ci, Rep_Upper_CI = rep_upper_ci,
            Diff_Lower_CI = diff_lower_ci, Diff_Upper_CI = diff_upper_ci)
}

results$Group[results$Group == "Party_American2"] <- "Party_Most\nAmericans2"
results$Group[results$Group == "Party_Immigrant2"] <- "Party_Immigrants\n(in general)2"

results <- results %>%
  arrange(Difference)

# Check
results
total_responses <- sum(!is.na(rep_plusInd_df$Party_Mexican2))
prop_1_2_3 <- sum(rep_plusInd_df$Party_Mexican2 %in% c(1, 2, 3), na.rm = TRUE) / total_responses
prop_5_6_7 <- sum(rep_plusInd_df$Party_Mexican2 %in% c(5, 6, 7), na.rm = TRUE) / total_responses
prop_1_2_3
prop_5_6_7

results <- results %>%
  arrange(rev(Difference)) %>%
  mutate(Group = factor(Group, levels = rev(Group)))

results$Group <- gsub("Party_", "", results$Group)
results$Group <- gsub("2", "", results$Group)

results <- results %>%
  mutate(Dem_Mean2 = -Dem_Mean)

results_melted <- results %>%
  dplyr::select(Group, Rep_Mean, Dem_Mean, Rep_Lower_CI, Rep_Upper_CI, Dem_Lower_CI, Dem_Upper_CI) %>%
  pivot_longer(cols = c(Rep_Mean, Dem_Mean),
               names_to = "variable",
               values_to = "Mean") %>%
  mutate(
    Lower_CI = ifelse(variable == "Rep_Mean", Rep_Lower_CI, Dem_Lower_CI),
    Upper_CI = ifelse(variable == "Rep_Mean", Rep_Upper_CI, Dem_Upper_CI)
  ) %>%
  dplyr::select(Group, variable, Mean, Lower_CI, Upper_CI)

print(results_melted, n = 30)

results_melted$Group <- factor(results_melted$Group, levels = unique(results$Group))

results_melted <- results_melted %>%
  mutate(value = ifelse(variable == "Dem_Mean", -Mean, Mean))
results_melted <- results_melted %>%
  mutate(Lower_CI2 = ifelse(variable == "Dem_Mean", -Lower_CI, Lower_CI))
results_melted <- results_melted %>%
  mutate(Upper_CI2 = ifelse(variable == "Dem_Mean", -Upper_CI, Upper_CI))

republican_label <- "<--- Perceived Democrat" 
democrat_label <- "Perceived Republican --->"

breaks <- scales::rescale(c(0.25, 0.75), from = c(0, 1), to = range(c(-0.8, 0.8)))

custom_labels_rep <- c("52%", "27%", "49%", "27%",
                       "43%", "25%", "36%", "38%",
                       "34%", "42%", "35%", "46%",
                       "28%", "50%", "27%", "53%",
                       "26%", "57%", "25%", "57%",
                       "22%", "63%")  

# Plot
(PerceivedParty_Republicans_Ind <- ggplot() +
    geom_bar(data = results_melted, aes(x = Group, y = value, fill = variable), 
             stat = "identity", alpha = 0.7, width = 0.6) +
    geom_errorbar(data = results_melted, aes(x = Group, ymin = Lower_CI2, ymax = Upper_CI2),
                  position = position_dodge(width = 1), width = 0.1) +
    scale_fill_manual(values = c("Rep_Mean" = "red", "Dem_Mean" = "blue"),
                      labels = c("Rep_Mean" = "Republican", "Dem_Mean" = "Democrat")) +
    geom_point(data = results, aes(x = Group, y = Difference), color = "black", size = 4, shape = 18) +
    geom_point(data = results, aes(x = Group, y = Rep_Mean), color = "black", size = 4, shape = 22, fill = "red") +
    geom_point(data = results, aes(x = Group, y = Dem_Mean2), color = "black", size = 4, shape = 21, fill = "blue") +
    geom_line(data = results, aes(x = Group, y = Difference, group = 1), 
              color = "black", linetype = "dashed") +
    labs(title = "Panel B: Republican Respondents",
         x = NULL,
         y = "Perceived Future Party Affiliation") +
    coord_flip() +
    theme_minimal() +
    scale_y_continuous(limits = c(-0.8, 0.8), 
                       breaks = seq(-0.8, 0.8, by = 0.2),
                       sec.axis = sec_axis(~ ., 
                                           breaks = breaks, 
                                           labels = c(republican_label, democrat_label))) +
    geom_text(data = results_melted, aes(x = Group, y = value, label = custom_labels_rep), 
              position = position_dodge(width = 0.5), vjust = -1.8, size = 5, color = "black") +
    theme(axis.text.y = element_text(angle = 0, hjust = 1),
          axis.ticks = element_blank(), 
          legend.position = "none") +  
    theme(
      plot.title = element_text(hjust = 0.5, size = 16),
      axis.text.y = element_text(size = 12),  
      axis.title.y = element_text(size = 14),
      axis.text.y.right = element_text(size = 12),  
      axis.title.y.right = element_text(size = 14),
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 14) 
    ) + 
    geom_hline(yintercept = 0, size = 1, color = "black")) +
  theme(panel.border = element_rect(colour = "black", fill = NA, size = 1))

# Appendix G1  ----
AppendixG1.Figure2Independents <- grid.arrange(PerceivedParty_Democrats_Ind, PerceivedParty_Republicans_Ind, ncol = 2)
ggsave("AppendixG1.Figure2Independents.png", plot = AppendixG1.Figure2Independents, width = 30, height = 22, units = "cm")

# ******************** ----
# Appendix G2: Figure 6 Including Independents ----
(AdmitHypo_Dem_Party4 <- dem_plusInd_df |> 
   group_by(Treatment_Hypo) |> 
   do(tidy(lm_robust(
     IncreaseImmig_Hypo ~ 1, data = .
   ))))

(AdmitHypo_Rep_Party4 <- rep_plusInd_df |> 
    group_by(Treatment_Hypo) |> 
    do(tidy(lm_robust(
      IncreaseImmig_Hypo ~ 1, data = .
    ))))

AdmitHypo_Dem_Party4$Treatment <- NA
AdmitHypo_Rep_Party4$Treatment <- NA

AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "0_D_100_R"] <- "100% Republican"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "25_D_75_R"] <- "75% Republican"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "50_D_50_R"] <- "50%-50% Split"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "75_D_25_R"] <- "75% Democrat"
AdmitHypo_Dem_Party4$Treatment[AdmitHypo_Dem_Party4$Treatment_Hypo == "100_D_0_R"] <- "100% Democrat"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "0_D_100_R"] <- "100% Republican"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "25_D_75_R"] <- "75% Republican"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "50_D_50_R"] <- "50%-50% Split"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "75_D_25_R"] <- "75% Democrat"
AdmitHypo_Rep_Party4$Treatment[AdmitHypo_Rep_Party4$Treatment_Hypo == "100_D_0_R"] <- "100% Democrat"

AdmitHypo_Dem_Party4$RespSubgroup <- "Democrat"
AdmitHypo_Rep_Party4$RespSubgroup <- "Republican"

results_df <- rbind(AdmitHypo_Dem_Party4,
  AdmitHypo_Rep_Party4)

results_df$RespSubgroup <- factor(results_df$RespSubgroup, 
  levels = c("Democrat", "Republican"))

results_df$Treatment <- factor(results_df$Treatment, levels = 
  c("100% Republican", "75% Republican", "50%-50% Split", "75% Democrat", "100% Democrat"))

(Figure6Independents <- ggplot(results_df, aes(x = Treatment, y = estimate, color = RespSubgroup, shape = RespSubgroup)) +
    geom_point(position = position_dodge(width = 0.5), size = 4) + 
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high), 
                  width = 0.2, 
                  position = position_dodge(width = 0.5)) + 
    labs(
      x = "Hypothetical Compositions of Immigrant Partisanship",
      y = "Support for Immigration"
    ) +
    scale_color_manual(values = c(
      "Democrat" = "blue",
      "Republican" = "red"
    ),
    breaks = c(
      "Republican",
      "Democrat"
    )) +
    scale_shape_manual(values = c(
      "Democrat" = 16,  
      "Republican" = 15 
    ),
    breaks = c(
      "Republican",
      "Democrat"
    )) +
    theme_minimal() +
    scale_y_continuous(breaks = seq(1, 4, by = 0.5), limits = c(1, 4))+
    coord_flip() +
    guides(color = guide_legend(title = "Respondent Subgroup"),
           shape = guide_legend(title = "Respondent Subgroup")) +
    theme(
      legend.position = "bottom",
      legend.box.spacing = unit(0, "cm"), 
      plot.title = element_text(hjust = 0.5, size = 20),
      axis.text.y = element_text(size = 12), 
      axis.title.y = element_text(size = 14), 
      axis.text.y.right = element_text(size = 12), 
      axis.title.y.right = element_text(size = 14),
      axis.text.x = element_text(size = 12),
      axis.title.x = element_text(size = 14),
      panel.border = element_rect(color = "black", fill = NA, size = 1)
    ))

# Appendix G2 ----
(AppendixG2.Figure6Independents <- Figure6Independents)
AppendixG2.Figure6Independents2 <- grid.arrange(AppendixG2.Figure6Independents, ncol = 1)
ggsave("AppendixG2.Figure6Independents.png", plot = AppendixG2.Figure6Independents2, width = 30, height = 22, units = "cm")

