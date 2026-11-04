# 1. Heat related vulnerabilities
# Author: Marcial Yangali
library(dplyr)
library(tidyr)
library(ggplot2)
library(forcats)


# Data --------------------------------------------------------------------

load("~/Documents/Data/Prisons/ENPOL RData/BD_ENPOL_2021.RData")

# Selection
data <- ENPOL2021_SOC |> 
    select(
        ID_PER, FAC_PER, P1_3, R1_24_9X, P1_24_2, P1_24_1,
        P1_25_1, P1_25_2, P1_25_9,
        P1_31_1, P1_31_2, P1_31_3, P1_31_4) |> 
    left_join(ENPOL2021_6 |> 
                  select(
                      ID_PER, P6_4_1, P6_4_4, P6_4_2, 
                      P6_5_1, P6_5_3,
                         P6_1, P6_2, P6_3, P6_3, P6_10_01),
              by = "ID_PER") |> 
    left_join(ENPOL2021_7 |>         
                  select(ID_PER, P7_49_10),
              by = "ID_PER") |> 
    left_join(ENPOL2021_8_9_10_11 |>         
                  select(ID_PER, P8_1_02, P8_1_05, P8_1_06),
              by = "ID_PER")


rm(ENPOL2021_SOC, ENPOL2021_2_3, ENPOL2021_4,
   ENPOL2021_5, ENPOL2021_6, ENPOL2021_7, ENPOL2021_8_9_10_11)

# Operationalization
data <- data |> 
    mutate(
    # Infrastructure
        # lack of windows
        lack_of_windows = recode(
            P6_4_1,
            `1` = "No",
            `2` = "Vulnerability",
            .default = NA_character_),
        
        # lack of electricity
        lack_of_electricity = recode(
            P6_4_4,
            `1` = "No",
            `2` = "Vulnerability",
            .default = NA_character_),
        
        # lack of water
        lack_of_water = case_when(
            P6_4_2 == "1" ~ "No",
            (P6_5_1 == "2" | 
                 P6_5_1 == "2"|
                P6_5_3 == "2") ~ "Vulnerability",
            T ~ NA_character_),
        
        # overcrowding
        persons_per_cell = case_when(
            P6_1 %in% c("98", "99") ~ NA_real_,
            T ~ suppressWarnings(as.numeric(P6_1))),
        
        overcrowding = case_when(
            persons_per_cell == 0 ~ "No",
            P6_3 == "2" ~ "No",
            # Share and dont have its own bed
            ((persons_per_cell >= 1) & 
                 (P6_3 == "1" | P6_2 == "2")) ~ "Vulnerability",
            T ~ NA_character_),
        
        
    # Biological
        # Older adults
        age_years = suppressWarnings(as.numeric(P1_3)),
        older_adults = case_when(
            age_years >= 60 ~ "Vulnerability", 
            age_years < 60 ~ "No"),
        
        # Respiratory
        respiratory = case_when(
            R1_24_9X %in% c(
                "10","11","12","13",
                "15","16","17","18") ~ "No",
            R1_24_9X == "14" ~ "Vulnerability", 
            T ~ NA_character_),
        
        # Circulatory (+ Hypertension)
        circulatory = case_when(
            R1_24_9X %in% c(
                "10", "11", "12", "13",
                "14", "15", "16", "17") ~ "No",
            (R1_24_9X == "18" | P1_24_2 == "1") ~ "Vulnerability",
            T ~ NA_character_),
        
        # Diabetes
        diabetes = recode(
            P1_24_1, `1` = "Vulnerability", 
            `2` = "No",
            .default = NA_character_),
        
        # seeing disability
        vis_dis = recode(
            P1_31_1, `1` = "Vulnerability", 
            `2` = "No",
            .default = NA_character_),
        # hearing disability
        hear_dis = recode(
            P1_31_2, `1` = "Vulnerability", 
            `2` = "No",
            .default = NA_character_),
        # walking disability
        walk_dis = recode(
            P1_31_3, `1` = "Vulnerability", 
            `2` = "No",
            .default = NA_character_),
        # other disability
        other_dis = recode(
            P1_31_4, `1` = "Vulnerability", 
            `2` = "No",
            .default = NA_character_),
        
        
    # Institutional
        # no_healthcare
        no_healthcare = recode(
            P6_10_01,
            `2` = "Vulnerability",
            `1` = "No",
            `3` = "No",
            .default = NA_character_),
        
        # pay for water
        pay_water = recode(
            P8_1_02, `1` = "Vulnerability", 
            `0` = "No",
            .default = NA_character_),
        # Pay for food
        pay_food = recode(
            P8_1_05, `1` = "Vulnerability", 
            `0` = "No",
            .default = NA_character_),
        # Pay for medicaments
        pay_meds = recode(
            P8_1_06, `1` = "Vulnerability", 
            `0` = "No", 
            .default = NA_character_),
        # Food/water reduction
        reduction_foodwater = recode(
            P7_49_10, `1` = "Vulnerability", 
            `2` = "No",
            .default = NA_character_)
    )


summary(data$persons_per_cell)
hist(data$persons_per_cell, breaks = 100)
sd(data$persons_per_cell, na.rm = T)
quantile(data$persons_per_cell, .9, na.rm = T)
table(data$lack_of_water)

# 3) LISTAS DE VARIABLES POR TIPO 
#Infrastructural vulnerabilities
infrastructural <- c(
    "lack_of_windows", "lack_of_electricity",
    "lack_of_water", "overcrowding")
#Biological vulnerabilities
biological <- c(
    "older_adults", "respiratory",
    "circulatory", "diabetes",
    "vis_dis", "hear_dis", "walk_dis", "other_dis")
# Institutional conributors
institutional <- c(
    "no_healthcare", "pay_water", "pay_food",
    "pay_meds", "reduction_foodwater")

# Heat related vulnerabilities
hrv <- c(infrastructural, biological, institutional)
hrv_labels <- c("Lack of windows", "Lack of electricity", 
         "Lack of water", "Overcrowding", "Older adults",
         "Respiratory disease", "Circulatory disease",
         "Diabetes disease",
         "Visusal disability", "Hearing disability",
         "Walking disability", "Other disability", 
         "Healthcare denied", "Water charged", 
         "Food charged", "Medications charged",
         "Food/water reduction")
hrv_labels <- setNames(hrv_labels, hrv)
# Summary
summary <- data |> 
    mutate(FAC_PER = as.numeric(FAC_PER)) |> 
    select(all_of(hrv), FAC_PER) |> 
    pivot_longer(cols = -c(FAC_PER), 
                 names_to = "variable",
                 values_to = "categoria") |> 
    group_by(variable, categoria) |> 
    summarise(N =  sum(FAC_PER, na.rm = TRUE)) |> 
    ungroup() |> 
    group_by(variable) |> 
    mutate(prop = N/ sum(N)*100) |> 
    ungroup() |> 
    filter(categoria == "Vulnerability") |> 
    select(-categoria) |> 
    mutate(
        categorie = case_when(
            variable %in% c(infrastructural) ~ "Infrastructural",
            variable %in% c(biological) ~ "Biological",
            variable %in% c(institutional) ~ "Institutional")) |> 
    arrange(categorie, desc(prop))


table(summary$variable)

fulltypes_plot <- summary |> 
    mutate(categorie = factor(
        categorie, levels = c(
            "Institutional",
            "Biological", "Infrastructural"))) |> 
    mutate(labels = dplyr::recode(variable,
                                  !!!as.list(hrv_labels))) |>
    ggplot()+
    aes(x = prop, y = fct_reorder(labels, prop),
        fill = categorie) +
    geom_col(stat = "identity", color = "black", linewidth = .2) +
    facet_wrap(~categorie, scale = "free_y", ncol = 1)+
    scale_fill_manual(values = c(
        "#377eb8","#4daf4a",
        "orange")) +
    scale_x_continuous(breaks = seq(0,100,5),
                       labels = paste0(seq(0,100,5), "%"))+
    theme_bw()+
    theme(legend.position = "none")+
    labs(x = NULL, y = NULL)
fulltypes_plot

data <- data |> 
    mutate(
        infra_any = if_any(all_of(infrastructural),
                           ~ coalesce(.x == "Vulnerability", FALSE)),
        bio_any   = if_any(all_of(biological),
                           ~ coalesce(.x == "Vulnerability", FALSE)),
        inst_any  = if_any(all_of(institutional),
                           ~ coalesce(.x == "Vulnerability", FALSE)),
        n_infra_subtypes = rowSums(across(all_of(infrastructural),
                                          ~ as.integer(coalesce(.x == "Vulnerability", FALSE)))),
        n_bio_subtypes   = rowSums(across(all_of(biological),
                                          ~ as.integer(coalesce(.x == "Vulnerability", FALSE)))),
        n_inst_subtypes  = rowSums(across(all_of(institutional),
                                          ~ as.integer(coalesce(.x == "Vulnerability", FALSE))))) |> 
    mutate(
        n_types = as.integer(infra_any) + as.integer(bio_any) + as.integer(inst_any),
        Vulnerability = case_when(
            n_types >= 2 ~ "Multiple Types",
            infra_any    ~ "Infrastructural",
            bio_any      ~ "Biological",
            inst_any     ~ "Institutional",
            TRUE         ~ "None")) |> 
    rowwise() |> 
    mutate(
        Subtypes = case_when(
            Vulnerability == "Multiple Types" ~ "Multiple Types",
            Vulnerability == "None" ~ "None",
            
            Vulnerability == "Infrastructural" & n_infra_subtypes >= 2 ~ "Multiple Infrastructural",
            Vulnerability == "Biological"     & n_bio_subtypes   >= 2 ~ "Multiple Biological",
            Vulnerability == "Institutional"  & n_inst_subtypes  >= 2 ~ "Multiple Institutional",
            
            Vulnerability == "Infrastructural" & n_infra_subtypes == 1 ~ 
                infrastructural[which(c_across(all_of(infrastructural)) == "Vulnerability")][1],
            
            Vulnerability == "Biological" & n_bio_subtypes == 1 ~ 
                biological[which(c_across(all_of(biological)) == "Vulnerability")][1],
            
            Vulnerability == "Institutional" & n_inst_subtypes == 1 ~ 
                institutional[which(c_across(all_of(institutional)) == "Vulnerability")][1],
            
            TRUE ~ NA_character_))  |> 
    ungroup() |> 
    mutate(
        Vulnerability = factor(
            Vulnerability,
            levels = c(
                "Infrastructural", "Biological", "Institutional",
                "Multiple Types", "None"))) 

summary2 <- data |> 
    mutate(FAC_PER = as.numeric(FAC_PER)) |> 
    group_by(Vulnerability) |> 
    summarise(N = sum(FAC_PER, na.rm = T)) |>
    ungroup() |> 
    mutate(prop = N/sum(N, na.rm = T)*100)

maintypes_plot <- summary2 |> 
    mutate(Vulnerability = factor(
        Vulnerability, levels = c(
            "None", 
            "Institutional",
            "Biological", "Infrastructural","Multiple Types"))) |> 
    mutate(categorie = "Grouped by dimension") |> 
    ggplot()+
    aes(x = Vulnerability, y = prop, fill = Vulnerability)+
    geom_col(stat = "identity",
             color = "black",
             linewidth = .2)+
    scale_y_continuous(breaks = seq(0,100,5),
                       labels = paste0(seq(0,100,5), "%"))+
    scale_fill_manual(values = c(
        "gray", "#377eb8","#4daf4a",
        "orange", "darkred")) +
    facet_wrap(~categorie) +
    theme_bw() +
    theme(legend.position = "none") +
    labs(x = NULL, y = NULL)

maintypes_plot

library(patchwork)
fulltypes_plot+maintypes_plot+plot_layout(widths = c(4,5))

# ggsave("out/heat_vulnerabilities_prevalence.png",
#        width = 10, height = 5, scale = 1, dpi = 300)



# Temporal precision ------------------------------------------------------

# Accurate
# Changing in time
changing <- c("older_adults")


# Unaccurate for some reason
# Interval
complete_half <- c("respiratory", "circulatory", "diabetes")
# complete are accurate, depend on the temporal item


# Atemporal
atemporal <- c("vis_dis", "hear_dis", "walk_dis", "other_dis",
               "lack_of_windows", "lack_of_electricity",
               "lack_of_water", "overcrowding",
               "no_healthcare")

# Last 12 months
pastyear <- c(
    "pay_water", "pay_food",
    "pay_meds", "reduction_foodwater")

data <- data |> 
    mutate(
        changing = if_any(all_of(changing),
                           ~ coalesce(.x == "Vulnerability", FALSE)),
        complete_half = if_any(all_of(complete_half),
                          ~ coalesce(.x == "Vulnerability", FALSE)),
        atemporal = if_any(all_of(atemporal),
                          ~ coalesce(.x == "Vulnerability", FALSE)),
        pastyear = if_any(all_of(pastyear),
                           ~ coalesce(.x == "Vulnerability", FALSE)))

table(data$pastyear)
table(data$changing)
table(data$atemporal)
table(data$complete_half)




# saveRDS(data |> select(ID_PER, lack_of_windows:Subtypes, 
#                        changing:pastyear),
#         "out/heat_vulnerabilities.rds")



