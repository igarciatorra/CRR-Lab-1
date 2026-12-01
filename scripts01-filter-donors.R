library(readxl)
library(dplyr)

rna_donors  <- read_excel("Data_raw/13059_2026_4061_MOESM3_ESM.xlsx", sheet = "per donor metadata", skip = 1)
atac_donors <- read_excel("Data_raw/13059_2026_4061_MOESM4_ESM.xlsx", sheet = "per donor metadata", skip = 1)

penn_rna_nd <- rna_donors %>%
  filter(
    .data[[names(rna_donors)[6]]] == "Penn",
    .data[["ND"]] == "ND"
  ) %>%
  mutate(
    donor_id  = .data[[names(rna_donors)[1]]],
    age_raw   = .data[[names(rna_donors)[2]]],
    age_num   = suppressWarnings(as.numeric(age_raw)),
    sex_clean = tolower(trimws(.data[[names(rna_donors)[5]]])),
    age_group = case_when(
      !is.na(age_num) & age_num < 40 ~ "Young (<40)",
      !is.na(age_num) & age_num >= 40 & age_num <= 59 ~ "Middle (40-59)",
      !is.na(age_num) & age_num >= 60 ~ "Old (>=60)",
      TRUE ~ paste0("Other/Non-numeric: ", age_raw)
    )
  )

penn_atac_all <- atac_donors %>%
  filter(.data[[names(atac_donors)[6]]] == "Penn") %>%
  mutate(
    donor_id  = .data[[names(atac_donors)[1]]],
    age_raw   = .data[[names(atac_donors)[2]]],
    age_num   = suppressWarnings(as.numeric(age_raw)),
    sex_clean = tolower(trimws(.data[[names(atac_donors)[5]]])),
    age_group = case_when(
      !is.na(age_num) & age_num < 40 ~ "Young (<40)",
      !is.na(age_num) & age_num >= 40 & age_num <= 59 ~ "Middle (40-59)",
      !is.na(age_num) & age_num >= 60 ~ "Old (>=60)",
      TRUE ~ paste0("Other/Non-numeric: ", age_raw)
    )
  )

dir.create("outputs", showWarnings = FALSE)
write.csv(penn_rna_nd,  "outputs/penn_rna_nd_donors.csv",  row.names = FALSE)
write.csv(penn_atac_all, "outputs/penn_atac_all_donors.csv", row.names = FALSE)
