# Cargamos librerías.
library(readr)
library(dplyr)
library(stringr)

# Leemos el CSV original.
df <- read_csv("post_pandemic_remote_work_health_impact_2025.csv",
               show_col_types = FALSE)
summary(df)

lapply(df, function(x) unique(x))

# Creamos nuevas métricas / variables derivadas.
df_mod <- df %>%
  # Recuento de problemas físicos (Índice combinado de malestar físico).
  mutate(
    physical_issue_count = case_when(
      is.na(Physical_Health_Issues) ~ 0L,
      str_trim(Physical_Health_Issues) == "" ~ 0L,
      Physical_Health_Issues == "None" ~ 0L,
      TRUE ~ str_count(Physical_Health_Issues, ";") + 1L
    )
  ) %>%
  # Métrica compuesta de bienestar laboral.
  mutate(
    burnout_score = case_when(
      Burnout_Level == "Low" ~ 1,
      Burnout_Level == "Medium" ~ 2,
      Burnout_Level == "High" ~ 3,
      TRUE ~ NA_real_
    ),
    work_life_norm = (Work_Life_Balance_Score - 1) / 4,
    isolation_norm = 1 - (Social_Isolation_Score - 1) / 4,
    burnout_norm = if_else(
      !is.na(burnout_score),
      1 - (burnout_score - 1) / 2,
      NA_real_
    ),
    wellbeing_index_raw = rowMeans(
      cbind(work_life_norm, isolation_norm, burnout_norm),
      na.rm = TRUE
    ),
    wellbeing_index = if_else(
      is.nan(wellbeing_index_raw),
      NA_real_,
      wellbeing_index_raw
    )
  ) %>%
  # Agrupación de industrias y salarios.
  mutate(
    Industry_Group = case_when(
      Industry == "Technology"~ "Technology / IT",
      Industry == "Healthcare"~ "Healthcare",
      Industry == "Finance"~ "Finance",
      Industry == "Manufacturing"~ "Manufacturing",
      Industry %in% c("Professional Services",
                      "Education",
                      "Customer Service",
                      "Retail",
                      "Marketing")~ "Services",
      TRUE~ "Other"
    ),
    Salary_clean = str_replace_all(Salary_Range, "[,$]", ""),
    Salary_mid = case_when(
      str_detect(Salary_clean, "\\+") ~
        as.numeric(str_extract(Salary_clean, "\\d+")),
      TRUE ~ {
        low  <- as.numeric(str_extract(Salary_clean, "^\\d+"))
        high <- as.numeric(str_extract(Salary_clean, "(?<=-).*?(?=K)"))
        (low + high) / 2
      }
    ),
    Salary_Group = case_when(
      Salary_mid < 60  ~ "Low",
      Salary_mid < 100 ~ "Medium",
      TRUE             ~ "High"
    )
  ) %>%
  # Índice normalizado de malestar físico (0–1).
  mutate(
    max_issues = max(physical_issue_count, na.rm = TRUE),
    physical_discomfort_index = physical_issue_count / max_issues
  ) %>%
  # Horas por semana estandarizadas.
  mutate(
    Hours_Per_Week_z = as.numeric(scale(Hours_Per_Week))
  ) %>%
  # Limpiamos columnas auxiliares.
  select(-Salary_clean, -max_issues)

# Guardamos el nuevo CSV modificado.
write_csv(df_mod, "post_pandemic_remote_work_health_impact_2025_modified.csv")