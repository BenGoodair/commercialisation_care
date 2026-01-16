
# Load necessary packages
library(tidyverse)
library(ggdist)        # for fancy violin plots
library(patchwork)     # for multi-panel layout
library(scales)        # for percent scales
library(ggthemes)      # for nice theme options
library(data.table)


####Create list of company numbers ####
# 
# myData <- download_zenodo(doi="10.5281/zenodo.5054717",quiet = T)
# unzip("NHSSpend-v.1.0.2.zip")
# unzip("crahal-NHSSpend-1846777/data/data_final/payments_ccg_final.zip")
# unzip("crahal-NHSSpend-1846777/data/data_final/payments_trust_final.zip")
# unzip("crahal-NHSSpend-1846777/data/data_final/payments_nhsengland_final.zip")


nhsccgs <- read.csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/GitHub_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/nhsspend/payments_ccg_final.csv")%>%
  dplyr::select(CompanyNumber)%>%
  dplyr::distinct(.keep_all = T)%>%
  dplyr::mutate(nhs_supplier = 1)
nhstrusts <- read.csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/GitHub_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/nhsspend/payments_trust_final.csv")%>%
  dplyr::select(CompanyNumber)%>%
  dplyr::distinct(.keep_all = T)%>%
  dplyr::mutate(nhs_supplier = 1)
nhsengland <- read.csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/GitHub_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/nhsspend/payments_nhsengland_final.csv")%>%
  dplyr::select(CompanyNumber)%>%
  dplyr::distinct(.keep_all = T)%>%
  dplyr::mutate(nhs_supplier = 1)



  
ofsted <- read.csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/Children's Care Homes Project/Data/companies_house_look_up.csv")%>%
  dplyr::select(Registered.number)%>%
  dplyr::rename(CompanyNumber = Registered.number)%>%
  dplyr::distinct(.keep_all = T)%>%
  dplyr::mutate(nhs_supplier = 1)

  
cqc <- read.csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/Children's Care Homes Project/CQC_API_materials/Data/complete inspection and location data_ben_feb2025v2.csv")%>%
  dplyr::select(providercompanieshousenumber)%>%
  dplyr::rename(CompanyNumber = providercompanieshousenumber)%>%
  dplyr::distinct(.keep_all = T)%>%
  dplyr::mutate(nhs_supplier = 1)

#write.csv(cqc, "~/Library/CloudStorage/OneDrive-Nexus365/bulk_companie/all_unique_cqc_companies.csv")

ephp <- read.csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/GitHub_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/ephp.csv")

nhscompanies <- rbind(nhsccgs,nhsengland, nhstrusts, cqc, ofsted)%>%
  dplyr::distinct(.keep_all = T)%>%
  dplyr::filter(CompanyNumber!="")

# ---------- 1. Load your data ----------
# If your dataset is in a CSV file, change the path below to that filename.
# If you've already read it into R, skip the read_csv and use your data frame directly.

# Example: data <- read_csv("balance_lines.csv")
# For paste-in data you could use readr::read_table2() or similar.

data_raw <- rbind(
  readr::read_csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_care_scraped_lines_partition_0.csv"),
  readr::read_csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_care_scraped_lines_partition_1.csv"),
  readr::read_csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_care_scraped_lines_partition_2.csv"),
  readr::read_csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_care_scraped_lines_partition_3.csv"),
  readr::read_csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_care_scraped_lines_partition_4.csv"),
  readr::read_csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_care_scraped_lines_partition_5.csv"),
  readr::read_csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_care_scraped_lines_partition_6.csv"),
  readr::read_csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_care_scraped_lines_partition_7.csv"),
  readr::read_csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_care_scraped_lines_partition_8.csv"),
  readr::read_csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_care_scraped_lines_partition_9.csv"))



####Five analyses####

####Wolves or Sheep####

companies <- read.csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/companies_house_data.csv")

companies <- companies %>%
  dplyr::left_join(., nhscompanies%>%
                     dplyr::rename(company_number  = CompanyNumber))


library(tidyverse)
library(lubridate)
library(scales)
library(patchwork)

# ---- Data preparation ---
companies_clean <- companies %>%
  mutate(
    created = as.Date(date_of_creation),
    ceased = as.Date(date_of_cessation),
    is_charity = str_detect(company_type, "private-limited-guarant"),
    nhs = if_else(is.na(nhs_supplier) | nhs_supplier %in% c("NA", "N/A", "", "na"), 0L, 1L)
  )

# ---- Build event data ---
events <- bind_rows(
  companies_clean %>% filter(!is.na(created)) %>% 
    transmute(date = created, nhs, delta_total = 1, delta_charity = as.integer(is_charity)),
  companies_clean %>% filter(!is.na(ceased)) %>% 
    transmute(date = ceased + days(1), nhs, delta_total = -1, delta_charity = -as.integer(is_charity))
) %>%
  complete(date = sort(unique(date)), nhs = c(0, 1), fill = list(delta_total = 0, delta_charity = 0)) %>%
  arrange(nhs, date) %>%
  group_by(nhs) %>%
  mutate(
    total = cumsum(delta_total),
    charity = cumsum(delta_charity),
    pct = if_else(total > 0, charity / total * 100, NA_real_)
  ) %>%
  ungroup()

# ---- Combined ASR-quality figure ---
# Panel A: Total companies over time (with n)
p1_data <- events %>%
  group_by(date) %>%
  summarise(delta_total = sum(delta_total), .groups = "drop") %>%
  arrange(date) %>%
  mutate(total = cumsum(delta_total))

# final total for annotation
final_total <- companies %>% dplyr::distinct(company_number) %>% nrow()
final_closed <- companies %>% dplyr::filter(date_of_cessation!="") %>% dplyr::distinct(company_number) %>% nrow()

p1 <- p1_data %>%
  ggplot(aes(date, total)) +
  geom_step(linewidth = 0.6, color = "grey20") +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y", expand = c(0.01, 0)) +
  coord_cartesian(xlim = c(as.Date("01/01/1980", format = "%d/%m/%Y"),
                           as.Date("01/07/2025", format = "%d/%m/%Y"))) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), labels = scales::comma) +
  labs(title = "A. Active health companies over time", x = NULL, y = "Number of companies") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title.y = element_text(size = 10, margin = margin(r = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 5, 5)
  ) +
  annotate(
    "label",
    x = as.Date("1990-12-01"),
    y = 300000,                       # near the top of the panel
    label = paste0("Total companies = ", formatC(final_total, format = "d", big.mark = ","), "\n",
                   "Companies closing = ", formatC(final_closed, format = "d", big.mark = ",")),
    hjust = 1, vjust = 1,
    size = 3.0,
    fill = "white",
    label.size = 0.25
  )

# Panel B: Overall % charitable (limited by guarantee) (with n total & n charity)
p2_data <- events %>%
  group_by(date) %>%
  summarise(delta_total = sum(delta_total), delta_charity = sum(delta_charity), .groups = "drop") %>%
  arrange(date) %>%
  mutate(
    total = cumsum(delta_total),
    charity = cumsum(delta_charity),
    pct = if_else(total > 0, charity / total * 100, NA_real_)
  )

# final totals for annotation
final_total2 <- final_total

final_charity2 <- companies_clean %>% dplyr::filter(is_charity)%>% dplyr::distinct(company_number) %>% nrow()
final_charity_pct <- if (final_total2 > 0) round(final_charity2 / final_total2 * 100, 1) else NA_real_

p2 <- p2_data %>%
  ggplot(aes(date, pct)) +
  geom_step(linewidth = 0.6, color = "grey20") +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y", expand = c(0.01, 0)) +
  coord_cartesian(xlim = c(as.Date("01/01/2010", format = "%d/%m/%Y"),
                           as.Date("01/07/2025", format = "%d/%m/%Y"))) +
  scale_y_continuous(limits = c(0, 30), expand = c(0, 0),
                     labels = function(x) paste0(x, "%")) +
  labs(title = "B. Charitable companies (limited by guarantee)",
       x = NULL, y = "Percent of active companies") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title.y = element_text(size = 10, margin = margin(r = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 5, 5)
  ) +
  annotate(
    "label",
    x = as.Date("2017-12-01"),
    y = 29,   # inside the 0-30 y-range near the top
    label = paste0(
      "n (total) = ", formatC(final_total2, format = "d", big.mark = ","), "\n",
      "n (charitable) = ", formatC(final_charity2, format = "d", big.mark = ","), " (", final_charity_pct, "%)"
    ),
    hjust = 1, vjust = 1,
    size = 3.0,
    fill = "white",
    label.size = 0.25
  )

# Panel C: By NHS supplier status (with n per group)

# Compute cumulative totals by nhs
p3_counts <- events %>%
  group_by(date, nhs) %>%
  summarise(delta_total = sum(delta_total), delta_charity = sum(delta_charity), .groups = "drop") %>%
  arrange(date) %>%
  group_by(nhs) %>%
  mutate(
    total = cumsum(delta_total),
    charity = cumsum(delta_charity)
  ) %>%
  ungroup() %>%
  filter(date == max(date))

# pull totals for nhs groups (ensure presence)
tot_nhs1 <- final_charity2 <- companies_clean %>% dplyr::filter(nhs == 1)%>% dplyr::distinct(company_number) %>% nrow()
tot_nhs0 <- final_charity2 <- companies_clean %>% dplyr::filter(nhs == 0)%>% dplyr::distinct(company_number) %>% nrow()


p3 <- events %>%
  mutate(nhs_label = factor(nhs, levels = c(0, 1),
                            labels = c("Non-NHS supplier", "NHS supplier"))) %>%
  ggplot(aes(date, pct, color = nhs_label)) +
  geom_step(linewidth = 0.6) +
  scale_color_manual(values = c("grey50", "grey20"), name = NULL) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y", expand = c(0.01, 0)) +
  coord_cartesian(xlim = c(as.Date("01/01/2010", format = "%d/%m/%Y"),
                           as.Date("01/07/2025", format = "%d/%m/%Y"))) +
  scale_y_continuous(limits = c(0, 30), expand = c(0, 0),
                     labels = function(x) paste0(x, "%")) +
  labs(title = "C. Charitable companies by NHS supplier status",
       x = "Year", y = "Percent of active companies") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title = element_text(size = 10, margin = margin(t = 0, r = 8)),
    axis.title.x = element_text(margin = margin(t = 8)),
    legend.position = c(0.98, 0.98),
    legend.justification = c(1, 1),
    legend.background = element_blank(),
    legend.key.height = unit(0.4, "cm"),
    legend.text = element_text(size = 9),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 10, 5)
  ) +
  annotate(
    "label",
    x = as.Date("2017-06-01"),
    y = 29,
    label = paste0(
      "NHS supplier n = ", formatC(tot_nhs1, format = "d", big.mark = ","), "\n",
      "Non-NHS supplier n = ", formatC(tot_nhs0, format = "d", big.mark = ",")
    ),
    hjust = 1, vjust = 1,
    size = 3.0,
    fill = "white",
    label.size = 0.25
  )


# Combine with patchwork
combined_plot <- p1 / (p2 + p3) + 
  plot_annotation(
    title = "Health Company Characteristics and Charitable Status, 1980–2024",
    caption = "Note: Charitable status defined as 'limited by guarantee' company type. NHS supplier status based on NHS, CQC, and Ofsted records.",
    theme = theme(
      plot.title = element_text(face = "bold", size = 13, margin = margin(b = 10)),
      plot.caption = element_text(size = 9, hjust = 0, margin = margin(t = 10), color = "grey30")
    )
  )

print(combined_plot)

ggsave(plot = combined_plot, filename = "~/Library/CloudStorage/OneDrive-Nexus365/Documents/Github/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Figures/plot_1.png", width = 9, height = 8, dpi=900)

####Knights or Knaves####

# #set working directory
# setwd("~/Library/CloudStorage/OneDrive-Nexus365/Documents/PhDing2020")
# 
# officers <- fread("Data/ch_full_officers.tsv.gz") %>%
#   dplyr::filter(`Officer Role` == "director")
# 
# 
# officers <- officers %>%
#   # Step 1: Normalize encoding so accented characters stay intact
#   mutate(across(everything(), ~ iconv(.x, from = "", to = "UTF-8"))) %>%
#   
#   # Step 2: Clean up Name text
#   mutate(
#     CleanName = Name %>%
#       str_replace_all("(?i)\\b(ltd|limited)\\b", "") %>%  # remove company terms
#       str_replace_all(",,+", ",") %>%                     # fix repeated commas
#       str_replace_all("[\\[\\]\\(\\)<>]", "") %>%         # remove brackets
#       str_replace_all("[:@*\\\\+`]+", " ") %>%            # remove odd punctuation
#       str_replace_all("\\s*&\\s*", " AND ") %>%           # normalize '&'
#       str_replace_all("//+", " ") %>%                     # remove stray slashes
#       str_squish()                                        # collapse extra spaces
#   ) %>%
#   
#   # Step 3: Drop company-like entries
#   filter(
#     !str_detect(Name, regex("\\b(ltd|limited)\\b", ignore_case = TRUE)),
#     !is.na(CleanName),
#     CleanName != ""
#   ) %>%
#   
#   # Step 4: Extract components
#   mutate(
#     # Surname is text before the first comma
#     Surname = str_to_upper(str_trim(str_extract(CleanName, "^[^,]+"))),
#     Surname = ifelse(Name == ",MANNAN, Abdul", "MANNAN", Surname),
#     Surname = Surname %>%
#       str_replace_all("[-]", " ") %>%   # treat hyphens as spaces
#       str_squish() %>%
#       word(1) %>%
#       str_to_upper(),
#     
#     # Everything after the first comma
#     Forenames = str_trim(str_remove(CleanName, "^[^,]+,")),
#     
#     # Step 5: Remove repetitive or trailing commas
#     Forenames = str_replace_all(Forenames, "^,+|,+$", "") %>%
#       str_squish(),
#     
#     # Step 6: Extract potential first name (including accented chars)
#     first_names  = str_to_upper(str_extract(Forenames, "^[A-Za-zÀ-ÿ\\-']+")),
#     
#     # Step 7: If first name is missing but a noble prefix exists, use that instead
#     first_names = case_when(
#       is.na(first_names) | first_names == "" ~ str_to_upper(
#         str_extract(Forenames, regex("\\b(LORD|DUKE|EARL|BARON|MARQUESS|MARQUIS|VISCOUNT|COUNTESS|HON|RT\\.?\\s*HON)\\b", ignore_case = TRUE))
#       ),
#       TRUE ~ first_names
#     ),
#     
#     dob = `Date of Birth`,
#     dob = na_if(dob, "N/A"),
#     # extract digits following "month':" using look-AHEAD instead
#     birth_month = str_extract(dob, "month':\\s*(\\d+)"),
#     birth_month = str_extract(birth_month, "\\d+"),
#     birth_month = as.integer(birth_month),
#     
#     # Step 8: Extract second name (if any)
#     second_names = str_to_upper(str_trim(str_extract(Forenames, "(?<=\\s)[A-Za-zÀ-ÿ\\-']+"))),
#     
#     # Step 9: Extract year of birth if present
#     YoB = str_extract(`Date of Birth`, "\\d{4}")
#   ) %>%
#   
#   # Step 10: Remove duplicates
#   distinct(.keep_all = TRUE)
# 
# officers <- officers %>%
#   dplyr::left_join(.,nhscompanies )
# 
# 
# officers_health <- officers %>% dplyr::filter(CompanyNumber %in% companies$company_number)
# 
# write.csv(officers_health, "~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/GitHub_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_officers.csv")
# 
# 
# # Convert to data.table in-place (cheap)
# setDT(officers)
# setDT(officers_health)
# 
# # Columns to match on
# key_cols <- c("first_names", "Surname", "birth_month", "YoB", "region")
# 
# # Optional but recommended: normalize strings so matches are not lost by case/whitespace differences
# # (only normalise character columns)
# norm_fun <- function(x) {
#   if (is.character(x)) x <- trimws(tolower(x))
#   x
# }
# officers[, (key_cols) := lapply(.SD, norm_fun), .SDcols = key_cols]
# officers_health[, (key_cols) := lapply(.SD, norm_fun), .SDcols = key_cols]
# 
# # Reduce the health table to unique keys first (saves work if officers_health is large or has duplicates)
# health_keys <- unique(officers_health[, ..key_cols])
# 
# # Set keys for very fast join (this modifies in-place, cheap)
# setkeyv(officers, key_cols)
# setkeyv(health_keys, key_cols)
# 
# # Semi-join: keep only officers that match any key in health_keys
# officers_related <- officers[health_keys, nomatch = 0L]
# 
# write.csv(officers_related, "~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/GitHub_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_officers_all_companies.csv")
# 
# 
# rm(officers)

officers_related <- read_csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/GitHub_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_officers_all_companies.csv")
officers_health <- read_csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/GitHub_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/health_officers.csv")

library(tidyverse)
library(lubridate)
library(scales)
library(patchwork)

# ---- Data preparation ---
# Normalize function
norm <- function(x) {
  x %>% 
    as.character() %>% 
    replace_na("") %>% 
    str_to_lower() %>% 
    str_remove_all("[^[:alnum:]]+") %>% 
    str_trim()
}

# Prepare main dataset
officers <- officers_health %>%
  filter(str_detect(`Officer Role`, regex("director", ignore_case = TRUE))) %>%
  mutate(
    across(c(first_names, Surname, birth_month, YoB, region), norm, .names = "{.col}_norm"),
    key = paste(first_names_norm, Surname_norm, birth_month_norm, YoB_norm, region_norm, sep = "_"),
    nhs = if_else(is.na(nhs_supplier) | nhs_supplier %in% c("NA", "N/A", "", "na"), 0L, 1L),
    appointed = as.Date(Appointed),
    Resigned_clean = na_if(Resigned, "N/A") %>% na_if("NA") %>% na_if(""),
    resigned = if_else(is.na(Resigned_clean), NA_Date_, as.Date(Resigned_clean))
  )

# Create comparison keys (excluding health companies)
related_officers <- officers_related %>%
  filter(!CompanyNumber %in% officers_health$CompanyNumber) %>%
  mutate(across(c(first_names, Surname, birth_month, YoB, region), norm, .names = "{.col}_norm")) %>%
  mutate(key = paste(first_names_norm, Surname_norm, birth_month_norm, YoB_norm, region_norm, sep = "_"))

related_keys <- unique(related_officers$key)

# Count companies per officer (5+ companies)
multi_directors <- related_officers %>%
  count(key) %>%
  filter(n > 5) %>%
  pull(key)

officers <- officers %>% 
  mutate(
    matched = key %in% related_keys,
    multi = key %in% multi_directors
  )

# ---- Build event data ---
events <- bind_rows(
  officers %>% filter(!is.na(appointed)) %>% 
    transmute(date = appointed, nhs, delta_total = 1, delta_matched = as.integer(matched), delta_multi = as.integer(multi)),
  officers %>% filter(!is.na(resigned)) %>% 
    transmute(date = resigned + days(1), nhs, delta_total = -1, delta_matched = -as.integer(matched), delta_multi = -as.integer(multi))
) %>%
  complete(date = sort(unique(date)), nhs = c(0, 1), fill = list(delta_total = 0, delta_matched = 0, delta_multi = 0)) %>%
  arrange(nhs, date) %>%
  group_by(nhs) %>%
  mutate(
    total = cumsum(delta_total),
    matched = cumsum(delta_matched),
    multi = cumsum(delta_multi),
    pct = if_else(total > 0, matched / total * 100, NA_real_),
    pct_multi = if_else(total > 0, multi / total * 100, NA_real_)
  ) %>%
  ungroup()

# # ---- Combined ASR-quality figure --
# # Panel A: Total officers over time
# p1 <- events %>%
#   group_by(date) %>%
#   summarise(delta_total = sum(delta_total), .groups = "drop") %>%
#   arrange(date) %>%
#   mutate(total = cumsum(delta_total)) %>%
#   ggplot(aes(date, total)) +
#   geom_line(linewidth = 0.6, color = "grey20") +
#   scale_x_date(date_breaks = "5 years", date_labels = "%Y", expand = c(0.01, 0)) +
#   coord_cartesian(xlim = c(as.Date("1980-01-01"), as.Date("2019-01-01"))) +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.05)), labels = comma) +
#   labs(title = "A. Active directors over time", x = NULL, y = "Number of directors") +
#   theme_minimal(base_size = 11, base_family = "sans") +
#   theme(
#     plot.title = element_text(face = "bold", size = 11, hjust = 0),
#     axis.title.y = element_text(size = 10, margin = margin(r = 8)),
#     panel.grid.minor = element_blank(),
#     panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
#     plot.margin = margin(5, 10, 5, 5)
#   )

# --- prepare p2 data and compute end counts for label ---
p2_data <- events %>%
  group_by(date) %>%
  summarise(
    delta_total = sum(delta_total),
    delta_matched = sum(delta_matched),
    delta_multi = sum(delta_multi),
    .groups = "drop"
  ) %>%
  arrange(date) %>%
  mutate(
    total = cumsum(delta_total),
    matched = cumsum(delta_matched),
    multi = cumsum(delta_multi),
    pct_matched = if_else(total > 0, matched / total * 100, NA_real_),
    pct_multi = if_else(total > 0, multi / total * 100, NA_real_)
  )

# counts at final date (used in the annotation box)
p2_end <- p2_data %>% slice_max(date, n = 1)
n_total_end   <- p2_end$total
n_matched_end <- p2_end$matched
n_multi_end   <- p2_end$multi

# formatted label text (multiline)
p2_label_text <- paste0(
  "n (total) = ", formatC(n_total_end, format = "d", big.mark = ","), "\n",
  "non-health = ", formatC(n_matched_end, format = "d", big.mark = ","), "\n",
  ">5 companies = ", formatC(n_multi_end, format = "d", big.mark = ",")
)

# Panel A (p2) — same plot but using p2_data and annotate label in top-right
p2 <- p2_data %>%
  pivot_longer(cols = c(pct_matched, pct_multi), names_to = "type", values_to = "pct") %>%
  mutate(type = factor(type, 
                       levels = c("pct_matched", "pct_multi"),
                       labels = c("Directing a non-health company", "Directing >5 companies"))) %>%
  ggplot(aes(date, pct, color = type)) +
  geom_step(linewidth = 0.6) +
  scale_color_manual(values = c("grey50", "grey20"), name = NULL) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y", expand = c(0.01, 0)) +
  coord_cartesian(xlim = c(as.Date("2010-01-01"), as.Date("2019-01-01"))) +
  scale_y_continuous(limits = c(0, 100), expand = c(0, 0), 
                     labels = function(x) paste0(x, "%")) +
  labs(title = "A. Directors with business interests", 
       x = NULL, y = "Percent of active directors") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title.y = element_text(size = 10, margin = margin(r = 8)),
    legend.position = c(0, 1),
    legend.justification = c(0, 1),
    legend.background = element_blank(),
    legend.key.height = unit(0.4, "cm"),
    legend.text = element_text(size = 7),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 5, 5)
  ) +
  # top-right label: x should be near the right edge of the plotted range, y near top
  annotate(
    "label",
    x = as.Date("2018-07-01"), # inside the xlim and near the right side
    y = 98,                    # near the top of y scale (0-100)
    label = p2_label_text,
    hjust = 1, vjust = 1,
    size = 3.0,
    fill = "white",
    label.size = 0.25
  )

# --- prepare p3 data and compute end counts for label (by nhs group) ---
# we compute cumulative totals by nhs across date to match how pct was derived
p3_data <- events %>%
  group_by(date, nhs) %>%
  summarise(
    delta_total = sum(delta_total),
    delta_multi = sum(delta_multi),
    .groups = "drop"
  ) %>%
  arrange(date) %>%
  group_by(nhs) %>%
  mutate(
    total = cumsum(delta_total),
    multi = cumsum(delta_multi)
  ) %>%
  ungroup()

# totals at final date by nhs
p3_end <- p3_data %>% filter(date == max(date))
# ensure both nhs values are present
tot_nhs1 <- p3_end %>% filter(nhs == 1) %>% pull(total) %>% sum(na.rm = TRUE)
tot_nhs0 <- p3_end %>% filter(nhs == 0) %>% pull(total) %>% sum(na.rm = TRUE)

p3_label_text <- paste0(
  "NHS supplier n = ", formatC(tot_nhs1, format = "d", big.mark = ","), "\n",
  "Non-NHS supplier n = ", formatC(tot_nhs0, format = "d", big.mark = ",")
)

# Panel B (p3) — using the approach you had but add annotation label
p3 <- events %>%
  mutate(nhs_label = factor(nhs, levels = c(0, 1), 
                            labels = c("Non-NHS supplier", "NHS supplier"))) %>%
  pivot_longer(cols = c(pct, pct_multi), names_to = "type", values_to = "percentage") %>%
  mutate(
    type = factor(type, levels = c("pct", "pct_multi"),
                  labels = c("Non-health company", ">5 companies")),
    group = paste(nhs_label, type, sep = ": ")
  ) %>%
  ggplot(aes(date, percentage, color = group, linetype = type)) +
  geom_step(linewidth = 0.6) +
  scale_color_manual(values = c("grey60", "grey40", "grey30", "grey10"), name = NULL) +
  scale_linetype_manual(values = c("solid", "dashed"), guide = "none") +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y", expand = c(0.01, 0)) +
  coord_cartesian(xlim = c(as.Date("2010-01-01"), as.Date("2019-01-01"))) +
  scale_y_continuous(limits = c(0, 100), expand = c(0, 0), 
                     labels = function(x) paste0(x, "%")) +
  labs(title = "B. Business interests by supplier status",
       x = "Year", y = "Percent of active directors") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title = element_text(size = 10, margin = margin(t = 0, r = 8)),
    axis.title.x = element_text(margin = margin(t = 8)),
    legend.position = c(0, 1),
    legend.justification = c(0, 1),
    legend.background = element_blank(),
    legend.key.height = unit(0.4, "cm"),
    legend.text = element_text(size = 7),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 10, 5)
  ) +
  annotate(
    "label",
    x = as.Date("2018-07-01"),
    y = 98,
    label = p3_label_text,
    hjust = 1, vjust = 1,
    size = 3.0,
    fill = "white",
    label.size = 0.25
  )

p4 <- related_officers %>%
  dplyr::left_join(., read.csv("~/Downloads/BasicCompanyDataAsOneFile-2025-12-01.csv"), by="CompanyNumber")

fig4 <- p4 %>%  
  dplyr::filter(
    !is.na(SICCode.SicText_1),
    SICCode.SicText_1 != "88990 - Other social work activities without accommodation n.e.c."
  ) %>%
  group_by(nhs_supplier, SICCode.SicText_1) %>%
  summarise(count = n(), .groups = "drop_last") %>%
  
  # calculate percentages *within* supplier vs non-supplier
  mutate(percent = count / sum(count) * 100) %>%
  ungroup() %>%
  
  # keep only the highest SICs per group
  group_by(nhs_supplier) %>%
  slice_max(percent, n = 10)%>%
  ungroup() %>%
  dplyr::mutate(NHS = ifelse(is.na(nhs_supplier), "Non-NHS supplier", "NHS supplier") )%>%
  
  ggplot(aes(
    x = reorder(SICCode.SicText_1, percent),
    y = percent
  )) +
  geom_col() +
  facet_wrap(~ NHS, scales = "free_y") +
  coord_flip() +
  labs(
    title = "C. The share of related industry involvements",
    x = "Industrial classification",
    y = "Percentage"
  ) +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title = element_text(size = 10),
    axis.title.x = element_text(margin = margin(t = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 10, 5)
  )



combined_plot <- ((p2 / p3) | fig4) +
  plot_annotation(
    title = "Health Company Directors and Non-Health Business Interests, 2011–2019",
    caption = "Note: Non-health directorships matched on name, birth month/year, and region. NHS supplier status based on company records.",
    theme = theme(
      plot.title = element_text(face = "bold", size = 13, margin = margin(b = 10)),
      plot.caption = element_text(size = 9, hjust = 0, margin = margin(t = 10), color = "grey30")
    )
  )


print(combined_plot)

# Save high-resolution version


ggsave(plot = combined_plot, filename = "~/Library/CloudStorage/OneDrive-Nexus365/Documents/Github/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Figures/plot_2.png", width = 16, height = 9, dpi=900)

####Bandits or Beacons####


companies <- read.csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/companies_house_data_insolvency_all.csv")

companies <- companies %>%
  dplyr::left_join(., nhscompanies%>%
                     dplyr::rename(company_number  = CompanyNumber))


library(tidyverse)
library(lubridate)
library(scales)
library(patchwork)

# ---- Data preparation ---
companies_clean <- companies %>%
  mutate(
    created = as.Date(date_of_creation),
    ceased = as.Date(date_of_cessation),
    nhs = if_else(is.na(nhs_supplier) | nhs_supplier %in% c("NA", "N/A", "", "na"), 0L, 1L),
    insolvency_date = as.Date(earliest_insolvency_date),
    has_serious_insolvency = !is.na(most_recent_case_type) & 
      most_recent_case_type != "" & 
      most_recent_case_type != "members-voluntary-liquidation"
  ) %>%
  filter(has_serious_insolvency, !is.na(insolvency_date))

# ---- Panel A: Number of insolvencies per year ---
p1 <- companies_clean %>%
  mutate(year = year(insolvency_date)) %>%
  count(year, name = "n_insolvencies") %>%
  ggplot(aes(year, n_insolvencies)) +
  geom_line(linewidth = 0.6, color = "grey20") +
  geom_point(size = 1.5, color = "grey20") +
  scale_x_continuous(breaks = seq(2012, 2025, 2), expand = c(0.01, 0)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), labels = comma) +
  labs(title = "A. Company insolvencies per year", 
       x = NULL, y = "Number of insolvencies") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title.y = element_text(size = 10, margin = margin(r = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 5, 5)
  )+
  coord_cartesian(xlim=c(2012,2024))

# ---- Build company activity events for panels B & C ---
all_companies <- companies %>%
  mutate(
    created = as.Date(date_of_creation),
    ceased = as.Date(date_of_cessation),
    nhs = if_else(is.na(nhs_supplier) | nhs_supplier %in% c("NA", "N/A", "", "na"), 0L, 1L),
    insolvency_date = as.Date(earliest_insolvency_date),
    has_serious_insolvency = !is.na(most_recent_case_type) & 
      most_recent_case_type != "" & 
      most_recent_case_type != "members-voluntary-liquidation"
  )

events <- bind_rows(
  all_companies %>% filter(!is.na(created)) %>% 
    transmute(date = created, nhs, delta_total = 1, delta_insolvency = as.integer(has_serious_insolvency & !is.na(insolvency_date))),
  all_companies %>% filter(!is.na(ceased)) %>% 
    transmute(date = ceased + days(1), nhs, delta_total = -1, delta_insolvency = -as.integer(has_serious_insolvency & !is.na(insolvency_date)))
) %>%
  complete(date = sort(unique(date)), nhs = c(0, 1), fill = list(delta_total = 0, delta_insolvency = 0)) %>%
  arrange(nhs, date) %>%
  group_by(nhs) %>%
  mutate(
    total = cumsum(delta_total),
    insolvency = cumsum(delta_insolvency),
    pct = if_else(total > 0, insolvency / total * 100, NA_real_),
    year = year(date)
  ) %>%
  ungroup()

# ---- Panel B: Insolvencies as % of active companies that year ---
# Get active company count each year
active_by_year <- events %>%
  group_by(date) %>%
  summarise(delta_total = sum(delta_total), .groups = "drop") %>%
  arrange(date) %>%
  mutate(
    total = cumsum(delta_total),
    year = year(date)
  ) %>%
  group_by(year) %>%
  summarise(active_companies = mean(total, na.rm = TRUE), .groups = "drop")

# Get insolvencies per year and calculate %
p2 <- companies_clean %>%
  mutate(year = year(insolvency_date)) %>%
  count(year, name = "n_insolvencies") %>%
  left_join(active_by_year, by = "year") %>%
  mutate(pct = if_else(active_companies > 0, n_insolvencies / active_companies * 100, NA_real_)) %>%
  ggplot(aes(year, pct)) +
  geom_line(linewidth = 0.6, color = "grey20") +
  geom_point(size = 1.5, color = "grey20") +
  scale_x_continuous(breaks = seq(2012, 2025, 2), expand = c(0.01, 0)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05)),
                     labels = function(x) paste0(x, "%")) +
  labs(title = "B. Annual insolvency rate", 
       x = NULL, y = "Insolvencies (%)") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title.y = element_text(size = 10, margin = margin(r = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 5, 5)
  )+
  coord_cartesian(xlim=c(2012,2024))

# ---- Panel C: By NHS supplier status ---
# Get active companies by year and NHS status
active_by_year_nhs <- events %>%
  mutate(year = year(date)) %>%
  group_by(year, nhs) %>%
  summarise(active_companies = mean(total, na.rm = TRUE), .groups = "drop")

# Get insolvencies per year by NHS status
p3 <- companies_clean %>%
  mutate(year = year(insolvency_date)) %>%
  count(year, nhs, name = "n_insolvencies") %>%
  left_join(active_by_year_nhs, by = c("year", "nhs")) %>%
  mutate(
    pct = if_else(active_companies > 0, n_insolvencies / active_companies * 100, NA_real_),
    nhs_label = factor(nhs, levels = c(0, 1), labels = c("Non-NHS supplier", "NHS supplier"))
  ) %>%
  ggplot(aes(year, pct, color = nhs_label)) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.5) +
  scale_color_manual(values = c("grey50", "grey20"), name = NULL) +
  scale_x_continuous(breaks = seq(2012, 2025, 2), expand = c(0.01, 0)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05)),
                     labels = function(x) paste0(x, "%")) +
  labs(title = "C. Annual insolvency rate by NHS supplier status",
       x = "Year", y = "Insolvencies (%)") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title = element_text(size = 10, margin = margin(t = 0, r = 8)),
    axis.title.x = element_text(margin = margin(t = 8)),
    legend.position = c(0.02, 0.22),
    legend.justification = c(0, 1),
    legend.background = element_blank(),
    legend.key.height = unit(0.4, "cm"),
    legend.text = element_text(size = 9),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 10, 5)
  )+
  coord_cartesian(xlim=c(2012,2024))

# Combine with patchwork
combined_plot <- p1 / p2 / p3 + 
  plot_annotation(
    title = "Health Company Insolvencies, 2012–2024",
    caption = "Note: Excludes members' voluntary liquidation (typically solvent company closures). Insolvency history tracked for currently active companies.",
    theme = theme(
      plot.title = element_text(face = "bold", size = 13, margin = margin(b = 10)),
      plot.caption = element_text(size = 9, hjust = 0, margin = margin(t = 10), color = "grey30")
    )
  )

print(combined_plot)

ggsave(plot = combined_plot, filename = "~/Library/CloudStorage/OneDrive-Nexus365/Documents/Github/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Figures/plot_3.png", width = 8, height = 7, dpi=900)


####Givers or Takers?####

  

# ---------- 2. Clean and normalize --
df <- data_raw %>%
  # rename for convenience (adjust if your column names differ)
  rename(
    company_number = company_number,
    company_name = company_name,
    period_end = period_end,
    label = label,
    current_year = current_year,
    previous_year = previous_year
  ) %>%
  # parse date (your dates are day/month/year)
  # period_end is already Date, so skip parsing
  mutate(period_end = as.Date(period_end),
         year = year(period_end)) %>%
  # choose which numeric column to use (using current_year here)
  mutate(value_raw = current_year) %>%
  # remove any non-numeric characters except minus and dot, then convert to numeric
  mutate(
    value = as.numeric(str_replace_all(value_raw, "[^0-9\\.-]", "")),
    # keep original label trimmed/lowered for classification
    label_clean = str_to_lower(str_squish(label))
  )


df <- df %>%
  dplyr::mutate(label = tolower(label))%>%
  dplyr::select(company_number, company_name, year, label, current_year)

# debt <- df %>%
#   filter(str_detect(label, "amounts") & str_detect(label, "within"))%>%
#   dplyr::rename(debt = current_year)%>%
#   dplyr::mutate(debt = ifelse(debt>0, debt*-1, debt)) %>%
#   dplyr::select(-label)%>%
#   dplyr::distinct(.keep_all = T)

current <- df %>%
                  mutate(text = tolower(str_remove_all(label, "[[:punct:]]"))) %>%
                  dplyr::filter(
                    # Cash
                    text == "cash at bank and in hand" |
                      text == "cash at bank" |
                      text == "cash in hand" |
                      text == "cash at bank and tn hand" |
                      text == "cash at bank and 1n hand" |
                      text == "cash at bank  in hand" |
                      text == "cash" |
                      text == "cash and cash equivalents" |
                      
                      # Debtors/Receivables
                      text == "debtors" |
                      text == "current assets debtors" |
                      text == "trade debtors" |
                      text == "other debtors" |
                      text == "current assets  debtors" |
                      text == "current assets | debtors" |
                      text == "due within one year trade debtors" |
                      text == "trade and other receivables" |
                      text == "amounts falling due within one year trade debtors" |
                      text == "current assets debtors amounts falling due within one year" |
                      text == "debtors amounts falling due within one year" |
                      text == "trade receivables" |
                      text == "other receivables" |
                      text == "| debtors" |
                      text == "debtors falling due within one year" |
                      text == "debtors and prepayments" |
                      text == "total debtors" |
                      text == "current assets trade and other receivables" |
                      text == "total current trade and other debtors" |
                      
                      # Prepayments
                      text == "prepayments and accrued income" |
                      text == "prepayments" |
                      
                      # Inventory/Stock
                      text == "stocks" |
                      text == "current assets stocks" |
                      text == "stock" |
                      text == "current assets stock" |
                      text == "current assets  stocks" |
                      text == "current assets | stocks" |
                      text == "inventories" |
                      text == "current assets inventories" |
                      text == "raw materials and consumables" |
                      text == "finished goods and goods for resale" |
                      text == "work in progress"
                  )%>%
  dplyr::rename(current = current_year,
                CompanyNumber = company_number)%>%
  dplyr::select(-label)%>%
  dplyr::distinct(.keep_all = T) %>%
  dplyr::left_join(., nhscompanies)


# df <- full_join(debt, net_current, by=c("company_number", "company_name", "year")) %>%
#   dplyr::mutate(current_assets = net_current+debt,
#                 year = as.numeric(year)) %>%
#   dplyr::left_join(., nhscompanies%>%
#                      dplyr::rename(company_number = CompanyNumber))%>%
#   mutate(nhs_supplier = ifelse(is.na(nhs_supplier), 0, 1))


shareholder_funds <- df %>%
  mutate(text = str_remove_all(label, "[[:punct:]]"))%>%
  dplyr::filter(text == "net assets"|
                  text == "shareholder funds"|
                  text == "shareholders funds"|
                  text == "share capital and reserves"|
                  text == "capital and reserves"|
                  text == "total equity"|
                  text == "equity"|
                  text == "called up share capital and reserves"|
                  text =="owners equity"
  )%>%
  dplyr::distinct(company_number,year, .keep_all = T)%>%
  dplyr::rename(shareholder_funds = current_year,
               CompanyNumber = company_number)%>%
  dplyr::left_join(., nhscompanies)

net_current <- df %>%
  filter(str_detect(label, "net") & str_detect(label, "current"))%>%
  dplyr::rename(net_current = current_year,
                CompanyNumber = company_number)%>%
  dplyr::select(-label)%>%
  dplyr::distinct(CompanyNumber,year, .keep_all = T) %>%
  dplyr::left_join(., nhscompanies)

total_less_current <- df %>%
  filter(str_detect(label, "total assets less current"))%>%
  dplyr::rename(total_less_current = current_year,
                CompanyNumber = company_number)%>%
  dplyr::select(-label)%>%
  dplyr::distinct(CompanyNumber,year, .keep_all = T) %>%
  dplyr::left_join(., nhscompanies)

fixed <- df %>%
  mutate(text = tolower(str_remove_all(label, "[[:punct:]]"))) %>%
  dplyr::filter(
    # Main categories
    text== "fixed assets" |
    text == "tangible assets" |
      text == "intangible assets" |
      text == "investment property" |
      text == "property plant and equipment" |
      text == "motor vehicles" |
      text == "investment properties" |
      text == "plant and machinery" |
      text == "investments in subsidiaries" |
      text == "land and buildings" |
      text == "fixtures and fittings" |
      text == "fixed asset investments" |
      text == "freehold" |
      text == "freehold property" |
      text == "short leasehold" |
      text == "long leasehold" |
      text == "motor vehicle" |
      text == "fixed asset investment" |
      text == "freehold buildings" |
      text == "freehold land and buildings" |
      text == "licences" |
      text == "leasehold premises" |
      text == "patent" |
      text == "long leasehold property")%>%
  dplyr::rename(fixed = current_year,
                CompanyNumber = company_number)%>%
  dplyr::select(-label)%>%
  dplyr::group_by(CompanyNumber,year, .keep_all = T) %>%
  dplyr::left_join(., nhscompanies)


library(tidyverse)
library(scales)
library(patchwork)

# ---- Data preparation ---
growth_data <- shareholder_funds %>%
  mutate(nhs = if_else(is.na(nhs_supplier) | nhs_supplier %in% c("NA", "N/A", "", "na"), 0L, 1L)) %>%
  arrange(CompanyNumber, year) %>%
  group_by(CompanyNumber) %>%
  mutate(
    shareholder_funds_lag = lag(shareholder_funds),
    growth_pct = if_else(!is.na(shareholder_funds_lag) & shareholder_funds_lag != 0,
                         (shareholder_funds - shareholder_funds_lag) / abs(shareholder_funds_lag) * 100,
                         NA_real_)
  ) %>%
  ungroup()

growth_data2 <- fixed %>%
  mutate(nhs = if_else(is.na(nhs_supplier) | nhs_supplier %in% c("NA", "N/A", "", "na"), 0L, 1L)) %>%
  arrange(CompanyNumber, year) %>%
  group_by(CompanyNumber, year, nhs) %>%
  dplyr::summarise(fixed = sum(fixed))%>%
  dplyr::ungroup()%>%
  group_by(CompanyNumber, nhs) %>%
  mutate(
    fixed_lag = lag(fixed),
    growth_pct = if_else(!is.na(fixed_lag) & fixed_lag != 0,
                         (fixed - fixed_lag) / abs(fixed_lag) * 100,
                         NA_real_)
  ) %>%
  ungroup()



# ---- Panel A: Number of accounts per year ---
p1 <- growth_data %>%
  count(year, name = "n_accounts") %>%
  ggplot(aes(year, n_accounts)) +
  geom_line(linewidth = 0.6, color = "grey20") +
  geom_point(size = 1.5, color = "grey20") +
  scale_x_continuous(breaks = seq(1980, 2025, 5), expand = c(0.01, 0)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), labels = comma) +
  labs(title = "A. Company accounts extracted per year", 
       x = NULL, y = "Number of accounts") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title.y = element_text(size = 10, margin = margin(r = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 5, 5)
  )+
  coord_cartesian(xlim=c(1995,2024))


growth_data_short <- growth_data %>%
  filter(!is.na(growth_pct),
         growth_pct>-300,
         growth_pct<300) %>%
  group_by(year) %>%
  summarise(mean_growth = mean(growth_pct, na.rm = TRUE), .groups = "drop") %>%
  dplyr::ungroup()%>%
  dplyr::mutate(balance = "Shareholder Equity")

growth_data2_short <- growth_data2 %>%
  filter(!is.na(growth_pct),
         growth_pct>-300,
         growth_pct<300) %>%
  group_by(year) %>%
  summarise(mean_growth = mean(growth_pct, na.rm = TRUE), .groups = "drop")%>%
  dplyr::ungroup()%>%
  dplyr::mutate(balance = "Fixed Assets")


plot_df <- rbind(growth_data_short, growth_data2_short)

# ---- Panel B: Average growth rate per year ---
p2 <- plot_df %>%
  ggplot(aes(year, mean_growth, colour = balance)) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.5) +
  scale_color_manual(values = c("grey50", "grey20"), name = NULL) +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3, color = "grey50") +
  scale_x_continuous(breaks = seq(1980, 2025, 5), expand = c(0.01, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "B. Average year-on-year growth in assets and funds", 
       x = NULL, y = "Mean growth (%)") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    legend.position = c(0.81, 0.83),
    legend.justification = c(0, 0),
    legend.background = element_blank(),
    legend.key.height = unit(0.4, "cm"),
    legend.text = element_text(size = 9),
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title.y = element_text(size = 10, margin = margin(r = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 5, 5)
  )+
  coord_cartesian(xlim=c(1995,2024),
                  ylim = c(-20,25))


# ---- Panel C: Growth rate by NHS supplier status (with Fixed Assets added) ---
# Prepare shareholder funds data
shareholder_nhs <- growth_data %>%
  filter(!is.na(growth_pct),
         growth_pct>-300,
         growth_pct<300) %>%
  mutate(nhs_label = factor(nhs, levels = c(0, 1), 
                            labels = c("Non-NHS supplier", "NHS supplier"))) %>%
  group_by(year, nhs_label) %>%
  summarise(mean_growth = mean(growth_pct, na.rm = TRUE), .groups = "drop") %>%
  mutate(metric = "Shareholder Equity")

# Prepare fixed assets data
fixed_nhs <- growth_data2 %>%
  filter(!is.na(growth_pct),
         growth_pct>-300,
         growth_pct<300) %>%
  mutate(nhs_label = factor(nhs, levels = c(0, 1), 
                            labels = c("Non-NHS supplier", "NHS supplier"))) %>%
  group_by(year, nhs_label) %>%
  summarise(mean_growth = mean(growth_pct, na.rm = TRUE), .groups = "drop") %>%
  mutate(metric = "Fixed Assets")

# Combine both datasets
panel_c_data <- bind_rows(shareholder_nhs, fixed_nhs)

p3 <- panel_c_data %>%
  ggplot(aes(year, mean_growth, color = nhs_label, linetype = metric)) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.5) +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3, color = "grey50") +
  scale_color_manual(values = c("grey50", "grey20"), name = NULL) +
  scale_linetype_manual(values = c("dashed", "solid"), name = NULL) +
  # make each legend a single-column (vertical) box, then lay the boxes out horizontally
  guides(
    color    = guide_legend(ncol = 1, byrow = FALSE),
    linetype = guide_legend(ncol = 1, byrow = FALSE)
  ) +
  scale_x_continuous(breaks = seq(1980, 2025, 5), expand = c(0.01, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "C. Average growth by NHS supplier status",
       x = "Year", y = "Mean growth (%)") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title = element_text(size = 10, margin = margin(t = 0, r = 8)),
    axis.title.x = element_text(margin = margin(t = 8)),
    # position + layout: two vertical legend boxes side-by-side
    legend.position = c(0.55, 0.80),
    legend.justification = c(0, 0),
    legend.direction = "vertical",   # each legend's entries are vertical
    legend.box = "horizontal",       # arrange the two legend boxes horizontally
    legend.box.spacing = unit(0.2, "cm"),
    legend.spacing.y = unit(0.12, "cm"),
    legend.key.width = unit(0.9, "cm"),
    legend.key.height = unit(0.45, "cm"),
    legend.background = element_blank(),
    legend.text = element_text(size = 9),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 10, 5)
  ) +
  coord_cartesian(xlim = c(1995, 2024), ylim = c(-20, 30))



# Combine with patchwork
combined_plot <- p1 / p2 / p3 + 
  plot_annotation(
    title = "Health Company Financial Performance, 1995–2024",
    caption = "Note: Growth rates calculated as year-on-year percentage change in shareholder funds and fixed assets.\nSolid lines show shareholder equity; dashed lines show fixed assets.",
    theme = theme(
      plot.title = element_text(face = "bold", size = 13, margin = margin(b = 10)),
      plot.caption = element_text(size = 9, hjust = 0, margin = margin(t = 10), color = "grey30")
    )
  )

print(combined_plot)


ggsave(plot = combined_plot, filename = "~/Library/CloudStorage/OneDrive-Nexus365/Documents/Github/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Figures/plot_4.png", width = 8, height = 7, dpi=900)




#### The privatination ####


nhs <- read.csv("~/Library/CloudStorage/OneDrive-Nexus365/Documents/GitHub/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Data/nhs_trust_accounts.csv")

library(tidyverse)
library(scales)
library(patchwork)

# ---- Prepare NHS data --
nhs <- nhs %>%
  dplyr::mutate(Taxpayer_equity = as.numeric(str_remove_all(Taxpayer_equity, "[[:punct:]]")),
                current.assets = as.numeric(str_remove_all(current.assets, "[[:punct:]]")),
                Fixed.assets = as.numeric(str_remove_all(Fixed.assets, "[[:punct:]]")),
                Total.assets.less.current.liabilities = as.numeric(str_remove_all(Total.assets.less.current.liabilities, "[[:punct:]]")))

nhs_totals <- nhs %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    equity = sum(Taxpayer_equity, na.rm = TRUE),
    fixed_assets = sum(Fixed.assets, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(sector = "NHS")

# ---- Prepare private sector data ---
private_equity <- shareholder_funds %>%
  dplyr::filter(shareholder_funds < 100000000) %>%
  arrange(year) %>%
  group_by(year) %>%
  summarise(equity = sum(shareholder_funds, na.rm = TRUE), .groups = "drop")

private_fixed <- fixed %>%
  arrange(CompanyNumber, year) %>%
  group_by(CompanyNumber, year) %>%
  dplyr::summarise(fixed = sum(fixed, na.rm = TRUE), .groups = "drop") %>%
  group_by(year) %>%
  dplyr::filter(fixed < 100000000) %>%  # Remove fixed assets over 1 billion
  summarise(fixed_assets = sum(fixed, na.rm = TRUE), .groups = "drop")

n_all <- companies_clean %>% dplyr::distinct(company_number)%>% nrow()

n_accounts <- data_raw %>% dplyr::distinct(company_number) %>%nrow()

percent_mulit_accounts <- n_accounts/n_all*100


private_totals <- private_equity %>%
  left_join(private_fixed, by = "year") %>%
  dplyr::mutate(sector = "Private")

private_totals <- private_totals %>%
  dplyr::mutate(equity = (equity/percent_mulit_accounts)*100,
                fixed_assets= (equity/percent_mulit_accounts)*100)

# ---- Combine data --
combined_data <- bind_rows(nhs_totals, private_totals)%>%
  dplyr::filter(year<2025)

# ---- Calculate indexed growth from 2000 --
base_year <- 2000
indexed_data <- combined_data %>%
  filter(year >= base_year) %>%
  group_by(sector) %>%
  mutate(
    equity_base = equity[year == base_year],
    fixed_base = fixed_assets[year == base_year],
    equity_indexed = (equity / equity_base) * 100,
    fixed_indexed = (fixed_assets / fixed_base) * 100
  ) %>%
  ungroup()


# ---- Panel A: Total Equity --
p1 <- combined_data %>%
  filter(year >= 1995) %>%
  ggplot(aes(year, equity, color = sector)) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.5) +
  scale_color_manual(values = c("NHS" = "grey20", "Private" = "grey50"), name = NULL) +
  scale_x_continuous(breaks = seq(1995, 2025, 5), expand = c(0.01, 0)) +
  scale_y_continuous(labels = label_number(scale = 1e-9, prefix = "£", suffix = "B"), 
                     expand = expansion(mult = c(0, 0.05))) +
  labs(title = "A. Total equity", 
       x = NULL, y = "Total equity") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    legend.position = c(0.1, 0.8),
    legend.justification = c(0, 0),
    legend.background = element_blank(),
    legend.key.height = unit(0.4, "cm"),
    legend.text = element_text(size = 9),
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title.y = element_text(size = 10, margin = margin(r = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 5, 5)
  ) +
  coord_cartesian(xlim = c(1995, 2024))

# ---- Panel B: Total Fixed Assets --
p2 <- combined_data %>%
  filter(year >= 1995) %>%
  ggplot(aes(year, fixed_assets, color = sector)) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.5) +
  scale_color_manual(values = c("NHS" = "grey20", "Private" = "grey50"), name = NULL) +
  scale_x_continuous(breaks = seq(1995, 2025, 5), expand = c(0.01, 0)) +
  scale_y_continuous(labels = label_number(scale = 1e-9, prefix = "£", suffix = "B"), 
                     expand = expansion(mult = c(0, 0.05))) +
  labs(title = "B. Total fixed assets", 
       x = "Year", y = "Total fixed assets") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title = element_text(size = 10, margin = margin(t = 0, r = 8)),
    axis.title.x = element_text(margin = margin(t = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 10, 5)
  ) +
  coord_cartesian(xlim = c(1995, 2024))



# ---- Panel D: Indexed Growth - Equity (2000 = 100) --
p4 <- indexed_data %>%
  ggplot(aes(year, equity_indexed, color = sector)) +
  geom_hline(yintercept = 100, linetype = "dashed", linewidth = 0.3, color = "grey50") +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.5) +
  scale_color_manual(values = c("NHS" = "grey20", "Private" = "grey50"), name = NULL) +
  scale_x_continuous(breaks = seq(2000, 2025, 5), expand = c(0.01, 0)) +
  scale_y_continuous(labels = function(x) paste0(x), expand = expansion(mult = c(0, 0.05))) +
  labs(title = "C. Indexed equity growth", 
       x = NULL, y = "Index (2000 = 100)") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title.y = element_text(size = 10, margin = margin(r = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 5, 5)
  ) +
  coord_cartesian(xlim = c(2000, 2024))

# ---- Panel E: Indexed Growth - Fixed Assets (2000 = 100) --
p5 <- indexed_data %>%
  ggplot(aes(year, fixed_indexed, color = sector)) +
  geom_hline(yintercept = 100, linetype = "dashed", linewidth = 0.3, color = "grey50") +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.5) +
  scale_color_manual(values = c("NHS" = "grey20", "Private" = "grey50"), name = NULL) +
  scale_x_continuous(breaks = seq(2000, 2025, 5), expand = c(0.01, 0)) +
  scale_y_continuous(labels = function(x) paste0(x), expand = expansion(mult = c(0, 0.05))) +
  labs(title = "D. Indexed fixed assets growth", 
       x = "Year", y = "Index (2000 = 100)") +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 11, hjust = 0),
    axis.title = element_text(size = 10, margin = margin(t = 0, r = 8)),
    axis.title.x = element_text(margin = margin(t = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(linewidth = 0.25, color = "grey90"),
    plot.margin = margin(5, 10, 10, 5)
  ) +
  coord_cartesian(xlim = c(2000, 2024))



# ---- Combine with patchwork --
combined_plot <- (p1 | p4) / (p2 | p5) + 
  plot_annotation(
    title = "NHS vs Private Healthcare Sector: Scale and Growth, 1995–2024",
    caption = "Note: Indexed growth shows relative change from base year 2000 = 100. Blue: NHS; Grey: Private sector.",
    theme = theme(
      plot.title = element_text(face = "bold", size = 14, margin = margin(b = 10)),
      plot.caption = element_text(size = 9, hjust = 0, margin = margin(t = 10), color = "grey30", lineheight = 1.2)
    )
  )

print(combined_plot)



ggsave(plot = combined_plot, filename = "~/Library/CloudStorage/OneDrive-Nexus365/Documents/Github/Github_new/Corporatisation_of_care_Big_Data/corporatisation_of_care/Figures/plot_5.png", width = 12, height = 7, dpi = 900)

































####old shit####



library(tidyverse)
library(tidyverse)

df2 <- df 
# First and last observed year per company *and NHS supplier status*
company_years <- df2 %>%
  group_by(company_name, nhs_supplier) %>%
  summarise(first_year = min(year),
            last_year = max(year),
            .groups = "drop")

company_years_clean <- company_years %>%
  filter(!is.na(first_year), !is.na(last_year))

# Range of your years
all_years <- tibble(year = min(df2$year, na.rm=TRUE):max(df2$year, na.rm=TRUE))

# Expand grid to compute survival by group
survival_df <- expand_grid(
  year = all_years$year,
  nhs_supplier = unique(company_years_clean$nhs_supplier)
) %>%
  rowwise() %>%
  mutate(active_companies =
           sum(company_years_clean$first_year <= year &
                 company_years_clean$last_year >= year &
                 company_years_clean$nhs_supplier == nhs_supplier)) %>%
  ungroup() %>%
  group_by(nhs_supplier) %>%
  mutate(percent_active = active_companies / max(active_companies)) %>%
  ungroup()

# Compute N per faceting group (N of companies)
n_counts <- company_years_clean %>%
  group_by(nhs_supplier) %>%
  summarise(N = n(), .groups = "drop")

# Add pretty facet labels containing N's
facet_labels <- n_counts %>%
  mutate(label = ifelse(nhs_supplier == 1,
                        paste0("NHS suppliers (N = ", N, ")"),
                        paste0("Non-NHS suppliers (N = ", N, ")"))) %>%
  select(nhs_supplier, label)


panel1 <- ggplot(survival_df, aes(x = year, y = percent_active)) +
  
  # --- Shaded sampling window --
 
  
  geom_line(size = 1.5, color = "#2c7bb6") +
  geom_point(size = 3, color = "#d7191c") +
  geom_smooth(method = "loess", se = TRUE,
              color = "#fdae61", fill = "#fdae61", alpha = 0.3) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(title = "Distribution of accounts successfully extracted",
       x = "Year",
       y = "% of Companies Reporting Digital Accounts") +
  facet_wrap(
    ~ nhs_supplier,
    labeller = labeller(
      nhs_supplier = setNames(facet_labels$label, facet_labels$nhs_supplier)
    )
  ) 





# --- Panel 2: Growth Rates (Violin) ---
growth_df <- df %>%
  group_by(company_name, nhs_supplier) %>%
  arrange(year) %>%
  mutate(growth_rate = (net_current - dplyr::lag(net_current)) / dplyr::lag(net_current) * 100) %>%
  ungroup() %>%
  filter(!is.na(growth_rate),
         growth_rate>-300,
         growth_rate<300)

n_counts <- growth_df %>%
  group_by(nhs_supplier) %>%
  summarise(N = n(), .groups = "drop")

# Add pretty facet labels containing N's
facet_labels <- n_counts %>%
  mutate(label = ifelse(nhs_supplier == 1,
                        paste0("NHS suppliers accounts (N = ", N, ")"),
                        paste0("Non-NHS suppliers accounts (N = ", N, ")"))) %>%
  select(nhs_supplier, label)

panel2 <- ggplot(growth_df, aes(x = "", y = growth_rate)) +
  stat_halfeye(adjust = 0.5, fill = "#2c7bb6", alpha = 0.7, color = NA) +
  geom_boxplot(width = 0.1, outlier.shape = NA, alpha = 0.5) +
  labs(title = "B: Distribution of average annual growth",
       subtitle = "Growth rate calculated as % change in net current assets",
       x = "",
       y = "Growth Rate (%)") +
  theme_bw(base_size = 14) +
  coord_flip()+
  facet_wrap(
    ~ nhs_supplier,
    labeller = labeller(
      nhs_supplier = setNames(facet_labels$label, facet_labels$nhs_supplier)
    )
  ) 

# --- Panel 3: Leverage Ratio (Debt / Net Current) ---
leverage_df <- df %>%
  mutate(leverage = debt / net_current,
         at_risk = ifelse(leverage > 1, 1, 0))

panel3  <- ggplot(leverage_df%>%
                    dplyr::filter(leverage<4,
                                  leverage>-4), aes(x = "", y = leverage)) +
  stat_halfeye(adjust = 0.5, fill = "#2c7bb6", alpha = 0.7, color = NA) +
  geom_boxplot(width = 0.1, outlier.shape = NA, alpha = 0.5) +
  labs(title = "C: Distribution of debt ratio",
       subtitle = "Leverage calculated as ammounts due within 1 year divided by net current assets",
       x = "",
       y = "Leverage (debt ratio)") +
  theme_bw(base_size = 14) +
  coord_flip()+
  facet_wrap(
    ~ nhs_supplier,
    labeller = labeller(
      nhs_supplier = setNames(facet_labels$label, facet_labels$nhs_supplier)
    )
  ) 


# --- Combine Panels ---
combined_plot <- panel1 / panel2 / panel3 + plot_layout(heights = c(1,1,1))

# Display
combined_plot



