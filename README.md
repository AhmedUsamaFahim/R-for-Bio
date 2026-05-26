# --- 1. DATA IMPORT ---
data1 <- read.csv("C:/Users/Fahim Ahmed/Downloads/raw_expression_matrix.csv", header = TRUE)
head(data1, 5)

data2 <- read.csv("C:/Users/Fahim Ahmed/Downloads/raw_clinical_metadata.csv", header = TRUE)
head(data2, 5)

library(tidyverse)

# --- 2. DATA CLEANING & IMPUTATION ---
# Fix the hyphens in the IDs
data2_M <- data2 %>% 
  mutate(Patient_ID = str_replace_all(Patient_ID, pattern = "-", replacement = "_"))

# Fix the text in the Age column and cast to numeric
data2_M1 <- data2_M %>% 
  mutate(
    Age = case_when(
      Age == "fifty-two" ~ "52",
      Age == "sixty-seven" ~ "67",
      TRUE ~ Age
    ),
    Age = as.numeric(Age)
  )

# --- 3. QUALITY CONTROL & FILTERING ---
# Check for missing values
sum(is.na(data2_M1))
data2_M1 %>%
  summarise(
    across(everything(), ~ sum(is.na(.) | str_trim(as.character(.)) == ""))
  )

# Remove rows with missing or blank clinical conditions
data2_M1_clean <- data2_M1 %>% 
  filter(
    !is.na(Condition),
    str_trim(Condition) != ""
  )

# --- 4. DATA MERGING ---
# Rename the ID column in the expression data to match the clinical data
data1_renamed <- data1 %>% 
  rename(Patient_ID = Sample_Ref)

# Execute the exact left join
Merge_data <- data2_M1_clean %>% 
  left_join(data1_renamed, by = "Patient_ID")

# --- 5. DATA RESHAPING ---
# Convert wide gene data to tidy long format
long_data <- Merge_data %>% 
  pivot_longer(
    cols = c(Gene_A, Gene_B, Gene_C),
    names_to = "Gene",
    values_to = "Expression_Level"
  )

# --- 6. DATA VISUALIZATION ---
# Construct the publication-ready faceted boxplot
polished_boxplot <- ggplot(long_data, aes(x = Condition, y = Expression_Level, fill = Condition)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.7) +
  geom_jitter(alpha = 0.6, width = 0.1, color = "black", size = 1.5) +
  facet_wrap(~ Gene, scales = "free_y") +
  scale_fill_manual(values = c("Normal" = "#2ECC71", "Tumor" = "#E74C3C")) +
  labs(
    title = "Biomarker Expression Levels",
    subtitle = "Individual sample points overlaid on distribution",
    x = "Clinical Condition",
    y = "log2 Expression Level"
  ) +
  theme_bw() +
  theme(legend.position = "none")

print(polished_boxplot)



# Analytical Interpretation

## Section 1: Biomarker Identification

Gene_C exhibits the highly anomalous, split sub-distribution within the Normal control patient cohort. While Gene_A and Gene_B show compact, unimodal distributions in their Normal groups, Gene_C's Normal group displays an unusually wide interquartile range spanning from approximately log2 = 1.5 to 8.5, indicating the presence of two distinct expression subpopulations within what should be a homogeneous control group.

------------------------------------------------------------------------

## Section 2: The Biological Paradox

When examining the individual jitter points for Gene_C's Normal group, a clear paradox emerges between the raw data and the boxplot summary. The majority of healthy individuals cluster at very low expression levels (log2 ≈ 1–2), which represents the expected baseline for a normal cohort. However, a distinct subset of outlier patients within that same healthy group express Gene_C at levels of log2 ≈ 9–10, values that are comparable to and overlapping with the Tumor group's expression range. The boxplot, by stretching to accommodate both clusters, creates a misleadingly large box that implies continuous spread across the full range, when in reality almost no patients fall in the middle. This means the box is not describing a single biological population but rather masking two structurally separate subgroups within the Normal cohort.

------------------------------------------------------------------------

## Section 3: The Biomedical Engineering Design Flaw

Because Gene_C's Normal group is bimodally distributed with one cluster near log2 ≈ 1–2 and another near log2 ≈ 9–10 the arithmetic mean will settle somewhere in the middle of these two clusters, around log2 ≈ 5–6. This value does not represent any actual patient in the dataset; it is a statistical artifact of averaging across two non-overlapping subpopulations. The Tumor group, by contrast, is tightly clustered around log2 ≈ 9–9.5. If a diagnostic cutoff threshold were engineered by comparing these two group means, the separation between Normal (mean ≈ 5–6) and Tumor (mean ≈ 9–9.5) would appear meaningful, and a threshold might be placed somewhere around log2 ≈ 7–8.

The dangerous consequence is that the large subgroup of healthy patients who genuinely express Gene_C at log2 ≈ 9–10 would fall above this threshold and be flagged as Tumor producing **false positives**. These are healthy individuals who would be misdiagnosed as oncology cases, potentially subjected to unnecessary biopsies, chemotherapy, or surgical intervention. Relying on the mean completely obscures the bimodal variance structure of the Normal distribution, and any screening test built on this flawed metric would systematically harm a subset of the healthy population it was designed to protect.
