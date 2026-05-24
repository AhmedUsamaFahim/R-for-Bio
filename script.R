#read datasets
data1 <- read.csv("C:/Users/Fahim Ahmed/Downloads/raw_expression_matrix.csv", header = TRUE)
head(data1,5)

data2 <- read.csv("C:/Users/Fahim Ahmed/Downloads/raw_clinical_metadata.csv", header = TRUE)
head(data2,5)


library(tidyverse)

data2_M <- data2 %>% mutate(Patient_ID= str_replace_all( Patient_ID, pattern = "-", replace= "_"))
data2_M1 <- data2_M %>% mutate(Age = case_when(
  Age == "fifty-two" ~ "52",
  Age == "sixty-seven" ~ "67",
  TRUE ~ Age),
Age = as.numeric(Age)
)
 
sum(is.na(data2_M1))
data2_M1 %>%
  summarise(
    across(everything(), ~ sum(is.na(.) | str_trim(as.character(.)) == ""))
  )

data2_M1_clean <- data2_M1 %>% 
  filter(str_trim(Condition) != ""
         )

data1_renamed <- data1 %>% 
  rename(
    Patient_ID = Sample_Ref 
  )

Merge_data <- data2_M1_clean %>% 
  left_join(data1_renamed, by = "Patient_ID")






long_data <- Merge_data %>% 
  pivot_longer(
    cols = c(Gene_A, Gene_B, Gene_C),
    names_to = "Gene",
    values_to = "Expression_Level"
     )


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
