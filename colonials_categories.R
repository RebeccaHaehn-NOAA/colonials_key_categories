library(tidyverse)
library(stringr)
library(readr)
library(janitor)

# 1. Load the data
df <- read_csv("Species_Generalized_Comparison_RHT.csv") %>%
  janitor::remove_empty(which = c("rows", "cols"))

# 2. Filter for "Erect" category
full_erect_df <- df %>%
  filter(str_detect(Status, regex("Erect|Branching", ignore_case = TRUE)))

# 3. Create Categories AND Sub-Categories
full_erect_df <- full_erect_df %>%
  mutate(
    # Combine descriptions for easier searching
    combined_desc = str_to_lower(paste(DES, RHT, STF, sep = " ")),
    
    # LEVEL 1: Primary Category
    `category (erect -> new group)` = case_when(
      str_detect(combined_desc, "branch|feathery|uniplanar") ~ "Erect -> Branching",
      str_detect(combined_desc, "stick|stalk|tubular|column") ~ "Erect -> Stick-shaped/Simple",
      TRUE ~ "Erect -> Other (Funnel/Irregular)"
    ),
    
    # LEVEL 2: Sub-Category
    `Sub-Category` = case_when(
      # Branching logic
      `category (erect -> new group)` == "Erect -> Branching" & str_detect(combined_desc, "uniplanar") ~ "Erect -> Branching -> Uniplanar (Flat Fan)",
      `category (erect -> new group)` == "Erect -> Branching" & str_detect(combined_desc, "non-pliable|rigid|stony") ~ "Erect -> Branching -> Rigid/Stony",
      `category (erect -> new group)` == "Erect -> Branching" & str_detect(combined_desc, "pliable|soft|flexible") ~ "Erect -> Branching -> Pliable/Soft",
      `category (erect -> new group)` == "Erect -> Branching" ~ "Erect -> Branching -> Other/General",
      
      # Stick/Simple logic
      `category (erect -> new group)` == "Erect -> Stick-shaped/Simple" & str_detect(combined_desc, "tubular|tube") ~ "Erect -> Stick/Simple -> Tubular",
      `category (erect -> new group)` == "Erect -> Stick-shaped/Simple" ~ "Erect -> Stick/Simple -> Stalk-like",
      
      # Other logic
      str_detect(combined_desc, "funnel|vase|cup") ~ "Erect -> Other -> Funnel/Vase",
      TRUE ~ "Erect -> Other -> Irregular/Fleshy"
    )
  )

# 4. Create Sub-Sub-Category (Refined Breakdown)
final_df <- full_erect_df %>%
  mutate(
    `Sub-Sub-Category` = case_when(
      # Breakdown for Rigid/Stony Branching
      `Sub-Category` == "Erect -> Branching -> Rigid/Stony" & class == "Hydrozoa" ~ 
        "Sub-Sub: Stony/Lacy (Lace Corals/Hydroids)",
      `Sub-Category` == "Erect -> Branching -> Rigid/Stony" ~ 
        "Sub-Sub: Stony/Calcified (Corals)",
      
      # Breakdown for Pliable/Soft Branching
      `Sub-Category` == "Erect -> Branching -> Pliable/Soft" & phylum == "Porifera" ~ 
        "Sub-Sub: Fleshy/Fibrous (Sponges)",
      `Sub-Category` == "Erect -> Branching -> Pliable/Soft" ~ 
        "Sub-Sub: Feathery/Filamentous (Hydroids/Black Corals)",
      
      # Breakdown for Stalk-like simple structures
      `Sub-Category` == "Erect -> Stick/Simple -> Stalk-like" & phylum == "Cnidaria" ~ 
        "Sub-Sub: Feather-like Stalk (Sea Pens)",
      `Sub-Category` == "Erect -> Stick/Simple -> Stalk-like" ~ 
        "Sub-Sub: Club/Simple Stalk (Sponges/Tunicates)",
      
      TRUE ~ "N/A"
    )
  )

# 5. Final selection and export
final_output <- final_df %>%
  select(
    species_name, 
    common_name, 
    species_code, 
    `category (erect -> new group)`, 
    `Sub-Category`, 
    `Sub-Sub-Category`
  )

write_csv(final_output, "Erect_Further_Breakdown.csv")
