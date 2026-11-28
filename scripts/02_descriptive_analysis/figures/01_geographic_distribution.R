# ============================================================
# Figure 1. Geographic distribution of survey respondents
# ============================================================

library(dplyr)
library(stringr)
library(ggplot2)
library(usmap)
library(scales)
library(tibble)


# ------------------------------------------------------------
# 1. Count respondents by state
# ------------------------------------------------------------

state_counts <- analysis_data %>%
  
  filter(
    !is.na(state_clean)
  ) %>%
  
  mutate(
    
    # Extract two-letter state abbreviation
    # e.g., "Washington (WA)" -> "WA"
    state = str_extract(
      state_clean,
      "(?<=\\()[A-Z]{2}(?=\\))"
    )
  ) %>%
  
  filter(
    !is.na(state)
  ) %>%
  
  count(
    state,
    name = "n"
  )


# ------------------------------------------------------------
# 2. Create all 50 states
# ------------------------------------------------------------

all_states <- tibble(
  state = state.abb
)


# ------------------------------------------------------------
# 3. Add states with zero respondents
# ------------------------------------------------------------

state_counts_map <- all_states %>%
  
  left_join(
    state_counts,
    by = "state"
  ) %>%
  
  mutate(
    
    # States absent from the survey data are TRUE zeros,
    # not missing values
    n = coalesce(n, 0L)
  )


# Check state counts
state_counts_map


# ============================================================
# 4. Plot US map
# ============================================================

p_state_map <- plot_usmap(
  data = state_counts_map,
  values = "n"
) +
  
  scale_fill_gradientn(
    
    colours = c(
      "#f2f7fc",  # 0 respondents: extremely light blue
      "#deebf7",  # 1 respondent
      "#9ecae1",
      "#4292c6",
      "#08519c"
    ),
    
    values = rescale(
      c(
        0,
        1,
        max(state_counts_map$n) * 0.33,
        max(state_counts_map$n) * 0.67,
        max(state_counts_map$n)
      )
    ),
    
    name = "Respondents",
    
    breaks = pretty_breaks(
      n = 5
    ),
    
    # Safety setting:
    # if any NA somehow remains, do NOT show black
    na.value = "#f2f7fc"
  ) +
  
  labs(
    title = "Geographic distribution of survey respondents"
  ) +
  
  theme(
    
    legend.position = "right",
    
    plot.title = element_text(
      face = "bold",
      size = 15,
      hjust = 0.5
    ),
    
    legend.title = element_text(
      size = 12,
      face = "bold"
    ),
    legend.text = element_text(size = 11)
  )


p_state_map


