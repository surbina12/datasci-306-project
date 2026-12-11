library(tidyverse); library(scales); library(ggridges); library(usmap); library(ggrepel)
source("scripts/data_cleaning.R")   # loads your cleaned data frames
oews_national <- oews_nat
bls_caption <- "Source: U.S. Bureau of Labor Statistics"

ls()                          # what are your data frames called?
names(qcew_clean)
unique(qcew_clean$industry)   # exact industry spellings
names(oews_nat)          # or whatever yours is called
names(oews_msa)

# Add state abbreviations + Census regions to QCEW (from the assignment's state_lookup)
if (!exists("state_lookup")) {
  state_lookup <- tibble(
    state_fips = c("01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
                   "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
                   "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
                   "50","51","53","54","55","56"),
    state_abbr = c("AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
                   "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
                   "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
                   "VT","VA","WA","WV","WI","WY"),
    region = c("South","West","West","South","West","West","Northeast","South","South","South",
               "South","West","West","Midwest","Midwest","Midwest","Midwest","South","South",
               "Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West",
               "Midwest","West","Northeast","Northeast","West","Northeast","South","Midwest",
               "Midwest","South","West","Northeast","Northeast","South","Midwest","South",
               "South","West","Northeast","South","West","South","Midwest","West"))
}

qcew_clean <- qcew_clean |>
  select(-any_of(c("state_fips", "state_abbr", "region"))) |>
  mutate(state_fips = str_sub(area_fips, 1, 2)) |>
  left_join(state_lookup, by = "state_fips")

#chart 1
make_ridgeline <- function(ind, states) {
  qcew_clean |>
    filter(industry == ind, state_abbr %in% states) |>
    ggplot(aes(annual_avg_wkly_wage,
               fct_reorder(state_abbr, annual_avg_wkly_wage, median))) +
    geom_density_ridges(fill = "steelblue", alpha = 0.7, scale = 0.95,
                        quantile_lines = TRUE, quantiles = 2) +
    scale_x_log10(labels = label_dollar(accuracy = 1),
                  breaks = c(300, 400, 500, 700, 1000, 1500, 2000)) +
    labs(title = paste("County Weekly Wage Distributions:", ind),
         subtitle = "Each ridge = one state's counties; line = state median",
         x = "Average weekly wage (USD, log scale)", y = NULL,
         caption = paste0(bls_caption, ", QCEW")) +
    theme_minimal(base_size = 13)
}
make_ridgeline("Retail Trade", c("CA", "TX", "NY", "OH", "MI"))

qcew_clean |>
  filter(industry == "Retail Trade", state_abbr %in% c("CA", "NY", "TX", "MI", "OH")) |>
  group_by(state_abbr) |>
  summarise(counties = n(),
            median = median(annual_avg_wkly_wage),
            p10 = quantile(annual_avg_wkly_wage, 0.10),
            p90 = quantile(annual_avg_wkly_wage, 0.90)) |>
  arrange(desc(median))

qcew_clean |>
  filter(industry == "Retail Trade", state_abbr %in% c("CA", "NY")) |>
  slice_max(annual_avg_wkly_wage, n = 5)

# ---- Chart 2: Choropleth map (QCEW) ----
# Question: Where are high- and low-wage counties clustered for a given industry?
make_map <- function(ind) {
  df <- qcew_clean |>
    filter(industry == ind) |>
    transmute(fips = area_fips, wage = annual_avg_wkly_wage)
  lims <- quantile(df$wage, c(0.02, 0.98), na.rm = TRUE)   # trims extreme outliers from the color range
  
  plot_usmap(regions = "counties", data = df, values = "wage", color = NA) +
    scale_fill_viridis_c(name = "Weekly wage", labels = label_dollar(accuracy = 1),
                         transform = "log10", limits = lims, oob = scales::squish,
                         na.value = "grey90") +
    labs(title = paste("Where", ind, "Pays the Most"),
         subtitle = "County average weekly wage; colors capped at 2nd/98th percentile; grey = suppressed or no data",
         caption = "Source: U.S. Bureau of Labor Statistics, QCEW") +
    theme(legend.position = "right",
          plot.title = element_text(size = 16),
          plot.subtitle = element_text(size = 10))
}

make_map("Information Tech Media")   # use the exact spelling from unique(qcew_clean$industry)

# ---- Occupation family lookup (used by charts 3 and 6) ----
soc_families <- tibble(
  family = c("11","13","15","17","29","35","41","43","47","51","53"),
  family_name = c("Management","Business & Finance","Computer & Math","Engineering",
                  "Healthcare Practitioners","Food Prep & Serving","Sales",
                  "Office & Admin","Construction","Production","Transportation"))

# ---- Chart 3: Dumbbell (OEWS national) ----
# Question: Which occupations have the widest gap between entry-level and senior pay?
make_dumbbell <- function(family, n = 15) {
  fam_name <- soc_families$family_name[soc_families$family == family]
  
  oews_national |>
    filter(o_group == "detailed", str_sub(occ_code, 1, 2) == family,
           !is.na(a_pct10), !is.na(a_pct90),
           !str_detect(occ_title, "All Other")) |>          # drop catch-all categories
    mutate(gap = a_pct90 - a_pct10) |>
    slice_max(gap, n = n) |>
    mutate(job = fct_reorder(str_wrap(occ_title, 30), gap)) |>   # wrap instead of truncate
    ggplot(aes(y = job)) +
    geom_segment(aes(x = a_pct10, xend = a_pct90, yend = job),
                 color = "grey70", linewidth = 1.5) +
    geom_point(aes(x = a_pct10), color = "#1b9e77", size = 3) +
    geom_point(aes(x = a_pct90), color = "#d95f02", size = 3) +
    scale_x_continuous(labels = label_dollar(accuracy = 1)) +
    labs(title = paste("Entry-Level vs. Senior Pay:", fam_name),
         subtitle = paste("Top", n, "occupations by pay gap; green = 10th percentile, orange = 90th percentile"),
         x = "Annual wage (USD)", y = NULL,
         caption = "Source: U.S. Bureau of Labor Statistics, OEWS") +
    theme_minimal(base_size = 13)
}

make_dumbbell("15")         # Computer & Math
make_dumbbell("29", n = 10) # Healthcare, fewer jobs

# ---- Chart 4: Bubble scatter (OEWS MSA) ----
# Question: Do metros where an occupation is more concentrated pay more for it?
make_bubble <- function(occ, min_emp = 500) {
  df <- oews_msa |>
    filter(o_group == "detailed", occ_title == occ, tot_emp >= min_emp,
           !is.na(loc_quotient), !is.na(a_median),
           !str_detect(area_title, ", PR$")) |>
    mutate(metro = str_remove(area_title, "-.*(?=,)"))
  
  nat_median <- oews_national |> filter(occ_title == occ) |> pull(a_median) |> first()
  
  ggplot(df, aes(loc_quotient, a_median)) +
    geom_hline(yintercept = nat_median, linetype = "dashed", color = "grey50") +
    geom_vline(xintercept = 1, linetype = "dotted", color = "grey50") +
    geom_point(aes(size = tot_emp), alpha = 0.5, color = "steelblue") +
    geom_smooth(method = "lm", se = FALSE, color = "#d95f02", linewidth = 0.8) +
    geom_text_repel(data = slice_max(df, a_median, n = 5),
                    aes(label = metro), size = 3.5, min.segment.length = 0,
                    bg.color = "white", bg.r = 0.15, box.padding = 0.5) +
    scale_y_continuous(labels = label_dollar(accuracy = 1)) +
    scale_size_area(name = "Employment", labels = label_comma(), max_size = 12) +
    labs(title = paste0(occ, ": Does Concentration Mean Higher Pay?"),
         subtitle = paste0("Each bubble = one metro with at least ", comma(min_emp),
                           " workers; dashed = U.S. median; dotted = U.S.-average concentration"),
         x = "Location quotient (1 = U.S. average concentration)",
         y = "Median annual wage (USD)",
         caption = "Source: U.S. Bureau of Labor Statistics, OEWS") +
    theme_minimal(base_size = 13)
}

# ---- Chart 5: Horizontal bar (OEWS national) ----
# Question: Which occupations pay the highest and lowest median wages?
make_bar <- function(which = "Highest", n = 15) {
  df <- oews_national |>
    filter(o_group == "detailed", !is.na(a_median),
           !str_detect(occ_title, "All Other"))              # same catch-all rule as the dumbbell
  df <- if (which == "Highest") slice_max(df, a_median, n = n) else slice_min(df, a_median, n = n)
  
  ggplot(df, aes(a_median, fct_reorder(str_wrap(occ_title, 35), a_median,
                                       .desc = (which == "Lowest")))) +
    geom_col(fill = if (which == "Highest") "#2c7fb8" else "#de2d26", width = 0.7) +
    geom_text(aes(label = label_dollar(scale = 1e-3, suffix = "K", accuracy = 1)(a_median)),
              hjust = -0.15, size = 3.5) +                    # value at end of each bar
    scale_x_continuous(labels = label_dollar(accuracy = 1),
                       expand = expansion(mult = c(0, 0.12))) +   # room for the labels
    labs(title = paste(which, "Paying Occupations in the U.S."),
         subtitle = paste0("Top ", n, " by median annual wage",
                           if (which == "Highest") "; top-coded jobs (e.g., surgeons) not shown" else ""),
         x = "Median annual wage (USD)", y = NULL,
         caption = "Source: U.S. Bureau of Labor Statistics, OEWS") +
    theme_minimal(base_size = 13) +
    theme(panel.grid.major.y = element_blank())
}

make_bar("Highest")
make_bar("Lowest", n = 10)

# ---- Chart 6: Jittered strip plot (OEWS national) ----
# Question: How spread out is pay within each occupation family, and how big is each family?
make_strip <- function(families, measure = "a_median") {
  measure_label <- c(a_pct10 = "10th percentile (entry-level)",
                     a_median = "median",
                     a_pct90 = "90th percentile (senior)")[[measure]]
  
  df <- oews_national |>
    filter(o_group == "detailed", !str_detect(occ_title, "All Other")) |>
    mutate(family = str_sub(occ_code, 1, 2), wage = .data[[measure]]) |>
    filter(!is.na(wage), !is.na(tot_emp), family %in% families) |>
    inner_join(soc_families, by = "family")
  
  ggplot(df, aes(wage, fct_reorder(family_name, wage, median))) +
    geom_point(aes(size = tot_emp), alpha = 0.4, color = "steelblue",
               position = position_jitter(height = 0.2, width = 0, seed = 1)) +
    stat_summary(fun = median, geom = "point", orientation = "y",
                 shape = 124, size = 10, color = "#d95f02") +
    scale_x_continuous(labels = label_dollar(accuracy = 1)) +
    scale_size_area(name = "Employment", labels = label_comma(), max_size = 10) +
    labs(title = "Pay Spread Within Occupation Families",
         subtitle = paste0("Each dot = one occupation's ", measure_label,
                           " annual wage (size = workers)\nOrange line = family median",
                           if (measure == "a_pct90") "; top-coded jobs (e.g., CEOs, surgeons) not shown" else ""),
         x = "Annual wage (USD)", y = NULL,
         caption = "Source: U.S. Bureau of Labor Statistics, OEWS") +
    theme_minimal(base_size = 13)
}

make_strip(c("11", "15", "29", "35", "41", "51"))
make_strip(c("11", "15", "29", "35", "41", "51"), measure = "a_pct90")
