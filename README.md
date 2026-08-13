Heat-Related Illness in Detroit, 2021-2026
================
Mohamed Khashafa
2026-08-13

# Requirements & Reproduction

## Required packages

R packages: `tidyverse`, `here`, `knitr`, `sf`, `tigris`, `tidycensus`

``` r
install.packages(c("tidyverse", "here", "knitr", "sf", "tigris", "tidycensus"))
```

## Census API key

The two map chunks (`canopy-count-map`, `canopy-map`) require an
internet connection and a Census API key. Get one at
<https://api.census.gov/data/key_signup.html>, then run once in the
console:

``` r
census_api_key("YOUR_KEY", install = TRUE)
```

## Data files

Data files live in `data/`:

- `HRISyndrome_2021todate.csv` — HRI case data
- `mi_tree_equity.csv` — tree canopy/equity data

## Running

Open `hri-detroit.Rproj` in RStudio, then knit `dhd_final.Rmd`.

# Data

MSSS heat-related illness (HRI) cases for Detroit: **527 visits, April
2021 to July 19, 2026**, filtered to visits carrying a heat ICD-10 code
(T67.-, X30, X32, P81.0).

``` r
raw <- read_csv(here::here("data", "HRISyndrome_2021todate.csv"), show_col_types = FALSE)
dim(raw)
```

    ## [1] 527  53

Parse the ICD-10 codes out of the `Diagnosis` field (they’re packed one
per line as `CODE^Description^CodeSet^Flag`) and build age bands and a
clean race field.

``` r
df <- raw %>%
  mutate(
    Admitted_dt = mdy_hm(Admitted, quiet = TRUE),
    year  = year(Admitted_dt),
    month = month(Admitted_dt),
    year_month = floor_date(Admitted_dt, "month"),
    race_clean = case_when(
      is.na(Race)                                   ~ "Unknown",
      str_detect(Race, "Black or African American") ~ "Black",
      str_detect(Race, "\\^White\\^")               ~ "White",
      str_detect(Race, "Asian")                     ~ "Asian",
      str_detect(Race, "Pacific Islander")          ~ "NHPI",
      str_detect(Race, "Other Race")                ~ "Other",
      TRUE                                          ~ "Unknown"
    ),
    age_band = factor(
      case_when(
        is.na(`Calculated Age`) ~ "Unknown",
        `Calculated Age` < 18   ~ "0-17",
        `Calculated Age` < 45   ~ "18-44",
        `Calculated Age` < 65   ~ "45-64",
        `Calculated Age` < 75   ~ "65-74",
        TRUE                    ~ "75+"
      ),
      levels = c("0-17","18-44","45-64","65-74","75+","Unknown")
    )
  )

extract_codes <- function(dx) {
  if (is.na(dx)) return(character(0))
  lines <- str_split(dx, "\n")[[1]]
  codes <- str_match(lines, "^([A-Z][0-9]+(?:\\.[0-9A-Z]+)?)\\^")[, 2]
  codes[!is.na(codes)]
}
df <- df %>% mutate(dx_codes = map(Diagnosis, extract_codes))
```

I split the non-heat diagnoses into two groups: **antecedent**
conditions people likely had beforehand (cardiovascular, diabetes,
chronic kidney disease, COPD/asthma, mental health, substance use,
chronic neuro) and **acute** problems the heat likely caused
(dehydration, acute kidney injury, rhabdomyolysis, syncope, altered
mental status, acute respiratory failure). ICD codes don’t prove timing,
so this grouping is by what each condition usually is. Kidney and
respiratory are split by the specific code (N17 acute vs N18 chronic;
J96/J18 acute vs J44/J45 chronic).

``` r
is_hri <- function(c) str_starts(c,"T67") | str_starts(c,"X30") | str_starts(c,"X32") | c=="P81.0"

classify <- function(codes) {
  ante <- character(0); seq <- character(0); soc <- character(0)
  for (c in codes) {
    if (is_hri(c)) next
    if (str_starts(c, "I"))                              ante <- c(ante, "Cardiovascular disease")
    if (str_detect(c, "^E1[0-4]"))                       ante <- c(ante, "Diabetes")
    if (str_starts(c, "N18"))                            ante <- c(ante, "Chronic kidney disease")
    if (str_starts(c, "J44") | str_starts(c, "J45"))     ante <- c(ante, "Chronic respiratory (COPD/asthma)")
    if (str_starts(c, "F10"))                            ante <- c(ante, "Alcohol use disorder")
    if (str_detect(c, "^F1[1-9]"))                       ante <- c(ante, "Other substance use")
    if (str_starts(c, "F") & !str_detect(c, "^F1[0-9]")) ante <- c(ante, "Mental health (non-substance)")
    if (str_starts(c, "G"))                              ante <- c(ante, "Chronic neurological")
    if (str_starts(c, "E86") | str_starts(c, "E87"))     seq  <- c(seq,  "Dehydration/electrolyte")
    if (str_starts(c, "N17"))                            seq  <- c(seq,  "Acute kidney injury")
    if (str_starts(c, "M62.82"))                         seq  <- c(seq,  "Rhabdomyolysis")
    if (str_starts(c, "R55"))                            seq  <- c(seq,  "Syncope")
    if (str_starts(c, "R40") | str_starts(c, "R41"))     seq  <- c(seq,  "Altered mental status")
    if (str_detect(c, "^J(96|18|69|80|90|91|95|98)"))    seq  <- c(seq,  "Acute respiratory failure")
    if (str_starts(c, "Z59"))                            soc  <- c(soc,  "Housing/social")
  }
  list(ante = unique(ante), seq = unique(seq), soc = unique(soc))
}
df <- df %>% mutate(cls = map(dx_codes, classify))

cat_axis <- c(
  "Cardiovascular disease"="ante","Diabetes"="ante","Chronic kidney disease"="ante",
  "Chronic respiratory (COPD/asthma)"="ante","Mental health (non-substance)"="ante",
  "Other substance use"="ante","Alcohol use disorder"="ante","Chronic neurological"="ante",
  "Dehydration/electrolyte"="seq","Syncope"="seq","Acute kidney injury"="seq",
  "Acute respiratory failure"="seq","Rhabdomyolysis"="seq","Altered mental status"="seq",
  "Housing/social"="soc"
)
for (cat in names(cat_axis)) {
  df[[paste0("has_", cat)]] <- map_lgl(df$cls, ~ cat %in% .x[[ cat_axis[[cat]] ]])
}
```

# Time trend

``` r
df %>%
  count(year_month) %>%
  ggplot(aes(year_month, n)) +
  geom_col(fill = "#c44536") +
  scale_x_datetime(date_breaks = "1 year", date_labels = "%Y") +
  labs(title = "HRI cases by month, 2021-2026", x = NULL, y = "Cases") +
  theme_minimal()
```

![](dhd_final_files/figure-gfm/fig-monthly-1.png)<!-- -->

Cases are almost entirely a summer thing, and the summer peaks get
taller each year. **July 2026 is the tallest bar in the dataset at 103
cases.**

``` r
peak <- df %>% filter(month %in% 6:7) %>% count(year)
ggplot(peak, aes(year, n)) +
  geom_col(fill = "#f4a261") +
  geom_text(aes(label = n), vjust = -0.5, fontface = "bold") +
  labs(title = "June + July cases by year", x = NULL, y = "Cases, Jun + Jul") +
  theme_minimal()
```

![](dhd_final_files/figure-gfm/fig-peak-1.png)<!-- -->

June-July counts by year: **34, 45, 53, 63, 60, then 119 in 2026.** The
2021 to 2025 climb is steady, about +6 cases a year. 2026 is far above
that. Part of that is a genuinely severe summer, and part is that this
is the freshest pull and recent months keep filling in, so 2026 is
clearly a record year even if the exact size of the jump will settle as
the data matures.

``` r
df %>%
  count(year, month) %>%
  complete(year, month = 1:12, fill = list(n = 0)) %>%
  mutate(month_lbl = factor(month.abb[month], levels = month.abb)) %>%
  ggplot(aes(month_lbl, factor(year), fill = n)) +
  geom_tile(color = "white", linewidth = 0.4) +
  geom_text(aes(label = ifelse(n == 0, "", n)), size = 3.2) +
  scale_fill_gradient(low = "#f8edeb", high = "#8b0000", name = "cases") +
  labs(title = "Cases by month x year", x = NULL, y = NULL) +
  theme_minimal()
```

![](dhd_final_files/figure-gfm/fig-heat-1.png)<!-- -->

Each summer peaks in a different month (2024 in June, 2023 and 2026 in
July), which suggests cases are tracking specific heat events rather
than a flat seasonal average.

# Demographics

``` r
tibble(
  Characteristic = c("Total","Male","Black","Median age",
                     "0-17","18-44","45-64","65-74","75+"),
  Value = c(
    nrow(df),
    sprintf("%d (%.0f%%)", sum(df$Gender=="M", na.rm=TRUE), 100*mean(df$Gender=="M", na.rm=TRUE)),
    sprintf("%d (%.0f%%)", sum(df$race_clean=="Black"), 100*mean(df$race_clean=="Black")),
    median(df$`Calculated Age`, na.rm = TRUE),
    sum(df$age_band=="0-17"), sum(df$age_band=="18-44"), sum(df$age_band=="45-64"),
    sum(df$age_band=="65-74"), sum(df$age_band=="75+")
  )
) %>% kable(caption = "Case characteristics (N = 527).")
```

| Characteristic | Value     |
|:---------------|:----------|
| Total          | 527       |
| Male           | 352 (67%) |
| Black          | 441 (84%) |
| Median age     | 50        |
| 0-17           | 36        |
| 18-44          | 195       |
| 45-64          | 181       |
| 65-74          | 69        |
| 75+            | 46        |

Case characteristics (N = 527).

**67% male, 84% Black, median age 50.** (Detroit is ~77% Black, so Black
residents are somewhat over-represented, though I can’t call it a rate
without population denominators.)

``` r
df %>%
  filter(age_band != "Unknown", Gender %in% c("F","M")) %>%
  count(age_band, Gender) %>%
  ggplot(aes(age_band, n, fill = Gender)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = n), position = position_dodge(0.9), vjust = -0.4, size = 3.3) +
  scale_fill_manual(values = c("F"="#e9c46a","M"="#264653"), labels = c("Female","Male")) +
  labs(title = "Cases by age band and sex", x = NULL, y = "Cases", fill = NULL) +
  theme_minimal()
```

![](dhd_final_files/figure-gfm/fig-agesex-1.png)<!-- -->

Men outnumber women about 2 to 1 through middle age.

``` r
df %>%
  filter(age_band != "Unknown", Gender %in% c("F","M")) %>%
  count(age_band, Gender) %>%
  pivot_wider(names_from = Gender, values_from = n, values_fill = 0) %>%
  mutate(mf = M / F) %>%
  ggplot(aes(age_band, mf, group = 1)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "grey50") +
  geom_line(color = "#264653", linewidth = 1) +
  geom_point(size = 3, color = "#c44536") +
  geom_text(aes(label = sprintf("%.1f", mf)), vjust = -0.9, size = 3.3) +
  labs(title = "Male-to-female ratio by age band", x = NULL, y = "M : F") +
  theme_minimal()
```

![](dhd_final_files/figure-gfm/fig-ratio-1.png)<!-- -->

The male skew fades with age and is even (1:1) by 75+. That points to
two different groups: working-age men, and the oldest adults where women
catch up.

# Co-occurring conditions

``` r
prev <- map_dfr(names(cat_axis), ~ tibble(
  category = .x,
  axis = recode(cat_axis[[.x]], ante="Antecedent", seq="Acute", soc="Social"),
  pct = mean(df[[paste0("has_", .x)]]) * 100
))
ggplot(prev, aes(pct, fct_reorder(category, pct), fill = axis)) +
  geom_col() +
  geom_text(aes(label = sprintf("%.0f%%", pct)), hjust = -0.15, size = 3) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Co-occurring condition prevalence", x = "% of cases", y = NULL, fill = NULL) +
  theme_minimal()
```

![](dhd_final_files/figure-gfm/fig-prev-1.png)<!-- -->

Most common: **dehydration/electrolyte (46%), cardiovascular (37%),
syncope and acute kidney injury (~19% each).** Dehydration and kidney
injury are acute (heat-driven); cardiovascular is chronic.

``` r
bands <- c("0-17","18-44","45-64","65-74","75+")
grad <- map_dfr(names(cat_axis), function(cat) {
  tibble(category = cat,
         axis = recode(cat_axis[[cat]], ante="Antecedent", seq="Acute", soc="Social"),
         age_band = bands,
         pct = map_dbl(bands, ~ mean(df[[paste0("has_", cat)]][df$age_band == .x]) * 100))
}) %>% filter(axis != "Social")

ggplot(grad, aes(factor(age_band, levels = bands), fct_rev(factor(category)), fill = pct)) +
  geom_tile(color = "white", linewidth = 0.4) +
  geom_text(aes(label = sprintf("%.0f", pct)), size = 3) +
  scale_fill_gradient(low = "#fef9f4", high = "#c44536", name = "% of cases") +
  facet_grid(axis ~ ., scales = "free_y", space = "free_y") +
  labs(title = "Condition prevalence by age band (%)", x = "Age band", y = NULL) +
  theme_minimal() +
  theme(strip.text.y = element_text(angle = 0, face = "bold"))
```

![](dhd_final_files/figure-gfm/fig-gradient-1.png)<!-- -->

The chronic conditions climb steeply with age (cardiovascular 0% to
75%); the acute ones stay flatter (dehydration is common at every age).
Two patterns: older patients pushed over the edge by existing disease,
younger patients injured directly by the heat.

Does that split show up in outcomes? Here’s the hospital admission rate
by age:

``` r
df <- df %>% mutate(admitted = `Current Patient Class` == "I")   # I = inpatient
df %>%
  filter(age_band != "Unknown") %>%
  group_by(age_band) %>%
  summarise(admit_pct = mean(admitted, na.rm = TRUE) * 100, .groups = "drop") %>%
  ggplot(aes(age_band, admit_pct)) +
  geom_col(fill = "#c44536", width = 0.7) +
  geom_text(aes(label = sprintf("%.0f%%", admit_pct)), vjust = -0.4, fontface = "bold") +
  labs(title = "Hospital admission rate by age band",
       x = NULL, y = "% admitted (inpatient)") +
  theme_minimal()
```

![](dhd_final_files/figure-gfm/fig-admit-age-1.png)<!-- -->

Yes. Admission climbs from **3% of under-18s to 52% of the 75+ group.**
So the older, chronic-disease patients aren’t just the biggest slice of
cases, they’re the ones who end up hospitalized. Same finding as the
gradient above, now in terms of outcome.

``` r
rh <- df %>% filter(`has_Rhabdomyolysis`)
top_co <- names(cat_axis)[cat_axis != "soc"] %>% setdiff("Rhabdomyolysis") %>%
  map_dfr(~ tibble(condition = .x, n = sum(rh[[paste0("has_", .x)]]))) %>%
  arrange(desc(n)) %>% slice_head(n = 3)
tibble(
  Metric = c("Cases","Median age","% male","Top co-occurring"),
  Value  = c(nrow(rh), median(rh$`Calculated Age`, na.rm = TRUE),
             sprintf("%.0f%%", 100*mean(rh$Gender=="M", na.rm=TRUE)),
             paste(top_co$condition, collapse = ", "))
) %>% kable(caption = "Rhabdomyolysis subgroup.")
```

| Metric | Value |
|:---|:---|
| Cases | 37 |
| Median age | 41 |
| % male | 89% |
| Top co-occurring | Dehydration/electrolyte, Acute kidney injury, Cardiovascular disease |

Rhabdomyolysis subgroup.

**37 rhabdomyolysis cases, 89% male, median age 41**, most often with
dehydration and acute kidney injury. That’s the exertional pattern
(overexertion in heat, muscle breakdown, kidney stress), likely
occupational.

# Geography and housing

``` r
df <- df %>%
  mutate(housing_text = str_detect(
           tolower(paste(`Current Complaint`, `Encounter Reason`)),
           "homeless|shelter|unhoused|outside|street"),
         housing_any = `has_Housing/social` | housing_text)
tibble(
  Source  = c("Z59 code","Text mention only","Any signal"),
  n       = c(sum(df$`has_Housing/social`),
              sum(df$housing_text & !df$`has_Housing/social`),
              sum(df$housing_any)),
  Percent = round(100 * c(sum(df$`has_Housing/social`),
                          sum(df$housing_text & !df$`has_Housing/social`),
                          sum(df$housing_any)) / nrow(df), 1)
) %>% kable(caption = "Signals of unhoused status.")
```

| Source            |   n | Percent |
|:------------------|----:|--------:|
| Z59 code          |  46 |     8.7 |
| Text mention only |  39 |     7.4 |
| Any signal        |  85 |    16.1 |

Signals of unhoused status.

About **9% carry a housing code (Z59), another ~7% mention
homelessness/shelter/outside in the text, so ~16% total.** The code
alone undercounts it.

Do the unhoused patients end up sicker? Comparing them to everyone else
by whether they were admitted as an inpatient:

``` r
poster_cats <- c("Cardiovascular disease", "Diabetes", "Chronic kidney disease",
                 "Dehydration/electrolyte", "Syncope", "Rhabdomyolysis")
bands <- c("0-17", "18-44", "45-64", "65-74", "75+")

gp <- purrr::map_dfr(poster_cats, function(cat) {
  tibble(
    condition = cat,
    axis = recode(cat_axis[[cat]], ante = "Chronic (had before)", seq = "Acute (heat-caused)"),
    age_band = bands,
    pct = map_dbl(bands, ~ mean(df[[paste0("has_", cat)]][df$age_band == .x]) * 100)
  )
})

ggplot(gp, aes(factor(age_band, levels = bands), fct_rev(factor(condition)), fill = pct)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.0f", pct)), size = 4.5) +
  scale_fill_gradient(low = "#fef9f4", high = "#c44536", name = "% of cases") +
  facet_grid(axis ~ ., scales = "free_y", space = "free_y") +
  labs(title = "Chronic conditions climb with age; acute ones stay flat",
       x = "Age band", y = NULL) +
  theme_minimal(base_size = 15) +
  theme(strip.text.y = element_text(angle = 0, face = "bold"),
        legend.position = "right")
```

![](dhd_final_files/figure-gfm/unnamed-chunk-1-1.png)<!-- -->

``` r
df <- df %>% mutate(admitted = `Current Patient Class` == "I")   # I = inpatient

df %>%
  group_by(housing_any) %>%
  summarise(admit_pct = mean(admitted, na.rm = TRUE) * 100, .groups = "drop") %>%
  mutate(grp = ifelse(housing_any, "Unhoused", "Housed")) %>%
  ggplot(aes(grp, admit_pct, fill = grp)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.0f%%", admit_pct)), vjust = -0.4, fontface = "bold") +
  scale_fill_manual(values = c("Unhoused" = "#c44536", "Housed" = "#8aa1a8")) +
  labs(title = "Hospital admission rate: unhoused vs housed",
       x = NULL, y = "% admitted (inpatient)") +
  theme_minimal()
```

![](dhd_final_files/figure-gfm/housing-admit-1.png)<!-- -->

Unhoused patients are admitted to the hospital about **twice as often
(35% vs 17%)**. Same age and sex as everyone else, but sicker on
arrival. The next chart shows why.

``` r
cond_cats <- names(cat_axis)[cat_axis != "soc"]   # the 14 clinical conditions
cmp <- map_dfr(cond_cats, function(c) {
  tibble(condition = c,
         `Unhoused`    = mean(df[[paste0("has_", c)]][df$housing_any])  * 100,
         `Housed` = mean(df[[paste0("has_", c)]][!df$housing_any]) * 100)
}) %>% pivot_longer(-condition, names_to = "grp", values_to = "pct")

ord <- cmp %>% filter(grp == "Unhoused") %>% arrange(pct) %>% pull(condition)

cmp %>%
  mutate(condition = factor(condition, levels = ord)) %>%
  ggplot(aes(pct, condition, fill = grp)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("Unhoused" = "#c44536", "Housed" = "#8aa1a8"),
                    name = NULL) +
  labs(title = "Co-occurring conditions: unhoused vs housed",
       x = "% of cases", y = NULL) +
  theme_minimal()
```

![](dhd_final_files/figure-gfm/housing-conditions-1.png)<!-- -->

The co-conditions most over-represented in the unhoused group is acute
heat damage: dehydration (60% vs 43%), acute renal failure (33% vs 17%),
acute respiratory failure (14% vs 4%), and psychiatric issues (22% vs
10%). Substance abuse is slightly higher (22% vs 16%) but isn’t the main
driver of difference, and alcohol use is actually lower. They’re
arriving to the hospital more cooked by the heat, which makes sense if
they have nowhere to cool off. Again, Cardoza (2020), no AC and no
housing is associated with worse heat related outcomes.

``` r
df %>%
  count(`Assigned Zip`, sort = TRUE) %>%
  slice_head(n = 8) %>%
  mutate(pct = round(100 * n / nrow(df), 1)) %>%
  kable(caption = "Top ZIP codes by case count.", col.names = c("ZIP","n","%"))
```

|   ZIP |   n |    % |
|------:|----:|-----:|
| 48219 |  55 | 10.4 |
| 48227 |  54 | 10.2 |
| 48235 |  49 |  9.3 |
| 48228 |  44 |  8.3 |
| 48221 |  40 |  7.6 |
| 48201 |  34 |  6.5 |
| 48207 |  34 |  6.5 |
| 48213 |  26 |  4.9 |

Top ZIP codes by case count.

Cases cluster in northwest Detroit: the **top 4 ZIPs (48219, 48227,
48235, 48228) are ~38% of cases.**

The last thing to check for this neighborhood is tree canopy, since
low-canopy areas run hotter. Here is the raw picture first: bubble size
is the case *count* per ZIP over tree canopy (green shading).

``` r
library(sf); library(tigris)
options(tigris_use_cache = TRUE)

# canopy % by block group + geometries
tree <- read_csv(here::here("data", "mi_tree_equity.csv"), show_col_types = FALSE,
                 col_types = cols(GEOID = "c")) %>%
  transmute(GEOID = as.character(GEOID), treecanopy) %>%
  filter(str_starts(GEOID, "26163"))

bg <- block_groups("MI", "Wayne", cb = TRUE, year = 2021) %>% st_transform(4326)
zc <- zctas(cb = TRUE, year = 2020) %>% st_transform(4326)
idcol   <- grep("^(GEOID|ZCTA5CE)", names(zc), value = TRUE)[1]
zc$zcta <- as.character(zc[[idcol]])
zc      <- filter(zc, str_starts(zcta, "482"))
bg_can  <- bg %>% left_join(tree, by = "GEOID") %>% st_filter(zc, .predicate = st_intersects)

# raw case counts -> bubbles at ZIP centroids
counts  <- df %>% count(`Assigned Zip`, name = "cases") %>%
  transmute(zcta = as.character(`Assigned Zip`), cases)
bubbles <- zc %>% left_join(counts, by = "zcta") %>%
  filter(!is.na(cases)) %>% st_centroid()

ggplot() +
  geom_sf(data = bg_can, aes(fill = treecanopy), color = NA) +
  scale_fill_gradient(low = "#f0f0f0", high = "#1b7837",
                      name = "Tree canopy", labels = scales::percent) +
  geom_sf(data = bubbles, aes(size = cases), color = "#c44536", alpha = 0.75) +
  scale_size_area(max_size = 14, name = "HRI cases") +
  coord_sf(xlim = c(-83.30, -82.90), ylim = c(42.25, 42.46), expand = FALSE) +
  labs(title = "HRI cases vs. tree canopy, Detroit",
       subtitle = "Green = canopy by block group; bubbles = raw case counts by ZIP") +
  theme_void()
```

![](dhd_final_files/figure-gfm/canopy-count-map-1.png)<!-- -->

The larger bubble here is partly a reflection of how many people live in
this ZIP, and not necessarily an indicator of higher risk. Thus, this
unadjusted map sets the stage for the adjusted map below instead of
being presented alone.

To make this map reflect the risk adjusted for population, we plot
bubble size as *HRI rate* (cases per 1000 residents), again with the
canopy shading. The ZIP level population is taken from the official
Census ACS 5-year estimates (table B01003) using tidycensus. This chunk
therefore requires you to have set up your Census API key in the
console, and also requires internet the first time for the map shapes
(tigris).

``` r
library(sf); library(tigris)
options(tigris_use_cache = TRUE)

# canopy % by block group + geometries
tree <- read_csv(here::here("data", "mi_tree_equity.csv"), show_col_types = FALSE,
                 col_types = cols(GEOID = "c")) %>%
  transmute(GEOID = as.character(GEOID), treecanopy) %>%
  filter(str_starts(GEOID, "26163"))

bg <- block_groups("MI", "Wayne", cb = TRUE, year = 2021) %>% st_transform(4326)
zc <- zctas(cb = TRUE, year = 2020) %>% st_transform(4326)
idcol   <- grep("^(GEOID|ZCTA5CE)", names(zc), value = TRUE)[1]
zc$zcta <- as.character(zc[[idcol]])
zc      <- filter(zc, str_starts(zcta, "482"))
bg_can  <- bg %>% left_join(tree, by = "GEOID") %>% st_filter(zc, .predicate = st_intersects)

# population by ZIP from the official Census ACS 5-year estimates (table B01003)
# one-time setup in the console: census_api_key("YOUR_KEY", install = TRUE)
library(tidycensus)
pop <- get_acs(geography = "zcta", variables = "B01003_001",
               year = 2022, survey = "acs5") %>%
  transmute(zcta = str_sub(GEOID, -5), pop = estimate) %>%
  filter(str_starts(zcta, "482"))

# counts -> rate per 1,000 residents; drop tiny-population ZIPs (unstable rates)
counts <- df %>% count(`Assigned Zip`, name = "cases") %>%
  transmute(zcta = as.character(`Assigned Zip`), cases)

rate_pts <- zc %>%
  left_join(counts, by = "zcta") %>%
  left_join(pop,    by = "zcta") %>%
  filter(!is.na(cases), !is.na(pop), pop >= 1000) %>%
  mutate(rate = cases / pop * 1000) %>%
  st_centroid()

ggplot() +
  geom_sf(data = bg_can, aes(fill = treecanopy), color = NA) +
  scale_fill_gradient(low = "#f0f0f0", high = "#1b7837",
                      name = "Tree canopy", labels = scales::percent) +
  geom_sf(data = rate_pts, aes(size = rate), color = "#c44536", alpha = 0.75) +
  scale_size_area(max_size = 14, name = "Cases per\n1,000 residents",
                  breaks = c(0.5, 1, 2, 3)) +
  coord_sf(xlim = c(-83.30, -82.90), ylim = c(42.25, 42.46), expand = FALSE) +
  labs(title = "HRI rate vs. tree canopy, Detroit",
       subtitle = "Green = canopy by block group; bubbles = cases per 1,000 residents by ZIP") +
  theme_void()
```

![](dhd_final_files/figure-gfm/canopy-map-1.png)<!-- -->

There’s no consistent canopy pattern, rates are broadly similar
throughout the city regardless of how green a block group is. The
exception is downtown/Midtown (48201): lowest canopy, highest rate.
However, this zip is also the most severe housing-insecurity hotspot in
the city, **with 32% of cases exhibiting an unhoused signal, about twice
the ~16% citywide**. Thus, the only spatial trend here is actually the
unhoused narrative from above, not trees, and this aligns with Cardoza
(2020), who found tree canopy was non-significant in Detroit. (Grey
block groups do not have a canopy value in the file; if it is mostly
empty, change year = 2021 in block_groups() to another year.)

# Caveats

- Two hospitals (DRH, Sinai) comprise ~two-thirds of cases, so the
  geography and demographics are somewhat indicative of those two ER
  jurisdictions, not all of Detroit.
- Antecedent vs acute is a grouping based on what conditions typically
  are, not case-by-case timing.
- The small subgroups (rhabdo n=37, 75+ band) mean those percentages are
  quite approximate.
- The unhoused signal has some component from free text (terms like
  ‐outside‐, ‐street‐) which may not fire reliably, so the ~16% is
  approximate. However, the large size of the gap between admitted and
  non-admitted (35% vs 17%) ensures the direction remains consistent
  even accounting for this.
- The canopy map is merely an ecological, exploratory analysis; we see
  no significant relationship, and the single hotspot (downtown) is
  better explained by the unhoused pattern than by tree cover.
- We have one age listed as 114 (a data error), and a handful of
  off-season cases (Nov-Mar, n=7), likely due to indoor overheating or
  misclassification.

# References

- Cardoza JE, et al. Heat-Related Illness Is Associated with Lack of Air
  Conditioning and Pre-Existing Health Problems in Detroit. *Int J
  Environ Res Public Health.* 2020;17(16):5704.
- van Steen Y, et al. Sex differences in mortality after heat waves: are
  elderly women at higher risk? *Int Arch Occup Environ Health.*
  2019;92(1):37-48.
- Nazish A, et al. Health impact of urban green spaces: a systematic
  review. *BMJ Open.* 2024;14(8):e081632.
