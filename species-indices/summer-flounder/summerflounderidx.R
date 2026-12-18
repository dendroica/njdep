#code from Sam T
library(dplyr)
library(tidyr)
library(readxl)
# IDX 10: NJ ----
# # NEED TO RUN THIS through the ALK.
# If you sum up L1:L160 you get what MT used for the index value.
# Because these need to be run through the ALKs and I don't want to re-develop
# them for the whole time series, I just tack on the end of NJ to what was in
# the previous assessment
idx10_nj_atlen <- read_excel(
  path = file.path("//dep-tcshared/shared/Nacote/Shared/Marine Fish/NJ Trawl Survey Data/SummerFlounder/NJOTSummerFlounderIndices.xlsx"),
  sheet = 'StratMeanCatch@LenAprOct - good') %>%
  slice(-1) %>%
  select(YEAR, L1:L160) %>%
  pivot_longer(L1:L160, names_to = 'LENGTH_CM', values_to = 'IDX_LEN') %>% #IDX_LEN is the value in the cell that corresponds to the year and length
  mutate(LENGTH_CM = sub('L', '', LENGTH_CM) %>% as.numeric(),
         YEAR = as.numeric(YEAR))
idx10_nj_atlen <- idx10_nj_atlen[idx10_nj_atlen$YEAR < 2024,]
alk_rec_dat <- readRDS(here::here("C:/Users/jgorzo/Downloads/alk_rec.rds")) %>%
  magrittr::extract2('alk_rec_dat')
alk_nj <- alk_rec_dat %>%
  
  # Don't try to apply this to older keys; use MT's decisions
  filter(YEAR > 2022) %>%
  group_by(YEAR, LENGTH_CM, AGE) %>%
  summarize(NUMAGE = sum(NUMAGE), .groups = 'drop') %>%
  group_by(YEAR, LENGTH_CM) %>%
  mutate(PROPAGE = NUMAGE / sum(NUMAGE)) %>%
  ungroup()

## Check 2023
holes_nj <- idx10_nj_atlen %>%
  filter(IDX_LEN > 0, YEAR > 2022) %>%
  left_join(alk_nj %>%
              group_by(YEAR, LENGTH_CM) %>%
              summarize(NUMAGE = sum(NUMAGE), .groups = 'drop'),
            by = join_by(YEAR, LENGTH_CM)) %>%
  filter(is.na(NUMAGE))

avg_alk <- alk_rec_dat %>%
  group_by(LENGTH_CM, AGE) %>%
  summarize(NUMAGE = sum(NUMAGE), .groups = 'drop') %>%
  group_by(LENGTH_CM) %>%
  mutate(PROPAGE = NUMAGE / sum(NUMAGE))

# In the average key the majority of the fish < 15 cm are age-0 so just call
# them age-0s
avg_alk %>%
  filter(LENGTH_CM < max(holes_nj$LENGTH_CM)) %>%
  select(-NUMAGE) %>%
  pivot_wider(names_from = AGE, values_from = PROPAGE, values_fill = 0)

# Everything <= 15 can be age-0
alk_nj <- alk_nj %>%
  complete(YEAR, LENGTH_CM = 1:15,
           fill = list(AGE = 0, PROPAGE = 1))

# Load in the 2023 MT matrix
nj2023 <- 'C:/Users/jgorzo/Downloads/datfile_2023.rds' %>%
  here::here() %>%
  readRDS(.) %>%
  magrittr::extract2('dat') %>%
  magrittr::extract2('IAA_mats') %>%
  magrittr::extract2(10) %>%
  magrittr::set_rownames(.[,1]) %>%
  magrittr::set_colnames(c('YEAR', 'VALUE', 'CV', 0:7, 'ESS')) %>%
  as_tibble() %>%
  select(YEAR, `0`:`7`) %>%
  pivot_longer(`0`:`7`, names_to = 'AGE', values_to = 'IDX_AGE') %>%
  mutate(AGE = as.numeric(AGE),
         IDX_NUM = 10)

idx10_nj_cmp <- idx10_nj_atlen %>%
  left_join(alk_nj,
            by = join_by(YEAR, LENGTH_CM)) %>%
  mutate(IDX_LEN_AGE = IDX_LEN * PROPAGE,
         AGE = ifelse(AGE > 7, 7, AGE)) %>%
  group_by(YEAR, AGE) %>%
  summarize(IDX_AGE = sum(IDX_LEN_AGE, na.rm = TRUE),
            .groups = 'drop') %>%
  drop_na(AGE) %>%
  mutate(IDX_NUM = 10,
         IDX_AGE = ifelse(YEAR %in% 2020:2021, NA, IDX_AGE)) %>%
  
  # This index depends on the ALK ... since I am not using MT's ALKs back
  # in time it looks like it doesn't align. Be sure I'm not trying to
  # re-invent.
  filter(YEAR >= 2023) %>%
  bind_rows(nj2023, .)

idx10_nj_val <- idx10_nj_cmp %>%
  mutate(IDX_AGE = ifelse(IDX_AGE == -999, NA, IDX_AGE)) %>%
  group_by(YEAR, IDX_NUM) %>%
  summarize(IDX = sum(IDX_AGE, na.rm = TRUE), .groups = 'drop') %>%
  
  # sum(NA, na.rm = TRUE) = 0. So, could be burned with a true IDX = 0. But,
  # that's not the case here
  mutate(IDX = ifelse(IDX == 0 | is.na(IDX), -999, IDX))