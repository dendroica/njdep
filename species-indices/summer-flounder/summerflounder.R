library(readxl)
library(dplyr)
library(tidyr)
library(data.table)

df <- read_excel(file.path(Sys.getenv("FILEPATH"), "data/NJ_SF_bio_data.xlsx"),
                 sheet = "Sheet1")
df <- df[!is.na(df$OtolithAge.FinalAge),]
df$year <- format(df$CollectionDate, format="%Y")
df <- df[df$year < 2025,]
df_list <- split(df, df$year)
results <- lapply(df_list, function(sub_df) {
  # Example: fit a linear model or compute a summary
  as.data.frame(xtabs(~TL_mm+OtolithAge.FinalAge, data=sub_df))
})
df_list <- as.data.frame(rbindlist(Map(function(df, nm) {
  df$year <- nm
  df
}, results, names(results))))
df_list$TL_mm <- as.numeric(as.character(df_list$TL_mm))
df_list$AGE <- as.numeric(as.character(df_list$OtolithAge.FinalAge))
df_list$YEAR <- as.numeric(df_list$year)
df_list$LENGTH_CM <- floor(df_list$TL_mm / 10)

alk_nj <- df_list %>% group_by(YEAR, LENGTH_CM, AGE) %>%
  summarize(NUMAGE = sum(Freq), .groups = 'drop') %>%
  group_by(YEAR, LENGTH_CM) %>%
  mutate(PROPAGE = NUMAGE / sum(NUMAGE)) %>%
  ungroup()

#WR.key <- prop.table(raw, margin=1)
#names(df)[names(df)=="OtolithAge.FinalAge"] <- "age"
idx10_nj_atlen <- read_excel(
  path = file.path("//dep-tcshared/shared/Nacote/Shared/Marine Fish/NJ Trawl Survey Data/SummerFlounder/NJOTSummerFlounderIndices.xlsx"),
  sheet = 'StratMeanCatch@LenAprOct - good') %>%
  slice(-1) %>%
  select(YEAR, L1:L160) %>%
  pivot_longer(L1:L160, names_to = 'LENGTH_CM', values_to = 'IDX_LEN') %>% #IDX_LEN is the value in the cell that corresponds to the year and length
  mutate(LENGTH_CM = sub('L', '', LENGTH_CM) %>% as.numeric(),
         YEAR = as.numeric(YEAR))
#idx10_nj_atlen <- idx10_nj_atlen[idx10_nj_atlen$YEAR < 2024,]

holes_nj <- idx10_nj_atlen %>%
  filter(IDX_LEN > 0) %>%
  left_join(alk_nj %>%
              group_by(YEAR, LENGTH_CM) %>%
              summarize(NUMAGE = sum(NUMAGE), .groups = 'drop'),
            by = join_by(YEAR, LENGTH_CM)) %>%
  filter(is.na(NUMAGE))