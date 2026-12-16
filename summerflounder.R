library(readxl)
library(dplyr)
df <- read_excel(file.path(Sys.getenv("FILEPATH"), "data/NJ_SF_bio_data.xlsx"),
                 sheet = "Sheet1")
df <- df[!is.na(df$OtolithAge.FinalAge),]
df$year <- format(df$CollectionDate, format="%Y")
df_list <- split(df, df$year)
results <- lapply(df_list, function(sub_df) {
  # Example: fit a linear model or compute a summary
  xtabs(~TL_mm+OtolithAge.FinalAge, data=sub_df)
})

#WR.key <- prop.table(raw, margin=1)
#names(df)[names(df)=="OtolithAge.FinalAge"] <- "age"
