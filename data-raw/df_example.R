devtools::load_all()
set.seed(1)

subset_individuals <- function(df, n = 100) {
  keep <- sample(unique(df$individual_id), min(n, dplyr::n_distinct(df$individual_id)))
  dplyr::filter(df, individual_id %in% keep)
}

df_flower <- download_test_data("flower") |> subset_individuals()
df_leaf   <- download_test_data("leaf")   |> subset_individuals()

# The USA-NPN download returns observation_date as text. Convert it to Date
# so the data matches what the package functions document and expect.
df_flower$observation_date <- as.Date(df_flower$observation_date)
df_leaf$observation_date   <- as.Date(df_leaf$observation_date)

usethis::use_data(df_flower, df_leaf, overwrite = TRUE, compress = "xz")
