## THIS SCRIPT COULD BE INTEGRATED INTO DATA PREP SCRIPTS/FUNCTIONS WHEN NEW VISUALISATION COMPLETED

# Need to run main data prep script first to load libraries and filepaths
# profiles tool geo lookup should also be up to data to ensure corect geo labelling


# read in geography lookup from 'shiny_app/data' project in this folder 
geo_lookup_path <- "shiny_app/data/profiles_geo_lookup.rds"
geo_lookup <- readRDS(geo_lookup_path)


## Population structure ----

demographic_dataset <- read_parquet(file=paste0(scotpho_folder, "/Data to be checked/demographics_populations.parquet")) |>
  rename(age=age_label)

#match on geography names and parent areas 
demographic_dataset <- demographic_dataset |> 
  left_join(geo_lookup, by = "code")
## save final file to local repo
write_parquet(demographic_dataset, "shiny_app/data/demographic_dataset", compression = "zstd")


## Populations Ethnicity ----
jsna_ethnicity <- read_parquet(file=paste0(scotpho_folder, "/Data to be checked/ethnicity_populations.parquet")) 
#match on geography names and parent areas 
jsna_ethnicity <- jsna_ethnicity |> 
  left_join(geo_lookup, by = "code")
## save final file to local repo
write_parquet(jsna_ethnicity, "shiny_app/data/jsna_ethnicity_dataset", compression = "zstd")


## Housing tenure ----
jsna_housing_tenure <- read_parquet(file=paste0(scotpho_folder, "/Data to be checked/housing_tenure.parquet")) #match on geography names and parent areas 
jsna_housing_tenure <- jsna_housing_tenure |> 
  left_join(geo_lookup, by = "code")
## save final file to local repo
write_parquet(jsna_housing_tenure, "shiny_app/data/jsna_housing_tenure_dataset", compression = "zstd")



## Populations by SIMD Decile----

jsna_simd_populations <- read_parquet(file=paste0(scotpho_folder, "/Test Shiny Data/jsna_population_by_simd_centiles.parquet"))

#match on geography names and parent areas 
jsna_simd_populations  <- jsna_simd_populations|> 
  left_join(geo_lookup, by = "code")


## save final file to local repo
write_parquet(jsna_simd_populations, "shiny_app/data/jsna_simd_pop_dataset", compression = "zstd")
