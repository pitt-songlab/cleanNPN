#' Example red maple leaf phenophase observations
#'
#' Individual phenophase status and intensity records for red maple
#' (*Acer rubrum*) leaf phenophases, downloaded from the USA National
#' Phenology Network (USA-NPN) with [download_test_data()]. Intended for
#' demonstrating and testing the cleaning functions in this package.
#'
#' @format A data frame with 2,248 rows and 24 columns:
#' \describe{
#'   \item{observation_id}{Unique identifier for the observation record.}
#'   \item{update_datetime}{Date and time the record was last updated.}
#'   \item{site_id}{Identifier for the observation site.}
#'   \item{latitude, longitude}{Location of the site, in decimal degrees.}
#'   \item{elevation_in_meters}{Elevation of the site, in meters.}
#'   \item{state}{State or province of the site.}
#'   \item{species_id}{USA-NPN identifier for the species.}
#'   \item{genus, species, common_name}{Taxonomic and common names of the
#'     species.}
#'   \item{kingdom}{Taxonomic kingdom (plant or animal).}
#'   \item{individual_id}{Identifier for the individual plant.}
#'   \item{phenophase_id}{Identifier for the phenophase.}
#'   \item{phenophase_description}{Text description of the phenophase.}
#'   \item{observation_date}{Date of the observation.}
#'   \item{day_of_year}{Day of year (1 to 366) of the observation.}
#'   \item{phenophase_status}{`1` = yes, `0` = no, `-1` = uncertain.}
#'   \item{intensity_category_id}{Identifier for the intensity category, if
#'     intensity was recorded.}
#'   \item{intensity_value}{Intensity value reported, if any.}
#'   \item{abundance_value}{Abundance value reported, if any.}
#'   \item{observedby_person_id}{Identifier for the observer.}
#'   \item{site_name}{Name of the observation site.}
#'   \item{dataset_id}{Identifier for the USA-NPN dataset.}
#' }
#' @source USA National Phenology Network, <https://www.usanpn.org>.
"df_leaf"

#' Example red maple flower phenophase observations
#'
#' Individual phenophase status and intensity records for red maple
#' (*Acer rubrum*) flower phenophases, downloaded from the USA-NPN with
#' [download_test_data()]. It has the same structure as [df_leaf], but
#' with 1,907 rows.
#'
#' @format A data frame with 1,907 rows and 24 columns. See [df_leaf] for
#'   a description of each column.
#' @source USA National Phenology Network, <https://www.usanpn.org>.
"df_flower"
