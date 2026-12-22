globalVariables(c("FEATTYPE", "name", "stop_name", "stop_type_text", "STREET", "CITY", "STATE", "ZIP", "STABR", "CENTRACT", "LIBNAME", "ADDRESS", "address", "geometry", "LSTREE", "LCITY", "LSTATE", "LZIP", "PINST", "PL_ADD", "PL_CIT", "PL_STABB", "PL_ZIP", "FIPSST", "FIPSCO", "INCITSST", "INCITSCO", "FIPSST", "FIPSPLAC", "ORG_ADDR_MATCH", "GEOCODER_SCORE", "F990_ORG_ADDR_ZIP", "CENSUS_COUNTY_NAME", "CENSUS_STATE_NAME", "CENSUS_STATE_ABBR", "CENSUS_CBSA_FIPS", "ORG_ADDR_MATCH", "NTEEV2", "ORG_NAME_CURRENT", "LATITUDE", "LONGITUDE", "nonprofits_geoselect", "ORG_ADDR_FULL", "NCCS_LEVEL_3", "ORG_YEAR_FIRST", "ORG_YEAR_LAST", "COUNTY", "YEAR", "LONGITUD", "MAN_COLL", "latitude", "longitud", "MAT_CENT", "GAL", "MSTATUS", "SCORE", "GEOMATCH", "GEOSTATUS", "GEOSCORE", "geo_is_geocoded", "geo_match_addr", "geo_score", "geo_postal", "org_name_display", "geo_lat", "geo_lon", "land_sq_mi", "org_addr_full", "org_name_raw", "nteev2_subsector", "first_year_in_bmf", "last_year_in_bmf", "STFIP", "CNTY", "row_name"))

# defining function to add leading zeroes and convert numeric values to character as needed. x is the value, digits is the desired number of digits
leading_zeroes <- function(x, digits) {
  x <- as.character(format(x, scientific = FALSE))

  if (nchar(x) < digits) {
    num_zeroes <- (digits - nchar(x))

    return(paste0(paste0(rep("0", num_zeroes), collapse = ""), x))
  } else {
    (return(x))
  }
}
leading_zeroes <- Vectorize(leading_zeroes)

retrieve_parks <- function(yrs, geog, geoselect, state, types) {
  
  if (!(is.null(geog))) {
    if (geog == "state") {
      # geog can only be state if state is NULL, since state is always NULL for retrieve_point_polygon and geog is never state for retrieve_aggregated, so there's no risk of this repeating the code above again, I just don't think I can run them together as one thing since testing for NULL gets weird in those sorts of contexts
      # geoselect cannot be NULL in this case, and GEOID is never needed
      geog_state <- tigris::states(year = 2023) |>
        dplyr::filter(STUSPS %in% geoselect)
      
      parks_intersect <- sf::st_transform(geog_state, crs = 4326)
      
      # using st_cast in case of multipolygon geometries (otherwise they will cause issues when I try to filter to them when retrieving the ArcGIS data)
      parks_filter <- suppressWarnings(sf::st_cast(parks_intersect, "POLYGON"))
      
      parks_filter <- transit_filter |>
        dplyr::select(geometry) |>
        sf::st_as_sfc()
    }
    
    if (geog == "county") {
      
      if (!(is.null(geoselect))) {
        # creating vector of state abbreviations just for requested counties so tigris call will run faster
        county_states <- unique(as.vector(substr(geoselect, 1, 2)))
        
        county_states <- dplyr::case_when(county_states == "01" ~ "AL",
                                          county_states == "02" ~ "AK",
                                          county_states == "04" ~ "AZ",
                                          county_states == "05" ~ "AR",
                                          county_states == "06" ~ "CA",
                                          county_states == "08" ~ "CO",
                                          county_states == "09" ~ "CT",
                                          county_states == "10" ~ "DE",
                                          county_states == "11" ~ "DC",
                                          county_states == "12" ~ "FL",
                                          county_states == "13" ~ "GA",
                                          county_states == "15" ~ "HI",
                                          county_states == "16" ~ "ID",
                                          county_states == "17" ~ "IL",
                                          county_states == "18" ~ "IN",
                                          county_states == "19" ~ "IA",
                                          county_states == "20" ~ "KS",
                                          county_states == "21" ~ "KY",
                                          county_states == "22" ~ "LA",
                                          county_states == "23" ~ "ME",
                                          county_states == "24" ~ "MD",
                                          county_states == "25" ~ "MA",
                                          county_states == "26" ~ "MI",
                                          county_states == "27" ~ "MN",
                                          county_states == "28" ~ "MS",
                                          county_states == "29" ~ "MO",
                                          county_states == "30" ~ "MT",
                                          county_states == "31" ~ "NE",
                                          county_states == "32" ~ "NV",
                                          county_states == "33" ~ "NH",
                                          county_states == "34" ~ "NJ",
                                          county_states == "35" ~ "NM",
                                          county_states == "36" ~ "NY",
                                          county_states == "37" ~ "NC",
                                          county_states == "38" ~ "ND",
                                          county_states == "39" ~ "OH",
                                          county_states == "40" ~ "OK",
                                          county_states == "41" ~ "OR",
                                          county_states == "42" ~ "PA",
                                          county_states == "44" ~ "RI",
                                          county_states == "45" ~ "SC",
                                          county_states == "46" ~ "SD",
                                          county_states == "47" ~ "TN",
                                          county_states == "48" ~ "TX",
                                          county_states == "49" ~ "UT",
                                          county_states == "50" ~ "VT",
                                          county_states == "51" ~ "VA",
                                          county_states == "53" ~ "WA",
                                          county_states == "54" ~ "WV",
                                          county_states == "55" ~ "WI",
                                          county_states == "56" ~ "WY")
        
        transit_intersect <- county_geoids(state = county_states, sf = TRUE, land_area = TRUE) |>
          dplyr::filter(GEOID %in% geoselect)
        
        # using st_cast in case of multipolygon geometries (otherwise they will cause issues when I try to filter to them when retrieving the ArcGIS data)
        transit_filter <- suppressWarnings(sf::st_cast(transit_intersect, "POLYGON"))
        
        transit_filter <- transit_filter |>
          dplyr::select(geometry) |>
          sf::st_as_sfc()
      }
      
      if (is.null(geoselect)) {
        transit_intersect <- county_geoids(sf = TRUE, land_area = TRUE)
      }
    }
    
    if (geog == "cbsa") {
      
      if (!(is.null(geoselect))) {
        transit_intersect <- cbsa_geoids(sf = TRUE, land_area = TRUE) |>
          dplyr::filter(GEOID %in% geoselect)
        
        # using st_cast in case of multipolygon geometries (otherwise they will cause issues when I try to filter to them when retrieving the ArcGIS data)
        transit_filter <- suppressWarnings(sf::st_cast(transit_intersect, "POLYGON"))
        
        transit_filter <- transit_filter |>
          dplyr::select(geometry) |>
          sf::st_as_sfc()
      }
      
      if (is.null(geoselect)) {
        transit_intersect <- cbsa_geoids(sf = TRUE, land_area = TRUE)
      }
    }
    
    if (geog == "place") {
      
      if (!(is.null(geoselect))) {
        # creating vector of state abbreviations just for requested places so tigris call in place_geoids will run faster
        place_states <- tigris::states(year = 2023) |>
          dplyr::filter(GEOID %in% as.vector(substr(geoselect, 1, 2)))
        
        place_states <- as.vector(place_states$STUSPS)
        
        geog_place <- place_geoids(state = place_states, sf = TRUE, land_area = TRUE)
        
        transit_intersect <- geog_place |>
          dplyr::filter(GEOID %in% geoselect)
        
        # using st_cast in case of multipolygon geometries (otherwise they will cause issues when I try to filter to them when retrieving the ArcGIS data)
        transit_filter <- suppressWarnings(sf::st_cast(transit_intersect, "POLYGON"))
        
        transit_filter <- transit_filter |>
          dplyr::select(geometry) |>
          sf::st_as_sfc()
      }
      
      if (is.null(geoselect)) {
        transit_intersect <- place_geoids(sf = TRUE, land_area = TRUE)
      }
    }
  }
  
    parks <- arcgislayers::arc_select(arcgislayers::arc_open("https://services.arcgis.com/P3ePLMYs2RVChkJx/ArcGIS/rest/services/USA_Detailed_Parks/FeatureServer/0"), fields = c("NAME", "FEATTYPE"), where = if (!(is.null(types$parks))) {
      paste0("LOWER(FEATTYPE) IN ('", paste(types$parks, collapse = "', '"), "')")
    } else {
      NULL
    }) |>
      dplyr::rename(name = NAME, type = FEATTYPE) |>
      dplyr::mutate(type = tolower(type), features = "parks", year = NA, address = NA, name = ifelse(name == " ", NA, name))

  if (!is.null(state)) {
    geog_state <- tigris::states(year = 2023) |>
      dplyr::filter(STUSPS %in% state)

    geog_state <- sf::st_transform(geog_state, crs = 4326)

    parks_intersect <- suppressWarnings(sf::st_intersection(parks, geog_state))

    parks <- parks |>
      dplyr::filter(row.names(parks) %in% rownames(parks_intersect))
  }

  if (!(is.null(geog))) {
    if (geog == "state") {
      # geog can only be state if state is NULL, since state is always NULL for retrieve_point_polygon and geog is never state for retrieve_aggregated, so there's no risk of this repeating the code above again, I just don't think I can run them together as one thing since testing for NULL gets weird in those sorts of contexts
      # geoselect cannot be NULL in this case, and GEOID is never needed
      geog_state <- tigris::states(year = 2023) |>
        dplyr::filter(STUSPS %in% geoselect)

      geog_state <- sf::st_transform(geog_state, crs = 4326)

      parks_intersect <- suppressWarnings(sf::st_intersection(parks, geog_state))

      parks <- parks |>
        dplyr::filter(row.names(parks) %in% rownames(parks_intersect))
    }

    if (geog == "county") {

      if (!(is.null(geoselect))) {
        # creating vector of state abbreviations just for requested counties so tigris call will run faster
        county_states <- unique(as.vector(substr(geoselect, 1, 2)))
        
        county_states <- dplyr::case_when(county_states == "01" ~ "AL",
                                          county_states == "02" ~ "AK",
                                          county_states == "04" ~ "AZ",
                                          county_states == "05" ~ "AR",
                                          county_states == "06" ~ "CA",
                                          county_states == "08" ~ "CO",
                                          county_states == "09" ~ "CT",
                                          county_states == "10" ~ "DE",
                                          county_states == "11" ~ "DC",
                                          county_states == "12" ~ "FL",
                                          county_states == "13" ~ "GA",
                                          county_states == "15" ~ "HI",
                                          county_states == "16" ~ "ID",
                                          county_states == "17" ~ "IL",
                                          county_states == "18" ~ "IN",
                                          county_states == "19" ~ "IA",
                                          county_states == "20" ~ "KS",
                                          county_states == "21" ~ "KY",
                                          county_states == "22" ~ "LA",
                                          county_states == "23" ~ "ME",
                                          county_states == "24" ~ "MD",
                                          county_states == "25" ~ "MA",
                                          county_states == "26" ~ "MI",
                                          county_states == "27" ~ "MN",
                                          county_states == "28" ~ "MS",
                                          county_states == "29" ~ "MO",
                                          county_states == "30" ~ "MT",
                                          county_states == "31" ~ "NE",
                                          county_states == "32" ~ "NV",
                                          county_states == "33" ~ "NH",
                                          county_states == "34" ~ "NJ",
                                          county_states == "35" ~ "NM",
                                          county_states == "36" ~ "NY",
                                          county_states == "37" ~ "NC",
                                          county_states == "38" ~ "ND",
                                          county_states == "39" ~ "OH",
                                          county_states == "40" ~ "OK",
                                          county_states == "41" ~ "OR",
                                          county_states == "42" ~ "PA",
                                          county_states == "44" ~ "RI",
                                          county_states == "45" ~ "SC",
                                          county_states == "46" ~ "SD",
                                          county_states == "47" ~ "TN",
                                          county_states == "48" ~ "TX",
                                          county_states == "49" ~ "UT",
                                          county_states == "50" ~ "VT",
                                          county_states == "51" ~ "VA",
                                          county_states == "53" ~ "WA",
                                          county_states == "54" ~ "WV",
                                          county_states == "55" ~ "WI",
                                          county_states == "56" ~ "WY")
         
        geog_county <- county_geoids(state = county_states, sf = TRUE) |>
          dplyr::filter(GEOID %in% geoselect)
      }

      if (is.null(geoselect)) {
        geog_county <- county_geoids(sf = TRUE)
      }

      parks_intersect <- suppressWarnings(sf::st_intersection(parks, geog_county))

      parks <- parks |>
        dplyr::mutate(row_name = as.numeric(row.names(parks))) |>
        dplyr::filter(row.names(parks) %in% rownames(parks_intersect))

      parks_intersect <- parks_intersect |>
        dplyr::mutate(row_name = trunc(as.numeric(rownames(parks_intersect))))

      parks <- dplyr::right_join(parks, as.data.frame(parks_intersect)["row_name"], by = dplyr::join_by(row_name)) |>
        dplyr::select(!row_name)
    }

    if (geog == "cbsa") {

      if (!(is.null(geoselect))) {
        geog_cbsa <- cbsa_geoids(sf = TRUE) |>
          dplyr::filter(GEOID %in% geoselect)
      }

      if (is.null(geoselect)) {
        geog_cbsa <- cbsa_geoids(sf = TRUE)
      }

      parks_intersect <- suppressWarnings(sf::st_intersection(parks, geog_cbsa))

      parks <- parks |>
        dplyr::mutate(row_name = as.numeric(row.names(parks))) |>
        dplyr::filter(row.names(parks) %in% rownames(parks_intersect))
      
      parks_intersect <- parks_intersect |>
        dplyr::mutate(row_name = trunc(as.numeric(rownames(parks_intersect))))
      
      parks <- dplyr::right_join(parks, as.data.frame(parks_intersect)["row_name"], by = dplyr::join_by(row_name)) |>
        dplyr::select(!row_name)
    }

    if (geog == "place") {

      if (!(is.null(geoselect))) {
        # creating vector of state abbreviations just for requested places so tigris call in place_geoids will run faster
        place_states <- tigris::states(year = 2023) |>
          dplyr::filter(GEOID %in% as.vector(substr(geoselect, 1, 2)))

        place_states <- as.vector(place_states$STUSPS)

        geog_place <- place_geoids(state = place_states, sf = TRUE)

        geog_place <- geog_place |>
          dplyr::filter(GEOID %in% geoselect)
      }

      if (is.null(geoselect)) {
        geog_place <- place_geoids(sf = TRUE)
      }

      parks_intersect <- suppressWarnings(sf::st_intersection(parks, geog_place))

      parks <- parks |>
        dplyr::mutate(row_name = as.numeric(row.names(parks))) |>
        dplyr::filter(row.names(parks) %in% rownames(parks_intersect))
      
      parks_intersect <- parks_intersect |>
        dplyr::mutate(row_name = trunc(as.numeric(rownames(parks_intersect))))
      
      parks <- dplyr::right_join(parks, as.data.frame(parks_intersect)["row_name"], by = dplyr::join_by(row_name)) |>
        dplyr::select(!row_name)
    }
  }
  
    parks <- parks |>
      # removing duplicate rows, which can occur if parks extend across multiple geographic areas
      dplyr::group_by_all() |>
      dplyr::slice_head(n = 1) |>
      dplyr::ungroup()

  return(parks)
}

retrieve_transit_stops <- function(yrs, geog, geoselect, state, types, from_retrieve_aggregated) {
  
  # setting transit_filter to NULL by default, in case data for the entire country is requested
  transit_filter <- NULL
  
  # setting transit_intersect to NULL by default, in case data for the entire country is requested
  transit_intersect <- NULL
  
  if (!is.null(state)) {
    geog_state <- tigris::states(year = 2023) |>
      dplyr::filter(STUSPS %in% state)
    
    transit_intersect <- sf::st_transform(geog_state, crs = 4326)
    
    # using st_cast in case of multipolygon geometries (otherwise they will cause issues when I try to filter to them when retrieving the ArcGIS data)
    transit_filter <- suppressWarnings(sf::st_cast(transit_intersect, "POLYGON"))
    
    transit_filter <- transit_filter |>
      dplyr::select(geometry) |>
      sf::st_as_sfc()
  }
  
  if (!(is.null(geog))) {
    if (geog == "state") {
      # geog can only be state if state is NULL, since state is always NULL for retrieve_point_polygon and geog is never state for retrieve_aggregated, so there's no risk of this repeating the code above again, I just don't think I can run them together as one thing since testing for NULL gets weird in those sorts of contexts
      # geoselect cannot be NULL in this case, and GEOID is never needed
      geog_state <- tigris::states(year = 2023) |>
        dplyr::filter(STUSPS %in% geoselect)
      
      transit_intersect <- sf::st_transform(geog_state, crs = 4326)
      
      # using st_cast in case of multipolygon geometries (otherwise they will cause issues when I try to filter to them when retrieving the ArcGIS data)
      transit_filter <- suppressWarnings(sf::st_cast(transit_intersect, "POLYGON"))
      
      transit_filter <- transit_filter |>
        dplyr::select(geometry) |>
        sf::st_as_sfc()
    }
    
    if (geog == "county") {
      
      if (!(is.null(geoselect))) {
        # creating vector of state abbreviations just for requested counties so tigris call will run faster
        county_states <- unique(as.vector(substr(geoselect, 1, 2)))
        
        county_states <- dplyr::case_when(county_states == "01" ~ "AL",
                                          county_states == "02" ~ "AK",
                                          county_states == "04" ~ "AZ",
                                          county_states == "05" ~ "AR",
                                          county_states == "06" ~ "CA",
                                          county_states == "08" ~ "CO",
                                          county_states == "09" ~ "CT",
                                          county_states == "10" ~ "DE",
                                          county_states == "11" ~ "DC",
                                          county_states == "12" ~ "FL",
                                          county_states == "13" ~ "GA",
                                          county_states == "15" ~ "HI",
                                          county_states == "16" ~ "ID",
                                          county_states == "17" ~ "IL",
                                          county_states == "18" ~ "IN",
                                          county_states == "19" ~ "IA",
                                          county_states == "20" ~ "KS",
                                          county_states == "21" ~ "KY",
                                          county_states == "22" ~ "LA",
                                          county_states == "23" ~ "ME",
                                          county_states == "24" ~ "MD",
                                          county_states == "25" ~ "MA",
                                          county_states == "26" ~ "MI",
                                          county_states == "27" ~ "MN",
                                          county_states == "28" ~ "MS",
                                          county_states == "29" ~ "MO",
                                          county_states == "30" ~ "MT",
                                          county_states == "31" ~ "NE",
                                          county_states == "32" ~ "NV",
                                          county_states == "33" ~ "NH",
                                          county_states == "34" ~ "NJ",
                                          county_states == "35" ~ "NM",
                                          county_states == "36" ~ "NY",
                                          county_states == "37" ~ "NC",
                                          county_states == "38" ~ "ND",
                                          county_states == "39" ~ "OH",
                                          county_states == "40" ~ "OK",
                                          county_states == "41" ~ "OR",
                                          county_states == "42" ~ "PA",
                                          county_states == "44" ~ "RI",
                                          county_states == "45" ~ "SC",
                                          county_states == "46" ~ "SD",
                                          county_states == "47" ~ "TN",
                                          county_states == "48" ~ "TX",
                                          county_states == "49" ~ "UT",
                                          county_states == "50" ~ "VT",
                                          county_states == "51" ~ "VA",
                                          county_states == "53" ~ "WA",
                                          county_states == "54" ~ "WV",
                                          county_states == "55" ~ "WI",
                                          county_states == "56" ~ "WY")
        
        transit_intersect <- county_geoids(state = county_states, sf = TRUE, land_area = TRUE) |>
          dplyr::filter(GEOID %in% geoselect)
        
        # using st_cast in case of multipolygon geometries (otherwise they will cause issues when I try to filter to them when retrieving the ArcGIS data)
        transit_filter <- suppressWarnings(sf::st_cast(transit_intersect, "POLYGON"))
        
        transit_filter <- transit_filter |>
          dplyr::select(geometry) |>
          sf::st_as_sfc()
      }
      
      if (is.null(geoselect)) {
        transit_intersect <- county_geoids(sf = TRUE, land_area = TRUE)
      }
    }
    
    if (geog == "cbsa") {
      
      if (!(is.null(geoselect))) {
        transit_intersect <- cbsa_geoids(sf = TRUE, land_area = TRUE) |>
          dplyr::filter(GEOID %in% geoselect)
        
        # using st_cast in case of multipolygon geometries (otherwise they will cause issues when I try to filter to them when retrieving the ArcGIS data)
        transit_filter <- suppressWarnings(sf::st_cast(transit_intersect, "POLYGON"))
        
        transit_filter <- transit_filter |>
          dplyr::select(geometry) |>
          sf::st_as_sfc()
      }
      
      if (is.null(geoselect)) {
        transit_intersect <- cbsa_geoids(sf = TRUE, land_area = TRUE)
      }
    }
    
    if (geog == "place") {
      
      if (!(is.null(geoselect))) {
        # creating vector of state abbreviations just for requested places so tigris call in place_geoids will run faster
        place_states <- tigris::states(year = 2023) |>
          dplyr::filter(GEOID %in% as.vector(substr(geoselect, 1, 2)))
        
        place_states <- as.vector(place_states$STUSPS)
        
        geog_place <- place_geoids(state = place_states, sf = TRUE, land_area = TRUE)
        
        transit_intersect <- geog_place |>
          dplyr::filter(GEOID %in% geoselect)
        
        # using st_cast in case of multipolygon geometries (otherwise they will cause issues when I try to filter to them when retrieving the ArcGIS data)
        transit_filter <- suppressWarnings(sf::st_cast(transit_intersect, "POLYGON"))
        
        transit_filter <- transit_filter |>
          dplyr::select(geometry) |>
          sf::st_as_sfc()
      }
      
      if (is.null(geoselect)) {
        transit_intersect <- place_geoids(sf = TRUE, land_area = TRUE)
      }
    }
  }
  
  if (is.null(transit_filter)) {
    
    # I should retrieve the 2 variables separately or the code is less likely to work because of a bug in the arcgislayers package
    transit_stops <- tryCatch(
      expr = {
        arcgislayers::arc_select(
          arcgislayers::arc_open("https://services.arcgis.com/xOi1kZaI0eWDREZv/ArcGIS/rest/services/NTAD_National_Transit_Map_Stops/FeatureServer/0"),
          fields = c("stop_name")
        )
      },
      error = function(e) {stop("There was an error in retrieving transit stops data. This is likely due to requesting a larger geographic area than the `arcgislayers` package (one of `cidar`'s dependencies) can handle. You can try running the same query again or requesting data for a smaller geographic area.")}
    )
    
    transit_stops_df <- tryCatch(
      expr = {
        as.data.frame(
          arcgislayers::arc_select(
            arcgislayers::arc_open("https://services.arcgis.com/xOi1kZaI0eWDREZv/ArcGIS/rest/services/NTAD_National_Transit_Map_Stops/FeatureServer/0"),
            fields = c("stop_type_text")
          )
        )[c("stop_type_text")]
      },
      error = function(e) {stop("There was an error in retrieving transit stops data. This is likely due to requesting a larger geographic area than the `arcgislayers` package (one of `cidar`'s dependencies) can handle. You can try running the same query again or requesting data for a smaller geographic area.")}
    )
    
    transit_stops <- cbind(transit_stops, transit_stops_df)
    
  } else {
    
    # creating empty datasets to rbind to
    transit_stops <- sf::st_sf(stop_name = character(), geometry = list(), crs = 4326)
    transit_stops_empty <- transit_stops
    
  # running for every feature in the transit_filter geometry since these features can't be combined in some cases
  for (i in 1:length(transit_filter)) {
    
  transit_stops_1 <- suppressMessages(tryCatch(
    expr = {
      arcgislayers::arc_select(
      arcgislayers::arc_open("https://services.arcgis.com/xOi1kZaI0eWDREZv/ArcGIS/rest/services/NTAD_National_Transit_Map_Stops/FeatureServer/0"),
      fields = c("stop_name", "stop_type_text"),
      filter_geom = transit_filter[i]
      )
    },
    error = function(e) {stop("There was an error in retrieving transit stops data. This is likely due to requesting a larger geographic area than the `arcgislayers` package (one of `cidar`'s dependencies) can handle. You can try running the same query again or requesting data for a smaller geographic area.")}
)
)
  
  # because the dataset looks different and won't rbind correctly when no features are retrieved, I am changing any empty datasets to the empty dataset we started with
  if (nrow(transit_stops_1) == 0) {
    transit_stops_1 <- transit_stops_empty
  }
  
  transit_stops <- rbind(transit_stops, transit_stops_1)
  }
  }
  
  transit_stops <- transit_stops |>
    dplyr::rename(name = stop_name, type = stop_type_text) |>
    dplyr::mutate(type = dplyr::case_when(type == "" ~ "unknown",
                                          .default = tolower(gsub("\"", "", gsub(";", "; ", type)))),
                  features = "transit stops",
                  year = NA,
                  address = NA,
                  name = ifelse(name == "-", NA, name))
  
  if (!is.null(types$`transit stops`)) {
    transit_stops_1 <- sf::st_sf(features = character(), year = numeric(), name = character(), type = character(), address = character(), geometry = list(), crs = 4326)
    
    # removing any values in transit_stops where the types do not include the user-requested type(s)
    
    for (i in 1:nrow(transit_stops)) {
      row_types <- transit_stops$type[i]
      
      row_types <- strsplit(row_types, "; ")[[1]]
      
      match <- FALSE
      
      for (n in row_types) {
        if (n %in% types$`transit stops`) {
          match <- TRUE
        }
      }
      
      if (match == TRUE) {
        transit_stops_1 <- rbind(transit_stops_1, transit_stops[i, ])
      }
    }
    
    transit_stops <- transit_stops_1
    
    row.names(transit_stops) <- 1:nrow(transit_stops)
  }
  
  # adding GEOID and land area info if called from retrieve_aggregated
  if (from_retrieve_aggregated == TRUE) {
    
    transit_stops_intersect <- suppressWarnings(sf::st_intersection(transit_stops, transit_intersect))
    
    transit_stops <- transit_stops |>
      dplyr::mutate(row_name = as.numeric(row.names(transit_stops))) |>
      dplyr::filter(row.names(transit_stops) %in% rownames(transit_stops_intersect))
    
    transit_stops_intersect <- transit_stops_intersect |>
      dplyr::mutate(row_name = trunc(as.numeric(rownames(transit_stops_intersect))))
    
    transit_stops <- dplyr::right_join(transit_stops, as.data.frame(transit_stops_intersect)[c("GEOID", "land_sq_mi", "row_name")], by = dplyr::join_by(row_name)) |>
      dplyr::select(!row_name)
  }
  
  return(transit_stops)
  
}


retrieve_schools <- function(schools_yrs, geog, geoselect, state, types) {
  empty_sf <- sf::st_sf(features = character(), year = numeric(), name = character(), type = character(), address = character(), geometry = list(), crs = 4326)

  # value is what will be used to select column(s) providing the geographic area of school locations, in accordance with the value given by geog, while where_clause is what will be used to filter the data if a state or geoselect value is given

  # setting value to return empty vector if none of the below functions to set its value differently apply
  value <- function(year, type) {
    return(c())
  }

  # setting where_clause to return NULL if none of the below functions to set its value differently apply
  where_clause <- function(year, type) {
    return(NULL)
  }

  if (!(is.null(geog))) {
    if (geog == "state") {
      # don't need to set value or check if geoselect is NULL since geog can only be state in retrieve_point_polygon, which always includes a geoselect value

      where_clause <- function(year, type) {
        clause_value <- "STATE"

        if (type == "public" & year == 2015) {
          clause_value <- "LSTATE"
        }

        if (type == "private" & year %in% 2015:2016) {
          clause_value <- "PL_STABB"
        }
        return(paste0(clause_value, " IN ('", paste(geoselect, collapse = "', '"), "')"))
      }
    }

    if (!is.null(state)) {
      where_clause <- function(year, type) {
        clause_value <- "STATE"

        if (type == "public" & year == 2015) {
          clause_value <- "LSTATE"
        }

        if (type == "private" & year %in% 2015:2016) {
          clause_value <- "PL_STABB"
        }
        return(paste0(clause_value, " IN ('", paste(state, collapse = "', '"), "')"))
      }
    }

    if (geog == "cbsa") {
      value <- function(year, type) {
        val <- "CBSA"

        if ((type == "public" & year == 2015) | (type == "private" & year %in% 2015:2016)) {
          val <- "CBSA15"
        }
        return(val)
      }

      if (!is.null(geoselect)) {
        where_clause <- function(year, type) {
          if (type == "private" & year %in% 2015:2016) {
            return(paste0(value(year, type), " IN (", paste(geoselect, collapse = ", "), ")"))
          } else {
            return(paste0(value(year, type), " IN ('", paste(geoselect, collapse = "', '"), "')"))
          }
        }
      }
    }

    if (geog == "place") {
      # am not setting value since this won't return place codes, just state codes

      if (!(is.null(geoselect))) {
        where_clause <- function(year, type) {
          # creating vector of state abbreviations just for requested places so function will run faster
          place_state_geoids <- as.vector(substr(geoselect, 1, 2))

          clause_value <- "STFIP"

          if ((type == "public" & year == 2015) | (type == "private" & year %in% 2015:2016)) {
            clause_value <- "STFIP15"
          }

          return(paste0(clause_value, " IN ('", paste(place_state_geoids, collapse = "', '"), "')"))
        }
      }
    }

    if (geog == "zip code") {
      value <- function(year, type) {
        val <- "ZIP"

        if (type == "public" & year == 2015) {
          val <- "LZIP"
        }

        if (type == "private" & year %in% 2015:2016) {
          val <- "PL_ZIP"
        }
        return(val)
      }

      if (!(is.null(geoselect))) {
        where_clause <- function(year, type) {
          return(paste0(value(year, type), " IN ('", paste(geoselect, collapse = "', '"), "')"))
        }
      }
    }

    if (geog == "county") {
      value <- function(year, type) {
        if (type == "public") {
          if (year == 2015) {
            val <- "CNTY15"
          } else {
            val <- "CNTY"
          }
        }

        if (type == "private") {
          if (year %in% 2015:2016) {
            val <- "CNTY15"
          } else if (year %in% 2017:2022) {
            val <- "CNTY"
          } else {
            val <- c("STFIP", "CNTY")
          }
        }

        return(val)
      }


      if (!(is.null(geoselect))) {
        where_clause <- function(year, type) {
          if (type == "public") {
            to_return <- paste0(value(year, type), " IN ('", paste(geoselect, collapse = "', '"), "')")
          }

          if (type == "private") {
            to_return <- paste0(ifelse(year < 2023, value(year, type), "CONCAT(STFIP, CNTY)"), " IN ('", paste(geoselect, collapse = "', '"), "')")
          }
          return(to_return)
        }
      }
    }
  }

  schools <- data.frame(empty_sf, GEOID = character())

  for (i in schools_yrs) {
    retrieve_public <- TRUE

    retrieve_private <- TRUE

    if (!is.null(types$schools)) {
      if (!("public" %in% types$schools)) {
        retrieve_public <- FALSE
      }

      if (!("private" %in% types$schools)) {
        retrieve_private <- FALSE
      }
    }

    if (retrieve_public == TRUE) {
      public_schools <- suppressMessages(arcgislayers::arc_select(arcgislayers::arc_open(paste0("https://nces.ed.gov/opengis/rest/services/K12_School_Locations/EDGE_GEOCODE_PUBLICSCH_", substr(as.character(i), 3, 4), substr(as.character(i + 1), 3, 4), "/MapServer/0")), fields = if (i > 2015) {
        c(c("NAME", "STREET", "CITY", "STATE", "ZIP"), value(i, "public"))
      } else {
        c("NAME", "LSTREE", "LCITY", "LSTATE", "LZIP", value(i, "public"))
      }, where = where_clause(i, "public")) |>
        dplyr::mutate(name = NAME, type = "public", address = ifelse(i > 2015, paste0(STREET, ", ", CITY, ", ", STATE, " ", ZIP), paste0(LSTREE, ", ", LCITY, ", ", LSTATE, " ", LZIP)), features = "schools", year = i))

      if (length(value(i, "public")) == 1) {
        public_schools <- public_schools |>
          dplyr::rename(GEOID = value(i, "public"))
      } else {
        # creating a placeholder column for GEOID when the value function does not produce a particular output as defined above
        public_schools <- public_schools |>
          dplyr::mutate(GEOID = NA)
      }

      if (nrow(public_schools) > 0) {
        public_schools <- public_schools |>
          dplyr::select(c(GEOID, features, year, name, type, address, geometry))


        # I have to transform CRS before merging the datasets because not all the datasets have the same CRS, but if I transform a 4326 dataset with this, it'll still have the same geometry
        public_schools <- sf::st_transform(public_schools, crs = 4326)
      } else {
        public_schools <- cbind(empty_sf, GEOID = character())
      }
    } else {
      public_schools <- cbind(empty_sf, GEOID = character())
    }


    if (retrieve_private == TRUE) {
      private_schools <- suppressMessages(arcgislayers::arc_select(arcgislayers::arc_open(ifelse(i > 2016, paste0("https://nces.ed.gov/opengis/rest/services/K12_School_Locations/EDGE_GEOCODE_PRIVATESCH_", ifelse(i %% 2 == 0, paste0(substr(as.character(i - 1), 3, 4), substr(as.character(i), 3, 4)), paste0(substr(as.character(i), 3, 4), substr(as.character(i + 1), 3, 4))), "/MapServer/0"), "https://nces.ed.gov/opengis/rest/services/K12_School_Locations/EDGE_GEOCODE_PRIVATESCH_15_16/MapServer/0")), fields = if (i > 2016) {
        c(c("NAME", "STREET", "CITY", "STATE", "ZIP"), value(i, "private"))
      } else {
        c(c("PINST", "PL_ADD", "PL_CIT", "PL_STABB", "PL_ZIP"), value(i, "private"))
      }, where = where_clause(i, "private")) |>
        dplyr::mutate(name = ifelse(i > 2016, NAME, PINST), type = "private", address = ifelse(i > 2016, paste0(STREET, ", ", CITY, ", ", STATE, " ", ZIP), paste0(PL_ADD, ", ", PL_CIT, ", ", PL_STABB, " ", PL_ZIP)), features = "schools", year = i))

      if (length(value(i, "private")) == 1) {
        private_schools <- private_schools |>
          dplyr::rename(GEOID = value(i, "private"))
      } else if (length(value(i, "private")) == 2) {
        # length of value is 2 when geog is county and school type is private schools. here, we have to concatenate STFIP together with CNTY to get the full county GEOID
        private_schools <- private_schools |>
          dplyr::mutate(GEOID = paste0(STFIP, CNTY))
      } else {
        # creating a placeholder column for GEOID when the value function does not produce a particular output as defined above
        private_schools <- private_schools |>
          dplyr::mutate(GEOID = NA)
      }

      if (nrow(private_schools) > 0) {
        private_schools <- private_schools |>
          dplyr::select(c(GEOID, features, year, name, type, address, geometry))

        private_schools <- sf::st_transform(private_schools, crs = 4326)
      } else {
        private_schools <- cbind(empty_sf, GEOID = character())
      }
    } else {
      private_schools <- cbind(empty_sf, GEOID = character())
    }

    if (nrow(public_schools) == 0 & nrow(private_schools) == 0) {
      schools_1 <- schools
    } else {
      schools_1 <- rbind(public_schools, private_schools)
      schools <- rbind(schools, schools_1)
    }
  }

  if (!(is.null(geog))) {
    if (geog == "place") {
      # removing GEOID variable (which is currently all NAs) so there won't be a duplicate GEOID column in the output of st_intersection in addition to the one associated with place_geoids, which will be added into schools_intersect during st_intersection
      schools <- schools |>
        dplyr::select(!GEOID)

      if (!(is.null(geoselect))) {
        # creating vector of state abbreviations just for requested places so tigris call in place_geoids will run faster
        place_states <- tigris::states(year = 2023) |>
          dplyr::filter(GEOID %in% as.vector(substr(geoselect, 1, 2)))

        place_states <- as.vector(place_states$STUSPS)

        geog_place <- place_geoids(state = place_states, sf = TRUE)

        geog_place <- geog_place |>
          dplyr::filter(GEOID %in% geoselect)
      }

      if (is.null(geoselect)) {
        geog_place <- place_geoids(sf = TRUE)
      }

      schools_intersect <- suppressWarnings(sf::st_intersection(schools, geog_place))

      schools <- schools |>
        dplyr::filter(row.names(schools) %in% rownames(schools_intersect))

      # must order the rows properly for cbind to work correctly
      schools_intersect <- schools_intersect[order(as.numeric(row.names(schools_intersect))), ]

      schools <- cbind(schools, GEOID = schools_intersect$GEOID)
    }
  }

  return(schools)
}


retrieve_libraries <- function(libraries_yrs, geog, geoselect, state, types) {
  empty_sf <- sf::st_sf(GEOID = character(), features = character(), year = numeric(), name = character(), type = character(), address = character(), geometry = list(), crs = 4326)

  if (!is.null(geog)) {
    if (geog == "cbsa" & min(libraries_yrs) < 2011) {
      geog_cbsa <- cbsa_geoids(sf = TRUE)

      if (!is.null(geoselect)) {
        geog_cbsa <- geog_cbsa |>
          dplyr::filter(GEOID %in% geoselect)
      }
    }

    if (geog == "place" & max(libraries_yrs) > 2014) {
      # creating vector of state abbreviations, just for requested places/states where applicable, so tigris call in place_geoids will run faster
      place_states <- tigris::states(year = 2023)

      if (!is.null(geoselect)) {
        place_states <- place_states |>
          dplyr::filter(GEOID %in% as.vector(substr(geoselect, 1, 2)))
      }

      if (!is.null(state)) {
        place_states <- place_states |>
          dplyr::filter(STUSPS %in% state)
      }
      place_states <- as.vector(place_states$STUSPS)

      geog_place <- place_geoids(state = place_states, sf = TRUE)

      if (!is.null(geoselect)) {
        geog_place <- geog_place |>
          dplyr::filter(GEOID %in% geoselect)
      }
    }
  }

  libraries <- empty_sf

  for (i in libraries_yrs) {
    temp <- tempfile()

    dplyr::case_when(i == 2023 ~ "https://www.imls.gov/sites/default/files/2025-08/pls_fy2023_csv.zip",
      i == 2022 ~ "https://www.imls.gov/sites/default/files/2024-06/pls_fy2022_csv.zip",
      i == 2021 ~ "https://www.imls.gov/sites/default/files/2023-06/pls_fy2021_csv.zip",
      i == 2020 ~ "https://www.imls.gov/sites/default/files/2022-07/pls_fy2020_csv.zip",
      i == 2019 ~ "https://www.imls.gov/sites/default/files/2021-05/pls_fy2019_csv.zip",
      i >= 2014 ~ paste0("https://www.imls.gov/sites/default/files/pls_fy", as.character(i), "_data_files_csv.zip"),
      i != 2011 ~ paste0("https://www.imls.gov/sites/default/files/pupld", substr(as.character(i), 3, 4), "a_csv.zip"),
      .default = "https://www.imls.gov/sites/default/files/pupld11b_csv.zip"
    ) |>
      utils::download.file(temp)

    temp2 <- tempfile()

    libraries_1 <- utils::read.csv(utils::unzip(temp, files = dplyr::case_when(i == 2023 ~ "CSV/pls_fy23_outlet_pud23i.csv",
      i >= 2021 ~ paste0("PLS_FY", as.character(i), " PUD_CSV/pls_fy", substr(as.character(i), 3, 4), "_outlet_pud", substr(as.character(i), 3, 4), "i.csv"),
      i >= 2019 ~ paste0("PLS_FY", substr(as.character(i), 3, 4), "_Outlet_pud", substr(as.character(i), 3, 4), "i.csv"),
      i == 2018 ~ "pls_fy18_outlet_pud18i.csv",
      i == 2017 ~ "PLS_FY2017_Data_Files_CSV/PLS_FY17_Outlet_pud17i.csv",
      i == 2016 ~ "PLS_FY2016_Outlet_puout16a.csv",
      i == 2015 ~ "CSV/PLS_FY2015_Outlet_puout15a.csv",
      i == 2014 ~ "PLS_FY2014_Data-Files_csv/PLS_FY2014_Outlet_puout14a.csv",
      i >= 2012 ~ paste0("Puout", substr(as.character(i), 3, 4), "a.csv"),
      i == 2011 ~ "puout11b.csv",
      .default = paste0("puout", substr(as.character(i), 3, 4), "a.csv")
    ), exdir = temp2))

    unlink(temp)

    unlink(temp2)

    if (i %in% 2008:2011) {
      # filtering to street-level geographic matches
      libraries_1 <- libraries_1 |>
        dplyr::filter(MAT_CENT == "0")
    }

    if (i %in% 2012:2014) {
      # filtering to address point-level geographic matches
      libraries_1 <- libraries_1 |>
        dplyr::filter(GAL == "addresspoint")
    }

    if (i %in% 2015:2016) {
      # removing libraries which could not be geocoded (MSTATUS of U) or had two matches with equally high scores (MSTATUS of T)
      # removing libraries with a geocode accuracy score of less than 90, as this is what I'm also doing for the nonprofits dataset, and because the libraries data documentation also uses a SCORE of 90 as an accuracy cutoff
      libraries_1 <- libraries_1 |>
        dplyr::filter(MSTATUS == "E" & SCORE >= 90)
    }

    if (i %in% 2017:2019) {
      # filtering to geographic matches at street address-level precision
      libraries_1 <- libraries_1 |>
        dplyr::filter(GEOMATCH == "A")
    }

    if (i %in% 2020:2023) {
      # removing libraries which could not be geocoded (GEOSTATUS of U) or had two matches with equally high scores (GEOSTATUS of T)
      # removing libraries with a geocode accuracy score of less than 90, as this is what I'm also doing for the nonprofits dataset, and because the libraries data documentation also uses a GEOSCORE of 90 as an accuracy cutoff
      libraries_1 <- libraries_1 |>
        dplyr::filter(GEOSTATUS == "E" & GEOSCORE >= 90)
    }

    libraries_1 <- libraries_1 |>
      dplyr::mutate(type = dplyr::case_when(
        C_OUT_TY == "CE" ~ "central library",
        C_OUT_TY == "BR" ~ "branch library",
        C_OUT_TY == "BS" ~ "bookmobile(s)",
        C_OUT_TY == "BM" ~ "books-by-mail only"
      ))

    if (!is.null(types$libraries)) {
      libraries_1 <- libraries_1 |>
        dplyr::filter(type %in% types$libraries)
    }

    libraries_1 <- sf::st_as_sf(libraries_1, coords = c("LONGITUD", "LATITUDE"), crs = 4326) |>
      # creating placeholder column for GEOID
      dplyr::mutate(GEOID = NA)

    if (!is.null(state)) {
      libraries_1 <- libraries_1 |>
        dplyr::filter(STABR %in% state)
    }

    if (!(is.null(geog))) {
      if (geog == "state") {
        # no need to test here whether geoselect is not NULL since geog is only "state" when not being used for retrieve_aggregated
        libraries_1 <- libraries_1 |>
          dplyr::filter(STABR %in% geoselect)
      }

      if (geog == "county") {
        if (i <= 2014) {
          libraries_1 <- libraries_1 |>
            dplyr::mutate(GEOID = paste0(leading_zeroes(FIPSST, 2), leading_zeroes(FIPSCO, 3)))
        }

        if (i %in% 2015:2021) {
          libraries_1 <- libraries_1 |>
            dplyr::mutate(GEOID = paste0(leading_zeroes(INCITSST, 2), leading_zeroes(INCITSCO, 3)))
        }

        if (i >= 2022) {
          libraries_1 <- libraries_1 |>
            dplyr::mutate(GEOID = substr(leading_zeroes(CENTRACT, 11), 1, 5))
        }
        if (!is.null(geoselect)) {
          libraries_1 <- libraries_1 |>
            dplyr::filter(GEOID %in% geoselect)
        }
      }

      if (geog == "cbsa") {
        if (i < 2011) {
          # removing GEOID variable (which is currently all NAs) so there won't be a duplicate GEOID column in the output of st_intersection in addition to the one associated with cbsa_geoids, which will be added into libraries_intersect during st_intersection
          libraries_1 <- libraries_1 |>
            dplyr::select(!GEOID)

          libraries_intersect <- sf::st_intersection(libraries_1, geog_cbsa)

          libraries_1 <- libraries_1 |>
            dplyr::filter(row.names(libraries_1) %in% rownames(libraries_intersect))

          # must order the rows properly for cbind to work correctly
          libraries_intersect <- libraries_intersect[order(as.numeric(row.names(libraries_intersect))), ]

          libraries_1 <- cbind(libraries_1, GEOID = libraries_intersect$GEOID)
        }

        if (i >= 2011) {
          libraries_1 <- libraries_1 |>
            dplyr::mutate(GEOID = leading_zeroes(CBSA, 5))

          if (!is.null(geoselect)) {
            libraries_1 <- libraries_1 |>
              dplyr::filter(GEOID %in% geoselect)
          }
        }
      }

      if (geog == "place") {
        if (i <= 2014) {
          libraries_1 <- libraries_1 |>
            dplyr::mutate(GEOID = paste0(leading_zeroes(FIPSST, 2), leading_zeroes(FIPSPLAC, 5)))

          if (!is.null(geoselect)) {
            libraries_1 <- libraries_1 |>
              dplyr::filter(GEOID %in% geoselect)
          }
        }

        if (i > 2014) {
          # removing GEOID variable (which is currently all NAs) so there won't be a duplicate GEOID column in the output of st_intersection in addition to the one associated with place_geoids, which will be added into libraries_intersect during st_intersection
          libraries_1 <- libraries_1 |>
            dplyr::select(!GEOID)

          libraries_intersect <- suppressWarnings(sf::st_intersection(libraries_1, geog_place))

          libraries_1 <- libraries_1 |>
            dplyr::filter(row.names(libraries_1) %in% rownames(libraries_intersect))

          # must order the rows properly for cbind to work correctly
          libraries_intersect <- libraries_intersect[order(as.numeric(row.names(libraries_intersect))), ]

          libraries_1 <- cbind(libraries_1, GEOID = libraries_intersect$GEOID)
        }
      }

      # zip code is not used with retrieve_aggregated
      if (geog == "zip code") {
        libraries_1 <- libraries_1 |>
          dplyr::filter(leading_zeroes(ZIP, 5) %in% geoselect)
      }
    }

    libraries_1 <- libraries_1 |>
      dplyr::mutate(
        name = LIBNAME,
        features = "libraries",
        year = i,
        address = paste0(ADDRESS, ", ", CITY, ", ", STABR, " ", leading_zeroes(ZIP, 5))
      ) |>
      dplyr::select(c(GEOID, name, features, year, address, type, geometry))

    if (nrow(libraries_1) == 0) {
      libraries <- libraries
    } else {
      libraries <- rbind(libraries, libraries_1)
    }
  }

  return(libraries)
}


retrieve_nonprofits <- function(nonprofits_yrs, geog, geoselect, state, types) {
  empty_sf <- sf::st_sf(features = character(), year = numeric(), name = character(), type = character(), address = character(), geometry = list(), crs = 4326)

  # setting states variable to all states as default, but changes to less states if code below applies
  states <- c("AK", "AL", "AR", "AZ", "CA", "CO", "CT", "DC", "DE", "FL", "GA", "HI", "IA", "ID", "IL", "IN", "KS", "KY", "LA", "MA", "MD", "ME", "MI", "MN", "MO", "MS", "MT", "NC", "ND", "NE", "NH", "NJ", "NM", "NV", "NY", "OH", "OK", "OR", "PA", "RI", "SC", "SD", "TN", "TX", "UT", "VA", "VT", "WA", "WI", "WV", "WY")

  if (!is.null(state)) {
    states <- state
  }

  if (!is.null(geoselect)) {
    if (geog == "state") {
      states <- geoselect
    }

    if (geog == "county" | geog == "place") {
      # retrieving numeric GEOIDs for states corresponding to the counties/places in geoselect
      state_geoids <- as.vector(substr(geoselect, 1, 2))

      states_match <- tigris::states(year = 2023) |>
        dplyr::filter(GEOID %in% state_geoids)

      states <- as.vector(states_match$STUSPS)
    }
  }

  nonprofits_all <- data.frame(geo_match_addr = character(), type = character(), org_name_display = character(), geo_lat = numeric(), geo_lon = numeric(), GEOID = character(), land_sq_mi = numeric(), org_addr_full = character(), org_name_raw = character(), nteev2_subsector = character(), first_year_in_bmf = numeric(), last_year_in_bmf = numeric())

  # saving initial timeout option value to change back to. then increasing limit before timeout so read.csv won't fail with larger csv files
  orig_timeout <- getOption("timeout")
  options(timeout = 600)

  for (i in states) {
    nonprofits_1 <- utils::read.csv(paste0("https://nccsdata.s3.us-east-1.amazonaws.com/master/bmf/state_marts/csv/bmf_master_", i, ".csv")) |>
      dplyr::filter( # removing rows that are not geocoded
        (geo_is_geocoded == "TRUE") &
          # removing rows with geocoded addresses that appear to start with zip codes
          (!((!grepl("\\D", substr(geo_match_addr, 1, 5))) & (((substr(geo_match_addr, 6, 6) == "-") & (!grepl("\\D", substr(geo_match_addr, 7, 10))) & substr(geo_match_addr, 11, 11) == ",") | (substr(geo_match_addr, 6, 6) == ",")))) &
          # removing rows with geocoded addresses of a match score less than 90 (from my observation, 90 appears to be the approximate threshold for reasonably reliable geocoding)
          (geo_score >= 90)
      ) |>
      dplyr::mutate(type = dplyr::case_when(nteev2_subsector == "ART" ~ "arts, culture, and humanities",
        nteev2_subsector == "EDU" ~ "education",
        nteev2_subsector == "ENV" ~ "environment and animals",
        nteev2_subsector == "HEL" ~ "health",
        nteev2_subsector == "HMS" ~ "human services",
        nteev2_subsector == "IFA" ~ "international, foreign affairs",
        nteev2_subsector == "MMB" ~ "mutual/membership benefit",
        nteev2_subsector == "PSB" ~ "public, societal benefit",
        nteev2_subsector == "REL" ~ "religion related",
        nteev2_subsector == "UNI" ~ "university",
        nteev2_subsector == "HOS" ~ "hospital",
        .default = "unknown"
      ), GEOID = NA, land_sq_mi = NA)


    if (!is.null(types$nonprofits)) {
      nonprofits_1 <- nonprofits_1 |>
        dplyr::filter(type %in% types$nonprofits)
    }

    if (!is.null(geog)) {
      # zip code is not used in retrieve_aggregated, so setting the GEOID isn't necessary, and there will always be a geoselect value
      if (geog == "zip code") {
        nonprofits_1 <- nonprofits_1 |>
          dplyr::filter(leading_zeroes(geo_postal, 5) %in% geoselect)
      }
    }

    nonprofits_1 <- nonprofits_1 |>
      dplyr::select(c(geo_match_addr, type, org_name_display, geo_lat, geo_lon, GEOID, land_sq_mi, org_addr_full, org_name_raw, nteev2_subsector, first_year_in_bmf, last_year_in_bmf))

    nonprofits_all <- rbind(nonprofits_all, nonprofits_1)
  }

  # changing timeout back to its initial value
  options(timeout = orig_timeout)

  nonprofits <- data.frame(geo_match_addr = character(), type = character(), org_name_display = character(), geo_lat = numeric(), geo_lon = numeric(), GEOID = character(), land_sq_mi = numeric(), year = numeric())

  for (i in nonprofits_yrs) {
    nonprofits_2 <- nonprofits_all |>
      dplyr::filter(last_year_in_bmf >= i & first_year_in_bmf <= i) |>
      dplyr::mutate(year = i) |>
      # using same method for determining distinct nonprofits as is used in calculating COI, except replacing NCCS_LEVEL_3 with similar variable due to change in dataset
      dplyr::distinct(org_addr_full, org_name_raw, nteev2_subsector, .keep_all = TRUE) |>
      dplyr::select(c(geo_match_addr, type, org_name_display, geo_lat, geo_lon, GEOID, land_sq_mi, year))

    nonprofits <- rbind(nonprofits, nonprofits_2)
  }

  nonprofits <- sf::st_as_sf(nonprofits, coords = c("geo_lon", "geo_lat"), crs = 4326)

  if (!is.null(geog)) {
    if (geog == "county") {
      geog_county <- county_geoids(sf = TRUE, land_area = TRUE)

      if (!is.null(geoselect)) {
        geog_county <- geog_county |>
          dplyr::filter(GEOID %in% geoselect)
      }

      # removing GEOID and land_sq_mi variables (which are currently all NAs) so there won't be duplicate GEOID and land_sq_mi columns in the output of st_intersection in addition to the ones associated with county_geoids, which will be added into nonprofits_intersect during st_intersection
      nonprofits <- nonprofits |>
        dplyr::select(!c(GEOID, land_sq_mi))

      nonprofits_intersect <- suppressWarnings(sf::st_intersection(nonprofits, geog_county))

      nonprofits <- nonprofits |>
        dplyr::filter(row.names(nonprofits) %in% rownames(nonprofits_intersect))

      # must order the rows properly for cbind to work correctly
      nonprofits_intersect <- nonprofits_intersect[order(as.numeric(row.names(nonprofits_intersect))), ]

      nonprofits <- cbind(nonprofits, GEOID = nonprofits_intersect$GEOID, land_sq_mi = nonprofits_intersect$land_sq_mi)
    }

    if (geog == "cbsa") {
      geog_cbsa <- cbsa_geoids(sf = TRUE, land_area = TRUE)

      if (!is.null(geoselect)) {
        geog_cbsa <- geog_cbsa |>
          dplyr::filter(GEOID %in% geoselect)
      }

      # removing GEOID and land_sq_mi variables (which are currently all NAs) so there won't be duplicate GEOID and land_sq_mi columns in the output of st_intersection in addition to the ones associated with cbsa_geoids, which will be added into nonprofits_intersect during st_intersection
      nonprofits <- nonprofits |>
        dplyr::select(!c(GEOID, land_sq_mi))

      nonprofits_intersect <- suppressWarnings(sf::st_intersection(nonprofits, geog_cbsa))

      nonprofits <- nonprofits |>
        dplyr::filter(row.names(nonprofits) %in% rownames(nonprofits_intersect))

      # must order the rows properly for cbind to work correctly
      nonprofits_intersect <- nonprofits_intersect[order(as.numeric(row.names(nonprofits_intersect))), ]

      nonprofits <- cbind(nonprofits, GEOID = nonprofits_intersect$GEOID, land_sq_mi = nonprofits_intersect$land_sq_mi)
    }

    if (geog == "place") {
      # creating vector of state abbreviations, just for requested places/states where applicable, so tigris call in place_geoids will run faster
      place_states <- tigris::states(year = 2023)

      if (!is.null(geoselect)) {
        place_states <- place_states |>
          dplyr::filter(GEOID %in% as.vector(substr(geoselect, 1, 2)))
      }

      if (!is.null(state)) {
        place_states <- place_states |>
          dplyr::filter(STUSPS %in% state)
      }
      place_states <- as.vector(place_states$STUSPS)

      geog_place <- place_geoids(state = place_states, sf = TRUE, land_area = TRUE)

      if (!is.null(geoselect)) {
        geog_place <- geog_place |>
          dplyr::filter(GEOID %in% geoselect)
      }

      # removing GEOID and land_sq_mi variables (which are currently all NAs) so there won't be duplicate GEOID and land_sq_mi columns in the output of st_intersection in addition to the ones associated with place_geoids, which will be added into nonprofits_intersect during st_intersection
      nonprofits <- nonprofits |>
        dplyr::select(!c(GEOID, land_sq_mi))

      nonprofits_intersect <- suppressWarnings(sf::st_intersection(nonprofits, geog_place))

      nonprofits <- nonprofits |>
        dplyr::filter(row.names(nonprofits) %in% rownames(nonprofits_intersect))

      # must order the rows properly for cbind to work correctly
      nonprofits_intersect <- nonprofits_intersect[order(as.numeric(row.names(nonprofits_intersect))), ]

      nonprofits <- cbind(nonprofits, GEOID = nonprofits_intersect$GEOID, land_sq_mi = nonprofits_intersect$land_sq_mi)
    }
  }

  nonprofits <- nonprofits |>
    dplyr::mutate(name = org_name_display, features = "nonprofits", address = geo_match_addr) |>
    dplyr::select(c(GEOID, land_sq_mi, name, type, features, year, address, geometry))


  return(nonprofits)
}

retrieve_crashes <- function(crashes_yrs, geog, geoselect, state, types) {
  empty_sf <- sf::st_sf(features = character(), year = numeric(), name = character(), type = character(), address = character(), geometry = list(), crs = 4326)

  crashes <- data.frame(STATE = numeric(), COUNTY = numeric(), YEAR = numeric(), LATITUDE = numeric(), LONGITUD = numeric(), MAN_COLL = numeric())

  for (i in crashes_yrs) {
    # saving initial timeout option value to change back to. then increasing limit before timeout so read.csv won't fail with larger csv files
    orig_timeout <- getOption("timeout")
    options(timeout = 600)

    temp <- tempfile()

    utils::download.file(paste0("https://static.nhtsa.gov/nhtsa/downloads/FARS/", as.character(i), "/National/FARS", as.character(i), "NationalCSV.zip"), temp)

    temp2 <- tempfile()

    crashes1 <- utils::read.csv(utils::unzip(temp, files = dplyr::case_when(i < 2006 ~ "ACCIDENT.CSV",
      i %in% 2006:2011 ~ paste0("FARS", as.character(i), "NationalCSV/ACCIDENT.CSV"),
      i %in% 2012:2014 ~ paste0("FARS", as.character(i), "NationalCSV/ACCIDENT.csv"),
      i %in% c(2015, 2020:2024) ~ paste0("FARS", as.character(i), "NationalCSV/accident.csv"),
      i %in% c(2016:2017, 2019) ~ "accident.CSV",
      .default = "accident.csv"
    ), exdir = temp2))

    if (i %in% 2001:2007) {
      crashes1 <- crashes1 |>
        dplyr::rename(LATITUDE = latitude, LONGITUD = longitud)
    }

    crashes1 <- crashes1 |>
      dplyr::select(c(STATE, COUNTY, YEAR, LATITUDE, LONGITUD, MAN_COLL))

    # changing timeout back to its initial value
    options(timeout = orig_timeout)

    unlink(temp)

    unlink(temp2)

    crashes <- rbind(crashes, crashes1)
  }

  crashes <- crashes |>
    dplyr::mutate(
      type = dplyr::case_when(MAN_COLL == 1 ~ "front-to-rear collision",
        MAN_COLL == 2 ~ "front-to-front collision",
        ((YEAR %in% 1999:2001 & MAN_COLL == 3) | (YEAR >= 2002 & MAN_COLL == 10)) ~ "rear-to-rear collision",
        ((YEAR %in% 1999:2001 & MAN_COLL == 4) | (YEAR %in% 2002:2009 & MAN_COLL %in% 3:6) | (YEAR >= 2010 & MAN_COLL == 6)) ~ "collision at angle",
        ((YEAR %in% 1999:2001 & MAN_COLL %in% 5:6) | (YEAR >= 2002 & MAN_COLL %in% 7:8)) ~ "sideswipe",
        .default = "other/unknown"
      ),
      GEOID = NA
    ) |>
    dplyr::filter((!is.na(LATITUDE)) & (!is.na(LONGITUD)))

  if (!is.null(types$`fatal crashes`)) {
    crashes <- crashes |>
      dplyr::filter(type %in% types$`fatal crashes`)
  }


  # creating and vectorizing function to make each longitude and latitude value with just one number in it be equal to just that number
  unique_crashes <- function(x) {
    unique(strsplit(x, "")[[1]])
  }
  unique_crashes <- Vectorize(unique_crashes)

  # removing not reported/not available/unknown latitudes and longitudes

  crashes_test <- crashes |>
    dplyr::mutate(LATITUDE = unique_crashes(gsub("\\.", "", gsub("0", "", as.character(LATITUDE)))), LONGITUD = unique_crashes(gsub("\\.", "", gsub("0", "", as.character(LONGITUD)))), row = row.names(crashes)) |>
    dplyr::filter((!(LATITUDE %in% c("7", "8", "9"))) & (!(LONGITUD %in% c("7", "8", "9"))))

  crashes <- crashes |>
    dplyr::filter(row.names(crashes) %in% crashes_test$row)


  if (!is.null(geog)) {
    if (geog == "county") {
      crashes <- crashes |>
        dplyr::mutate(GEOID = paste0(leading_zeroes(STATE, 2), leading_zeroes(COUNTY, 3)))

      if (!is.null(geoselect)) {
        crashes <- crashes |>
          dplyr::filter(GEOID %in% geoselect)
      }
    }

    if (geog == "state" | !(is.null(state))) {
      if (geog == "state") {
        state_select <- geoselect
      }
      if (!is.null(state)) {
        state_select <- state
      }

      crashes <- crashes |>
        dplyr::mutate(state_num = leading_zeroes(STATE, 2))

      # we can assume in this case that geoselect is not null since geog cannot be state with retrieve_aggregated
      crashes_states <- tigris::states(year = 2023) |>
        dplyr::filter(STUSPS %in% state_select) |>
        dplyr::select(GEOID) |>
        dplyr::rename(state_num = GEOID)

      crashes <- dplyr::inner_join(crashes, crashes_states, by = dplyr::join_by("state_num"))
    }

    # I really tried to figure out what CRS this data is in and couldn't figure it out for certain, but another crash data document from NTHSA said it uses WGS84 (4326), and it sounds like the two main coordinate systems have a difference of only like 1-3 meters anyway. also, the documentation for this specific dataset discusses the coordinates being GPS, which it seems like is more aligned with WGS84
    crashes <- sf::st_as_sf(crashes, coords = c("LONGITUD", "LATITUDE"), crs = 4326)

    if (geog == "cbsa") {
      geog_cbsa <- cbsa_geoids(sf = TRUE)

      if (!is.null(geoselect)) {
        geog_cbsa <- geog_cbsa |>
          dplyr::filter(GEOID %in% geoselect)
      }

      # removing GEOID variable (which is currently all NAs) so there won't be a duplicate GEOID column in the output of st_intersection in addition to the one associated with cbsa_geoids, which will be added into crashes_intersect during st_intersection
      crashes <- crashes |>
        dplyr::select(!GEOID)

      crashes_intersect <- suppressWarnings(sf::st_intersection(crashes, geog_cbsa))

      crashes <- crashes |>
        dplyr::filter(row.names(crashes) %in% rownames(crashes_intersect))

      # must order the rows properly for cbind to work correctly
      crashes_intersect <- crashes_intersect[order(as.numeric(row.names(crashes_intersect))), ]

      crashes <- cbind(crashes, GEOID = crashes_intersect$GEOID)
    }

    if (geog == "place") {
      # removing GEOID variable (which is currently all NAs) so there won't be a duplicate GEOID column in the output of st_intersection in addition to the one associated with place_geoids, which will be added into crashes_intersect during st_intersection
      crashes <- crashes |>
        dplyr::select(!GEOID)

      if (!(is.null(geoselect))) {
        # creating vector of state abbreviations just for requested places so tigris call in place_geoids will run faster
        place_states <- tigris::states(year = 2023) |>
          dplyr::filter(GEOID %in% as.vector(substr(geoselect, 1, 2)))

        place_states <- as.vector(place_states$STUSPS)

        geog_place <- place_geoids(state = place_states, sf = TRUE)

        geog_place <- geog_place |>
          dplyr::filter(GEOID %in% geoselect)
      }

      if (is.null(geoselect)) {
        geog_place <- place_geoids(sf = TRUE)
      }

      crashes_intersect <- suppressWarnings(sf::st_intersection(crashes, geog_place))

      crashes <- crashes |>
        dplyr::filter(row.names(crashes) %in% rownames(crashes_intersect))

      # must order the rows properly for cbind to work correctly
      crashes_intersect <- crashes_intersect[order(as.numeric(row.names(crashes_intersect))), ]

      crashes <- cbind(crashes, GEOID = crashes_intersect$GEOID)
    }
  }

  crashes <- crashes |>
    dplyr::mutate(name = NA, features = "fatal crashes", year = YEAR, address = NA) |>
    dplyr::select(c(GEOID, name, type, features, year, address, geometry))

  return(crashes)
}

#' Retrieves shapefile of point or polygon features from chosen source
#' @description Retrieves shapefile of point or polygon features of user-specified data category,
#'  from data sources such as ArcGIS Online and the Institute of Museum and Library Services.
#' @param features Before supplying this argument,
#' ensure you have read the [retrieve_point_polygon_features()] function description, and have run that function to
#' return the data frame of retrievable features and their types. The `features`
#' argument for this [retrieve_point_polygon()] function can be supplied in one of two ways:
#' * Specify a character vector of feature sets to retrieve.
#' * Specify a list of named vectors, where vector names are feature sets and
#' vector values are the types to include within each feature set. Set a vector
#'  equal to `NULL` to include all possible types within the given feature set.
#' @param yrs If yrs is a numeric vector, this function will retrieve all
#' specified features for all years in the specified vector. If yrs is `NULL`,
#' this function will retrieve all most recent years of selected features. If yrs is not provided,
#' retrieve all available years for all features associated with specific years.
#'  The years for which data is available for each feature set are included in the
#'   [retrieve_point_polygon_features()] dataset. Please note that if `yrs` is
#'   equal to `NA` in that dataset, the feature set can only be retrieved in
#'   this [retrieve_point_polygon()] function when `yrs` is set to `NULL`.
#' @param geog Optionally, specify a geographic area to filter to. Can be
#' `"state"`, `"county"`, `"cbsa"` (core based statistical
#' area), `"place"`, or `"zip code"`. If no value is provided, a nationwide
#' dataset will be returned. Please see [retrieve_point_polygon_features()] to
#'  determine whether a particular feature set is able to be filtered to a particular
#'  geographic area, and only specify a geographic area that all selected feature
#'   sets can be filtered to.
#' @param geoselect If a value is supplied for `geog`, optionally supply a vector (in character format) of two-letter state abbreviations; county,
#'  CBSA, or place GEOIDS; or zip codes (depending on whether `geog` is set to `"state"`,
#'  `"county"`, `"cbsa"` or `"place"`, or `"zip code"`) to filter to. By default, all possible
#'   values will be returned by the
#' function. To determine the corresponding GEOID for a particular county, CBSA,
#'  or place, use [county_geoids()], [cbsa_geoids()], or [place_geoids()],
#'  respectively. Note that for polygon features, all features intersecting the
#'  specified geographic area will be returned, not just those fully inside of it.
#' @param dataset_info Specify whether to append columns containing
#'  source information for the dataset in this function's
#'   output. Default value is `TRUE`. The appended information will
#'   be the same as that contained in the [retrieve_point_polygon_features()] data frame.
#' @export

retrieve_point_polygon <- function(features, yrs = 1999:2024, geog = NULL, geoselect = NULL, dataset_info = TRUE) {
  if (!(is(features, "character")) & !(is(features, "list"))) {
    stop("`features` must be of class `character` or `list`.")
  }

  if (!is.null(yrs)) {
    
    yrs <- suppressWarnings(as.numeric(yrs))
    
    if (NA %in% yrs) {
      stop("Must enter `yrs` value that can be coerced to numeric.")
    }

    if (FALSE %in% (yrs %% 1 == 0)) {
      stop("All numeric values in `yrs` must be whole numbers.")
    }
  }

  if (length(dataset_info) != 1) {
    stop("`dataset_info` must have length 1.")
  }

  dataset_info <- as.logical(dataset_info)

  if (!(dataset_info %in% c(TRUE, FALSE))) {
    stop("`dataset_info` must be coercible to logical (`TRUE` or `FALSE`).")
  }

  if (!is.null(geog)) {
    if (length(geog) != 1) {
      stop("`geog` must have length 1.")
    }

    if (!(geog %in% c("state", "county", "cbsa", "place", "zip code"))) {
      stop("`geog` must be `state`, `county`, `cbsa`, `place`, or `zip code`.")
    }
  }


  if (is.null(geog) & !is.null(geoselect)) {
    stop("No value is provided for `geog`. A `geog` value must be provided (the geographical category of the `geoselect` value) when a value is given for `geoselect`.")
  }

  if (!is.null(geoselect)) {
    
    geoselect <- as.character(geoselect)

    if (geog == "county") {
      geoselect_test <- geoselect %in% county_geoids()$GEOID

      if (FALSE %in% geoselect_test) {
        geoselect_vals <- which(geoselect_test == FALSE)

        geoselect_vec <- rep(NA, length(geoselect_vals))

        for (i in 1:length(geoselect_vals)) {
          geoselect_val <- geoselect_vals[i]
          geoselect_vec[i] <- geoselect[geoselect_val]
        }

        stop(paste0("`geoselect` contains the following invalid GEOID(s): ", paste(geoselect_vec, collapse = ", "), ". Use GEOIDs that are present in the `GEOID` column of the dataset retrieved by `county_geoids()`."))
      }
    }

    if (geog == "cbsa") {
      geoselect_test <- geoselect %in% cbsa_geoids()$GEOID

      if (FALSE %in% geoselect_test) {
        geoselect_vals <- which(geoselect_test == FALSE)

        geoselect_vec <- rep(NA, length(geoselect_vals))

        for (i in 1:length(geoselect_vals)) {
          geoselect_val <- geoselect_vals[i]
          geoselect_vec[i] <- geoselect[geoselect_val]
        }

        stop(paste0("`geoselect` contains the following invalid GEOID(s): ", paste(geoselect_vec, collapse = ", "), ". Use GEOIDs that are present in the `GEOID` column of the dataset retrieved by `cbsa_geoids()`."))
      }
    }

    if (geog == "place") {
      geoselect_test <- geoselect %in% place_geoids()$GEOID

      if (FALSE %in% geoselect_test) {
        geoselect_vals <- which(geoselect_test == FALSE)

        geoselect_vec <- rep(NA, length(geoselect_vals))

        for (i in 1:length(geoselect_vals)) {
          geoselect_val <- geoselect_vals[i]
          geoselect_vec[i] <- geoselect[geoselect_val]
        }

        stop(paste0("`geoselect` contains the following invalid GEOID(s): ", paste(geoselect_vec, collapse = ", "), ". Use GEOIDs that are present in the `GEOID` column of the dataset retrieved by `place_geoids()`."))
      }
    }

    if (geog == "state") {
      geoselect_test <- geoselect %in% c("AK", "AL", "AR", "AZ", "CA", "CO", "CT", "DC", "DE", "FL", "GA", "HI", "IA", "ID", "IL", "IN", "KS", "KY", "LA", "MA", "MD", "ME", "MI", "MN", "MO", "MS", "MT", "NC", "ND", "NE", "NH", "NJ", "NM", "NV", "NY", "OH", "OK", "OR", "PA", "RI", "SC", "SD", "TN", "TX", "UT", "VA", "VT", "WA", "WI", "WV", "WY")

      if (FALSE %in% geoselect_test) {
        geoselect_vals <- which(geoselect_test == FALSE)

        geoselect_vec <- rep(NA, length(geoselect_vals))

        for (i in 1:length(geoselect_vals)) {
          geoselect_val <- geoselect_vals[i]
          geoselect_vec[i] <- geoselect[geoselect_val]
        }

        stop(paste0("`geoselect` contains the following invalid state abbreviation(s): ", paste(geoselect_vec, collapse = ", "), ". Make sure `geoselect` is set equal to a character vector of two-letter abbreviations for any of the 50 states or DC."))
      }
    }

    if (geog == "zip code") {
      geoselect_test <- geoselect %in% c("01001", "01002", "01005", "01007", "01008", "01009", "01010", "01011", "01050", "01012", "01020", "01013", "01026", "01027", "01028", "01029", "01030", "01031", "01032", "01033", "01101", "01034", "01035", "01036", "01037", "01038", "01039", "01096", "01040", "01053", "01054", "01056", "01095", "01057", "01059", "01060", "01062", "01066", "01068", "01069", "01070", "01071", "01072", "01073", "01074", "01075", "01077", "01079", "01080", "01081", "01082", "01083", "01085", "01089", "01092", "01093", "01094", "01098", "01103", "01107", "01108", "01115", "01106", "01109", "01151", "01201", "01220", "01222", "01223", "01225", "01226", "01262", "01230", "01235", "01236", "01237", "01238", "01240", "01242", "01243", "01259", "01245", "01247", "01253", "01254", "01255", "01257", "01258", "01260", "01266", "01267", "01301", "01330", "01331", "01337", "01338", "01339", "01340", "01341", "01342", "01373", "01344", "01346", "01376", "01351", "01355", "01360", "01364", "01366", "01367", "01370", "01375", "01379", "01420", "01430", "01431", "01432", "01434", "01436", "01438", "01440", "01450", "01451", "01452", "01453", "01460", "01462", "01463", "01464", "01468", "01469", "01472", "01473", "01475", "01501", "01503", "01504", "01505", "01506", "01507", "01508", "01510", "01515", "01516", "01518", "01519", "01520", "01522", "01523", "01524", "01525", "01526", "01527", "01529", "01531", "01585", "01532", "01534", "01535", "01536", "01537", "01540", "01538", "01541", "01542", "01543", "01545", "01550", "01560", "01561", "01562", "01564", "01566", "01568", "01569", "01570", "01571", "01581", "01583", "01588", "01590", "01602", "01613", "01603", "01605", "01606", "01607", "01612", "01701", "01702", "01720", "01721", "01730", "01803", "01740", "01741", "01742", "01745", "01746", "01747", "01748", "01749", "01752", "01754", "01756", "01757", "01760", "01770", "01772", "01773", "01775", "01776", "01778", "01784", "01801", "01810", "01821", "01824", "01826", "01827", "01835", "01830", "01833", "01834", "01840", "01844", "01845", "01851", "01854", "01852", "01860", "01862", "01863", "01864", "01865", "01866", "01867", "01876", "01879", "01880", "01885", "01886", "01887", "01890", "01901", "01904", "01905", "01906", "01907", "01908", "01913", "01915", "01921", "01922", "01923", "01960", "01929", "01930", "01936", "01937", "01938", "01940", "01944", "01945", "01949", "01950", "01952", "01965", "01966", "01969", "01970", "01982", "01983", "01984", "01985", "02043", "02019", "02065", "02021", "02025", "02026", "02030", "02032", "02035", "02038", "02066", "02041", "02045", "02047", "02048", "02050", "02051", "02052", "02053", "02054", "02056", "02059", "02061", "02062", "02067", "02093", "02071", "02072", "02081", "02090", "02114", "02205", "02111", "02113", "02215", "02116", "02118", "02119", "02120", "02121", "02122", "02115", "02124", "02125", "02126", "02127", "02128", "02150", "02129", "02130", "02131", "02132", "02133", "02135", "02136", "02143", "02139", "02140", "02141", "02144", "02145", "02148", "02149", "02151", "02152", "02155", "02169", "02170", "02171", "02176", "02180", "02184", "02186", "02188", "02189", "02190", "02191", "02109", "02199", "02138", "02302", "02301", "02322", "02324", "02333", "02327", "02330", "02332", "02331", "02334", "02337", "02338", "02339", "02341", "02343", "02345", "02346", "02347", "02350", "02351", "02355", "02356", "02358", "02359", "02360", "02361", "02362", "02364", "02366", "02367", "02368", "02370", "02375", "02379", "02381", "02382", "02420", "02446", "02451", "02452", "02472", "02481", "02460", "02459", "02461", "02462", "02464", "02465", "02466", "02467", "02468", "02453", "02476", "02474", "02478", "02482", "02492", "02493", "02494", "02458", "02532", "02534", "02535", "02568", "02536", "02537", "02538", "02539", "02540", "02543", "02553", "02554", "02556", "02557", "02558", "02559", "02561", "02562", "02563", "02564", "02571", "02574", "02575", "02576", "02584", "02601", "02630", "02631", "02632", "02633", "02635", "02637", "02638", "02639", "02641", "02642", "02643", "02644", "02645", "02646", "02647", "02648", "02649", "02650", "02651", "02652", "02653", "02655", "02657", "02659", "02660", "02661", "02662", "02663", "02664", "02666", "02667", "02668", "02669", "02670", "02671", "02672", "02673", "02675", "02702", "02703", "02712", "02713", "02715", "02764", "02717", "02718", "02780", "02719", "02720", "02722", "02723", "02724", "02726", "02738", "02770", "02739", "02740", "02743", "02745", "02744", "02746", "02747", "02748", "02763", "02760", "02762", "02766", "02767", "02768", "02769", "02771", "02777", "02790", "02791", "02801", "02802", "02804", "02806", "02807", "02808", "02809", "02812", "02813", "02814", "02816", "02818", "02852", "02822", "02823", "02824", "02825", "02826", "02828", "02829", "02830", "02831", "02832", "02833", "02835", "02837", "02838", "02839", "02840", "02841", "02842", "02857", "02859", "02860", "02861", "02863", "02864", "02865", "02871", "02872", "02873", "02874", "02875", "02876", "02878", "02879", "02881", "02882", "02885", "02886", "02888", "02889", "02891", "02892", "02893", "02894", "02895", "02898", "02903", "02904", "02905", "02907", "02906", "02908", "02909", "02910", "02911", "02919", "02914", "02915", "02916", "02917", "02920", "03031", "03032", "03033", "03055", "03034", "03036", "03038", "03037", "03041", "03042", "03043", "03044", "03077", "03045", "03047", "03048", "03049", "03051", "03053", "03054", "03057", "03060", "03070", "03071", "03073", "03076", "03079", "03082", "03084", "03086", "03087", "03103", "03101", "03106", "03110", "03215", "03216", "03217", "03225", "03220", "03221", "03222", "03223", "03224", "03276", "03226", "03227", "03229", "03230", "03231", "03233", "03234", "03235", "03237", "03238", "03240", "03241", "03242", "03243", "03244", "03245", "03246", "03249", "03251", "03252", "03253", "03254", "03255", "03256", "03257", "03259", "03260", "03261", "03262", "03263", "03264", "03266", "03268", "03269", "03273", "03275", "03278", "03279", "03280", "03281", "03282", "03284", "03287", "03289", "03290", "03291", "03301", "03303", "03307", "03431", "03440", "03441", "03443", "03444", "03445", "03446", "03447", "03448", "03449", "03450", "03451", "03452", "03455", "03456", "03458", "03461", "03462", "03464", "03465", "03466", "03467", "03468", "03469", "03470", "03561", "03570", "03574", "03576", "03579", "03580", "03581", "03582", "03583", "03584", "03585", "03588", "03590", "03592", "03595", "03597", "03598", "03601", "03602", "03603", "03608", "03605", "03740", "03741", "03743", "03746", "03748", "03749", "03750", "03751", "03752", "03753", "03754", "03755", "03765", "03766", "03784", "03768", "03770", "03771", "03773", "03774", "03777", "03779", "03780", "03781", "03782", "03785", "03801", "03804", "03809", "03810", "03811", "03812", "03813", "03814", "03884", "03896", "03817", "03818", "03819", "03841", "03820", "03824", "03825", "03826", "03827", "03830", "03832", "03833", "03835", "03836", "03837", "03838", "03839", "03867", "03840", "03842", "03844", "03845", "03846", "03848", "03849", "03850", "03851", "03852", "03853", "03854", "03855", "03856", "03857", "03858", "03859", "03860", "03862", "03864", "03865", "03869", "03870", "03871", "03872", "03873", "03874", "03875", "03878", "03882", "03883", "03885", "03886", "03887", "03890", "03894", "03901", "03908", "03902", "03903", "03904", "03905", "03906", "03907", "04090", "03909", "03910", "03911", "04001", "04002", "04073", "04003", "04004", "04005", "04072", "04006", "04008", "04009", "04010", "04011", "04015", "04016", "04017", "04019", "04020", "04021", "04096", "04022", "04024", "04027", "04029", "04087", "04032", "04037", "04038", "04039", "04040", "04041", "04042", "04043", "04046", "04047", "04048", "04049", "04050", "04051", "04054", "04055", "04056", "04057", "04061", "04062", "04063", "04064", "04066", "04068", "04069", "04074", "04071", "04076", "04077", "04078", "04079", "04082", "04083", "04084", "04085", "04086", "04088", "04091", "04101", "04093", "04094", "04095", "04092", "04105", "04108", "04106", "04210", "04216", "04217", "04219", "04220", "04292", "04221", "04250", "04223", "04224", "04276", "04225", "04227", "04258", "04231", "04234", "04236", "04237", "04238", "04239", "04254", "04240", "04252", "04253", "04255", "04256", "04257", "04259", "04260", "04261", "04263", "04265", "04266", "04267", "04268", "04270", "04271", "04274", "04275", "04280", "04281", "04282", "04284", "04285", "04286", "04289", "04290", "04291", "04294", "04330", "04341", "04342", "04343", "04345", "04347", "04348", "04349", "04350", "04351", "04352", "04353", "04354", "04355", "04357", "04358", "04359", "04360", "04363", "04364", "04444", "04401", "04406", "04408", "04410", "04411", "04473", "04412", "04413", "04414", "04415", "04416", "04417", "04418", "04419", "04421", "04422", "04427", "04424", "04426", "04428", "04429", "04430", "04431", "04434", "04435", "04438", "04441", "04442", "04443", "04448", "04493", "04449", "04450", "04451", "04453", "04455", "04456", "04457", "04459", "04460", "04461", "04462", "04463", "04464", "04468", "04472", "04474", "04475", "04476", "04478", "04479", "04487", "04488", "04489", "04490", "04491", "04495", "04496", "04497", "04530", "04535", "04537", "04538", "04539", "04541", "04543", "04547", "04548", "04551", "04553", "04554", "04555", "04556", "04562", "04563", "04564", "04565", "04568", "04571", "04572", "04573", "04574", "04575", "04576", "04578", "04579", "04605", "04606", "04607", "04609", "04611", "04612", "04613", "04614", "04616", "04617", "04619", "04622", "04623", "04624", "04625", "04626", "04627", "04628", "04630", "04654", "04631", "04634", "04635", "04640", "04643", "04644", "04645", "04646", "04648", "04649", "04650", "04652", "04653", "04655", "04657", "04658", "04660", "04662", "04664", "04666", "04667", "04668", "04669", "04671", "04672", "04674", "04675", "04676", "04677", "04679", "04680", "04681", "04683", "04684", "04685", "04691", "04693", "04694", "04730", "04732", "04733", "04776", "04734", "04735", "04736", "04786", "04739", "04740", "04742", "04743", "04744", "04745", "04746", "04747", "04750", "04756", "04757", "04758", "04760", "04762", "04763", "04765", "04766", "04768", "04769", "04772", "04773", "04774", "04777", "04779", "04780", "04781", "04783", "04785", "04787", "04841", "04843", "04848", "04849", "04850", "04851", "04852", "04853", "04854", "04855", "04856", "04858", "04860", "04861", "04862", "04863", "04864", "04865", "04901", "04910", "04911", "04950", "04912", "04915", "04917", "04918", "04920", "04921", "04922", "04923", "04924", "04925", "04926", "04927", "04928", "04929", "04930", "04932", "04933", "04935", "04936", "04937", "04938", "04939", "04941", "04942", "04943", "04944", "04945", "04947", "04949", "04951", "04952", "04953", "04961", "04955", "04956", "04957", "04958", "04962", "04963", "04964", "04965", "04966", "04967", "04969", "04970", "04971", "04981", "04973", "04974", "04975", "04976", "04978", "04979", "04982", "04983", "04984", "04985", "04986", "04987", "04988", "04989", "04992", "05001", "05030", "05031", "05032", "05033", "05034", "05035", "05036", "05037", "05038", "05039", "05040", "05041", "05042", "05043", "05045", "05046", "05047", "05048", "05050", "05051", "05052", "05053", "05054", "05055", "05088", "05056", "05058", "05059", "05060", "05061", "05062", "05065", "05067", "05068", "05069", "05070", "05071", "05072", "05073", "05074", "05076", "05077", "05079", "05081", "05085", "05086", "05089", "05091", "05101", "05154", "05142", "05143", "05146", "05148", "05149", "05150", "05151", "05152", "05153", "05156", "05158", "05159", "05161", "05201", "05250", "05255", "05251", "05252", "05253", "05254", "05257", "05260", "05261", "05262", "05301", "05340", "05341", "05342", "05343", "05344", "05345", "05346", "05350", "05362", "05353", "05354", "05355", "05356", "05357", "05358", "05359", "05360", "05361", "05363", "05401", "05403", "05404", "05408", "05440", "05441", "05443", "05444", "05445", "05482", "05446", "05450", "05448", "05452", "05453", "05454", "05455", "05456", "05491", "05457", "05458", "05459", "05460", "05461", "05462", "05463", "05464", "05465", "05466", "05468", "05469", "05470", "05472", "05473", "05474", "05476", "05477", "05478", "05481", "05485", "05486", "05487", "05488", "05489", "05490", "05492", "05494", "05495", "05602", "05640", "05641", "05647", "05648", "05649", "05650", "05651", "05652", "05654", "05655", "05656", "05657", "05658", "05660", "05661", "05672", "05663", "05664", "05665", "05667", "05669", "05670", "05673", "05674", "05675", "05676", "05677", "05678", "05679", "05680", "05681", "05682", "05701", "05730", "05743", "05732", "05733", "05734", "05735", "05777", "05737", "05738", "05739", "05740", "05764", "05742", "05744", "05745", "05746", "05747", "05748", "05750", "05751", "05753", "05757", "05758", "05759", "05760", "05761", "05762", "05763", "05765", "05766", "05767", "05768", "05769", "05770", "05772", "05773", "05774", "05775", "05776", "05778", "05819", "05820", "05821", "05822", "05823", "05824", "05825", "05826", "05828", "05829", "05855", "05830", "05832", "05833", "05836", "05837", "05838", "05841", "05842", "05843", "05845", "05846", "05847", "05848", "05849", "05850", "05851", "05853", "05857", "05858", "05859", "05860", "05861", "05862", "05863", "05866", "05871", "05868", "05872", "05873", "05902", "05903", "05904", "05905", "05906", "05907", "06001", "06002", "06010", "06013", "06016", "06018", "06031", "06019", "06020", "06021", "06022", "06023", "06037", "06024", "06025", "06026", "06078", "06027", "06028", "06029", "06066", "06032", "06033", "06035", "06039", "06042", "06043", "06050", "06057", "06098", "06058", "06059", "06060", "06061", "06062", "06063", "06064", "06065", "06067", "06068", "06069", "06070", "06071", "06072", "06073", "06074", "06076", "06077", "06079", "06082", "06084", "06085", "06088", "06096", "06089", "06092", "06090", "06093", "06095", "06101", "06114", "06110", "06106", "06111", "06117", "06118", "06103", "06107", "06108", "06109", "06112", "06120", "06226", "06231", "06248", "06232", "06233", "06234", "06235", "06237", "06238", "06268", "06239", "06241", "06242", "06243", "06244", "06255", "06247", "06249", "06250", "06254", "06260", "06256", "06258", "06259", "06262", "06263", "06264", "06266", "06281", "06277", "06278", "06279", "06280", "06320", "06330", "06331", "06332", "06333", "06334", "06360", "06335", "06339", "06336", "06338", "06340", "06349", "06350", "06351", "06353", "06354", "06355", "06357", "06385", "06359", "06370", "06382", "06371", "06372", "06373", "06374", "06375", "06376", "06377", "06379", "06378", "06380", "06383", "06384", "06387", "06388", "06390", "06401", "06403", "06404", "06405", "06409", "06410", "06492", "06412", "06413", "06414", "06415", "06416", "06417", "06418", "06419", "06422", "06423", "06424", "06426", "06437", "06438", "06439", "06440", "06441", "06442", "06443", "06444", "06447", "06450", "06455", "06456", "06457", "06460", "06467", "06468", "06469", "06470", "06471", "06472", "06473", "06475", "06477", "06483", "06478", "06479", "06480", "06481", "06484", "06488", "06489", "06498", "06511", "06512", "06513", "06514", "06515", "06516", "06517", "06518", "06519", "06602", "06610", "06608", "06611", "06612", "06614", "06701", "06703", "06704", "06705", "06712", "06716", "06750", "06751", "06752", "06753", "06754", "06755", "06756", "06757", "06787", "06759", "06762", "06770", "06776", "06794", "06777", "06779", "06795", "06781", "06782", "06783", "06784", "06785", "06786", "06790", "06791", "06793", "06796", "06798", "06801", "06804", "06807", "06810", "06812", "06820", "06907", "06824", "06825", "06829", "06831", "06830", "06838", "06840", "06854", "06850", "06853", "06870", "06875", "06876", "06877", "06878", "06851", "06880", "06883", "06890", "06896", "06897", "06910", "06901", "06905", "06906", "06902", "07001", "07002", "07003", "07004", "07006", "07005", "07008", "07009", "07010", "07011", "07012", "07014", "07016", "07018", "07017", "07020", "07021", "07022", "07023", "07024", "07632", "07026", "07027", "07028", "07029", "07030", "07032", "07031", "07033", "07034", "07035", "07036", "07039", "07040", "07083", "07041", "07042", "07043", "07044", "07045", "07046", "07054", "07047", "07050", "07052", "07055", "07057", "07058", "07059", "07060", "07062", "07063", "07064", "07095", "07065", "07066", "07067", "07068", "07069", "07070", "07071", "07072", "07073", "07075", "07076", "07077", "07078", "07079", "07080", "07081", "07082", "07087", "07086", "07088", "07090", "07092", "07093", "07094", "07102", "07103", "07109", "07104", "07105", "07106", "07107", "07110", "07114", "07208", "07201", "07202", "07203", "07204", "07205", "07302", "07304", "07305", "07306", "07307", "07401", "07430", "07403", "07405", "07470", "07407", "07410", "07416", "07417", "07418", "07462", "07419", "07420", "07421", "07422", "07423", "07424", "07428", "07432", "07435", "07438", "07436", "07439", "07440", "07442", "07444", "07446", "07450", "07452", "07456", "07457", "07458", "07460", "07461", "07463", "07465", "07480", "07481", "07510", "07512", "07503", "07506", "07508", "07513", "07606", "07601", "07603", "07604", "07605", "07607", "07620", "07621", "07624", "07626", "07627", "07628", "07630", "07676", "07631", "07640", "07641", "07642", "07643", "07644", "07663", "07645", "07646", "07647", "07648", "07649", "07652", "07650", "07657", "07656", "07660", "07661", "07662", "07666", "07670", "07675", "07677", "07701", "07702", "07704", "07710", "07711", "07712", "07716", "07717", "07718", "07719", "07720", "07721", "07747", "07722", "07728", "07723", "07724", "07726", "07727", "07731", "07730", "07732", "07760", "07733", "07734", "07735", "07737", "07738", "07739", "07740", "07746", "07748", "07750", "07751", "07752", "07753", "07755", "07756", "07757", "07758", "07762", "07763", "07764", "07765", "07801", "07820", "07821", "07822", "07826", "07823", "07825", "07827", "07828", "07830", "07882", "07832", "07833", "07834", "07836", "07837", "07838", "07840", "07839", "07842", "07843", "07844", "07845", "07847", "07876", "07871", "07849", "07850", "07851", "07852", "07853", "07855", "07856", "07857", "07860", "07863", "07865", "07866", "07870", "07874", "07875", "07877", "07878", "07879", "07880", "07885", "07901", "07920", "07921", "07922", "07924", "07926", "07927", "07950", "07928", "07930", "07931", "07932", "07933", "07934", "07935", "07936", "07938", "07939", "07940", "07945", "07946", "07960", "07961", "07970", "07974", "07976", "07977", "07978", "07979", "07980", "08001", "08034", "08002", "08003", "08004", "08005", "08006", "08007", "08096", "08008", "08009", "08010", "08077", "08011", "08012", "08014", "08015", "08016", "08018", "08019", "08088", "08020", "08056", "08021", "08022", "08023", "08062", "08026", "08043", "08027", "08028", "08094", "08029", "08030", "08104", "08032", "08033", "08035", "08036", "08054", "08037", "08038", "08039", "08041", "08042", "08045", "08046", "08048", "08049", "08084", "08050", "08051", "08080", "08052", "08053", "08055", "08057", "08059", "08060", "08061", "08063", "08064", "08065", "08066", "08067", "08085", "08068", "08069", "08070", "08071", "08072", "08073", "08074", "08075", "08078", "08079", "08081", "08083", "08086", "08087", "08089", "08090", "08091", "08092", "08093", "08318", "08098", "08031", "08102", "08105", "08106", "08107", "08108", "08109", "08110", "08201", "08234", "08202", "08210", "08203", "08204", "08212", "08213", "08214", "08215", "08217", "08219", "08220", "08221", "08244", "08223", "08224", "08225", "08226", "08230", "08243", "08231", "08232", "08240", "08242", "08245", "08246", "08247", "08248", "08250", "08251", "08252", "08260", "08270", "08302", "08310", "08360", "08311", "08312", "08313", "08314", "08315", "08316", "08317", "08319", "08330", "08320", "08321", "08322", "08323", "08324", "08326", "08327", "08328", "08329", "08332", "08340", "08341", "08342", "08343", "08344", "08345", "08346", "08347", "08348", "08349", "08350", "08352", "08353", "08402", "08406", "08401", "08501", "08620", "08502", "08504", "08505", "08510", "08511", "08512", "08520", "08514", "08515", "08518", "08525", "08534", "08527", "08528", "08530", "08551", "08533", "08535", "08536", "08540", "08542", "08550", "08553", "08554", "08555", "08556", "08559", "08558", "08560", "08561", "08562", "08608", "08610", "08619", "08650", "08638", "08628", "08629", "08640", "08641", "08648", "08701", "08720", "08721", "08722", "08723", "08730", "08736", "08731", "08732", "08733", "08734", "08735", "08738", "08739", "08740", "08741", "08742", "08750", "08751", "08753", "08752", "08757", "08758", "08759", "08801", "08802", "08886", "08803", "08804", "08865", "08805", "08899", "08807", "08808", "08809", "08810", "08812", "08816", "08817", "08837", "08821", "08822", "08824", "08825", "08826", "08827", "08828", "08831", "08829", "08830", "08832", "08833", "08848", "08835", "08844", "08836", "08840", "08846", "08850", "08852", "08853", "08854", "08857", "08858", "08859", "08861", "08863", "08867", "08868", "08869", "08870", "08872", "08873", "08876", "08879", "08880", "08882", "08884", "08885", "08887", "08888", "08889", "08902", "08901", "08904", "10001", "10002", "10003", "10007", "10009", "10010", "10011", "10014", "10013", "10016", "10017", "10018", "10019", "10036", "10075", "10021", "10022", "10023", "10024", "10025", "10027", "10026", "10028", "10029", "10030", "10031", "10037", "10032", "10040", "10033", "10034", "10035", "10039", "10044", "10128", "10020", "10038", "10301", "10302", "10314", "10303", "10304", "10305", "10306", "10307", "10312", "10308", "10309", "10310", "10451", "10452", "10453", "10454", "10455", "10456", "10457", "10458", "10459", "10460", "10461", "10462", "10463", "10464", "10465", "10466", "10467", "10468", "10469", "10470", "10471", "10472", "10473", "10474", "10475", "10501", "10502", "10503", "10504", "10541", "10598", "10506", "10507", "10509", "10510", "10511", "10512", "10514", "10516", "10547", "10517", "10518", "10590", "10519", "10520", "10522", "10523", "10524", "10526", "10528", "10583", "10532", "10533", "10535", "10536", "10537", "10588", "10538", "10540", "10542", "10543", "10545", "10546", "10548", "10549", "10550", "10552", "10560", "10562", "10566", "10570", "10573", "10576", "10577", "10578", "10579", "10580", "10587", "10589", "10591", "10594", "10595", "10596", "10597", "10606", "10601", "10603", "10605", "10701", "10704", "10705", "10706", "10707", "10708", "10709", "10710", "10801", "10803", "10804", "10901", "10975", "10911", "10925", "10913", "10914", "10915", "10916", "10917", "10918", "10919", "10920", "10921", "10922", "10923", "10924", "10926", "10927", "10928", "10930", "10931", "10932", "10933", "10940", "10941", "10950", "10952", "10953", "10954", "10956", "10958", "10959", "10960", "10962", "10963", "10964", "10965", "10968", "10983", "10969", "10970", "10973", "10974", "10976", "10977", "10979", "10980", "10981", "10982", "10984", "10985", "10986", "10987", "10988", "10989", "10990", "10992", "10993", "10994", "10996", "10998", "11001", "11003", "11004", "11010", "11023", "11021", "11030", "11040", "11050", "11691", "11096", "11101", "11102", "11103", "11104", "11105", "11106", "11201", "11203", "11204", "11206", "11205", "11207", "11208", "11209", "11210", "11211", "11212", "11213", "11214", "11215", "11216", "11217", "11238", "11218", "11219", "11220", "11221", "11222", "11223", "11224", "11225", "11226", "11228", "11229", "11230", "11231", "11232", "11233", "11234", "11235", "11236", "11237", "11355", "11354", "11356", "11357", "11358", "11360", "11361", "11362", "11364", "11365", "11366", "11367", "11368", "11373", "11369", "11370", "11372", "11374", "11375", "11377", "11378", "11379", "11385", "11411", "11412", "11413", "11414", "11415", "11256", "11417", "11418", "11419", "11420", "11421", "11422", "11423", "11424", "11426", "11428", "11430", "11432", "11434", "11435", "11501", "11507", "11509", "11510", "11514", "11590", "11516", "11518", "11520", "11530", "11542", "11545", "11547", "11548", "11550", "11552", "11553", "11554", "11557", "11558", "11559", "11560", "11561", "11563", "11565", "11566", "11568", "11569", "11570", "11572", "11575", "11576", "11577", "11579", "11580", "11596", "11598", "11692", "11693", "11694", "11701", "11702", "11704", "11703", "11705", "11706", "11709", "11710", "11713", "11714", "11715", "11716", "11717", "11718", "11719", "11720", "11721", "11746", "11722", "11724", "11743", "11725", "11726", "11727", "11729", "11730", "11731", "11732", "11733", "11735", "11738", "11739", "11740", "11741", "11742", "11747", "11751", "11752", "11753", "11801", "11754", "11755", "11756", "11757", "11758", "11762", "11763", "11764", "11765", "11766", "11767", "11768", "11769", "11770", "11771", "11772", "11776", "11777", "11778", "11779", "11780", "11782", "11783", "11784", "11786", "11787", "11788", "11789", "11790", "11791", "11792", "11793", "11795", "11796", "11797", "11798", "11803", "11804", "11901", "11930", "11931", "11932", "11933", "11934", "11935", "11937", "11939", "11940", "11941", "11942", "11944", "11946", "11947", "11948", "11949", "11950", "11951", "11952", "11953", "11954", "11955", "11956", "11957", "11958", "11971", "11959", "11960", "11961", "11962", "11963", "11964", "11965", "11967", "11968", "11970", "11972", "11973", "11975", "11976", "11977", "11978", "11980", "12007", "12148", "12009", "12010", "12015", "12017", "12018", "12027", "12020", "12022", "12023", "12062", "12025", "12057", "12029", "13459", "12032", "12033", "12035", "12036", "12037", "12040", "12041", "12051", "12043", "12045", "12046", "12047", "12050", "12052", "12053", "12054", "12056", "12058", "12059", "12060", "12061", "12063", "12064", "12065", "12066", "12067", "12068", "12070", "12071", "12072", "12073", "12074", "12075", "12076", "12077", "12078", "12082", "12083", "12084", "12085", "12086", "12087", "12089", "12090", "12092", "12093", "12094", "12095", "12106", "12108", "12110", "12115", "12116", "12117", "12118", "12120", "12121", "12122", "12123", "12124", "12125", "12130", "12131", "12132", "12133", "12134", "12136", "12137", "12138", "12139", "12140", "12143", "12144", "12147", "12149", "12150", "12151", "12153", "12154", "12155", "12156", "12157", "12158", "12159", "12160", "12164", "12165", "12166", "12167", "12168", "12170", "12172", "12173", "12174", "12175", "12177", "12180", "12182", "12188", "12183", "12184", "12185", "12186", "12187", "12189", "12190", "12193", "12194", "12196", "12197", "12198", "12207", "12288", "12203", "12211", "12205", "12206", "12208", "12210", "12224", "12305", "12302", "12303", "12309", "12401", "12404", "12405", "12406", "12455", "12407", "12409", "12498", "12410", "12411", "12412", "12413", "12414", "12416", "12417", "12418", "12419", "12420", "12421", "12423", "12485", "12427", "12428", "12429", "12430", "12431", "12432", "12434", "12435", "12436", "12438", "12439", "12496", "12440", "12472", "12465", "12442", "12443", "12444", "12446", "12448", "12449", "12450", "12451", "12452", "12453", "12454", "12456", "12457", "12458", "12459", "12460", "12461", "12463", "12464", "12466", "12468", "12469", "12471", "12473", "12474", "12475", "12477", "12480", "12481", "12482", "12483", "12484", "12486", "12487", "12489", "12490", "12491", "12528", "12494", "12495", "12501", "12592", "12502", "12516", "12503", "12506", "12508", "12555", "12510", "12512", "12513", "12514", "12545", "12515", "12517", "12518", "12520", "12521", "12522", "12523", "12571", "12524", "12525", "12548", "12526", "12527", "12529", "12530", "12531", "12533", "12540", "12534", "12537", "12538", "12541", "12542", "12543", "12544", "12546", "12547", "12549", "12550", "12553", "12561", "12563", "12564", "12565", "12566", "12567", "12568", "12569", "12603", "12570", "12572", "12574", "12575", "12577", "12578", "12580", "12581", "12582", "12583", "12584", "12585", "12586", "12588", "12589", "12590", "12594", "12601", "12701", "12719", "12732", "12720", "12786", "12721", "12790", "12722", "12723", "12724", "12725", "12726", "12729", "12733", "12779", "12734", "12754", "12767", "12737", "12738", "12740", "12741", "12742", "12743", "12745", "12746", "12747", "12788", "12748", "12749", "12750", "12751", "12752", "12758", "12759", "12760", "12762", "12763", "12789", "12764", "12765", "12766", "12768", "12769", "12770", "12771", "12775", "12776", "12778", "12780", "12781", "12783", "12784", "12785", "12787", "12791", "12792", "12801", "12804", "12808", "12809", "12810", "12811", "12812", "12814", "12815", "12816", "12817", "12819", "12887", "12820", "12821", "12822", "12823", "12824", "12827", "12828", "12831", "12832", "12833", "12834", "12835", "12836", "12837", "12838", "12839", "12841", "12842", "12843", "12844", "12845", "12846", "12847", "12848", "12849", "12850", "12851", "12852", "12853", "12854", "12855", "12856", "12857", "12883", "12859", "12860", "12861", "12862", "12863", "12865", "12866", "12870", "12871", "12872", "12873", "12874", "12878", "12884", "12885", "12886", "12901", "12910", "12912", "12913", "12914", "12920", "12916", "12917", "12918", "12919", "12921", "12973", "12923", "12926", "12927", "12928", "12929", "12930", "12932", "12933", "12934", "12935", "12936", "12937", "12939", "12941", "12942", "12943", "12944", "12945", "12946", "12950", "12952", "12953", "12956", "12957", "12958", "12960", "12961", "12962", "12964", "12965", "12966", "12967", "12969", "12970", "12972", "12974", "12975", "12976", "12983", "12978", "12979", "12980", "12981", "12985", "12986", "12987", "12989", "12992", "12993", "12996", "12997", "13020", "13021", "13022", "13026", "13027", "13028", "13029", "13041", "13030", "13031", "13209", "13032", "13033", "13034", "13035", "13036", "13037", "13040", "13042", "13043", "13044", "13045", "13051", "13052", "13053", "13163", "13057", "13060", "13061", "13062", "13063", "13064", "13065", "13066", "13068", "13069", "13071", "13072", "13073", "13074", "13076", "13077", "13078", "13080", "13081", "13082", "13083", "13084", "13087", "13088", "13090", "13092", "13093", "13101", "13102", "13103", "13104", "13108", "13110", "13111", "13112", "13113", "13114", "13115", "13116", "13117", "13118", "13152", "13205", "13120", "13121", "13122", "13123", "13124", "13126", "13131", "13132", "13134", "13135", "13136", "13137", "13138", "13139", "13140", "13141", "13142", "13143", "13144", "13145", "13601", "13146", "13147", "13148", "13153", "13154", "13155", "13156", "13157", "13158", "13159", "13160", "13162", "13164", "13165", "13166", "13167", "13201", "13218", "13217", "13206", "13211", "13220", "13214", "13215", "13235", "13261", "13301", "13302", "13303", "13304", "13504", "13305", "13308", "13309", "13402", "13343", "13313", "13314", "13315", "13316", "13317", "13318", "13319", "13320", "13321", "13322", "13323", "13324", "13325", "13326", "13327", "13328", "13329", "13331", "13332", "13408", "13335", "13337", "13338", "13339", "13340", "13346", "13348", "13350", "13352", "13353", "13354", "13355", "13357", "13360", "13439", "13363", "13364", "13365", "13367", "13368", "13403", "13404", "13416", "13407", "13409", "13410", "13411", "13413", "13417", "13420", "13421", "13424", "13425", "13426", "13428", "13431", "13433", "13435", "13436", "13437", "13438", "13440", "13441", "13452", "13454", "13455", "13456", "13457", "13460", "13461", "13464", "13468", "13469", "13470", "13471", "13472", "13473", "13475", "13476", "13477", "13478", "13479", "13480", "13483", "13484", "13485", "13486", "13488", "13489", "13490", "13491", "13492", "13493", "13494", "13495", "13502", "13501", "13602", "13605", "13606", "13607", "13608", "13611", "13612", "13613", "13614", "13615", "13616", "13617", "13618", "13619", "13620", "13621", "13622", "13623", "13624", "13625", "13626", "13628", "13630", "13632", "13634", "13635", "13636", "13637", "13638", "13639", "13640", "13641", "13642", "13643", "13645", "13646", "13647", "13648", "13649", "13650", "13651", "13652", "13654", "13655", "13656", "13658", "13659", "13660", "13667", "13661", "13662", "13664", "13665", "13666", "13668", "13669", "13672", "13673", "13674", "13676", "13678", "13679", "13680", "13681", "13682", "13683", "13684", "13685", "13690", "13691", "13693", "13694", "13695", "13696", "13697", "13730", "13731", "13732", "13733", "13838", "13812", "13736", "13737", "13738", "13753", "13740", "13743", "13745", "13902", "13746", "13747", "13748", "13749", "13750", "13751", "13754", "13755", "13756", "13757", "13801", "13760", "13774", "13775", "13776", "13862", "13778", "13780", "13782", "13783", "13784", "13786", "13787", "13788", "13790", "13794", "13795", "13796", "13797", "13802", "13803", "13804", "13806", "13807", "13808", "13809", "13811", "13813", "13814", "13815", "13820", "13825", "13827", "13830", "13832", "13833", "13834", "13835", "13839", "13841", "13843", "13844", "13847", "13848", "13849", "13850", "13856", "13859", "13860", "13861", "13863", "13864", "13865", "13903", "14001", "14004", "14005", "14006", "14008", "14108", "14009", "14010", "14011", "14012", "14013", "14020", "14024", "14025", "14043", "14026", "14027", "14029", "14030", "14031", "14032", "14033", "14034", "14035", "14036", "14039", "14040", "14041", "14070", "14042", "14047", "14048", "14051", "14052", "14143", "14055", "14141", "14056", "14057", "14125", "14059", "14060", "14062", "14063", "14065", "14066", "14067", "14068", "14069", "14072", "14075", "14080", "14081", "14136", "14082", "14083", "14085", "14086", "14091", "14092", "14094", "14098", "14101", "14102", "14103", "14105", "14107", "14109", "14110", "14111", "14112", "14113", "14145", "14120", "14126", "14127", "14129", "14130", "14131", "14304", "14132", "14134", "14135", "14138", "14139", "14140", "14150", "14167", "14168", "14169", "14170", "14171", "14172", "14173", "14174", "14202", "14203", "14240", "14207", "14215", "14212", "14213", "14217", "14218", "14220", "14219", "14221", "14223", "14224", "14225", "14226", "14301", "14305", "14410", "14411", "14413", "14414", "14415", "14416", "14478", "14420", "14422", "14511", "14546", "14424", "14425", "14427", "14530", "14428", "14429", "14432", "14433", "14435", "14437", "14441", "14469", "14445", "14589", "14450", "14452", "14453", "14454", "14456", "14461", "14462", "14463", "14464", "14466", "14467", "14468", "14470", "14471", "14472", "14475", "14476", "14477", "14480", "14481", "14510", "14482", "14485", "14487", "14489", "14502", "14504", "14505", "14506", "14534", "14507", "14508", "14512", "14513", "14514", "14515", "14516", "14517", "14532", "14519", "14520", "14521", "14522", "14525", "14526", "14527", "14529", "14533", "14536", "14537", "14538", "14539", "14541", "14542", "14543", "14544", "14547", "14548", "14549", "14550", "14551", "14555", "14556", "14557", "14559", "14560", "14572", "14561", "14563", "14564", "14568", "14569", "14571", "14580", "14585", "14586", "14588", "14590", "14591", "14592", "14692", "14603", "14606", "14609", "14610", "14625", "14624", "14612", "14613", "14614", "14615", "14621", "14618", "14619", "14626", "14701", "14706", "14707", "14715", "14709", "14710", "14711", "14712", "14714", "14716", "14717", "14718", "14719", "14720", "14721", "14722", "14723", "14724", "14726", "14772", "14727", "14728", "14757", "14729", "14731", "14732", "14733", "14735", "14736", "14737", "14738", "14739", "14740", "14741", "14742", "14743", "14744", "14745", "14747", "14748", "14750", "14752", "14753", "14754", "14755", "14760", "14766", "14767", "14769", "14770", "14774", "14775", "14777", "14778", "14779", "14781", "14782", "14783", "14784", "14785", "14786", "14787", "14788", "14801", "14802", "14803", "14804", "14805", "14901", "14806", "14807", "14808", "14809", "14810", "14812", "14813", "14814", "14887", "14816", "14817", "14818", "14820", "14821", "14822", "14823", "14843", "14867", "14825", "14892", "14826", "14827", "14830", "14836", "14837", "14838", "14839", "14840", "14841", "14842", "14845", "14846", "14847", "14850", "14851", "14854", "14855", "14856", "14857", "14858", "14859", "14860", "14861", "14863", "14864", "14865", "14869", "14870", "14871", "14872", "14873", "14874", "14876", "14877", "14878", "14879", "14880", "14895", "14881", "14882", "14883", "14884", "14885", "14886", "14889", "14891", "14893", "14894", "14897", "14903", "14904", "15001", "15003", "15004", "15005", "15006", "15007", "15009", "15010", "15012", "15065", "15014", "15090", "15015", "15017", "15018", "15019", "15021", "15020", "15022", "15024", "15025", "15026", "15074", "15027", "15028", "15068", "15030", "15031", "15032", "15033", "15062", "15034", "15134", "15137", "15035", "15037", "15038", "15042", "15043", "15050", "15044", "15045", "15236", "15046", "15047", "15049", "15051", "15052", "15059", "15053", "15054", "15055", "15056", "15057", "15060", "15061", "15063", "15064", "15066", "15067", "15071", "15072", "15075", "15076", "15077", "15078", "15081", "15082", "15083", "15089", "15084", "15085", "15087", "15088", "15091", "15095", "15101", "15102", "15104", "15106", "15205", "15108", "15110", "15112", "15116", "15120", "15122", "15126", "15127", "15129", "15135", "15136", "15139", "15147", "15140", "15146", "15142", "15143", "15144", "15145", "15148", "15201", "15224", "15290", "15233", "15203", "15210", "15206", "15207", "15237", "15209", "15211", "15212", "15213", "15215", "15216", "15217", "15218", "15219", "15220", "15235", "15222", "15223", "15226", "15234", "15227", "15229", "15238", "15239", "15241", "15243", "15244", "15301", "15310", "15312", "15313", "15314", "15315", "15316", "15317", "15320", "15321", "15322", "15323", "15324", "15325", "15327", "15329", "15330", "15331", "15332", "15333", "15370", "15334", "15336", "15337", "15338", "15340", "15341", "15342", "15344", "15346", "15347", "15348", "15349", "15350", "15351", "15352", "15353", "15357", "15358", "15359", "15360", "15362", "15363", "15364", "15365", "15366", "15367", "15368", "15376", "15377", "15378", "15379", "15380", "15401", "15411", "15412", "15413", "15415", "15416", "15417", "15419", "15420", "15421", "15422", "15423", "15424", "15425", "15427", "15428", "15430", "15431", "15432", "15433", "15477", "15435", "15436", "15437", "15438", "15474", "15440", "15442", "15443", "15444", "15445", "15446", "15447", "15448", "15449", "15450", "15454", "15455", "15456", "15458", "15459", "15460", "15461", "15462", "15463", "15469", "15464", "15465", "15466", "15468", "15470", "15472", "15473", "15475", "15476", "15478", "15479", "15480", "15482", "15483", "15484", "15486", "15488", "15489", "15490", "15501", "15520", "15521", "15522", "15530", "15531", "15532", "15533", "15534", "15550", "15535", "15536", "15537", "15538", "15539", "15540", "15563", "15541", "15542", "15544", "15545", "15547", "15551", "15552", "15553", "15554", "15557", "15558", "15560", "15561", "15562", "15601", "15610", "15622", "15611", "15612", "15613", "15642", "15615", "15616", "15617", "15618", "15619", "15620", "15650", "15623", "15624", "15625", "15626", "15627", "15628", "15629", "15631", "15668", "15633", "15634", "15635", "15636", "15637", "15638", "15639", "15640", "15641", "15656", "15644", "15646", "15647", "15655", "15658", "15661", "15662", "15663", "15664", "15665", "15666", "15670", "15671", "15672", "15673", "15674", "15675", "15676", "15678", "15679", "15680", "15681", "15682", "15683", "15684", "15685", "15686", "15687", "15688", "15689", "15690", "15692", "15693", "15695", "15696", "15697", "15698", "15701", "15710", "15711", "15712", "15775", "15714", "15715", "15716", "15717", "15720", "15724", "15722", "15732", "15725", "15727", "15728", "15729", "15748", "15733", "15734", "15736", "15737", "15738", "15741", "15742", "15744", "15745", "15746", "15747", "15752", "15753", "15754", "15756", "15757", "15759", "15762", "15765", "15767", "15771", "15772", "15773", "15774", "15777", "15778", "15779", "15781", "15801", "15821", "15823", "15824", "15825", "15827", "15860", "15829", "15846", "15832", "15834", "15840", "15841", "15845", "15847", "15848", "15849", "15851", "15853", "15856", "15857", "15861", "15863", "15864", "15865", "15868", "15870", "15901", "15904", "15920", "15955", "15922", "15923", "15924", "15925", "15963", "15926", "15927", "15928", "15929", "15930", "15931", "15934", "15935", "15936", "15937", "15946", "15938", "15940", "15942", "15943", "15944", "15948", "15949", "15951", "15952", "15954", "15956", "15958", "15959", "15960", "15961", "15962", "16001", "16020", "16022", "16056", "16023", "16024", "16025", "16027", "16028", "16029", "16030", "16033", "16034", "16035", "16036", "16063", "16038", "16041", "16045", "16046", "16048", "16049", "16050", "16051", "16108", "16052", "16053", "16054", "16055", "16057", "16058", "16059", "16061", "16066", "16101", "16105", "16110", "16111", "16112", "16113", "16114", "16115", "16116", "16117", "16120", "16146", "16121", "16124", "16125", "16127", "16130", "16131", "16132", "16133", "16137", "16134", "16136", "16140", "16141", "16142", "16143", "16145", "16148", "16150", "16151", "16153", "16154", "16155", "16156", "16157", "16159", "16160", "16161", "16201", "16210", "16211", "16212", "16255", "16214", "16217", "16262", "16218", "16220", "16222", "16223", "16242", "16224", "16258", "16226", "16229", "16230", "16232", "16233", "16234", "16235", "16236", "16238", "16239", "16240", "16244", "16245", "16246", "16248", "16249", "16250", "16254", "16256", "16259", "16263", "16301", "16311", "16350", "16313", "16314", "16316", "16317", "16346", "16322", "16323", "16326", "16327", "16329", "16331", "16361", "16333", "16334", "16335", "16340", "16341", "16342", "16343", "16344", "16345", "16347", "16351", "16352", "16353", "16354", "16360", "16362", "16364", "16365", "16371", "16372", "16373", "16374", "16375", "16401", "16407", "16403", "16404", "16405", "16406", "16410", "16411", "16417", "16412", "16413", "16415", "16416", "16420", "16421", "16515", "16422", "16424", "16426", "16427", "16428", "16433", "16434", "16435", "16436", "16438", "16440", "16441", "16442", "16443", "16506", "16501", "16601", "16611", "16613", "16681", "16617", "16619", "16620", "16621", "16622", "16623", "16624", "16625", "16627", "16630", "16631", "16633", "16634", "16635", "16636", "16637", "16639", "16640", "16641", "16644", "16646", "16647", "16648", "16650", "16651", "16652", "16655", "16656", "16657", "16660", "16662", "16663", "16664", "16665", "16666", "16667", "16668", "16669", "16672", "16673", "16674", "16678", "16679", "16680", "16683", "16684", "16686", "16689", "16691", "16692", "16693", "16694", "16701", "16720", "16724", "16725", "16726", "16727", "16729", "16730", "16731", "16732", "16740", "16734", "16735", "16738", "16743", "16744", "16745", "16746", "16748", "16749", "16750", "16801", "16820", "16821", "16822", "16823", "16881", "16826", "16827", "16828", "16829", "16830", "16832", "16833", "16834", "16835", "16836", "16838", "16840", "16841", "16843", "16870", "16844", "16845", "16847", "16848", "16849", "16851", "16852", "16853", "16854", "16855", "16856", "16858", "16874", "16861", "16863", "16865", "16866", "16868", "16872", "16873", "16875", "16876", "16877", "16878", "16879", "16882", "16901", "16947", "16911", "16912", "16933", "16914", "16915", "16917", "16920", "16921", "16922", "16923", "16925", "16926", "16950", "16928", "16929", "16930", "16932", "16935", "16936", "16937", "16938", "16939", "16940", "16942", "16943", "16945", "16946", "16948", "17011", "17002", "17004", "17003", "17005", "17006", "17047", "17007", "17013", "17009", "17010", "17049", "17016", "17030", "17061", "17018", "17019", "17020", "17021", "17022", "17023", "17024", "17025", "17026", "17027", "17028", "17029", "17032", "17033", "17034", "17057", "17082", "17036", "17037", "17038", "17039", "17040", "17041", "17042", "17043", "17044", "17045", "17048", "17055", "17051", "17052", "17053", "17054", "17056", "17059", "17060", "17062", "17063", "17064", "17065", "17066", "17067", "17068", "17069", "17070", "17072", "17073", "17074", "17075", "17076", "17078", "17080", "17081", "17083", "17084", "17085", "17086", "17087", "17088", "17090", "17094", "17097", "17098", "17099", "17110", "17111", "17106", "17108", "17112", "17113", "17201", "17210", "17267", "17238", "17213", "17214", "17215", "17220", "17221", "17222", "17233", "17224", "17236", "17225", "17229", "17231", "17232", "17235", "17237", "17240", "17241", "17243", "17244", "17257", "17246", "17247", "17249", "17250", "17251", "17252", "17253", "17254", "17255", "17256", "17260", "17261", "17262", "17263", "17264", "17265", "17266", "17268", "17271", "17272", "17301", "17309", "17402", "17303", "17304", "17306", "17307", "17310", "17311", "17312", "17313", "17314", "17315", "17404", "17316", "17317", "17318", "17319", "17320", "17321", "17322", "17323", "17325", "17327", "17329", "17331", "17339", "17340", "17342", "17343", "17344", "17345", "17347", "17349", "17350", "17352", "17355", "17356", "17358", "17360", "17361", "17362", "17363", "17364", "17365", "17366", "17368", "17370", "17371", "17372", "17401", "17407", "17501", "17522", "17502", "17503", "17504", "17576", "17505", "17506", "17507", "17508", "17509", "17512", "17516", "17517", "17557", "17519", "17520", "17521", "17527", "17528", "17529", "17532", "17533", "17534", "17535", "17536", "17537", "17538", "17540", "17543", "17545", "17547", "17550", "17551", "17552", "17554", "17555", "17560", "17566", "17562", "17563", "17564", "17565", "17567", "17568", "17569", "17570", "17572", "17575", "17578", "17579", "17580", "17581", "17582", "17584", "17585", "17601", "17604", "17603", "17701", "17702", "17720", "17721", "17740", "17724", "17726", "17728", "17764", "17729", "17730", "17731", "17735", "17737", "17742", "17744", "17745", "17747", "17748", "17749", "17750", "17751", "17752", "17754", "17756", "17758", "17760", "17762", "17763", "17765", "17768", "17771", "17772", "17774", "17776", "17777", "17779", "17801", "17886", "17810", "17812", "17841", "17813", "17842", "17814", "17815", "17820", "17821", "17872", "17823", "17824", "17870", "17827", "17829", "17830", "17831", "17832", "17833", "17834", "17835", "17837", "17851", "17844", "17845", "17846", "17847", "17850", "17853", "17855", "17857", "17858", "17859", "17860", "17861", "17862", "17864", "17865", "17868", "17876", "17881", "17882", "17884", "17885", "17887", "17888", "17889", "17901", "17920", "17921", "17922", "17923", "17929", "17930", "17931", "17933", "17935", "17936", "17938", "17983", "17943", "17944", "17945", "17946", "17948", "17951", "17952", "17953", "17954", "17959", "17960", "17961", "17963", "17964", "17965", "17967", "17968", "17970", "17972", "17976", "17978", "17979", "17980", "17981", "17982", "17985", "18017", "18011", "18062", "18012", "18013", "18014", "18015", "18016", "18020", "18109", "18018", "18030", "18031", "18034", "18035", "18036", "18037", "18071", "18038", "18039", "18045", "18041", "18046", "18049", "18051", "18052", "18053", "18054", "18055", "18056", "18058", "18067", "18059", "18060", "18063", "18064", "18065", "18066", "18068", "18069", "18070", "18072", "18076", "18074", "18077", "18078", "18079", "18080", "18081", "18083", "18084", "18085", "18088", "18087", "18091", "18101", "18106", "18201", "18210", "18211", "18235", "18212", "18252", "18214", "18216", "18218", "18232", "18219", "18220", "18221", "18222", "18223", "18224", "18225", "18229", "18230", "18231", "18234", "18237", "18239", "18240", "18241", "18242", "18244", "18245", "18246", "18247", "18248", "18249", "18250", "18251", "18254", "18255", "18256", "18301", "18320", "18321", "18322", "18323", "18324", "18325", "18326", "18327", "18328", "18330", "18331", "18332", "18333", "18346", "18334", "18335", "18336", "18337", "18340", "18343", "18344", "18347", "18370", "18350", "18351", "18352", "18353", "18354", "18355", "18372", "18356", "18357", "18360", "18403", "18405", "18407", "18410", "18411", "18413", "18414", "18415", "18444", "18417", "18419", "18420", "18421", "18424", "18425", "18426", "18427", "18428", "18431", "18433", "18447", "18434", "18435", "18436", "18437", "18439", "18440", "18446", "18443", "18445", "18451", "18464", "18452", "18454", "18456", "18457", "18458", "18459", "18462", "18847", "18463", "18465", "18466", "18469", "18470", "18471", "18472", "18473", "18503", "18505", "18504", "18517", "18512", "18602", "18603", "18610", "18611", "18612", "18614", "18640", "18615", "18616", "18634", "18617", "18618", "18619", "18651", "18621", "18655", "18622", "18623", "18624", "18625", "18626", "18627", "18628", "18629", "18630", "18631", "18632", "18635", "18642", "18643", "18644", "18653", "18656", "18657", "18660", "18661", "18701", "18704", "18705", "18707", "18708", "18709", "18801", "18840", "18810", "18812", "18813", "18814", "18816", "18817", "18818", "18821", "18822", "18826", "18824", "18825", "18828", "18829", "18830", "18848", "18831", "18832", "18833", "18834", "18837", "18842", "18843", "18844", "18845", "18853", "18846", "18850", "18851", "18854", "18901", "18910", "18911", "18912", "18913", "18914", "18915", "18917", "18918", "18920", "18921", "18922", "18923", "18925", "18927", "18928", "18929", "18930", "18931", "18932", "18950", "18934", "18935", "18936", "18938", "18940", "18942", "18943", "18944", "18946", "18947", "18949", "18951", "18953", "18954", "18966", "18955", "18956", "18957", "18958", "18960", "18962", "18963", "18969", "18968", "18970", "18971", "18972", "18974", "18976", "18977", "18979", "18980", "18981", "19001", "19002", "19003", "19004", "19006", "19007", "19008", "19009", "19010", "19399", "19027", "19012", "19013", "19014", "19015", "19017", "19018", "19020", "19021", "19079", "19023", "19034", "19026", "19028", "19074", "19029", "19030", "19055", "19031", "19032", "19033", "19036", "19035", "19063", "19038", "19039", "19040", "19041", "19043", "19044", "19046", "19047", "19050", "19052", "19053", "19061", "19064", "19066", "19067", "19070", "19072", "19073", "19075", "19076", "19078", "19081", "19082", "19083", "19085", "19086", "19087", "19090", "19094", "19095", "19096", "19104", "19102", "19103", "19105", "19110", "19111", "19145", "19154", "19115", "19116", "19118", "19144", "19119", "19140", "19120", "19132", "19122", "19124", "19125", "19141", "19127", "19128", "19129", "19130", "19131", "19133", "19134", "19135", "19136", "19137", "19138", "19139", "19153", "19143", "19146", "19147", "19148", "19149", "19151", "19176", "19301", "19310", "19311", "19312", "19316", "19317", "19390", "19319", "19320", "19330", "19342", "19333", "19335", "19341", "19343", "19344", "19346", "19347", "19348", "19350", "19351", "19352", "19354", "19355", "19357", "19358", "19362", "19363", "19365", "19366", "19367", "19369", "19372", "19373", "19374", "19375", "19376", "19380", "19395", "19428", "19403", "19401", "19405", "19406", "19407", "19409", "19421", "19422", "19474", "19425", "19426", "19430", "19432", "19435", "19454", "19477", "19437", "19438", "19440", "19442", "19443", "19444", "19446", "19450", "19456", "19457", "19460", "19462", "19464", "19468", "19470", "19472", "19473", "19475", "19492", "19480", "19481", "19486", "19490", "19501", "19503", "19504", "19505", "19506", "19507", "19508", "19510", "19511", "19512", "19516", "19518", "19520", "19522", "19523", "19525", "19526", "19529", "19530", "19533", "19534", "19547", "19536", "19538", "19539", "19540", "19541", "19543", "19544", "19545", "19548", "19549", "19550", "19551", "19554", "19555", "19559", "19560", "19562", "19564", "19565", "19567", "19612", "19606", "19607", "19608", "19610", "19701", "19703", "19809", "19706", "19707", "19708", "19709", "19710", "19711", "19720", "19730", "19731", "19732", "19733", "19734", "19736", "19801", "19803", "19810", "19804", "19805", "19807", "19808", "19904", "19902", "19930", "19945", "19931", "19956", "19933", "19973", "19934", "19936", "19938", "19939", "19940", "19941", "19947", "19943", "19946", "19950", "19951", "19952", "19953", "19954", "19963", "19955", "19958", "19971", "19960", "19961", "19962", "21649", "19966", "19968", "19969", "19975", "19977", "19979", "19980", "20001", "20018", "20002", "20003", "20024", "20009", "20037", "20007", "20016", "20008", "20010", "20066", "20011", "20015", "20017", "20020", "20748", "20019", "20032", "20036", "20006", "20166", "20005", "20004", "20120", "20105", "20106", "20110", "20111", "20115", "20117", "20136", "20119", "20124", "20128", "20175", "20129", "20131", "20132", "20135", "20155", "20137", "20138", "20139", "20140", "20141", "20143", "20144", "20101", "20148", "20151", "20158", "20160", "20164", "20165", "20169", "20170", "20171", "20178", "20180", "20181", "20184", "20187", "20186", "20190", "20197", "20198", "20602", "20603", "20606", "20607", "20637", "20609", "20610", "20632", "20612", "20613", "20615", "20616", "20617", "20618", "20619", "20620", "20621", "20622", "20623", "20624", "20625", "20626", "20627", "20628", "20634", "20636", "20639", "20640", "20664", "20646", "20650", "20653", "20656", "20657", "20658", "20659", "20660", "20661", "20662", "20667", "20670", "20674", "20675", "20676", "20677", "20678", "20680", "20684", "20685", "20686", "20688", "20692", "20693", "20701", "20706", "20705", "20707", "20708", "20782", "20711", "20714", "20715", "20716", "20720", "20722", "20743", "20732", "20733", "20735", "20736", "20737", "20740", "20744", "20745", "20746", "20747", "20751", "20754", "20755", "20758", "20759", "20763", "20764", "20765", "20770", "20769", "20772", "20774", "20776", "20777", "20779", "20781", "20784", "20785", "20783", "20790", "20794", "20812", "20817", "20815", "20818", "20832", "20833", "20837", "20838", "20841", "20874", "20842", "20852", "20851", "20850", "20854", "20855", "20861", "20860", "20866", "20868", "20871", "20872", "20877", "20878", "20886", "20880", "20882", "20895", "20896", "20898", "20904", "20902", "20906", "20910", "20901", "20912", "21001", "21005", "21009", "21010", "21012", "21401", "21013", "21014", "21017", "21018", "21022", "21023", "21027", "21028", "21029", "21030", "21032", "21034", "21035", "21036", "21037", "21040", "21043", "21042", "21044", "21045", "21047", "21048", "21157", "21050", "21051", "21222", "21053", "21120", "21054", "21056", "21061", "21071", "21074", "21075", "21076", "21078", "21082", "21084", "21085", "21087", "21090", "21093", "21102", "21133", "21105", "21106", "21108", "21111", "21113", "21114", "21117", "21146", "21122", "21236", "21128", "21130", "21131", "21132", "21154", "21136", "21139", "21140", "21144", "21150", "21152", "21153", "21155", "21156", "21160", "21161", "21162", "21163", "21202", "21233", "21286", "21213", "21206", "21207", "21208", "21209", "21211", "21210", "21212", "21214", "21215", "21216", "21217", "21218", "21220", "21221", "21223", "21224", "21225", "21227", "21228", "21229", "21230", "21231", "21234", "21237", "21239", "21244", "21281", "21282", "21285", "21204", "21403", "21402", "21502", "21503", "21504", "21505", "21520", "21521", "21523", "21524", "21528", "21529", "21530", "21531", "21532", "21536", "21538", "21539", "21562", "21541", "21543", "21545", "21550", "21555", "21556", "21557", "21560", "21561", "21601", "21607", "21609", "21610", "21612", "21613", "21617", "21619", "21666", "21620", "21622", "21623", "21625", "21628", "21629", "21631", "21643", "21632", "21634", "21635", "21636", "21638", "21639", "21660", "21640", "21641", "21644", "21645", "21676", "21677", "21651", "21653", "21654", "21655", "21657", "21658", "21659", "21661", "21662", "21663", "21664", "21678", "21668", "21669", "21670", "21671", "21673", "21679", "21701", "21702", "21710", "21711", "21722", "21713", "21714", "21716", "21717", "21718", "21719", "21780", "21720", "21721", "21797", "21727", "21733", "21795", "21734", "21737", "21738", "21740", "21742", "21750", "21774", "21755", "21756", "21757", "21791", "21762", "21765", "21767", "21769", "21770", "21771", "21773", "21775", "21776", "21777", "21778", "21788", "21782", "21783", "21784", "21787", "21793", "21794", "21798", "21801", "21803", "21810", "21811", "21813", "21814", "21817", "21821", "21853", "21822", "21824", "21826", "21829", "21830", "21835", "21871", "21837", "21838", "21840", "21841", "21842", "21849", "21850", "21874", "21851", "21856", "21861", "21863", "21865", "21866", "21867", "21869", "21872", "21901", "21902", "21903", "21904", "21911", "21912", "21913", "21914", "21915", "21921", "21916", "21917", "21918", "21919", "21920", "22003", "22015", "22193", "22026", "22027", "22124", "22030", "22031", "22116", "22039", "22046", "22041", "22042", "22044", "22060", "22066", "22079", "22101", "22102", "22121", "22122", "22125", "22134", "22150", "22151", "22152", "22172", "22180", "22182", "22191", "22201", "22202", "22206", "22203", "22204", "22205", "22207", "22211", "22209", "22314", "22301", "22302", "22303", "22310", "22304", "22309", "22306", "22307", "22315", "22312", "22320", "22401", "22406", "22405", "22407", "22427", "22554", "22432", "22508", "22435", "22436", "22560", "22437", "22438", "22469", "22443", "22446", "22448", "22451", "22454", "22460", "22572", "22463", "22488", "22471", "22472", "22473", "22480", "22481", "22482", "22485", "22501", "22503", "22507", "22511", "22513", "22514", "22517", "22520", "22523", "22524", "22526", "22529", "22530", "22534", "22535", "22538", "22539", "22542", "22545", "22546", "22547", "22548", "22553", "22565", "22567", "22577", "22578", "22579", "22580", "22601", "22610", "22630", "22611", "22620", "22624", "22625", "22627", "22637", "22639", "22657", "22642", "22643", "22644", "22645", "22655", "22646", "22652", "22654", "22656", "22660", "22663", "22664", "22701", "22727", "22712", "22713", "22714", "22715", "22718", "22742", "22723", "22726", "22728", "22729", "22730", "22731", "22733", "22734", "22737", "22738", "22740", "22747", "22748", "22801", "22802", "22810", "22811", "22815", "22812", "22820", "22821", "22824", "22827", "22830", "22831", "22833", "22834", "22835", "22840", "22841", "22842", "22843", "22844", "22845", "22846", "22847", "22849", "22850", "22851", "22853", "22906", "22902", "22905", "22920", "22980", "22922", "22949", "22923", "22942", "22924", "22931", "22932", "22973", "22936", "22937", "22938", "22969", "22939", "22940", "22943", "22945", "22946", "22947", "22948", "22960", "22952", "22958", "22959", "22963", "22964", "22965", "22967", "22968", "22971", "22972", "22974", "22987", "23001", "23002", "23003", "23004", "23123", "23005", "23009", "23011", "23168", "23015", "23018", "23022", "23148", "23024", "23128", "23027", "23030", "23032", "23175", "23035", "23038", "23039", "23102", "23040", "23043", "23109", "23047", "23050", "23055", "23056", "23060", "23061", "23062", "23063", "23064", "23065", "23066", "23067", "23068", "23069", "23232", "23070", "23071", "23072", "23075", "23076", "23083", "23084", "23085", "23086", "23089", "23090", "23156", "23092", "23093", "23103", "23106", "23110", "23116", "23111", "23112", "23113", "23115", "23117", "23119", "23120", "23124", "23125", "23126", "23127", "23129", "23131", "23138", "23139", "23140", "23141", "23146", "23147", "23149", "23150", "23153", "23178", "23162", "23163", "23169", "23176", "23177", "23181", "23183", "23184", "23185", "23188", "23192", "23219", "23220", "23226", "23227", "23223", "23224", "23225", "23228", "23229", "23230", "23231", "23238", "23234", "23235", "23236", "23241", "23301", "23302", "23303", "23416", "23304", "23306", "23413", "23308", "23310", "23313", "23314", "23315", "23487", "23316", "23320", "23321", "23322", "23323", "23501", "23324", "23325", "23336", "23337", "23341", "23347", "23350", "23354", "23395", "23415", "23357", "23359", "23389", "23397", "23398", "23401", "23404", "23405", "23407", "23408", "23410", "23414", "23417", "23418", "23420", "23421", "23422", "23423", "23424", "23427", "23430", "23432", "23435", "23433", "23434", "23437", "23438", "23440", "23441", "23443", "23452", "23451", "23454", "23456", "23455", "23457", "23462", "23464", "23480", "23486", "23488", "23502", "23503", "23505", "23517", "23509", "23511", "23513", "23514", "23518", "23523", "23601", "23602", "23603", "23608", "23604", "23605", "23670", "23606", "23607", "23663", "23661", "23662", "23666", "23665", "23669", "23692", "23690", "23694", "23696", "23701", "23707", "23703", "23704", "23801", "23803", "23805", "23821", "23824", "23827", "23829", "23828", "23830", "23882", "23831", "23832", "23833", "23834", "23837", "23888", "23840", "23841", "23842", "23843", "23868", "23845", "23847", "23850", "23851", "23856", "23857", "23860", "23866", "23867", "23872", "23874", "23875", "23878", "23879", "23881", "23883", "23884", "23885", "23887", "23889", "23890", "23893", "23894", "23897", "23898", "23899", "23901", "23915", "23917", "23919", "23920", "23921", "23922", "23923", "23924", "23927", "23930", "23934", "23936", "23937", "23938", "23939", "23942", "23944", "23947", "23950", "23974", "23954", "23955", "23958", "23959", "23960", "23962", "23963", "23964", "23966", "23967", "23968", "23970", "23976", "24011", "24012", "24014", "24015", "24017", "24018", "24019", "24022", "24053", "24054", "24055", "24058", "24059", "24060", "24064", "24065", "24066", "24067", "24073", "24069", "24070", "24072", "24079", "24076", "24077", "24078", "24082", "24083", "24084", "24085", "24086", "24087", "24088", "24089", "24090", "24091", "24092", "24093", "24095", "24101", "24102", "24104", "24105", "24111", "24112", "24120", "24121", "24122", "24124", "24134", "24126", "24127", "24128", "24141", "24132", "24133", "24136", "24137", "24138", "24149", "24139", "24146", "24147", "24148", "24150", "24151", "24153", "24162", "24165", "24167", "24168", "24171", "24174", "24175", "24176", "24177", "24179", "24184", "24185", "24203", "24201", "24210", "24216", "24219", "24260", "24218", "24256", "24221", "24244", "24224", "24225", "24226", "24228", "24230", "24236", "24272", "24239", "24243", "24277", "24245", "24246", "24248", "24251", "24258", "24263", "24265", "24266", "24270", "24271", "24273", "24279", "24280", "24281", "24282", "24283", "24292", "24293", "24301", "24311", "24354", "24312", "24313", "24314", "24315", "24319", "24317", "24318", "24323", "24368", "24324", "24325", "24326", "24348", "24327", "24328", "24330", "24333", "24340", "24343", "24347", "24351", "24352", "24360", "24382", "24361", "24363", "24366", "24370", "24374", "24375", "24378", "24380", "24381", "24401", "24411", "24412", "24413", "24415", "24416", "24421", "24422", "24426", "24430", "24431", "24432", "24433", "24458", "24435", "24467", "24439", "24440", "24441", "24445", "24448", "24450", "24457", "24459", "24460", "24463", "24464", "24465", "24469", "24471", "24472", "24473", "24474", "24476", "24477", "24479", "24482", "24484", "24486", "24487", "24506", "24502", "24503", "24504", "24517", "24520", "24521", "24522", "24523", "24526", "24527", "24528", "24529", "24598", "24530", "24531", "24533", "24534", "24535", "24536", "24538", "24539", "24541", "24549", "24550", "24551", "24553", "24554", "24555", "24556", "24557", "24558", "24563", "24565", "24566", "24569", "24571", "24572", "24574", "24576", "24577", "24578", "24579", "24580", "24586", "24588", "24589", "24590", "24592", "24593", "24594", "24597", "24599", "24601", "24602", "24609", "24603", "24614", "24604", "24605", "24701", "24606", "24607", "24651", "24612", "24613", "24619", "24620", "24622", "24641", "24624", "24627", "24628", "24630", "24631", "24634", "24635", "24637", "24639", "24646", "24649", "24656", "24657", "24658", "24712", "24733", "24715", "24716", "24719", "24736", "24731", "24740", "24732", "24737", "24738", "24747", "24801", "24808", "24811", "24879", "24815", "24816", "24817", "24818", "24822", "24823", "24826", "24827", "24828", "24868", "24830", "24870", "24836", "24839", "24881", "24845", "24872", "24847", "24848", "24849", "24874", "24850", "24851", "24853", "24854", "24861", "24866", "24867", "24871", "24873", "24878", "24880", "24882", "24884", "24887", "24888", "24892", "24894", "24895", "24898", "24901", "24910", "24944", "24916", "24918", "24920", "24924", "24925", "24931", "24934", "24935", "24938", "24941", "24945", "24946", "24951", "24954", "24957", "24963", "24966", "24970", "24976", "24983", "24977", "24981", "24985", "24986", "24991", "25031", "25003", "25005", "25007", "25209", "25142", "25011", "25015", "25301", "25019", "25043", "25021", "25022", "25024", "25026", "25206", "25045", "25033", "25035", "25036", "25039", "25040", "25044", "25047", "25049", "25051", "25053", "25054", "25139", "25059", "25060", "25061", "25140", "25063", "25064", "25067", "25070", "25071", "25075", "25076", "25079", "25081", "25082", "25083", "25136", "25085", "25086", "25090", "25093", "25102", "25103", "25106", "25107", "25108", "25109", "25110", "25111", "25112", "25113", "25114", "25118", "25119", "25121", "25123", "25248", "25124", "25125", "25126", "25130", "25132", "25133", "25134", "25143", "25177", "25148", "25149", "25154", "25156", "25159", "25160", "25161", "25162", "25164", "25165", "25168", "25213", "25173", "25174", "25181", "25183", "25186", "25193", "25201", "25202", "25203", "25204", "25205", "25208", "25211", "25214", "25234", "25235", "25239", "25241", "25243", "25244", "25271", "25247", "25259", "25252", "25253", "25260", "25276", "25261", "25262", "25265", "25266", "25267", "25275", "25285", "25286", "25303", "25312", "25313", "25387", "25309", "25302", "25304", "25315", "25389", "25404", "25411", "25413", "25414", "25438", "25419", "25420", "25428", "25422", "25425", "25427", "25430", "25434", "25437", "25441", "25442", "25443", "25444", "25446", "25501", "25502", "25504", "25505", "25506", "25507", "25508", "25510", "25511", "25512", "25514", "25515", "25517", "25520", "25521", "25523", "25524", "25526", "25530", "25557", "25535", "25704", "25537", "25540", "25541", "25545", "25547", "25550", "25555", "25559", "25560", "25562", "25564", "25565", "25567", "25569", "25570", "25571", "25601", "25606", "25607", "25608", "25611", "25617", "25621", "25624", "25625", "25628", "25630", "25634", "25635", "25637", "25638", "25639", "25644", "25646", "25647", "25649", "25650", "25651", "25652", "25653", "25661", "25666", "25667", "25669", "25670", "25671", "25672", "25674", "25676", "25678", "25685", "25688", "25690", "25691", "25692", "25696", "25699", "25702", "25701", "25705", "25801", "25810", "25928", "25812", "25813", "25817", "25818", "25922", "25823", "25825", "25826", "25827", "25831", "25832", "25918", "25836", "25837", "25839", "25840", "25844", "25845", "25846", "25848", "25865", "25851", "25853", "25854", "25855", "25857", "25862", "25864", "25866", "25868", "25882", "25871", "25873", "25875", "25878", "25879", "25880", "25901", "25904", "25906", "25907", "25908", "25909", "25911", "25915", "25917", "25919", "25921", "25927", "25932", "25938", "25951", "25958", "25962", "25976", "25969", "25971", "25972", "25977", "25978", "25979", "25981", "25984", "25985", "25986", "25989", "26003", "26030", "26031", "26032", "26033", "26034", "26035", "26062", "26036", "26037", "26038", "26041", "26040", "26047", "26050", "26056", "26058", "26059", "26060", "26070", "26075", "26101", "26104", "26105", "26133", "26134", "26136", "26137", "26147", "26142", "26143", "26146", "26148", "26149", "26150", "26155", "26159", "26160", "26337", "26164", "26167", "26170", "26175", "26178", "26180", "26181", "26184", "26187", "26201", "26202", "26203", "26205", "26206", "26210", "26447", "26217", "26218", "26222", "26224", "26229", "26230", "26237", "26238", "26241", "26250", "26253", "26254", "26257", "26259", "26260", "26261", "26263", "26264", "26266", "26269", "26270", "26271", "26287", "26273", "26275", "26276", "26278", "26280", "26283", "26288", "26289", "26291", "26292", "26293", "26294", "26298", "26301", "26320", "26321", "26323", "26325", "26421", "26330", "26335", "26456", "26443", "26346", "26347", "26348", "26349", "26351", "26354", "26361", "26362", "26386", "26369", "26372", "26410", "26376", "26377", "26378", "26385", "26404", "26405", "26408", "26412", "26415", "26416", "26419", "26422", "26424", "26425", "26426", "26430", "26431", "26435", "26436", "26437", "26438", "26440", "26444", "26448", "26451", "26452", "26463", "26508", "26505", "26506", "26537", "26520", "26521", "26525", "26527", "26531", "26534", "26541", "26542", "26547", "26544", "26546", "26554", "26559", "26582", "26563", "26566", "26568", "26570", "26571", "26572", "26574", "26575", "26576", "26578", "26581", "26587", "26588", "26590", "26591", "26601", "26610", "26617", "26621", "26623", "26624", "26627", "26629", "26631", "26636", "26651", "26656", "26660", "26662", "26667", "26671", "26675", "26676", "26678", "26679", "26680", "26681", "26690", "26691", "26704", "26705", "26707", "26710", "26711", "26716", "26717", "26719", "26720", "26722", "26726", "26739", "26743", "26750", "26753", "26755", "26757", "26761", "26763", "26764", "26767", "26801", "26802", "26804", "26807", "26808", "26810", "26812", "26814", "26815", "26817", "26836", "26823", "26833", "26845", "26847", "26851", "26852", "26855", "26865", "26884", "26886", "27006", "27007", "27041", "27009", "27010", "27011", "27012", "27013", "27014", "27016", "27052", "27017", "27018", "27019", "27020", "27021", "27022", "27046", "27023", "27024", "27025", "27027", "27028", "27030", "27040", "27105", "27042", "27043", "27045", "27047", "27048", "27049", "27050", "27051", "27053", "27054", "27055", "27103", "27106", "27101", "27107", "27201", "27249", "27203", "27207", "27208", "27209", "27379", "27213", "27214", "27215", "27217", "27312", "27229", "27230", "27231", "27233", "27235", "27239", "27242", "27243", "27244", "27247", "27248", "27252", "27253", "27256", "27258", "27259", "27260", "27262", "27263", "27278", "27281", "27376", "27282", "27298", "27284", "27288", "27291", "27292", "27299", "27301", "27302", "27305", "27306", "27310", "27311", "27313", "27314", "27315", "27316", "27317", "27320", "27325", "27326", "27330", "27340", "27341", "27342", "27343", "27344", "27349", "27350", "27351", "27355", "27356", "27357", "27358", "27360", "27370", "27371", "27373", "27374", "27375", "27377", "27401", "27408", "27405", "27406", "27407", "27498", "27409", "27501", "27502", "27572", "27504", "27505", "27506", "27507", "27508", "27509", "27510", "27511", "27514", "27519", "27520", "27521", "27522", "27524", "27525", "27526", "27529", "27530", "27534", "27536", "27540", "27541", "27583", "27542", "27543", "27544", "27545", "27546", "27549", "27551", "27589", "27552", "27553", "27563", "27555", "27556", "27557", "27559", "27560", "27562", "27565", "27576", "27569", "27570", "27571", "27573", "27577", "27581", "27582", "27584", "27587", "27591", "27592", "27593", "27594", "27596", "27597", "27610", "27601", "27606", "27604", "27605", "27615", "27676", "27613", "27609", "27628", "27607", "27616", "27703", "27701", "27712", "27704", "27705", "27707", "27709", "27804", "27801", "27805", "27806", "27807", "27808", "27809", "27810", "27811", "27812", "27813", "27814", "27816", "27817", "27818", "27855", "27819", "27820", "27821", "27822", "27823", "27824", "27825", "27826", "27827", "27828", "27829", "27830", "27831", "27832", "27870", "27834", "27858", "27837", "27839", "27840", "27871", "27841", "27842", "27843", "27874", "27844", "27845", "27846", "27847", "27869", "27849", "27850", "27851", "27852", "27853", "27856", "27857", "27860", "27862", "27863", "27864", "27865", "27866", "27867", "27868", "27872", "27873", "27875", "27876", "27877", "27878", "27879", "27880", "27881", "27882", "27883", "27884", "27885", "27886", "27887", "27888", "27889", "27890", "27891", "27892", "27893", "27897", "27909", "27910", "27915", "27916", "27917", "27958", "27919", "27944", "27920", "27921", "27922", "27923", "27924", "27925", "27926", "27927", "27928", "27932", "27935", "27936", "27937", "27938", "27939", "27941", "27949", "27942", "27943", "27946", "27947", "27948", "27950", "27953", "27954", "27956", "27957", "27959", "27960", "27962", "27964", "27965", "27966", "27967", "27968", "27969", "27970", "27973", "27974", "27976", "27979", "27980", "27981", "27983", "27985", "27986", "28001", "28006", "28007", "28009", "28117", "28012", "28016", "28017", "28018", "28043", "28019", "28020", "28150", "28021", "28023", "28024", "28025", "28027", "28031", "28032", "28033", "28092", "28034", "28036", "28037", "28038", "28039", "28040", "28041", "28042", "28052", "28054", "28078", "28071", "28138", "28072", "28073", "28074", "28075", "28076", "28077", "28079", "28110", "28080", "28083", "28086", "28088", "28089", "28090", "28091", "28097", "28098", "28101", "28102", "28103", "28105", "28107", "28108", "28109", "28112", "28114", "28115", "28119", "28170", "28120", "28124", "28125", "28126", "28127", "28137", "28128", "28129", "28130", "28133", "28134", "28135", "28139", "28144", "28159", "28160", "28163", "28164", "28166", "28167", "28168", "28173", "28174", "28214", "28204", "28205", "28213", "28206", "28228", "28217", "28212", "28215", "28216", "28209", "28269", "28211", "28277", "28227", "28278", "28226", "28262", "28208", "28312", "28301", "28303", "28314", "28305", "28306", "28307", "28315", "28318", "28391", "28320", "28323", "28325", "28326", "28327", "28328", "28330", "28331", "28332", "28333", "28334", "28337", "28338", "28339", "28340", "28341", "28342", "28343", "28352", "28344", "28345", "28363", "28348", "28349", "28398", "28350", "28351", "28355", "28356", "28357", "28358", "28362", "28364", "28365", "28366", "28367", "28368", "28369", "28374", "28371", "28372", "28373", "28375", "28376", "28377", "28378", "28379", "28382", "28383", "28384", "28385", "28386", "28387", "28390", "28392", "28393", "28394", "28395", "28396", "28399", "28401", "28403", "28411", "28405", "28412", "28420", "28421", "28456", "28422", "28461", "28423", "28450", "28424", "28425", "28428", "28429", "28430", "28431", "28432", "28463", "28433", "28434", "28435", "28436", "28438", "28439", "28441", "28442", "28443", "28444", "28445", "28447", "28478", "28448", "28449", "28451", "28452", "28453", "28454", "28455", "28457", "28458", "28470", "28460", "28462", "28464", "28466", "28465", "28469", "28472", "28479", "28480", "28501", "28508", "28572", "28509", "28510", "28511", "28512", "28513", "28515", "28516", "28518", "28519", "28520", "28521", "28522", "28523", "28585", "28524", "28525", "28526", "28527", "28586", "28528", "28531", "28529", "28530", "28532", "28537", "28538", "28539", "28540", "28545", "28546", "28547", "28551", "28553", "28554", "28555", "28556", "28557", "28562", "28560", "28570", "28571", "28573", "28574", "28577", "28578", "28579", "28580", "28584", "28583", "28590", "28594", "28602", "28601", "28604", "28605", "28606", "28654", "28607", "28609", "28610", "28611", "28612", "28613", "28658", "28615", "28640", "28616", "28617", "28618", "28619", "28621", "28622", "28623", "28675", "28624", "28677", "28684", "28627", "28628", "28629", "28630", "28631", "28643", "28634", "28635", "28636", "28637", "28638", "28641", "28642", "28644", "28645", "28646", "28647", "28649", "28650", "28651", "28652", "28653", "28655", "28657", "28659", "28660", "28661", "28662", "28663", "28665", "28666", "28667", "28668", "28669", "28670", "28671", "28673", "28676", "28678", "28698", "28681", "28682", "28683", "28685", "28688", "28689", "28690", "28692", "28693", "28694", "28697", "28699", "28701", "28702", "28771", "28704", "28705", "28707", "28708", "28709", "28710", "28711", "28712", "28713", "28714", "28715", "28716", "28717", "28718", "28719", "28720", "28721", "28722", "28723", "28724", "28725", "28726", "28727", "28728", "28729", "28730", "28731", "28732", "28733", "28734", "28736", "28752", "28786", "28792", "28741", "28742", "28743", "28745", "28746", "28747", "28748", "28749", "28750", "28751", "28787", "28753", "28754", "28756", "28757", "28758", "28760", "28761", "28762", "28763", "28765", "28766", "28768", "28770", "28772", "28773", "28774", "28775", "28776", "28777", "28778", "28779", "28901", "28781", "28782", "28783", "28790", "28789", "28810", "28801", "28803", "28804", "28805", "28806", "28902", "28904", "28903", "28905", "28906", "28909", "29001", "29102", "29002", "29003", "29070", "29009", "29010", "29014", "29015", "29065", "29016", "29018", "29020", "29030", "29135", "29031", "29178", "29032", "29169", "29036", "29138", "29038", "29039", "29115", "29040", "29041", "29042", "29044", "29045", "29046", "29047", "29048", "29051", "29052", "29053", "29054", "29055", "29056", "29058", "29059", "29061", "29209", "29062", "29063", "29067", "29069", "29071", "29073", "29074", "29075", "29078", "29079", "29080", "29161", "29081", "29082", "29101", "29104", "29150", "29105", "29107", "29108", "29111", "29112", "29113", "29114", "29122", "29123", "29125", "29126", "29127", "29128", "29129", "29130", "29133", "29137", "29142", "29145", "29146", "29147", "29148", "29152", "29160", "29162", "29163", "29164", "29166", "29168", "29175", "29177", "29180", "29201", "29206", "29207", "29210", "29223", "29229", "29203", "29204", "29205", "29301", "29306", "29316", "29320", "29321", "29322", "29323", "29324", "29325", "29329", "29330", "29331", "29332", "29333", "29334", "29335", "29336", "29338", "29341", "29346", "29348", "29349", "29351", "29353", "29356", "29360", "29364", "29365", "29368", "29369", "29370", "29372", "29373", "29374", "29375", "29376", "29377", "29378", "29379", "29384", "29385", "29386", "29388", "29403", "29401", "29418", "29405", "29406", "29407", "29412", "29426", "29449", "29429", "29431", "29479", "29432", "29434", "29461", "29435", "29436", "29437", "29438", "29439", "29440", "29445", "29446", "29448", "29450", "29451", "29452", "29453", "29455", "29456", "29485", "29458", "29464", "29468", "29469", "29470", "29471", "29477", "29472", "29474", "29475", "29476", "29481", "29482", "29483", "29487", "29488", "29493", "29501", "29505", "29506", "29510", "29511", "29512", "29516", "29518", "29560", "29519", "29520", "29525", "29526", "29530", "29532", "29536", "29541", "29543", "29545", "29569", "29546", "29547", "29550", "29554", "29555", "29556", "29563", "29564", "29565", "29566", "29567", "29568", "29570", "29571", "29572", "29577", "29574", "29575", "29576", "29579", "29580", "29581", "29582", "29583", "29584", "29585", "29588", "29589", "29590", "29591", "29592", "29593", "29594", "29596", "29602", "29604", "29606", "29608", "29610", "29650", "29616", "29620", "29621", "29623", "29624", "29627", "29628", "29630", "29631", "29635", "29661", "29636", "29638", "29639", "29640", "29643", "29644", "29645", "29646", "29649", "29653", "29654", "29655", "29656", "29657", "29658", "29659", "29662", "29664", "29691", "29665", "29666", "29667", "29669", "29670", "29671", "29678", "29673", "29675", "29676", "29677", "29680", "29681", "29682", "29683", "29684", "29686", "29687", "29688", "29689", "29690", "29692", "29693", "29696", "29697", "29702", "29703", "29704", "29706", "29715", "29709", "29710", "29712", "29730", "29714", "29717", "29745", "29718", "29720", "29726", "29727", "29728", "29729", "29732", "29741", "29742", "29743", "29744", "29801", "29803", "29809", "29810", "29812", "29816", "29817", "29819", "29835", "29821", "29822", "29824", "29826", "29827", "29828", "29851", "29829", "29831", "29832", "29834", "29836", "29838", "29839", "29840", "29841", "29844", "29845", "29846", "29847", "29848", "29849", "29850", "29853", "29856", "29902", "29906", "29904", "29905", "29909", "29910", "29911", "29924", "29926", "29916", "29918", "29920", "29921", "29922", "29923", "29927", "29928", "29929", "29944", "29931", "29932", "29934", "29935", "29936", "29940", "29941", "29943", "29945", "30002", "30021", "30093", "30004", "30005", "30067", "30068", "30008", "30009", "30092", "30011", "30019", "30012", "30013", "30014", "30017", "30018", "30024", "30025", "30040", "30096", "30030", "30034", "30058", "30039", "30041", "30044", "30043", "30046", "30047", "30052", "30054", "30055", "30056", "30060", "30062", "30066", "30070", "30072", "30075", "30076", "30078", "30079", "30080", "30083", "30084", "30087", "30071", "30101", "30102", "30103", "30104", "30105", "30165", "30369", "30107", "30108", "30109", "30110", "30111", "30117", "30113", "30114", "30121", "30120", "30122", "30123", "30124", "30125", "30126", "30127", "30129", "30132", "30134", "30135", "30137", "30139", "30140", "30141", "30142", "30143", "30144", "30145", "30146", "30147", "30148", "30150", "30151", "30153", "30168", "30170", "30171", "30172", "30173", "30175", "30176", "30177", "30178", "30179", "30180", "30182", "30183", "30184", "30185", "30187", "30188", "30189", "30204", "30205", "30206", "30212", "30213", "30214", "30216", "30233", "30217", "30218", "30293", "30220", "30230", "30222", "30223", "30228", "30229", "30234", "30236", "30241", "30240", "30248", "30250", "30251", "30259", "30253", "30256", "30295", "30257", "30258", "30297", "30260", "30263", "30266", "30268", "30269", "30272", "30273", "30281", "30274", "30275", "30276", "30277", "30284", "30285", "30286", "30288", "30289", "30290", "30291", "30292", "30294", "30314", "30303", "30304", "30306", "30308", "30324", "30310", "30311", "30315", "30316", "30317", "30319", "30354", "30327", "30350", "30333", "30336", "30337", "30349", "30339", "30340", "30342", "30338", "30355", "30309", "30328", "30345", "30344", "30341", "30318", "30401", "30410", "30445", "30411", "30412", "30413", "30441", "30414", "30415", "30417", "30420", "30421", "30423", "30424", "30425", "30426", "30427", "30428", "30429", "30436", "30439", "30477", "30442", "30446", "30448", "30449", "30450", "30451", "30452", "30453", "30454", "30455", "30456", "30457", "30458", "30464", "30467", "30470", "30471", "30473", "30474", "30501", "30507", "30502", "30510", "30531", "30511", "30512", "30513", "30518", "30516", "30520", "30517", "30519", "30521", "30522", "30523", "30525", "30527", "30528", "30529", "30533", "30534", "30535", "30540", "30537", "30538", "30577", "30539", "30541", "30542", "30543", "30545", "30546", "30547", "30548", "30549", "30552", "30553", "30554", "30560", "30557", "30558", "30559", "30568", "30563", "30564", "30565", "30566", "30567", "30571", "30572", "30573", "30575", "30576", "30580", "30581", "30582", "30601", "30606", "30619", "30620", "30621", "30622", "30623", "30624", "30625", "30650", "30627", "30635", "30628", "30629", "30630", "30631", "30669", "30633", "30634", "30638", "30639", "30641", "30656", "30642", "30643", "30645", "30646", "30647", "30648", "30655", "30660", "30673", "30662", "30663", "30664", "30678", "30666", "30667", "30668", "30677", "30680", "30683", "30701", "30705", "30707", "30708", "30710", "30711", "30721", "30720", "30724", "30725", "30726", "30728", "30730", "30731", "30732", "30733", "30734", "30735", "30736", "30738", "30752", "30739", "30740", "30741", "30742", "30746", "30747", "37350", "30751", "30753", "30755", "30756", "30757", "30802", "30803", "30805", "30808", "30807", "30814", "30809", "30810", "30812", "30813", "30815", "30816", "30817", "30833", "30824", "30820", "30828", "30821", "30822", "30823", "30830", "30901", "30909", "30905", "30906", "30907", "30904", "31001", "31002", "31003", "31004", "31005", "31006", "31007", "31008", "31030", "31009", "31023", "31015", "31011", "31055", "31012", "31013", "31014", "31016", "31044", "31018", "31019", "31020", "31021", "31022", "31024", "31025", "31027", "31028", "31088", "31029", "31031", "31032", "31033", "31034", "31096", "31036", "31037", "31038", "31064", "31039", "31041", "31042", "31045", "31046", "31047", "31069", "31049", "31051", "31052", "31054", "31057", "31058", "31061", "31060", "31063", "31065", "31066", "31067", "31068", "31070", "31071", "31072", "31075", "31076", "31077", "31078", "31079", "31081", "31082", "31083", "31085", "31086", "31087", "31089", "31090", "31091", "31092", "31094", "31097", "30307", "30326", "30331", "31206", "31201", "31204", "31210", "31213", "31301", "31302", "31303", "31329", "31304", "31305", "31307", "31308", "31321", "31324", "31313", "31312", "31314", "31316", "31318", "31319", "31320", "31322", "31323", "31326", "31327", "31328", "31331", "31333", "31401", "31405", "31404", "31406", "31408", "31409", "31410", "31419", "31501", "31510", "31512", "31513", "31516", "31518", "31519", "31520", "31522", "31527", "31532", "31533", "31537", "31539", "31542", "31544", "31546", "31547", "31548", "31549", "31551", "31554", "31553", "31555", "31556", "31557", "31558", "31560", "31562", "31563", "31564", "31565", "31566", "31567", "31568", "31569", "31602", "31601", "31620", "31622", "31623", "31624", "31642", "31625", "31626", "31627", "31629", "31630", "31631", "31632", "31634", "31635", "31636", "31637", "31638", "31639", "31641", "31643", "31645", "31647", "31648", "31649", "31650", "31701", "31705", "31707", "31709", "31711", "31712", "31714", "31716", "31720", "31722", "31727", "31730", "31733", "31735", "31738", "31768", "31743", "31744", "31747", "31749", "31750", "31753", "31756", "31757", "31763", "31765", "31769", "31771", "31772", "31796", "31773", "31774", "31775", "31778", "31779", "31780", "31781", "31782", "31783", "31784", "31787", "31789", "31790", "31791", "31792", "31794", "31795", "31798", "31801", "31803", "31804", "31907", "31805", "31806", "31807", "31808", "31810", "31811", "31812", "31815", "31816", "31820", "31821", "31822", "31823", "31824", "31825", "31826", "31827", "31830", "31831", "31832", "31833", "31836", "31901", "31903", "31906", "31904", "31905", "32065", "32082", "32003", "32007", "32008", "32009", "32011", "32013", "32055", "32033", "32034", "32038", "32040", "32097", "32042", "32043", "32044", "32091", "32046", "32068", "32052", "32053", "32054", "32058", "32059", "32064", "32062", "32071", "32063", "32060", "32066", "32073", "32079", "32080", "32084", "32083", "32087", "32092", "32094", "32096", "32102", "32105", "32110", "32111", "32112", "32113", "32114", "32118", "32119", "32117", "32127", "32130", "32131", "32132", "32133", "32134", "32137", "32136", "32138", "32139", "32140", "32145", "32147", "32148", "32181", "32159", "32160", "32168", "32169", "32174", "32176", "32177", "32179", "32180", "32182", "32185", "32187", "32189", "32190", "32192", "32193", "32195", "32203", "32208", "32205", "32206", "32207", "32209", "32244", "32277", "32212", "32246", "32257", "32218", "32233", "32225", "32228", "32234", "32250", "32216", "32256", "32259", "32303", "32301", "32304", "32308", "32320", "32321", "32322", "32324", "32327", "32328", "32330", "32331", "32332", "32333", "32334", "32336", "32337", "32340", "32343", "32344", "32346", "32348", "32350", "32351", "32355", "32356", "32358", "32359", "32361", "32362", "32401", "32403", "32405", "32407", "32420", "32421", "32422", "32443", "32424", "32425", "32426", "32427", "32428", "32430", "32431", "32432", "32435", "32437", "32438", "32439", "32440", "32442", "32460", "32444", "32445", "32446", "32465", "32455", "32456", "32459", "32461", "32462", "32463", "32464", "32466", "32503", "32504", "32507", "32506", "32508", "32501", "32526", "32530", "32531", "32533", "32535", "32539", "32541", "32542", "32569", "32548", "32550", "32560", "32561", "32566", "32564", "32565", "32567", "32568", "32570", "32571", "32577", "32578", "32579", "32580", "32608", "32601", "32615", "32617", "32618", "32619", "32621", "32622", "32625", "32626", "32628", "32631", "32633", "32634", "32605", "32639", "32640", "32643", "32648", "32654", "32656", "32658", "32662", "32663", "32664", "32666", "32667", "32668", "32669", "32680", "32681", "32683", "32686", "32692", "32693", "32694", "32696", "32714", "32702", "32712", "32706", "32707", "32708", "32709", "32710", "32763", "32701", "32720", "32724", "32725", "32726", "32730", "32732", "32733", "32735", "32738", "32744", "32746", "32747", "32750", "32751", "32713", "32754", "32757", "32759", "32765", "32764", "32767", "32768", "32773", "32771", "32775", "32776", "32777", "32778", "32779", "32780", "32784", "32789", "32792", "32798", "32805", "32801", "32803", "32804", "32806", "32807", "32818", "32809", "32810", "32811", "32822", "32926", "32817", "32819", "32828", "32837", "32808", "32862", "32901", "32935", "32903", "32904", "32905", "32907", "32920", "32922", "32925", "32937", "32931", "32940", "32948", "32949", "32950", "32951", "32953", "32955", "32957", "32958", "32959", "32960", "32963", "32966", "32970", "33001", "33002", "33004", "33009", "33010", "33012", "33013", "33014", "33015", "33016", "33022", "33021", "33024", "33027", "33029", "33030", "33032", "33034", "33036", "33037", "33040", "33042", "33043", "33050", "33051", "33054", "33056", "33069", "33062", "33067", "33070", "33064", "33065", "33071", "33082", "33063", "33073", "33101", "33152", "33119", "33134", "33116", "33146", "33125", "33126", "33133", "33127", "33138", "33140", "33141", "33142", "33143", "33144", "33147", "33149", "33153", "33155", "33197", "33160", "33181", "33180", "33162", "33175", "33166", "33168", "33169", "33170", "33172", "33183", "33184", "33177", "33131", "33139", "33145", "33256", "33176", "33257", "33266", "33283", "33196", "33310", "33311", "33334", "33312", "33328", "33316", "33317", "33319", "33351", "33345", "33326", "33332", "33304", "33306", "33348", "33325", "33401", "33403", "33404", "33415", "33416", "33407", "33408", "33410", "33417", "33411", "33414", "33436", "33435", "33486", "33428", "33432", "33430", "33431", "33433", "33437", "33438", "33440", "33441", "33442", "33484", "33446", "33467", "33455", "33458", "33493", "33460", "33461", "33462", "33469", "33470", "33471", "33476", "33480", "33483", "33503", "33511", "33513", "33514", "33521", "33525", "33524", "33527", "33530", "33534", "33537", "33538", "33542", "33543", "33547", "33549", "33550", "33556", "33566", "33569", "33572", "33573", "33574", "33570", "33576", "33584", "33585", "33586", "33587", "33592", "33593", "33594", "33597", "33598", "33602", "33605", "33604", "33607", "33621", "33610", "33611", "33612", "33614", "33615", "33617", "33618", "33619", "33630", "33624", "33647", "33629", "33701", "33702", "33704", "33705", "33706", "33711", "33708", "33710", "33709", "33730", "33744", "33755", "33765", "33762", "33763", "33770", "33772", "33773", "33781", "33785", "33815", "33805", "33803", "33813", "33830", "33823", "33825", "33827", "33834", "33835", "33837", "33838", "33839", "33840", "33841", "33843", "33844", "33846", "33847", "33848", "33849", "33850", "33851", "33852", "33853", "33854", "33855", "33856", "33857", "33858", "33860", "33863", "33865", "33868", "33870", "33873", "33877", "33880", "33881", "33890", "33907", "33901", "33903", "33990", "33905", "33912", "33904", "33919", "33920", "33921", "33922", "33924", "33953", "33928", "33930", "33931", "33935", "33936", "33952", "33946", "33954", "33950", "33956", "33957", "33960", "33991", "33993", "34102", "34104", "34108", "34116", "34135", "34139", "34140", "34141", "34142", "34145", "34203", "34211", "34205", "34207", "34209", "34215", "34216", "34217", "34219", "34221", "34222", "34223", "34228", "34229", "34230", "34231", "34232", "34238", "34239", "34250", "34251", "34264", "34266", "34267", "34268", "34270", "34272", "34275", "34285", "34287", "34286", "34420", "34429", "34432", "34461", "34436", "34442", "34445", "34446", "34449", "34450", "34465", "34478", "34472", "34474", "34484", "34491", "34487", "34488", "34498", "34601", "34604", "34606", "34636", "34639", "34653", "34655", "34660", "34661", "34667", "34668", "34677", "34680", "34681", "34683", "34689", "34690", "34695", "34698", "34705", "34711", "34714", "34731", "34734", "34736", "34737", "34739", "34769", "34760", "34741", "34744", "34746", "34747", "34748", "34753", "34755", "34756", "34758", "34761", "34762", "34787", "34785", "34786", "34788", "34797", "34981", "34950", "34952", "34986", "34956", "34957", "34972", "34990", "34992", "34994", "34997", "35004", "35005", "35006", "35007", "35010", "35013", "35014", "35015", "35016", "35019", "35055", "35020", "35023", "35031", "35032", "35033", "35034", "35035", "35036", "35062", "35040", "35042", "35043", "35044", "35045", "35048", "35049", "35051", "35053", "35054", "35060", "35061", "35063", "35064", "35068", "35070", "35071", "35072", "35073", "35074", "35077", "35078", "35079", "35080", "35150", "35083", "35085", "35087", "35089", "35091", "35094", "35096", "35097", "35098", "35111", "35112", "35114", "35115", "35116", "35118", "35119", "35120", "35121", "35123", "35124", "35128", "35126", "35127", "35130", "35131", "35133", "35135", "35136", "35137", "35142", "35143", "35146", "35147", "35148", "35149", "35160", "35171", "35180", "35173", "35175", "35176", "35178", "35179", "35181", "35182", "35183", "35184", "35185", "35186", "35187", "35188", "35203", "35222", "35212", "35207", "35217", "35208", "35209", "35210", "35211", "35213", "35214", "35215", "35218", "35228", "35243", "35244", "35242", "35223", "35205", "35206", "35216", "35401", "35405", "35440", "35441", "35442", "35443", "35444", "35446", "35447", "35448", "35449", "35452", "35476", "35453", "35456", "35458", "35459", "35460", "35461", "35462", "35463", "35464", "35466", "35470", "35474", "35477", "35478", "35481", "35482", "35490", "35491", "35501", "35540", "35541", "35542", "35555", "35543", "35544", "35545", "35546", "35548", "35549", "35550", "35565", "35552", "35553", "35554", "35559", "35560", "35563", "35564", "35570", "35571", "35572", "35573", "35574", "35575", "35578", "35576", "35577", "35579", "35580", "35581", "35582", "35584", "35585", "35586", "35587", "35592", "35593", "35594", "35601", "35610", "35611", "35615", "35616", "35617", "35618", "35672", "35619", "35620", "35621", "35622", "35630", "35640", "35643", "35645", "35646", "35648", "35649", "35650", "35651", "35652", "35653", "35660", "35661", "35670", "35671", "35673", "35674", "35677", "38449", "35740", "35741", "35742", "35744", "35766", "35747", "35748", "35749", "35750", "35752", "35754", "35755", "35758", "35759", "35760", "35761", "35762", "35763", "35764", "35765", "35767", "35768", "35771", "35772", "35773", "35775", "35776", "35801", "35802", "35805", "35816", "35808", "35810", "35813", "35901", "35903", "35904", "35905", "35950", "35952", "35953", "35954", "35957", "35958", "35959", "35960", "35961", "35962", "35963", "35964", "35966", "35967", "35971", "35972", "35973", "35974", "35976", "35978", "35979", "35980", "35981", "35983", "35984", "35986", "35987", "35988", "35989", "35990", "36003", "36005", "36006", "36009", "36010", "36064", "36015", "36016", "36017", "36020", "36022", "36024", "36025", "36054", "36026", "36027", "36028", "36029", "36089", "36030", "36031", "36032", "36033", "36034", "36035", "36081", "36036", "36037", "36038", "36040", "36041", "36042", "36043", "36046", "36047", "36048", "36049", "36051", "36053", "36065", "36066", "36069", "36071", "36075", "36078", "36080", "36083", "36087", "36091", "36093", "36104", "36105", "36106", "36123", "36108", "36109", "36121", "36111", "36116", "36119", "36201", "36203", "36204", "36205", "36250", "36251", "36253", "36254", "36255", "36256", "36257", "36258", "36260", "36264", "36262", "36263", "36265", "36266", "36269", "36271", "36272", "36273", "36274", "36275", "36276", "36277", "36278", "36279", "36280", "36302", "36303", "36310", "36311", "36312", "36313", "36314", "36316", "36330", "36318", "36319", "36320", "36321", "36322", "36323", "36340", "36343", "36344", "36345", "36346", "36375", "36350", "36351", "36352", "36353", "36360", "36362", "36370", "36371", "36373", "36374", "36376", "36401", "36420", "36425", "36426", "36432", "36726", "36446", "36439", "36441", "36442", "36444", "36445", "36451", "36453", "36467", "36475", "36455", "36456", "36458", "36460", "36470", "36471", "36474", "36476", "36477", "36480", "36481", "36482", "36483", "36502", "36505", "36525", "36507", "36509", "36511", "36512", "36513", "36518", "36521", "36522", "36523", "36524", "36526", "36528", "36529", "36530", "36532", "36535", "36538", "36558", "36539", "36540", "36545", "36541", "36542", "36544", "36548", "36549", "36550", "36551", "36553", "36555", "36556", "36559", "36560", "36561", "36562", "36564", "36567", "36568", "36569", "36571", "36572", "36575", "36576", "36578", "36579", "36580", "36582", "36583", "36585", "36587", "36601", "36604", "36605", "36606", "36608", "36609", "36610", "36618", "36619", "36607", "36611", "36703", "36728", "36722", "36723", "36784", "36732", "36736", "36738", "36740", "36741", "36742", "36744", "36748", "36749", "36750", "36751", "36752", "36768", "36754", "36756", "36758", "36759", "36761", "36763", "36764", "36765", "36766", "36767", "36769", "36775", "36776", "36782", "36783", "36785", "36786", "36790", "36792", "36801", "36830", "36850", "36851", "36852", "36854", "36853", "36855", "36856", "36858", "36860", "36861", "36862", "36863", "36866", "36867", "36871", "36874", "36875", "36877", "36879", "36901", "36904", "36907", "36908", "36912", "36916", "36919", "36921", "36922", "36925", "37010", "37013", "37012", "37184", "37014", "37015", "37016", "37018", "37019", "37091", "37020", "37022", "37023", "37028", "37027", "37025", "37098", "37026", "37029", "37055", "37030", "37031", "37032", "37033", "37034", "37035", "37036", "37037", "37040", "37042", "37043", "37046", "37047", "37048", "37066", "37049", "37050", "37051", "37052", "37057", "37058", "37059", "37060", "37061", "37062", "37064", "37072", "37071", "37073", "37074", "37075", "37076", "37078", "37079", "37080", "37082", "37083", "37085", "37086", "37090", "37087", "37095", "37096", "37097", "37101", "37110", "37115", "37118", "37122", "37130", "37129", "37134", "37135", "37137", "37138", "37141", "37143", "37144", "37145", "37146", "37148", "37149", "37150", "37151", "37152", "37153", "37160", "37165", "37166", "37167", "37172", "37174", "37175", "37178", "37179", "37180", "37181", "37183", "37185", "37186", "37187", "37188", "37189", "37190", "37191", "37202", "37203", "37204", "37205", "37206", "37207", "37228", "37209", "37210", "37211", "37212", "37214", "37215", "37216", "37217", "37221", "37229", "37301", "37302", "37303", "37305", "37306", "37307", "37308", "37309", "37310", "37311", "37313", "37385", "37315", "37317", "37318", "37375", "37321", "37322", "37324", "37398", "37325", "37326", "37327", "37328", "37329", "37330", "37331", "37332", "37333", "37334", "37335", "37336", "37381", "37338", "37339", "37340", "37341", "37342", "37343", "37345", "37347", "37348", "37355", "37352", "37353", "37354", "37356", "37359", "37360", "37388", "37362", "37363", "37365", "37366", "37367", "37370", "37373", "37374", "37376", "37377", "37378", "37379", "37380", "37382", "37387", "37391", "37394", "37396", "37397", "37402", "37404", "37405", "37406", "37409", "37411", "37412", "37415", "37416", "37421", "37601", "37604", "37615", "37616", "37641", "37617", "37618", "37620", "37640", "37642", "37643", "37645", "37650", "37656", "37657", "37658", "37659", "37664", "37660", "37663", "37681", "37682", "37683", "37684", "37686", "37687", "37688", "37690", "37691", "37692", "37694", "37701", "37801", "37705", "37752", "37708", "37709", "37710", "37769", "37711", "37713", "37821", "37714", "37715", "37716", "37719", "37721", "37722", "37723", "37763", "37724", "37725", "37726", "37727", "37766", "37730", "37731", "37732", "37737", "37738", "37742", "37743", "37748", "37754", "37755", "37756", "37757", "37760", "37762", "37764", "37770", "37771", "37825", "37774", "37777", "37779", "37806", "37807", "37818", "37810", "37811", "37813", "37814", "37820", "37826", "37828", "37829", "37830", "37840", "37841", "37843", "37845", "37846", "37847", "37849", "37852", "37853", "37854", "37857", "37860", "37861", "37862", "37863", "37865", "37866", "37869", "37870", "37871", "37872", "37873", "37874", "37877", "37879", "37880", "37881", "37882", "37885", "37886", "37887", "37888", "37890", "37891", "37892", "37902", "37921", "37912", "37914", "37917", "37918", "37919", "37920", "37931", "37922", "37923", "37938", "37950", "38001", "38002", "38004", "38006", "38024", "38008", "38049", "38011", "38012", "38014", "38015", "38018", "38017", "38019", "38021", "38023", "38028", "38029", "38030", "38034", "38036", "38037", "38039", "38040", "38041", "38063", "38042", "38044", "38046", "38047", "38060", "38050", "38052", "38053", "38054", "38057", "38058", "38059", "38061", "38066", "38067", "38068", "38069", "38070", "38071", "38075", "38077", "38079", "38080", "38101", "38103", "38104", "38107", "38108", "38109", "38111", "38114", "38113", "38115", "38116", "38117", "38118", "38119", "38122", "38125", "38127", "38128", "38134", "38138", "38201", "38220", "38221", "38222", "38223", "38224", "38225", "38226", "38229", "38230", "38231", "38232", "38233", "38235", "38236", "38237", "38240", "38241", "38242", "38251", "38253", "38255", "38256", "42041", "38258", "38259", "38260", "38261", "38271", "38301", "38305", "38310", "38311", "38313", "38315", "38316", "38317", "38318", "38320", "38321", "38324", "38326", "38327", "38329", "38363", "38330", "38332", "38333", "38334", "38337", "38338", "38339", "38340", "38341", "38342", "38343", "38344", "38352", "38346", "38347", "38348", "38351", "38355", "38356", "38357", "38358", "38359", "38361", "38362", "38365", "38366", "38367", "38368", "38369", "38370", "38371", "38372", "38374", "38375", "38376", "38378", "38379", "38380", "38381", "38382", "38387", "38388", "38389", "38390", "38391", "38392", "38393", "38401", "38425", "38450", "38451", "38472", "38452", "38454", "38455", "38456", "38468", "38459", "38460", "38461", "38462", "38463", "38464", "38469", "38473", "38474", "38487", "38477", "38478", "38481", "38482", "38483", "38485", "38486", "38488", "38501", "38503", "38504", "38506", "38541", "38570", "38543", "38544", "38545", "38547", "38548", "38549", "38550", "38551", "38552", "38553", "38554", "38574", "38555", "38556", "38558", "38559", "38587", "38560", "38562", "38563", "38564", "38565", "38567", "38568", "38573", "38575", "38577", "38578", "38580", "38581", "38582", "38583", "38585", "38588", "38601", "38602", "38603", "38606", "38610", "38611", "38614", "38617", "38618", "38619", "38620", "38621", "38622", "38623", "38625", "38663", "38626", "38627", "38629", "38631", "38632", "38633", "38635", "38637", "38638", "38639", "38641", "38680", "38642", "38643", "38646", "38645", "38647", "38650", "38651", "38652", "38654", "38655", "38658", "38659", "38661", "38664", "38665", "38666", "38668", "38670", "38671", "38673", "38674", "38676", "38679", "38683", "38685", "38703", "38701", "38720", "38721", "38722", "38723", "38725", "38726", "38730", "38732", "38736", "38737", "38739", "38740", "38744", "38745", "38746", "38748", "38751", "38753", "38754", "38756", "38759", "38760", "38761", "38762", "38764", "38767", "38768", "38769", "38771", "38773", "38774", "38776", "38778", "38780", "38781", "38801", "38804", "38820", "38821", "38824", "38825", "38826", "38827", "38828", "38829", "38833", "38834", "38838", "38873", "38839", "38841", "38863", "38843", "38844", "38846", "38847", "38848", "38849", "38866", "38850", "38851", "38852", "38855", "38856", "38857", "38858", "38860", "38862", "38864", "38865", "38868", "38869", "38870", "38871", "38874", "38876", "38877", "38878", "38879", "38880", "38901", "38915", "38916", "38917", "38920", "38921", "38922", "38923", "38924", "38925", "38927", "38928", "38929", "38930", "38940", "38941", "38943", "38944", "38946", "38947", "38948", "38950", "38951", "38952", "38953", "38954", "38957", "38961", "38962", "38963", "38964", "38965", "38966", "38967", "39038", "39039", "39040", "39041", "39042", "39044", "39045", "39046", "39047", "39051", "39054", "39056", "39057", "39059", "39062", "39063", "39066", "39067", "39069", "39071", "39073", "39074", "39077", "39078", "39079", "39080", "39082", "39083", "39086", "39087", "39088", "39090", "39092", "39094", "39095", "39096", "39097", "39098", "39108", "39109", "39110", "39111", "39113", "39114", "39116", "39117", "39119", "39120", "39140", "39144", "39145", "39146", "39148", "39149", "39150", "39151", "39152", "39153", "39154", "39156", "39157", "39159", "39160", "39161", "39162", "39163", "39165", "39166", "39167", "39168", "39169", "39170", "39173", "39174", "39175", "39176", "39177", "39180", "39189", "39190", "39191", "39192", "39193", "39194", "39206", "39211", "39209", "39204", "39201", "39208", "39212", "39213", "39218", "39232", "39269", "39272", "39216", "39301", "39305", "39320", "39322", "39323", "39324", "39325", "39326", "39327", "39328", "39330", "39363", "39332", "39335", "39336", "39337", "39338", "39339", "39341", "39342", "39345", "39346", "39347", "39348", "39350", "39352", "39354", "39355", "39356", "39358", "39359", "39360", "39361", "39362", "39364", "39365", "39366", "39367", "39402", "39401", "39421", "39422", "39423", "39425", "39426", "39466", "39427", "39428", "39429", "39436", "39437", "39439", "39440", "39451", "39452", "39455", "39456", "39457", "39459", "39461", "39462", "39463", "39464", "39465", "39470", "39474", "39475", "39476", "39477", "39478", "39479", "39480", "39481", "39482", "39483", "39507", "39501", "39503", "39520", "39525", "39530", "39531", "39540", "39534", "39552", "39553", "39555", "39556", "39560", "39561", "39563", "39564", "39565", "39567", "39571", "39572", "39573", "39574", "39577", "39601", "39629", "39630", "39631", "39633", "39638", "39635", "39641", "39643", "39645", "39647", "39648", "39652", "39653", "39654", "39656", "39657", "39661", "39662", "39663", "39664", "39665", "39666", "39667", "39668", "39669", "39705", "39701", "39702", "39730", "39735", "39736", "39737", "39739", "39740", "39741", "39743", "39744", "39745", "39772", "39746", "39747", "39750", "39751", "39776", "39752", "39755", "39756", "39759", "39762", "39766", "39767", "39769", "39771", "39773", "39813", "39815", "39817", "39823", "39824", "39825", "39826", "39828", "39829", "39832", "39897", "39834", "39836", "39837", "39840", "39841", "39842", "39845", "39846", "39851", "39852", "39854", "39859", "39861", "39862", "39866", "39870", "39877", "39885", "39886", "40003", "40065", "40004", "40006", "40007", "40008", "40009", "40033", "40010", "40011", "40012", "40013", "40014", "40018", "40019", "40020", "40022", "40067", "40023", "40071", "40025", "40026", "40027", "40031", "40037", "40040", "40045", "40076", "40047", "40048", "40050", "40051", "40052", "40055", "40056", "40057", "40058", "40059", "40221", "40060", "40063", "40068", "40069", "40077", "40078", "40104", "40108", "40107", "40150", "40109", "40165", "40111", "40143", "40115", "40146", "40117", "40118", "40152", "40121", "40129", "40140", "40142", "40144", "40153", "40155", "40157", "40160", "40162", "40170", "40175", "40176", "40203", "40204", "40213", "40207", "40209", "40211", "40216", "40217", "40219", "40220", "40222", "40223", "40243", "40291", "40231", "40205", "40258", "40299", "40202", "40310", "40311", "40312", "40380", "40313", "40351", "40316", "40317", "40319", "40322", "40324", "40328", "40437", "40330", "40336", "40337", "40339", "40356", "40342", "40346", "40347", "40383", "40348", "40353", "40355", "40357", "40358", "40360", "40359", "40361", "40363", "40370", "40371", "40372", "40374", "40379", "40385", "40387", "40390", "40391", "40402", "40403", "40405", "40409", "40410", "40419", "40422", "40434", "40440", "40442", "40444", "40445", "40447", "40448", "40464", "40456", "40461", "40468", "40475", "40481", "40484", "40486", "40489", "40492", "40517", "40513", "40504", "40505", "40511", "40502", "40507", "40601", "40701", "40729", "40730", "40734", "40737", "40740", "40741", "40755", "40759", "40769", "40763", "40771", "40828", "40803", "40806", "40831", "40807", "40808", "40810", "40813", "40977", "40815", "40819", "40820", "40823", "40854", "40826", "40827", "40829", "40927", "40844", "40847", "40849", "40855", "40856", "40862", "40863", "40865", "40868", "40870", "40873", "40902", "40903", "40906", "40913", "40914", "40962", "40915", "40921", "40923", "40930", "40932", "40935", "40939", "40940", "40941", "40943", "40944", "40949", "40955", "40965", "40972", "40979", "40982", "40983", "40988", "41001", "41002", "41003", "41004", "41005", "41006", "41040", "41007", "41008", "41010", "41011", "41018", "41015", "41016", "41017", "41042", "41030", "41031", "41033", "41034", "41035", "41039", "41041", "41043", "41044", "41095", "41046", "41048", "41049", "41051", "41052", "41055", "41056", "41059", "41063", "41064", "41071", "41073", "41075", "41076", "41080", "41081", "41083", "41085", "41091", "41092", "41093", "41094", "41096", "41097", "41098", "41102", "41101", "41144", "41124", "41171", "41129", "41143", "41179", "41139", "41141", "41142", "41146", "41230", "41159", "41164", "41166", "41168", "41169", "41173", "41174", "41175", "41181", "41183", "41189", "41203", "41204", "41240", "41224", "41219", "41222", "41231", "41232", "41234", "41238", "41250", "41256", "41260", "41262", "41265", "41267", "41268", "41274", "41301", "41339", "41311", "41314", "41332", "41365", "41368", "41385", "41386", "41397", "41408", "41413", "41472", "41425", "41426", "41451", "41465", "41501", "41503", "41512", "41537", "41513", "41514", "41517", "41519", "41520", "41522", "41524", "41527", "41553", "41531", "41534", "41538", "41539", "41540", "41543", "41544", "41548", "41554", "41555", "41557", "41559", "41560", "41562", "41564", "41566", "41572", "41601", "41602", "41653", "41603", "41635", "41605", "41606", "41607", "41616", "41621", "41643", "41630", "41631", "41636", "41647", "41642", "41650", "41655", "41659", "41666", "41667", "41669", "41701", "41712", "41713", "41714", "41719", "41721", "41722", "41822", "41727", "41731", "41735", "41736", "41740", "41743", "41746", "41749", "41751", "41754", "41759", "41763", "41776", "41772", "41773", "41777", "41778", "41804", "41858", "41810", "41824", "41825", "41826", "41862", "41834", "41835", "41836", "41837", "41839", "41840", "41843", "41844", "41847", "41848", "42003", "42001", "42036", "42071", "42021", "42022", "42023", "42024", "42087", "42025", "42027", "42028", "42029", "42031", "42032", "42033", "42035", "42086", "42038", "42039", "42040", "42066", "42044", "42045", "42047", "42048", "42049", "42050", "42051", "42053", "42054", "42055", "42056", "42058", "42081", "42060", "42061", "42079", "42064", "42069", "42078", "42082", "42083", "42085", "42088", "42104", "42101", "42120", "42164", "42122", "42127", "42129", "42133", "42134", "42140", "42141", "42152", "42154", "42159", "42160", "42210", "42166", "42167", "42170", "42171", "42201", "42202", "42276", "42204", "42206", "42207", "42211", "42214", "42215", "42216", "42217", "42261", "42220", "42221", "42223", "42232", "42234", "42236", "42240", "42252", "42256", "42259", "42262", "42266", "42273", "42274", "42285", "42286", "42288", "42301", "42303", "42320", "42337", "42327", "42323", "42345", "42325", "42330", "42328", "42347", "42332", "42339", "42343", "42344", "42348", "42370", "42350", "42352", "42351", "42354", "42355", "42366", "42367", "42369", "42372", "42374", "42376", "42378", "42404", "42406", "42420", "42408", "42409", "42410", "42431", "42411", "42445", "42413", "42436", "42437", "42440", "42450", "42442", "42444", "42451", "42452", "42453", "42455", "42456", "42458", "42459", "42460", "42461", "42462", "42463", "42464", "42501", "42518", "42519", "42528", "42533", "42539", "42541", "42544", "42553", "42567", "42602", "42603", "42629", "42631", "42633", "42634", "42653", "42635", "42638", "42642", "42647", "42701", "42712", "42726", "42713", "42765", "42715", "42728", "42716", "42748", "42717", "42718", "42721", "42746", "42724", "42729", "42732", "42740", "42743", "42749", "42754", "42757", "42758", "42759", "42762", "42764", "42776", "42782", "42784", "42788", "43001", "43031", "43016", "43003", "43004", "43005", "43006", "43014", "43067", "43008", "43009", "43078", "43010", "43011", "43013", "43015", "43017", "43018", "43019", "43021", "43074", "43022", "43023", "43025", "43026", "43028", "43029", "43030", "43033", "43035", "43344", "43037", "43040", "43044", "43045", "43046", "43048", "43050", "43054", "43055", "43056", "43060", "43061", "43062", "43064", "43065", "43066", "43068", "43070", "43071", "43080", "43072", "43073", "43076", "43077", "43082", "43083", "43235", "43085", "43081", "43102", "43103", "43105", "43106", "43107", "43109", "43110", "43111", "43112", "43113", "43115", "43164", "43146", "43116", "43126", "43119", "43228", "43123", "43125", "43138", "43128", "43130", "43135", "43136", "43137", "43140", "43142", "43143", "45716", "43145", "43147", "43148", "43149", "43150", "43151", "43154", "43155", "43156", "43157", "43158", "43160", "43162", "43201", "43216", "43214", "43202", "43204", "43203", "43207", "43209", "43210", "43211", "43224", "43212", "43213", "43215", "43218", "43220", "43222", "43229", "43227", "43230", "43232", "43302", "43310", "43348", "43311", "43314", "43315", "43316", "43317", "43318", "43319", "43320", "43338", "43321", "43322", "43323", "43324", "43325", "43326", "43331", "43332", "43334", "43336", "43337", "43340", "43341", "43343", "43346", "43347", "43350", "43351", "43356", "43357", "43358", "43359", "43360", "43402", "43406", "43450", "43407", "43408", "43410", "43412", "43413", "43414", "43416", "43420", "43430", "43431", "43433", "43434", "43435", "43452", "43437", "43438", "43439", "43440", "43441", "43442", "43443", "43445", "43446", "43447", "43449", "43451", "43456", "43457", "43458", "43460", "43604", "43462", "43463", "43464", "43465", "43466", "43467", "43468", "43469", "43501", "43570", "43502", "43504", "43560", "43505", "43506", "43510", "43511", "43516", "43512", "43515", "43517", "43518", "43520", "43521", "43522", "43524", "43526", "43527", "43528", "43529", "43530", "43554", "43532", "43533", "43534", "43535", "43537", "43540", "43542", "43543", "43545", "43547", "43548", "43549", "43551", "43553", "43555", "43556", "43557", "43558", "43565", "43566", "43567", "43569", "43571", "43601", "43605", "43606", "43607", "43608", "43614", "43620", "43611", "43612", "43613", "43615", "43616", "43623", "43701", "43711", "43713", "43716", "43717", "43718", "43719", "43720", "43771", "43740", "43722", "43723", "43724", "43725", "43727", "43728", "43730", "43764", "43731", "43732", "43772", "43733", "43734", "43735", "43739", "43793", "43748", "43749", "43754", "43755", "43756", "43758", "43759", "43761", "43762", "43767", "43768", "43773", "43777", "43780", "43783", "43786", "43787", "43788", "43791", "43802", "43821", "43803", "43804", "43811", "43812", "43822", "43824", "43845", "43830", "43832", "43836", "43837", "43840", "43842", "43843", "43844", "43901", "43917", "43903", "43905", "43906", "43907", "43908", "43909", "43910", "43912", "43913", "43952", "43915", "43916", "43920", "43925", "43926", "43950", "43928", "43930", "43968", "43931", "43932", "43933", "43934", "43935", "43937", "43938", "43939", "43940", "43948", "43942", "43943", "43944", "43945", "43946", "43947", "43951", "43953", "43961", "43962", "43963", "43964", "43967", "43971", "43973", "43974", "43976", "43985", "43981", "43983", "43986", "43988", "44001", "44003", "44004", "44010", "44041", "44011", "44012", "44017", "44021", "44022", "44024", "44026", "44028", "44030", "44032", "44047", "44033", "44035", "44039", "44040", "44044", "44045", "44046", "44048", "44049", "44050", "44052", "44056", "44057", "44060", "44062", "44064", "44065", "44068", "44070", "44072", "44074", "44076", "44077", "44080", "44081", "44082", "44084", "44085", "44086", "44087", "44088", "44089", "44090", "44092", "44093", "44094", "44095", "44099", "44101", "44102", "44103", "44104", "44105", "44106", "44107", "44108", "44109", "44110", "44111", "44118", "44112", "44114", "44116", "44117", "44143", "44119", "44120", "44121", "44122", "44132", "44124", "44125", "44126", "44127", "44128", "44129", "44130", "44131", "44133", "44134", "44135", "44136", "44146", "44138", "44139", "44140", "44147", "44141", "44144", "44145", "44181", "44199", "44201", "44202", "44203", "44210", "44240", "44212", "44254", "44215", "44256", "44216", "44217", "44223", "44221", "44224", "44230", "44231", "44232", "44233", "44234", "44235", "44236", "44241", "44250", "44251", "44255", "44260", "44262", "44264", "44265", "44266", "44270", "44272", "44273", "44274", "44275", "44278", "44280", "44281", "44285", "44286", "44287", "44288", "44319", "44302", "44306", "44309", "44310", "44312", "44333", "44314", "44321", "44401", "44402", "44403", "44438", "44428", "44405", "44406", "44408", "44410", "44411", "44412", "44429", "44413", "44415", "44416", "44418", "44420", "44422", "44423", "44424", "44425", "44427", "44430", "44431", "44432", "44436", "44437", "44439", "44446", "44441", "44442", "44443", "44444", "44445", "44449", "44450", "44451", "44452", "44453", "44454", "44460", "44470", "44471", "44473", "44481", "44484", "44490", "44491", "44493", "44501", "44505", "44509", "44511", "44512", "44514", "44515", "44601", "44606", "44607", "44608", "44609", "44672", "44610", "44611", "44676", "44612", "44662", "44614", "44615", "44617", "44618", "44619", "44620", "44621", "44683", "44622", "44624", "44625", "44657", "44626", "44627", "44628", "44637", "44629", "44630", "44632", "44685", "44633", "44634", "44636", "44638", "44639", "44640", "44641", "44643", "44644", "44645", "44646", "44650", "44651", "44652", "44653", "44654", "44656", "44659", "44661", "44663", "44665", "44666", "44667", "44669", "44670", "44671", "44675", "44677", "44678", "44680", "44681", "44682", "44687", "44688", "44689", "44690", "44691", "44695", "44697", "44702", "44705", "44711", "44707", "44708", "44718", "44720", "44730", "44802", "44830", "44804", "44805", "44807", "44809", "44811", "44813", "44814", "44815", "44889", "44818", "44820", "44822", "44824", "44825", "44826", "44827", "44828", "44833", "44836", "44883", "44837", "44838", "44839", "44840", "44841", "44842", "44843", "44844", "44846", "44847", "44848", "44849", "44850", "44851", "44853", "44854", "44855", "44857", "44859", "44860", "44861", "44862", "44864", "44865", "44866", "44867", "44870", "44874", "44875", "44878", "44880", "44881", "44882", "44887", "44890", "44901", "44904", "44906", "44907", "45001", "45002", "45003", "45005", "45014", "45011", "45013", "45030", "45032", "45034", "45036", "45039", "45040", "45041", "45042", "45050", "45052", "45053", "45055", "45056", "45061", "45062", "45063", "45064", "45065", "45066", "45067", "45068", "45069", "45070", "45101", "45102", "45103", "45105", "45106", "45107", "45112", "45113", "45115", "45118", "45119", "45120", "45121", "45122", "45150", "45123", "45130", "45131", "45132", "45133", "45135", "45140", "45142", "45144", "45159", "45147", "45152", "45153", "45154", "45155", "45157", "45158", "45160", "45162", "45164", "45166", "45167", "45169", "45171", "45172", "45174", "45176", "45177", "45202", "45203", "45205", "45212", "45206", "45208", "45227", "45209", "45211", "45236", "45215", "45217", "45240", "45219", "45220", "45222", "45224", "45251", "45230", "45231", "45233", "45238", "45241", "45242", "45243", "45255", "45249", "45234", "45258", "45301", "45302", "45303", "45304", "45305", "45459", "45306", "45307", "45308", "45309", "45310", "45311", "45320", "45312", "45314", "45315", "45317", "45318", "45356", "45319", "45321", "45322", "45323", "45324", "45327", "45328", "45330", "45331", "45332", "45333", "45334", "45335", "45336", "45337", "45383", "45338", "45359", "45340", "45341", "45344", "45342", "45345", "45346", "45347", "45362", "45349", "45350", "45351", "45352", "45354", "45358", "45360", "45361", "45363", "45380", "45365", "45368", "45369", "45370", "45371", "45372", "45373", "45377", "45378", "45381", "45382", "45384", "45385", "45387", "45388", "45389", "47390", "45401", "45406", "45402", "45404", "45405", "45409", "45432", "45414", "45426", "45417", "45420", "45424", "45429", "45433", "45437", "45449", "45501", "45601", "45612", "45613", "45653", "45614", "45616", "45617", "45618", "45619", "45620", "45631", "45621", "45623", "45628", "45629", "45694", "45630", "45692", "45638", "45640", "45643", "45644", "45645", "45646", "45661", "45647", "45648", "45651", "45652", "45656", "45657", "45658", "45659", "45660", "45662", "45669", "45672", "45673", "45674", "45677", "45678", "45679", "45680", "45681", "45682", "45684", "45685", "45686", "45688", "45690", "45693", "45696", "45697", "45698", "45701", "45710", "45711", "45732", "45784", "45713", "45714", "45715", "45719", "45720", "45723", "45724", "45744", "45767", "45735", "45739", "45740", "45760", "45742", "45743", "45771", "45745", "45750", "45761", "45780", "45764", "45766", "45768", "45773", "45769", "45770", "45772", "45778", "45779", "45783", "45786", "45801", "45806", "45807", "45817", "45810", "45812", "45813", "45814", "45820", "45821", "45879", "45822", "45826", "45827", "45873", "45828", "45830", "45831", "45832", "45833", "45835", "45836", "45840", "45843", "45844", "45845", "45865", "45846", "45848", "45849", "45850", "45851", "45853", "45855", "45856", "45858", "45859", "45860", "45861", "45862", "45882", "45863", "45864", "45866", "45867", "45868", "45869", "45870", "45871", "45872", "45874", "45891", "45875", "45876", "45877", "45880", "45881", "45883", "45884", "45885", "45886", "45887", "45888", "45889", "45890", "45893", "45894", "45895", "45896", "45898", "45899", "46001", "46011", "46016", "46017", "46030", "46034", "46031", "46072", "46032", "46035", "46036", "46038", "46039", "46902", "46040", "46041", "46044", "46047", "46048", "46049", "46050", "46051", "46052", "46055", "46056", "46057", "46058", "46060", "46063", "46064", "46065", "46067", "46068", "46069", "46070", "46071", "46074", "46075", "46076", "46077", "46102", "46103", "46104", "46105", "46106", "46131", "46107", "46111", "46112", "46113", "46115", "46117", "46118", "46120", "46121", "46122", "46124", "46125", "46126", "46127", "46128", "46130", "46133", "46135", "46140", "46142", "46144", "46148", "46149", "46150", "46151", "46154", "46156", "46173", "46157", "46158", "46160", "46161", "46163", "46164", "46165", "46166", "46167", "46168", "46171", "46172", "46175", "46176", "46180", "46181", "46182", "46183", "46184", "46186", "46201", "46204", "46203", "46220", "46206", "46208", "46254", "46236", "46227", "46218", "46219", "46241", "46222", "46224", "46226", "46229", "46234", "46239", "46240", "46256", "46268", "46301", "46302", "46303", "46304", "46307", "46310", "46311", "46375", "46312", "46319", "46320", "46321", "46322", "46323", "46324", "46340", "46382", "46341", "46342", "46345", "46346", "46347", "46392", "46348", "46374", "46349", "46350", "46356", "46360", "46365", "46366", "46368", "46371", "46372", "46373", "46376", "46377", "46379", "46383", "46385", "46390", "46391", "46394", "46401", "46403", "46404", "46405", "46407", "46410", "46501", "46502", "46504", "46506", "46507", "46516", "46508", "46510", "46580", "46511", "46513", "46524", "46526", "46530", "46531", "46532", "46534", "46614", "46536", "46537", "46538", "46555", "46539", "46540", "46542", "46543", "46567", "46544", "46550", "46552", "46553", "46554", "46556", "46561", "46562", "46563", "46565", "46570", "46571", "46573", "46574", "46590", "46595", "46601", "46615", "46619", "46701", "46702", "46750", "46703", "46704", "46705", "46747", "46706", "46710", "46711", "46714", "46721", "46723", "46725", "46730", "46731", "46732", "46733", "46737", "46738", "46740", "46741", "46765", "46742", "46743", "46745", "46746", "46748", "46755", "46759", "46760", "46761", "46763", "46787", "46766", "46767", "46770", "46771", "46772", "46773", "46774", "46776", "46777", "46779", "46780", "46781", "46782", "46783", "46784", "46795", "46785", "46786", "46788", "46789", "46791", "46792", "46793", "46794", "46796", "46797", "46798", "46799", "46802", "46809", "46805", "46806", "46808", "46815", "46825", "46901", "46910", "46975", "46911", "46970", "46929", "46914", "46915", "46916", "46917", "46919", "46952", "46920", "46922", "46923", "46926", "46928", "46931", "46932", "46933", "46936", "46937", "46939", "46940", "46941", "46992", "46942", "46962", "46945", "46946", "46947", "46950", "46951", "46957", "46958", "46960", "46965", "46974", "46978", "46979", "46980", "46982", "46984", "46985", "46987", "46988", "46989", "46990", "46991", "46994", "46996", "47001", "47025", "47006", "47010", "47012", "47016", "47017", "47018", "47019", "47020", "47043", "47021", "47022", "47023", "47042", "47024", "47030", "47031", "47032", "47033", "47034", "47037", "47040", "47039", "47041", "47102", "47170", "47106", "47164", "47108", "47167", "47111", "47112", "47114", "47115", "47161", "47116", "47118", "47117", "47119", "47120", "47122", "47124", "47125", "47126", "47130", "47129", "47135", "47136", "47137", "47138", "47140", "47141", "47143", "47145", "47146", "47147", "47150", "47162", "47163", "47165", "47166", "47172", "47201", "47220", "47223", "47224", "47225", "47226", "47227", "47228", "47229", "47230", "47231", "47232", "47234", "47235", "47240", "47243", "47250", "47244", "47245", "47246", "47260", "47263", "47264", "47265", "47270", "47272", "47273", "47274", "47280", "47281", "47282", "47283", "47302", "47305", "47320", "47322", "47324", "47325", "47326", "47371", "47327", "47330", "47374", "47331", "47334", "47335", "47336", "47337", "47338", "47339", "47340", "47341", "47342", "47344", "47345", "47346", "47348", "47351", "47352", "47353", "47354", "47355", "47356", "47357", "47358", "47359", "47360", "47361", "47362", "47366", "47367", "47368", "47369", "47370", "47373", "47380", "47394", "47383", "47384", "47385", "47386", "47387", "47388", "47392", "47393", "47396", "47408", "47401", "47404", "47420", "47421", "47424", "47458", "47427", "47429", "47431", "47432", "47433", "47434", "47435", "47436", "47437", "47438", "47441", "47443", "47445", "47446", "47448", "47449", "47451", "47452", "47454", "47455", "47456", "47459", "47460", "47462", "47463", "47464", "47465", "47467", "47468", "47469", "47470", "47471", "47501", "47512", "47513", "47586", "47515", "47516", "47520", "47521", "47522", "47523", "47524", "47527", "47529", "47550", "47532", "47535", "47537", "47541", "47542", "47545", "47546", "47553", "47557", "47558", "47561", "47562", "47564", "47567", "47568", "47575", "47577", "47578", "47579", "47581", "47584", "47585", "47588", "47590", "47591", "47596", "47597", "47598", "47601", "47610", "47611", "47635", "47612", "47633", "47613", "47639", "47616", "47617", "47618", "47619", "47660", "47620", "47630", "47631", "47634", "47637", "47638", "47670", "47648", "47649", "47654", "47665", "47666", "47708", "47712", "47710", "47714", "47715", "47802", "47803", "47805", "47807", "47831", "47832", "47833", "47840", "47834", "47836", "47837", "47838", "47841", "47842", "47845", "47846", "47847", "47848", "47849", "47850", "47851", "47852", "47853", "47854", "47855", "47857", "47858", "47859", "47861", "47862", "47863", "47866", "47869", "47870", "47871", "47872", "47874", "47875", "47876", "47878", "47879", "47880", "47881", "47882", "47884", "47905", "47901", "47916", "47917", "47918", "47920", "47921", "47922", "47923", "47924", "47925", "47926", "47928", "47929", "47930", "47932", "47933", "47940", "47941", "47942", "47943", "47944", "47946", "47948", "47949", "47950", "47951", "47952", "47987", "47954", "47955", "47957", "47958", "47959", "47960", "47963", "47964", "47965", "47966", "47967", "47968", "47969", "47970", "47971", "47974", "47975", "47977", "47978", "47980", "47981", "47982", "47983", "47989", "47990", "47991", "47992", "47993", "47994", "47995", "47906", "48001", "48002", "48005", "48003", "48004", "48006", "48097", "48099", "48012", "48014", "48015", "48090", "48017", "48021", "48022", "48023", "48025", "48037", "48026", "48066", "48027", "48054", "48028", "48030", "48032", "48046", "48038", "48044", "48039", "48040", "48061", "48041", "48045", "48047", "48048", "48049", "48059", "48062", "48065", "48068", "48070", "48071", "48083", "48072", "48074", "48076", "48079", "48080", "48094", "48101", "48103", "48105", "48104", "48111", "48116", "48117", "48118", "48120", "48122", "48124", "48127", "48130", "48131", "48133", "48134", "48135", "48137", "48169", "48138", "48139", "48140", "48182", "48141", "48143", "48144", "48145", "48146", "48150", "48152", "48157", "48158", "48159", "48160", "48161", "48164", "48165", "48166", "48167", "48335", "48170", "48173", "48174", "48180", "48168", "48176", "48177", "48178", "48179", "48183", "48184", "48185", "48187", "48189", "48190", "48191", "48197", "48195", "48192", "48193", "48202", "48203", "48212", "48204", "48205", "48207", "48208", "48233", "48209", "48210", "48214", "48230", "48218", "48223", "48219", "48221", "48220", "48224", "48227", "48228", "48234", "48235", "48236", "48237", "48238", "48239", "48304", "48302", "48308", "48307", "48309", "48311", "48317", "48320", "48343", "48326", "48322", "48327", "48329", "48333", "48336", "48346", "48347", "48350", "48353", "48356", "48361", "48366", "48428", "48367", "48371", "48390", "48376", "48381", "48387", "48393", "48401", "48450", "48410", "48411", "48412", "48413", "48414", "48415", "48416", "48417", "48418", "48419", "48471", "48420", "48421", "48446", "48422", "48423", "48426", "48472", "48427", "48429", "48430", "48433", "48504", "48434", "48435", "48436", "48451", "48437", "48438", "48519", "48440", "48441", "48442", "48444", "48445", "48449", "48473", "48453", "48454", "48455", "48456", "48457", "48458", "48460", "48461", "48462", "48463", "48464", "48466", "48467", "48468", "48469", "48470", "48475", "48476", "48480", "48502", "48505", "48507", "48509", "48532", "48601", "48603", "48610", "48611", "48612", "48652", "48655", "48615", "48637", "48616", "48617", "48618", "48619", "48621", "48620", "48622", "48623", "48624", "48625", "48626", "48627", "48628", "48629", "48630", "48631", "48632", "48633", "48634", "48654", "48636", "48647", "48640", "48649", "48650", "48651", "48653", "48656", "48657", "48658", "48659", "48661", "48701", "48723", "48703", "48705", "48740", "48706", "48708", "48720", "48755", "48762", "48722", "48724", "48725", "48726", "48727", "48744", "48728", "48729", "48730", "48731", "48732", "48733", "48734", "48735", "48737", "48738", "48750", "48739", "48741", "48742", "48745", "48746", "48747", "48748", "48770", "48749", "48754", "48756", "48757", "48758", "48759", "48760", "48761", "48763", "48767", "48768", "48801", "48858", "48864", "48806", "48807", "48831", "48808", "48809", "48811", "48812", "48813", "48815", "48816", "48817", "48867", "48818", "48819", "48854", "48820", "48821", "48822", "48823", "48827", "48829", "48830", "48832", "48877", "48833", "48834", "48835", "48836", "48837", "48838", "48840", "48841", "48842", "48843", "48845", "48846", "48847", "48848", "48849", "48850", "48851", "48852", "48853", "48856", "48871", "48857", "48872", "48860", "48861", "48862", "48865", "48866", "48873", "48874", "48875", "48876", "48878", "48879", "48880", "48881", "48882", "48883", "48884", "48888", "48885", "48886", "48889", "48890", "48891", "48892", "48893", "48894", "48895", "48896", "48897", "48933", "48917", "48924", "48910", "49001", "49009", "49004", "49007", "49010", "49011", "49016", "49013", "49020", "49021", "49022", "49026", "49027", "49028", "49029", "49092", "49030", "49031", "49032", "49033", "49034", "49035", "49036", "49038", "49040", "49041", "49042", "49043", "49045", "49046", "49047", "49050", "49051", "49052", "49053", "49055", "49056", "49057", "49058", "49060", "49061", "49067", "49062", "49063", "49064", "49065", "49066", "49068", "49070", "49080", "49071", "49072", "49073", "49048", "49075", "49076", "49078", "49079", "49024", "49082", "49083", "49084", "49085", "49087", "49088", "49089", "49094", "49090", "49091", "49093", "49095", "49096", "49097", "49098", "49099", "49101", "49127", "49103", "49106", "49107", "49120", "49111", "49112", "49113", "49115", "49128", "49117", "49119", "49125", "49126", "49129", "49130", "49202", "49201", "49220", "49221", "49224", "49227", "49228", "49229", "49230", "49232", "49274", "49233", "49234", "49235", "49236", "49237", "49238", "49270", "49239", "49240", "49241", "49242", "49245", "49246", "49247", "49248", "49249", "49250", "49251", "49252", "49254", "49255", "49256", "49258", "49259", "49261", "49262", "49263", "49264", "49265", "49266", "49267", "49268", "49269", "49271", "49272", "49276", "49277", "49279", "49282", "49283", "49284", "49285", "49286", "49287", "49288", "49289", "49301", "49302", "49316", "49303", "49330", "49304", "49305", "49306", "49307", "49309", "49310", "49340", "49311", "49349", "49314", "49315", "49317", "49318", "49319", "49341", "49320", "49321", "49322", "49329", "49323", "49325", "49326", "49327", "49337", "49328", "49348", "49331", "49332", "49333", "49335", "49336", "49338", "49339", "49343", "49342", "49344", "49345", "49346", "49347", "49401", "49402", "49403", "49451", "49404", "49405", "49454", "49406", "49408", "49409", "49410", "49411", "49412", "49415", "49417", "49428", "49419", "49420", "49421", "49423", "49425", "49457", "49426", "49427", "49430", "49431", "49435", "49436", "49437", "49440", "49444", "49445", "49446", "49455", "49448", "49449", "49450", "49452", "49453", "49456", "49458", "49459", "49460", "49461", "49464", "49418", "49501", "49503", "49504", "49505", "49506", "49512", "49509", "49507", "49508", "49601", "49610", "49611", "49612", "49613", "49614", "49615", "49616", "49617", "49618", "49638", "49619", "49620", "49621", "49622", "49623", "49625", "49683", "49626", "49627", "49628", "49629", "49630", "49631", "49632", "49633", "49635", "49636", "49637", "49643", "49639", "49640", "49642", "49644", "49645", "49646", "49648", "49649", "49650", "49651", "49653", "49654", "49655", "49656", "49657", "49659", "49660", "49663", "49664", "49665", "49666", "49667", "49668", "49670", "49673", "49674", "49675", "49676", "49677", "49679", "49680", "49682", "49684", "49686", "49688", "49689", "49690", "49701", "49705", "49706", "49707", "49709", "49710", "49712", "49713", "49715", "49717", "49718", "49719", "49720", "49721", "49722", "49723", "49724", "49788", "49725", "49726", "49727", "49728", "49729", "49735", "49733", "49736", "49740", "49738", "49743", "49744", "49745", "49746", "49747", "49748", "49749", "49751", "49752", "49753", "49755", "49756", "49757", "49759", "49760", "49761", "49762", "49764", "49765", "49766", "49768", "49769", "49770", "49774", "49775", "49776", "49777", "49779", "49780", "49781", "49782", "49783", "49791", "49793", "49795", "49796", "49797", "49799", "49801", "49802", "49913", "49806", "49807", "49808", "49812", "49814", "49815", "49816", "49817", "49818", "49829", "49820", "49821", "49825", "49827", "49831", "49841", "49835", "49836", "49837", "49838", "49839", "49840", "49845", "49847", "49874", "49848", "49849", "49853", "49868", "49854", "49855", "49858", "49861", "49862", "49863", "49866", "49870", "49871", "49872", "49873", "49876", "49878", "49879", "49880", "49881", "49883", "49884", "49885", "49886", "49887", "49891", "49892", "49893", "49894", "49895", "49896", "49901", "49902", "49903", "49905", "49931", "49908", "49946", "49910", "49911", "49938", "49912", "49915", "49916", "49917", "49918", "49919", "49920", "49922", "49925", "49927", "49929", "49930", "49934", "49935", "49945", "49947", "49948", "49950", "49952", "49953", "49955", "49958", "49959", "49960", "49961", "49962", "49963", "49964", "49965", "49967", "49968", "49969", "49970", "49971", "50002", "50003", "50005", "50006", "50126", "50007", "50008", "50009", "50317", "50010", "50014", "50020", "50023", "50022", "50025", "50026", "50027", "50028", "50029", "50031", "50032", "50034", "50035", "50036", "50038", "50039", "50040", "50041", "50042", "50044", "50046", "50047", "50048", "50049", "50050", "50051", "50054", "50055", "50056", "50058", "50060", "50061", "50063", "50065", "50066", "50067", "50068", "50069", "50070", "50071", "50072", "50073", "50074", "50075", "50076", "50078", "50102", "50103", "50104", "50105", "50106", "50107", "50108", "50109", "50110", "50111", "50112", "50115", "50116", "50118", "50119", "50120", "50122", "50123", "50124", "50125", "50128", "50129", "50130", "50131", "50132", "50133", "50144", "50135", "50136", "50137", "50138", "50139", "50140", "50141", "50142", "50143", "50145", "50146", "50147", "50148", "50149", "50150", "50151", "50153", "50154", "50155", "50156", "50157", "50158", "50160", "50161", "50162", "50163", "50164", "50166", "50167", "50168", "50169", "50170", "50171", "50173", "50174", "50201", "50206", "50207", "50208", "50210", "50211", "50212", "50213", "50214", "50216", "50217", "50219", "50220", "50223", "50225", "50226", "50228", "50229", "50230", "50231", "50232", "50233", "50234", "50235", "50236", "50237", "50238", "50239", "50240", "50241", "50243", "50244", "50246", "50247", "50248", "50249", "50250", "50251", "50830", "50255", "50257", "50258", "50261", "50262", "50263", "50264", "50265", "50325", "50268", "50269", "50271", "50272", "50273", "50274", "50275", "50276", "50277", "50278", "50318", "50315", "50310", "50311", "50313", "50321", "50322", "50323", "50309", "50401", "50420", "50421", "50423", "50438", "50424", "50428", "50430", "50431", "50432", "50434", "50435", "50436", "50440", "50441", "50444", "50446", "50447", "50448", "50449", "50450", "50451", "50452", "50453", "50456", "50457", "50458", "50459", "50460", "50461", "50464", "50465", "50466", "50468", "50469", "50470", "50471", "50472", "50473", "50475", "50476", "50477", "50478", "50479", "50480", "50482", "50483", "50484", "50501", "50510", "50511", "50514", "50578", "50536", "50516", "50517", "50518", "50519", "50520", "50522", "50523", "50524", "50525", "50527", "50528", "50529", "50530", "50531", "50532", "50533", "50535", "50538", "50539", "50540", "50541", "50542", "50543", "50544", "50546", "50574", "50548", "50551", "50554", "50556", "50557", "50558", "50561", "50563", "50565", "50566", "50567", "50568", "50570", "50571", "50573", "50575", "50576", "50577", "50579", "50581", "50582", "50583", "50585", "50586", "50588", "50590", "50591", "50592", "50593", "50594", "50595", "50597", "50598", "50599", "50601", "50602", "50603", "50604", "50625", "50650", "50607", "50609", "50613", "50616", "50619", "50621", "50622", "50623", "50624", "50626", "50627", "50628", "50629", "50630", "50631", "50635", "50634", "50636", "50638", "50641", "50642", "50643", "50644", "50647", "50648", "50651", "50652", "50653", "50654", "50655", "50658", "50659", "50660", "50662", "50665", "50666", "50667", "50668", "50669", "50670", "50677", "50672", "50673", "50674", "50675", "50676", "50680", "50682", "50701", "50801", "50831", "50833", "50854", "50836", "50837", "50840", "50841", "50843", "50845", "50846", "50847", "50849", "50851", "50853", "50858", "50859", "50860", "50861", "50862", "50863", "50864", "51001", "51002", "51003", "51004", "51005", "51006", "51007", "51008", "51009", "51010", "51012", "51014", "51016", "51018", "51019", "51020", "51022", "51023", "51024", "51025", "51026", "51027", "51028", "51029", "51030", "51031", "51033", "51034", "51035", "51036", "51037", "51038", "51039", "51040", "51041", "51045", "51046", "51047", "51048", "51049", "51050", "51052", "51053", "51054", "51055", "51058", "51060", "51061", "51062", "51063", "51101", "51201", "51230", "51231", "51249", "51234", "51235", "51237", "51238", "51239", "51240", "51241", "51242", "51243", "51245", "51246", "51247", "51248", "51250", "51301", "51331", "51333", "51334", "51338", "51340", "51341", "51342", "51345", "51346", "51347", "51350", "51351", "51354", "51355", "51357", "51358", "51360", "51363", "51364", "51365", "51366", "51401", "51430", "51431", "51433", "51436", "51439", "51440", "51441", "51442", "51443", "51444", "51445", "51446", "51448", "51449", "51450", "51451", "51452", "51453", "51454", "51455", "51458", "51460", "51461", "51463", "51465", "51466", "51467", "51503", "68111", "51521", "51523", "51525", "51526", "51527", "51528", "51529", "51530", "51531", "51537", "51532", "51533", "51534", "51535", "51536", "51540", "51555", "51543", "51544", "51546", "51549", "51551", "51552", "51553", "51554", "51556", "51557", "51558", "51572", "51559", "51560", "51562", "51563", "51564", "51565", "51566", "51570", "51571", "51573", "51575", "51576", "51577", "51579", "51601", "51630", "51631", "51632", "51636", "51637", "51638", "51639", "51640", "51646", "51649", "51650", "51651", "51652", "51653", "51654", "51656", "52002", "52001", "52030", "52031", "52032", "52033", "52035", "52042", "52037", "52038", "52040", "52043", "52045", "52046", "52047", "52049", "52050", "52052", "52053", "52054", "52056", "52057", "52060", "52064", "52065", "52068", "52069", "52070", "52072", "52073", "52075", "52076", "52077", "52078", "52079", "52101", "52132", "52133", "52134", "52135", "52136", "52141", "52142", "52144", "52146", "52147", "52149", "52151", "52154", "52155", "52156", "52157", "52158", "52159", "52160", "52161", "52162", "52163", "52165", "52166", "52168", "52169", "52171", "52172", "52175", "52201", "52202", "52203", "52205", "52206", "52404", "52207", "52208", "52209", "52210", "52211", "52212", "52213", "52214", "52215", "52216", "52218", "52220", "52222", "52223", "52224", "52225", "52227", "52228", "52229", "52233", "52402", "52235", "52237", "52240", "52241", "52247", "52248", "52249", "52251", "52253", "52254", "52255", "52301", "52302", "52305", "52306", "52307", "52308", "52309", "52310", "52313", "52314", "52315", "52316", "52317", "52318", "52320", "52321", "52322", "52323", "52324", "52325", "52326", "52327", "52329", "52330", "52332", "52333", "52334", "52335", "52336", "52337", "52338", "52339", "52340", "52342", "52344", "52345", "52346", "52347", "52348", "52349", "52351", "52352", "52353", "52354", "52356", "52358", "52361", "52362", "52401", "52501", "52530", "52531", "52533", "52534", "52535", "52565", "52536", "52537", "52540", "52542", "52543", "52544", "52548", "52549", "52551", "52552", "52553", "52554", "52555", "52556", "52560", "52561", "52563", "52566", "52567", "52568", "52569", "52570", "52571", "52574", "52576", "52577", "52580", "52581", "52583", "52584", "52585", "52586", "52590", "52591", "52594", "52595", "52601", "52619", "52620", "52621", "52623", "52641", "52624", "52625", "52626", "52627", "52631", "52632", "52635", "52637", "52638", "52639", "52640", "52644", "52645", "52646", "52647", "52649", "52651", "52652", "52653", "52654", "52655", "52656", "52658", "52659", "52701", "52720", "52721", "52722", "52726", "52728", "52729", "52730", "52732", "52731", "52738", "52739", "52742", "52745", "52746", "52747", "52748", "52749", "52750", "52751", "52753", "52754", "52755", "52756", "52757", "52758", "52761", "52766", "52767", "52768", "52769", "52772", "52773", "52776", "52777", "52778", "52802", "52806", "53001", "53002", "53095", "53003", "53004", "53045", "53006", "53048", "53007", "53010", "53011", "53012", "53013", "53070", "53014", "53015", "53016", "53017", "53022", "53018", "53019", "53065", "53020", "53042", "53021", "53023", "53024", "53027", "53029", "53032", "53033", "53034", "53035", "53036", "53037", "53038", "53094", "53039", "53040", "53044", "53085", "53046", "53047", "53049", "53050", "53051", "53056", "53057", "53058", "53059", "53060", "53061", "53063", "53064", "53066", "53069", "53072", "53073", "53074", "53075", "53076", "53078", "53079", "53080", "53081", "53086", "53088", "53089", "53091", "53092", "53093", "53181", "53103", "53150", "53104", "53105", "53108", "53154", "53109", "53110", "53172", "53114", "53115", "53118", "53119", "53149", "53120", "53121", "53122", "53125", "53191", "53126", "53127", "53128", "53129", "53132", "53130", "53137", "53138", "53139", "53140", "53158", "53151", "53147", "53148", "53152", "53153", "53156", "53190", "53157", "53159", "53167", "53168", "53170", "53171", "53176", "53177", "53178", "53179", "53182", "53183", "53184", "53185", "53186", "53192", "53194", "53195", "53203", "53202", "53204", "53219", "53205", "53206", "53207", "53208", "53209", "53210", "53211", "53212", "53226", "53214", "53216", "53217", "53218", "53220", "53221", "53225", "53223", "53227", "53403", "53404", "53406", "53501", "53502", "53536", "53503", "53504", "53505", "53506", "53507", "53533", "53508", "53510", "53511", "53515", "53572", "53516", "53517", "53518", "53520", "53521", "53589", "53522", "53523", "53538", "53525", "53526", "53527", "53528", "53529", "53530", "53531", "53532", "53534", "53535", "53537", "53540", "53541", "53543", "53544", "53545", "53549", "53550", "53551", "53553", "53554", "53555", "53556", "53588", "53557", "53558", "53559", "53590", "53560", "53561", "53562", "53563", "53565", "53566", "53569", "53570", "53571", "53573", "53581", "53574", "53575", "53576", "53577", "53578", "53579", "53580", "53582", "53583", "53584", "53585", "53586", "53587", "53593", "53594", "53597", "53598", "53599", "53703", "53714", "53705", "53711", "53715", "53716", "53801", "53802", "53803", "53804", "53805", "53806", "53807", "53808", "53809", "53810", "53811", "53812", "53813", "53816", "53817", "53818", "53820", "53821", "53825", "53826", "53901", "53910", "53911", "53955", "53913", "53916", "53919", "53946", "53920", "53922", "53923", "53956", "53924", "53925", "53926", "53928", "53929", "53930", "53931", "53932", "53933", "53934", "53935", "53936", "53937", "53939", "53940", "53941", "53959", "53942", "53943", "53944", "53965", "53947", "53948", "53949", "53950", "53951", "53952", "53953", "53954", "53960", "53961", "53962", "53963", "53964", "53968", "53969", "54001", "54002", "54003", "54011", "54004", "54005", "54006", "54007", "54009", "54020", "54013", "54014", "54015", "54016", "54017", "54021", "54022", "54023", "54024", "54025", "54026", "54027", "54028", "54101", "54102", "54103", "54104", "54106", "54165", "54107", "54110", "54111", "54112", "54113", "54130", "54114", "54115", "54120", "54121", "54123", "54124", "54174", "54125", "54126", "54128", "54129", "54135", "54136", "54137", "54138", "54139", "54140", "54141", "54143", "54149", "54150", "54151", "54152", "54153", "54154", "54155", "54156", "54157", "54160", "54161", "54162", "54166", "54169", "54170", "54173", "54175", "54177", "54180", "54201", "54202", "54204", "54205", "54207", "54208", "54209", "54210", "54211", "54212", "54213", "54214", "54215", "54216", "54217", "54220", "54227", "54228", "54229", "54230", "54232", "54234", "54235", "54240", "54241", "54245", "54246", "54247", "54302", "54303", "54301", "54304", "54474", "54403", "54405", "54406", "54407", "54408", "54409", "54410", "54411", "54412", "54449", "54413", "54414", "54499", "54415", "54416", "54417", "54420", "54421", "54422", "54423", "54424", "54425", "54426", "54448", "54427", "54428", "54433", "54435", "54436", "54437", "54440", "54442", "54487", "54443", "54446", "54447", "54450", "54451", "54452", "54455", "54456", "54457", "54458", "54459", "54460", "54463", "54464", "54465", "54466", "54467", "54494", "54470", "54471", "54473", "54476", "54475", "54479", "54480", "54481", "54484", "54485", "54486", "54488", "54489", "54490", "54491", "54493", "54498", "54501", "54511", "54520", "54512", "54513", "54514", "54517", "54519", "54521", "54524", "54552", "54525", "54526", "54530", "54527", "54529", "54531", "54532", "54534", "54536", "54537", "54538", "54539", "54540", "54541", "54566", "54542", "54545", "54546", "54547", "54548", "54550", "54554", "54555", "54556", "54557", "54558", "54559", "54560", "54561", "54562", "54563", "54564", "54568", "54601", "54610", "54611", "54612", "54613", "54614", "54615", "54616", "54618", "54619", "54656", "54621", "54622", "54623", "54624", "54625", "54626", "54627", "54628", "54629", "54630", "54631", "54632", "54634", "54635", "54636", "54638", "54639", "54642", "54643", "54644", "54645", "54646", "54648", "54649", "54650", "54651", "54652", "54653", "54654", "54655", "54658", "54659", "54660", "54661", "54662", "54664", "54665", "54666", "54667", "54669", "54670", "54703", "54720", "54721", "54736", "54722", "54723", "54724", "54725", "54726", "54727", "54728", "54729", "54730", "54731", "54766", "54732", "54733", "54735", "54737", "54738", "54739", "54740", "54741", "54742", "54743", "54745", "54746", "54747", "54748", "54749", "54751", "54750", "54754", "54755", "54756", "54757", "54758", "54759", "54760", "54761", "54762", "54763", "54765", "54767", "54768", "54769", "54770", "54771", "54772", "54773", "54801", "54812", "54806", "54810", "54813", "54814", "54817", "54819", "54820", "54847", "54821", "54822", "54824", "54829", "54827", "54828", "54830", "54832", "54835", "54867", "54880", "54837", "54838", "54839", "54840", "54841", "54868", "54842", "54843", "54844", "54871", "54848", "54849", "54850", "54853", "54854", "54856", "54858", "54859", "54861", "54896", "54864", "54865", "54870", "54872", "54873", "54874", "54875", "54876", "54888", "54889", "54890", "54891", "54893", "54895", "54902", "54901", "54903", "54909", "54911", "54913", "54921", "54922", "54923", "54926", "54927", "54928", "54929", "54930", "54931", "54932", "54933", "54935", "54940", "54983", "54941", "54942", "54943", "54944", "54945", "54946", "54947", "54948", "54949", "54950", "54952", "54956", "54960", "54961", "54962", "54963", "54964", "54965", "54966", "54967", "54968", "54969", "54970", "54982", "54971", "54974", "54984", "54977", "54978", "54979", "54980", "54981", "54985", "54986", "55001", "55003", "55082", "55005", "55006", "55007", "55008", "55009", "55010", "55011", "55012", "55013", "55014", "55016", "55017", "55018", "55057", "55019", "55020", "55021", "55024", "55025", "55026", "55027", "55029", "55030", "55031", "55032", "55033", "55037", "55038", "55040", "55041", "55042", "55043", "55044", "55045", "55046", "55047", "55073", "55049", "55060", "55051", "55052", "55053", "55055", "55056", "55063", "55065", "55066", "55069", "55068", "55070", "55071", "55072", "55074", "55075", "55076", "55079", "55080", "55084", "55085", "55087", "55088", "55090", "55092", "55106", "55101", "55107", "55117", "55104", "55116", "55113", "55108", "55109", "55110", "55111", "55112", "55114", "55118", "55121", "55128", "55122", "55124", "55125", "55127", "55150", "55301", "55374", "55302", "55303", "55304", "55343", "55337", "55307", "55362", "55308", "55309", "55310", "55311", "55369", "55312", "55313", "55314", "55315", "55317", "55316", "55318", "55319", "55320", "55321", "55322", "55323", "55324", "55325", "55327", "55328", "55329", "55389", "55330", "55331", "55332", "55333", "55334", "55335", "55336", "55338", "55339", "55340", "55341", "55342", "55344", "55345", "55349", "55350", "55352", "55353", "55354", "55355", "55356", "55357", "55358", "55359", "55360", "55361", "55363", "55364", "55366", "55367", "55368", "55370", "55371", "55372", "55373", "55375", "55376", "55378", "55379", "55381", "55382", "55384", "55385", "55386", "55387", "55388", "55390", "55391", "55395", "55396", "55398", "55401", "55402", "55403", "55406", "55407", "55408", "55424", "55411", "55418", "55414", "55415", "55416", "55417", "55419", "55420", "55421", "55422", "55423", "55426", "55427", "55429", "55428", "55438", "55432", "55448", "55449", "55439", "55442", "55443", "55447", "55601", "55602", "55616", "55603", "55614", "55604", "55605", "55606", "55609", "55612", "55613", "55615", "55779", "55723", "55704", "55705", "55706", "55707", "55708", "55709", "55711", "55712", "55713", "55716", "55724", "55718", "55720", "55719", "55721", "55722", "55725", "55771", "55726", "55731", "55732", "55733", "55734", "55735", "55736", "55738", "55741", "55793", "55744", "55746", "55748", "55750", "55751", "55753", "55756", "55757", "55792", "55760", "55763", "55764", "55765", "55767", "55768", "55769", "55775", "55780", "55781", "55782", "55783", "55786", "55787", "55790", "55791", "55795", "55797", "55798", "55802", "55806", "55803", "55807", "55810", "55901", "55904", "55909", "55910", "55912", "55917", "55918", "55919", "55920", "55921", "55922", "55923", "55924", "55925", "55926", "55927", "55944", "55929", "55931", "55932", "55934", "55935", "55936", "55939", "55940", "55941", "55943", "55945", "55981", "55946", "55947", "55949", "55950", "55951", "55952", "55953", "55954", "55955", "55956", "55957", "55959", "55987", "55960", "55961", "55962", "55963", "55964", "55965", "55967", "55969", "55970", "55971", "55972", "55974", "55975", "55976", "55979", "55982", "55983", "55992", "55985", "55990", "55991", "56001", "56003", "56007", "56009", "56010", "56098", "56011", "56013", "56014", "56016", "56017", "56019", "56020", "56021", "56023", "56024", "56025", "56026", "56027", "56028", "56029", "56073", "56031", "56032", "56033", "56034", "56035", "56036", "56037", "56039", "56041", "56042", "56043", "56044", "56045", "56046", "56048", "56050", "56051", "56052", "56054", "56055", "56056", "56057", "56058", "56060", "56062", "56063", "56065", "56068", "56069", "56071", "56072", "56074", "56078", "56080", "56081", "56082", "56083", "56085", "56087", "56088", "56089", "56090", "56091", "56093", "56096", "56097", "56101", "56110", "56111", "56113", "56114", "56115", "56116", "56117", "56119", "56120", "56121", "56122", "56123", "56127", "56128", "56129", "56131", "56134", "56136", "56137", "56138", "56156", "56141", "56142", "56143", "56144", "56145", "56149", "56150", "56151", "56152", "56153", "56155", "56157", "56158", "56159", "56160", "56161", "56162", "56164", "56167", "56168", "56169", "56170", "56171", "56172", "56174", "56175", "56176", "56178", "56180", "56181", "56183", "56185", "56186", "56187", "56201", "56207", "56208", "56209", "56211", "56212", "56214", "56215", "56216", "56218", "56219", "56220", "56221", "56222", "56223", "56225", "56226", "56228", "56245", "56230", "56231", "56232", "56235", "56236", "56237", "56239", "56240", "56241", "56243", "56244", "56248", "56249", "56251", "56252", "56253", "56255", "56256", "56257", "56258", "56260", "56262", "56263", "56264", "56265", "56266", "56267", "56270", "56271", "56273", "56276", "56277", "56278", "56279", "56280", "56281", "56282", "56283", "56284", "56285", "56288", "56289", "56291", "56292", "56293", "56294", "56295", "56296", "56297", "56301", "56307", "56308", "56309", "56310", "56311", "56312", "56313", "56314", "56315", "56316", "56364", "56318", "56319", "56320", "56321", "56323", "56324", "56325", "56326", "56349", "56328", "56329", "56330", "56331", "56352", "56332", "56333", "56334", "56335", "56336", "56338", "56339", "56340", "56341", "56342", "56343", "56345", "56347", "56350", "56353", "56354", "56355", "56356", "56358", "56359", "56360", "56361", "56362", "56367", "56368", "56369", "56373", "56374", "56376", "56377", "56378", "56379", "56381", "56382", "56384", "56385", "56386", "56387", "56401", "56425", "56431", "56433", "56434", "56435", "56437", "56438", "56440", "56441", "56444", "56442", "56443", "56446", "56447", "56449", "56450", "56452", "56453", "56455", "56458", "56461", "56464", "56465", "56466", "56467", "56468", "56469", "56470", "56472", "56473", "56474", "56475", "56477", "56479", "56481", "56482", "56484", "56501", "56510", "56511", "56554", "56514", "56515", "56516", "56517", "56540", "56518", "56519", "58075", "56520", "56521", "56522", "56523", "56524", "56525", "56527", "56528", "56573", "56529", "56531", "56534", "56535", "56536", "56537", "56541", "56542", "56543", "56544", "56545", "56546", "56547", "56548", "56549", "56550", "56551", "56552", "56553", "56556", "56557", "56560", "56566", "56567", "56569", "56570", "56571", "56572", "56574", "56575", "56576", "56579", "56580", "56581", "56584", "56585", "56586", "56587", "56588", "56589", "56590", "56591", "56592", "56593", "56594", "56601", "56621", "56623", "56626", "56627", "56628", "56629", "56630", "56636", "56633", "56634", "56657", "56637", "56639", "56644", "56646", "56647", "56649", "56650", "56651", "56653", "56654", "56655", "56660", "56661", "56662", "56663", "56666", "56667", "56668", "56670", "56671", "56672", "56673", "56676", "56678", "56679", "56680", "56681", "56683", "56685", "56686", "56701", "56710", "56711", "56713", "56714", "56715", "56716", "56720", "58201", "56721", "56723", "56725", "56726", "56727", "56728", "56731", "56732", "56733", "56734", "56735", "56736", "56737", "56738", "56741", "56742", "56744", "56748", "56750", "56751", "56754", "56763", "56757", "56758", "56759", "56760", "56761", "56762", "57001", "57002", "57003", "57004", "57005", "57006", "57012", "57013", "57014", "57015", "57039", "57016", "57017", "57018", "57020", "57021", "57022", "57025", "57026", "57027", "57028", "57319", "57029", "57030", "57031", "57032", "57033", "57034", "57035", "57036", "57037", "57038", "57049", "57040", "57042", "57043", "57045", "57046", "57048", "57050", "57051", "57052", "57053", "57054", "57058", "57059", "57061", "57062", "57063", "57064", "57065", "57066", "57067", "57068", "57069", "57070", "57071", "57072", "57073", "57075", "57076", "57077", "57078", "57104", "57106", "57201", "57212", "57213", "57214", "57216", "57217", "57218", "57219", "57274", "57220", "57221", "57223", "57224", "57225", "57226", "57227", "57231", "57232", "57261", "57234", "57235", "57236", "57237", "57238", "57239", "57241", "57242", "57243", "57245", "57246", "57247", "57248", "57249", "57251", "57252", "57255", "57257", "57258", "57259", "57260", "57262", "57263", "57264", "57265", "57266", "57268", "57270", "57272", "57273", "57276", "57278", "57279", "57301", "57311", "57312", "57313", "57314", "57315", "57317", "57321", "57322", "57323", "57324", "57325", "57328", "57330", "57366", "57332", "57334", "57335", "57339", "57340", "57341", "57342", "57345", "57348", "57349", "57350", "57353", "57354", "57355", "57356", "57358", "57359", "57361", "57362", "57363", "57364", "57365", "57367", "57368", "57369", "57370", "57371", "57373", "57374", "57375", "57376", "57380", "57381", "57382", "57383", "57384", "57385", "57401", "57454", "57445", "57424", "57426", "57427", "57428", "57429", "57430", "57433", "57434", "57435", "57436", "57437", "57438", "57439", "57440", "57469", "57441", "57442", "57446", "57448", "57450", "57451", "57452", "57456", "57460", "57479", "57461", "57465", "57466", "57467", "57468", "57471", "57472", "57473", "57475", "57476", "57477", "57481", "57501", "57520", "57521", "57522", "57523", "57528", "57531", "57532", "57533", "57534", "57536", "57538", "57541", "57543", "57544", "57547", "57548", "57551", "57552", "57567", "57555", "57559", "57560", "57563", "57564", "57566", "57568", "57569", "57570", "57572", "57576", "57577", "57579", "57580", "57584", "57585", "57601", "57620", "57621", "57623", "57625", "57626", "57656", "57631", "57632", "57633", "57645", "57636", "57638", "57639", "57641", "57642", "57644", "57646", "57648", "57651", "57652", "57657", "57661", "57701", "57719", "57714", "57716", "57717", "57718", "57720", "57747", "57724", "57725", "57761", "57730", "57732", "57735", "57737", "57785", "57738", "57741", "57744", "57745", "57748", "57790", "57750", "57751", "57752", "57754", "57756", "57759", "57760", "57762", "57763", "57764", "57766", "57791", "57769", "57770", "57772", "57773", "57775", "57776", "57779", "57780", "57782", "57783", "57787", "57788", "57792", "57793", "57794", "58001", "58048", "58006", "58011", "58012", "58015", "58016", "58017", "58018", "58021", "58027", "58029", "58030", "58031", "58032", "58033", "58035", "58038", "58040", "58041", "58042", "58043", "58045", "58046", "58047", "58049", "58051", "58052", "58053", "58054", "58058", "58059", "58060", "58061", "58062", "58063", "58064", "58067", "58068", "58071", "58072", "58077", "58078", "58081", "58102", "58103", "58204", "58210", "58212", "58214", "58228", "58220", "58218", "58222", "58225", "58227", "58229", "58230", "58231", "58233", "58235", "58237", "58238", "58240", "58243", "58249", "58250", "58251", "58254", "58256", "58257", "58258", "58259", "58261", "58262", "58265", "58266", "58272", "58267", "58269", "58270", "58271", "58273", "58274", "58275", "58276", "58277", "58278", "58282", "58301", "58316", "58317", "58318", "58321", "58324", "58329", "58330", "58332", "58348", "58335", "58338", "58341", "58344", "58345", "58346", "58351", "58352", "58365", "58356", "58357", "58361", "58380", "58366", "58367", "58368", "58369", "58372", "58374", "58377", "58379", "58384", "58385", "58401", "58413", "58416", "58418", "58420", "58421", "58486", "58424", "58467", "58425", "58428", "58482", "58433", "58436", "58438", "58439", "58456", "58441", "58442", "58443", "58444", "58445", "58448", "58451", "58454", "58455", "58458", "58460", "58461", "58463", "58464", "58466", "58472", "58474", "58475", "58494", "58478", "58479", "58480", "58481", "58483", "58487", "58488", "58490", "58492", "58495", "58496", "58497", "58504", "58501", "58520", "58563", "58521", "58523", "58528", "58538", "58529", "58530", "58531", "58576", "58572", "58533", "58535", "58540", "58541", "58542", "58544", "58545", "58561", "58552", "58554", "58559", "58560", "58562", "58565", "58570", "58571", "58573", "58575", "58577", "58579", "58580", "58581", "58601", "58621", "58622", "58623", "58636", "58640", "58630", "58631", "58632", "58634", "58638", "58639", "58652", "58645", "58646", "58647", "58649", "58650", "58651", "58653", "58655", "58656", "58701", "58704", "58710", "58711", "58736", "58716", "58718", "58721", "58722", "58723", "58725", "58727", "58730", "58733", "58759", "58740", "58741", "58744", "58746", "58748", "58750", "58752", "58755", "58756", "58757", "58760", "58761", "58762", "58763", "58765", "58770", "58771", "58772", "58773", "58775", "58776", "58790", "58779", "58781", "58782", "58783", "58784", "58785", "58787", "58788", "58792", "58793", "58795", "58801", "58830", "58831", "58833", "58835", "58843", "58844", "58845", "58849", "58852", "58853", "58854", "59001", "59003", "59006", "59007", "59008", "59010", "59011", "59012", "59013", "59014", "59015", "59016", "59018", "59019", "59020", "59022", "59024", "59025", "59026", "59027", "59028", "59029", "59030", "59031", "59032", "59033", "59034", "59035", "59036", "59037", "59038", "59039", "59041", "59043", "59044", "59046", "59047", "59050", "59053", "59054", "59055", "59057", "59087", "59059", "59062", "59063", "59064", "59065", "59066", "59067", "59068", "59069", "59070", "59071", "59072", "59074", "59075", "59077", "59078", "59079", "59083", "59085", "59086", "59088", "59089", "59101", "59102", "59105", "59201", "59211", "59254", "59212", "59213", "59214", "59215", "59217", "59218", "59219", "59221", "59222", "59223", "59225", "59226", "59230", "59241", "59243", "59247", "59248", "59250", "59252", "59253", "59255", "59256", "59258", "59259", "59260", "59261", "59262", "59263", "59270", "59274", "59275", "59276", "59301", "59311", "59312", "59313", "59314", "59330", "59316", "59317", "59318", "59322", "59323", "59324", "59326", "59327", "59332", "59344", "59337", "59339", "59347", "59349", "59351", "59353", "59354", "59401", "59405", "59410", "59411", "59412", "59414", "59416", "59417", "59418", "59419", "59420", "59421", "59422", "59424", "59425", "59427", "59430", "59432", "59433", "59434", "59435", "59436", "59457", "59442", "59443", "59444", "59446", "59447", "59448", "59450", "59451", "59452", "59453", "59454", "59460", "59462", "59463", "59464", "59465", "59467", "59468", "59469", "59471", "59472", "59474", "59477", "59479", "59482", "59483", "59484", "59485", "59486", "59487", "59489", "59501", "59520", "59521", "59522", "59523", "59524", "59525", "59526", "59527", "59528", "59529", "59530", "59531", "59532", "59537", "59538", "59540", "59542", "59544", "59545", "59546", "59547", "59601", "59602", "59631", "59632", "59633", "59634", "59635", "59636", "59638", "59639", "59642", "59643", "59644", "59645", "59648", "59701", "59710", "59711", "59713", "59714", "59718", "59716", "59715", "59720", "59721", "59722", "59724", "59725", "59727", "59728", "59729", "59730", "59733", "59735", "59736", "59739", "59740", "59741", "59743", "59745", "59746", "59747", "59748", "59749", "59751", "59752", "59754", "59755", "59756", "59758", "59759", "59760", "59761", "59762", "59801", "59802", "59808", "59820", "59821", "59823", "59824", "59825", "59826", "59827", "59828", "59829", "59830", "59831", "59832", "59833", "59834", "59837", "59840", "59843", "59844", "59845", "59847", "59851", "59853", "59854", "59855", "59856", "59858", "59859", "59860", "59864", "59865", "59866", "59868", "59870", "59871", "59872", "59873", "59874", "59875", "59901", "59910", "59911", "59912", "59913", "59914", "59915", "59936", "59917", "59918", "59919", "59920", "59922", "59923", "59925", "59927", "59930", "59931", "59932", "59933", "59934", "59935", "59937", "60002", "60046", "60005", "60007", "60010", "60014", "60013", "60015", "60018", "60016", "60020", "60073", "60021", "60022", "60026", "60029", "60030", "60031", "60033", "60034", "60035", "60040", "60041", "60042", "60043", "60091", "60044", "60045", "60047", "60048", "60050", "60053", "60056", "60060", "60061", "60062", "60064", "60067", "60068", "60069", "60070", "60071", "60072", "60075", "60077", "60085", "60081", "60082", "60083", "60084", "60088", "60089", "60090", "60093", "60095", "60096", "60097", "60098", "60099", "60101", "60102", "60103", "60133", "60104", "60106", "60107", "60108", "60109", "60110", "60111", "60146", "60112", "60178", "60113", "60115", "60118", "60119", "60120", "60123", "60126", "60129", "60130", "60304", "60131", "60134", "60175", "60135", "60136", "60142", "60137", "60188", "60139", "60140", "60141", "60143", "60144", "60145", "60147", "60148", "60150", "60151", "60152", "60153", "60154", "60155", "60157", "60173", "60160", "60162", "60164", "60194", "60169", "60171", "60172", "60174", "60176", "60177", "60180", "60181", "60183", "60184", "60185", "60187", "60189", "60190", "60191", "60201", "60202", "60301", "60305", "60401", "60402", "60436", "60406", "60407", "60424", "60408", "60409", "60410", "60411", "60415", "60455", "60416", "60417", "60445", "60419", "60420", "60421", "60425", "60422", "60423", "60426", "60428", "60429", "60430", "60432", "60437", "60438", "60439", "60440", "60441", "60442", "60443", "60444", "60446", "60447", "60448", "60449", "60450", "60451", "60452", "60453", "60460", "60461", "60462", "60463", "60482", "60464", "60466", "60468", "60469", "60470", "60471", "60472", "60473", "60474", "60475", "60476", "60477", "60478", "60479", "60480", "60481", "60499", "60501", "60505", "60598", "60510", "60511", "60512", "60560", "60513", "60514", "60515", "60517", "60518", "60519", "60520", "60523", "60521", "60525", "60526", "60527", "60530", "60531", "60532", "60534", "60536", "60537", "60538", "60540", "60541", "60542", "60543", "60544", "60545", "60546", "60548", "60549", "60550", "60551", "60552", "60553", "60554", "60555", "60556", "60558", "60559", "60599", "60564", "60699", "60608", "60609", "60621", "60610", "60611", "60612", "60613", "60614", "60653", "60616", "60617", "60618", "60619", "60620", "60657", "60647", "60607", "60623", "60624", "60625", "60660", "60628", "60629", "60630", "60631", "60632", "60633", "60634", "60636", "60637", "60638", "60639", "60640", "60641", "60643", "60644", "60659", "60712", "60646", "60649", "60651", "60652", "60655", "60706", "60626", "60604", "60666", "60707", "60714", "60804", "60805", "60827", "60901", "60910", "60911", "60912", "60913", "60914", "60915", "60917", "60918", "60919", "60920", "60921", "60922", "60924", "60926", "60927", "60928", "60929", "60930", "60931", "60932", "60933", "60934", "60935", "60936", "60938", "60939", "60940", "60941", "60942", "60944", "60945", "60946", "60948", "60957", "60949", "60950", "60951", "60952", "60953", "60954", "60955", "60956", "60964", "60959", "60960", "60961", "60962", "60963", "60966", "60967", "60968", "60970", "60973", "60974", "61001", "61085", "61006", "61068", "61007", "61008", "61010", "61011", "61012", "61013", "61014", "61015", "61061", "61016", "61125", "61018", "61019", "61020", "61021", "61024", "61063", "61025", "61027", "61036", "61028", "61030", "61031", "61032", "61037", "61038", "61039", "61041", "61042", "61043", "61062", "61046", "61047", "61054", "61048", "61049", "61050", "61051", "61052", "61053", "61074", "61057", "61059", "61060", "61064", "61065", "61067", "61070", "61071", "61072", "61073", "61075", "61077", "61078", "61079", "61080", "61081", "61084", "61087", "61101", "61088", "61089", "61091", "61104", "61107", "61111", "61201", "61230", "61231", "61232", "61233", "61234", "61235", "61236", "61237", "61238", "61254", "61239", "61240", "61241", "61242", "61243", "61244", "61250", "61252", "61256", "61257", "61259", "61260", "61261", "61270", "61262", "61263", "61264", "61265", "61273", "61274", "61275", "61276", "61277", "61278", "61279", "61281", "61282", "61283", "61284", "61285", "61301", "61310", "61312", "61313", "61314", "61315", "61316", "61317", "61318", "61319", "61320", "61321", "61322", "61323", "61325", "61326", "61327", "61349", "61329", "61330", "61331", "61332", "61333", "61334", "61335", "61336", "61337", "61338", "61340", "61341", "61342", "61344", "61345", "61346", "61348", "61350", "61353", "61354", "61356", "61358", "61359", "61360", "61361", "61362", "61363", "61364", "61367", "61368", "61369", "61370", "61371", "61372", "61373", "61374", "61375", "61376", "61377", "61378", "61379", "61401", "61410", "61411", "61412", "61413", "61414", "61415", "61416", "61417", "61418", "61462", "61419", "61420", "61421", "61422", "61423", "61424", "61425", "61426", "61427", "61428", "61448", "61430", "61431", "61432", "61531", "61433", "61434", "61436", "61437", "61438", "61439", "61440", "61484", "61441", "61442", "61443", "61447", "61449", "61450", "61451", "61452", "61453", "61454", "61455", "61458", "61459", "61460", "61465", "61466", "61467", "61469", "61470", "61471", "61472", "61473", "61476", "61477", "61478", "61479", "61480", "61482", "61483", "61485", "61486", "61488", "61489", "61490", "61491", "61501", "61516", "61517", "61519", "61520", "61523", "61524", "61525", "61526", "61528", "61529", "61530", "61532", "61533", "61534", "61535", "61568", "61536", "61537", "61539", "61540", "61541", "61542", "61543", "61544", "61545", "61546", "61547", "61548", "61550", "61552", "61553", "61554", "61559", "61560", "61561", "61562", "61563", "61564", "61567", "61569", "61570", "61571", "61572", "61601", "61602", "61614", "61607", "61611", "61701", "61720", "61721", "61722", "61723", "61724", "61725", "61726", "61727", "61728", "61729", "61732", "61730", "61731", "61733", "61734", "61735", "61736", "61752", "61737", "61738", "61739", "61740", "61741", "61742", "61743", "61744", "61745", "61747", "61748", "61749", "61751", "61753", "61754", "61755", "61756", "61759", "61760", "61761", "61764", "61769", "61770", "61771", "61772", "61773", "61774", "61775", "61776", "61777", "61778", "61802", "61801", "61810", "61811", "61812", "61813", "61814", "61832", "61816", "61817", "61818", "61820", "61821", "61830", "61831", "61839", "61840", "61841", "61842", "61843", "61844", "61845", "61846", "61847", "61848", "61849", "61850", "61851", "61852", "61853", "61854", "61856", "61858", "61859", "61862", "61863", "61880", "61864", "61865", "61866", "61870", "61871", "61872", "61873", "61874", "61875", "61876", "61877", "61878", "61882", "61883", "61884", "61910", "61911", "61912", "61913", "61914", "61917", "61919", "61920", "61924", "61925", "61929", "61930", "61931", "61932", "61933", "61936", "61937", "61938", "61940", "61942", "61943", "61944", "61949", "61951", "61953", "61955", "61956", "61957", "62001", "62002", "62006", "62009", "62033", "62010", "62012", "62013", "62014", "62015", "62049", "62016", "62017", "62018", "62024", "62019", "62021", "62022", "62023", "62025", "62027", "62028", "62030", "62031", "62032", "62034", "62035", "62037", "62040", "62044", "62045", "62046", "62047", "62048", "62095", "62050", "62092", "62051", "62052", "62053", "62054", "62056", "62058", "62060", "62061", "62062", "62063", "62067", "62069", "62201", "62074", "62075", "62076", "62077", "62078", "62079", "62080", "62081", "62082", "62085", "62086", "62087", "62088", "62089", "62090", "62093", "62094", "62097", "62203", "62206", "62207", "62208", "62223", "62214", "62215", "62216", "62217", "62218", "62219", "62220", "62225", "62230", "62231", "62232", "62234", "62233", "62236", "62237", "62238", "62239", "62240", "62241", "62242", "62243", "62295", "62245", "62246", "62248", "62249", "62250", "62252", "62253", "62254", "62255", "62256", "62257", "62258", "62260", "62262", "62263", "62264", "62265", "62266", "62268", "62269", "62271", "62272", "62273", "62274", "62275", "62277", "62278", "62280", "62281", "62294", "62282", "62284", "62285", "62286", "62288", "62289", "62292", "62293", "62298", "62301", "62311", "62312", "62313", "62314", "62316", "62319", "62320", "62321", "62353", "62326", "62330", "62334", "62336", "62338", "62339", "62340", "62341", "62343", "62345", "62347", "62348", "62349", "62351", "62352", "62354", "62355", "62356", "62357", "62358", "62360", "62361", "62362", "62363", "62365", "62366", "62367", "62370", "62374", "62375", "62376", "62378", "62379", "62380", "62401", "62410", "62411", "62413", "62414", "62417", "62439", "62418", "62471", "62419", "62420", "62421", "62422", "62424", "62425", "62426", "62427", "62428", "62431", "62432", "62433", "62434", "62436", "62440", "62441", "62442", "62443", "62445", "62446", "62447", "62448", "62449", "62450", "62451", "62454", "62452", "62458", "62459", "62460", "62461", "62462", "62463", "62464", "62465", "62466", "62467", "62468", "62469", "62473", "62474", "62475", "62476", "62477", "62478", "62479", "62480", "62481", "62501", "62510", "62512", "62513", "62514", "62515", "62518", "62519", "62520", "62523", "62526", "62530", "62531", "62532", "62533", "62534", "62535", "62536", "62537", "62538", "62539", "62540", "62541", "62543", "62544", "62545", "62546", "62547", "62548", "62549", "62550", "62551", "62553", "62554", "62556", "62557", "62558", "62560", "62561", "62563", "62565", "62567", "62568", "62570", "62571", "62572", "62573", "62601", "62610", "62611", "62612", "62613", "62615", "62617", "62618", "62621", "62691", "62624", "62625", "62626", "62627", "62628", "62629", "62630", "62631", "62633", "62634", "62635", "62638", "62640", "62642", "62643", "62644", "62649", "62650", "62655", "62656", "62661", "62663", "62664", "62665", "62666", "62667", "62668", "62670", "62671", "62672", "62673", "62674", "62675", "62677", "62681", "62682", "62684", "62685", "62689", "62690", "62692", "62693", "62694", "62695", "62701", "62702", "62704", "62703", "62706", "62801", "62803", "62806", "62807", "62808", "62810", "62811", "62812", "62814", "62895", "62815", "62816", "62817", "62818", "62819", "62821", "62822", "62823", "62824", "62825", "62827", "62828", "62830", "62831", "62832", "62835", "62897", "62837", "62838", "62839", "62841", "62842", "62844", "62846", "62848", "62849", "62850", "62851", "62852", "62853", "62854", "62856", "62858", "62859", "62860", "62861", "62862", "62863", "62864", "62867", "62868", "62869", "62870", "62871", "62872", "62875", "62876", "62877", "62880", "62881", "62882", "62883", "62884", "62885", "62886", "62887", "62888", "62890", "62891", "62892", "62893", "62894", "62896", "62898", "62899", "62901", "62905", "62906", "62907", "62908", "62910", "62912", "62914", "62915", "62916", "62917", "62918", "62919", "62920", "62921", "62922", "62924", "62926", "62927", "62928", "62930", "62931", "62932", "62933", "62934", "62935", "62938", "62939", "62940", "62941", "62942", "62946", "62947", "62948", "62949", "62959", "62952", "62953", "62954", "62956", "62957", "62958", "62960", "62961", "62963", "62964", "62965", "62966", "62967", "62969", "62970", "62972", "62974", "62976", "62977", "62979", "62982", "62984", "62995", "62987", "62988", "62990", "62992", "62994", "62996", "62997", "62998", "62999", "63017", "63010", "63011", "63021", "63012", "63052", "63013", "63014", "63015", "63089", "63016", "63019", "63028", "63020", "63023", "63025", "63026", "63030", "63031", "63033", "63036", "63037", "63038", "63039", "63040", "63041", "63042", "63043", "63044", "63047", "63048", "63049", "63050", "63051", "63053", "63055", "63056", "63060", "63070", "63066", "63068", "63090", "63069", "63071", "63072", "63073", "63074", "63077", "63079", "63080", "63084", "63087", "63088", "63091", "63101", "63155", "63118", "63105", "63106", "63108", "63115", "63139", "63110", "63112", "63114", "63116", "63117", "63119", "63121", "63122", "63123", "63141", "63125", "63126", "63129", "63130", "63131", "63132", "63134", "63135", "63136", "63138", "63143", "63144", "63145", "63146", "63147", "63104", "63301", "63303", "63332", "63333", "63334", "63336", "63338", "63339", "63341", "63342", "63343", "63344", "63345", "63346", "63347", "63348", "63349", "63350", "63351", "63383", "63352", "63353", "63357", "63359", "63361", "63362", "63379", "63363", "63365", "63366", "63369", "63373", "63376", "63377", "63381", "63382", "63384", "63385", "63387", "63388", "63389", "63390", "63401", "63430", "63474", "63435", "63436", "63437", "63468", "63439", "63440", "63441", "63443", "63445", "63446", "63447", "63448", "63451", "63452", "63461", "63456", "63457", "63458", "63460", "63462", "63463", "63465", "63466", "63469", "63472", "63501", "63530", "63531", "63532", "63533", "63534", "63536", "63537", "63538", "63539", "63563", "63544", "63546", "63547", "63548", "63549", "63551", "63552", "63555", "63556", "63557", "63558", "63559", "63560", "63561", "63565", "63566", "63601", "63620", "63957", "63650", "63622", "63664", "63624", "63625", "63670", "63628", "63629", "63630", "63631", "63633", "63637", "63638", "63640", "63645", "63648", "63651", "63654", "63655", "63660", "63662", "63663", "63665", "63673", "63674", "63701", "63730", "63740", "63732", "63775", "63735", "63736", "63738", "63755", "63769", "63744", "63748", "63750", "63787", "63764", "63752", "63758", "63760", "63766", "63767", "63770", "63771", "63774", "63779", "63780", "63781", "63782", "63784", "63785", "63801", "63820", "63821", "63822", "63863", "63823", "63824", "63825", "63841", "63826", "63827", "63828", "63829", "63830", "63833", "63834", "63837", "63873", "63839", "63840", "63845", "63846", "63852", "63848", "63857", "63850", "63851", "63853", "63855", "63860", "63862", "63866", "63867", "63868", "63869", "63870", "63874", "63876", "63877", "63878", "63879", "63880", "63882", "63901", "63932", "63933", "63935", "63936", "63937", "63939", "63940", "63965", "63943", "63944", "63945", "63951", "63953", "63954", "63955", "63956", "63960", "63961", "63964", "63966", "63967", "64001", "64020", "64011", "64075", "64012", "64014", "64016", "64018", "64019", "64093", "64021", "64022", "64024", "64028", "64029", "64030", "64034", "64081", "64035", "64085", "64036", "64037", "64040", "64048", "64060", "64050", "64052", "64055", "64061", "64062", "64064", "64066", "64067", "64068", "64070", "64071", "64072", "64074", "64076", "64077", "64078", "64079", "64080", "64083", "64088", "64089", "64092", "64096", "64097", "64098", "64108", "64106", "64111", "64131", "64114", "64113", "64145", "64116", "64118", "64119", "64156", "64120", "64127", "64121", "64123", "64126", "64130", "64133", "64134", "64138", "64152", "64150", "64154", "64153", "64401", "64402", "64420", "64421", "64423", "64424", "64426", "64427", "64428", "64468", "64429", "64430", "64431", "64432", "64433", "64434", "64436", "64437", "64439", "64440", "64441", "64442", "64443", "64444", "64492", "64445", "64446", "64448", "64449", "64451", "64453", "64454", "64455", "64456", "64457", "64459", "64461", "64463", "64489", "64465", "64477", "64466", "64469", "64470", "64471", "64473", "64474", "64475", "64476", "64479", "64480", "64481", "64482", "64483", "64484", "64485", "64487", "64490", "64491", "64493", "64494", "64497", "64498", "64501", "64506", "64504", "64601", "64620", "64622", "64623", "64624", "64625", "64628", "64630", "64631", "64658", "64632", "64673", "64633", "64635", "64636", "64637", "64638", "64656", "64639", "64640", "64641", "64683", "64643", "64644", "64647", "64648", "64649", "64650", "64671", "64651", "64652", "64653", "64655", "64657", "64670", "64659", "64660", "64661", "64667", "64668", "64672", "64674", "64676", "64679", "64681", "64682", "64686", "64688", "64689", "64701", "64720", "64722", "64723", "64724", "64725", "64747", "64728", "64730", "64733", "64735", "64734", "64738", "64776", "64739", "64740", "64763", "64741", "64742", "64743", "64744", "64745", "64746", "64748", "64750", "64752", "64755", "64759", "64761", "64762", "64765", "64767", "64769", "64770", "64772", "64778", "64779", "64781", "64783", "64784", "64788", "64790", "64801", "64804", "64830", "64831", "64832", "64834", "64833", "64835", "64870", "64836", "64840", "64841", "64842", "64874", "64843", "64850", "64844", "64847", "64848", "64862", "64857", "64854", "64855", "64856", "64858", "64859", "64861", "64863", "64864", "64865", "64866", "64867", "64868", "65001", "65010", "65026", "65013", "65014", "65066", "65016", "65054", "65017", "65018", "65020", "65023", "65024", "65025", "65032", "65034", "65035", "65037", "65039", "65040", "65041", "65042", "65043", "65046", "65047", "65049", "65051", "65052", "65053", "65055", "65058", "65059", "65061", "65063", "65064", "65065", "65067", "65068", "65069", "65072", "65074", "65075", "65076", "65077", "65078", "65079", "65080", "65081", "65082", "65083", "65084", "65085", "65109", "65101", "65201", "65203", "65230", "65254", "65231", "65232", "65233", "65236", "65237", "65239", "65240", "65243", "65244", "65247", "65248", "65250", "65251", "65255", "65256", "65257", "65258", "65259", "65260", "65261", "65262", "65263", "65264", "65265", "65270", "65274", "65275", "65276", "65278", "65279", "65280", "65281", "65282", "65283", "65284", "65285", "65287", "65301", "65336", "65305", "65320", "65321", "65322", "65323", "65324", "65325", "65326", "65327", "65329", "65330", "65332", "65333", "65334", "65335", "65337", "65338", "65339", "65340", "65344", "65348", "65349", "65350", "65351", "65354", "65355", "65360", "65401", "65462", "65438", "65439", "65560", "65440", "65441", "65453", "65444", "65483", "65446", "65452", "65583", "65550", "65459", "65463", "65536", "65464", "65466", "65470", "65473", "65479", "65548", "65484", "65486", "65501", "65532", "65534", "65535", "65542", "65557", "65555", "65556", "65559", "65565", "65566", "65567", "65570", "65571", "65580", "65582", "65584", "65586", "65588", "65590", "65591", "65601", "65613", "65603", "65604", "65605", "65606", "65791", "65608", "65609", "65626", "65610", "65738", "65611", "65612", "65781", "65614", "65753", "65616", "65672", "65617", "65619", "65620", "65622", "65624", "65737", "65625", "65627", "65653", "65629", "65631", "65632", "65633", "65656", "65634", "65668", "65770", "65636", "65637", "65640", "65785", "65641", "65644", "65706", "65646", "65647", "65648", "65649", "65650", "65674", "65652", "65742", "65655", "65658", "65747", "65660", "65711", "65661", "65662", "65667", "65663", "65664", "65669", "65721", "65673", "65675", "65676", "65761", "65679", "65680", "65686", "65681", "65682", "65685", "65688", "65689", "65793", "65692", "65702", "65746", "65704", "65705", "65707", "65712", "65708", "65710", "65713", "65714", "65717", "65720", "65722", "65723", "65724", "65725", "65726", "65729", "65730", "65731", "65732", "65733", "65734", "65739", "65740", "65745", "65754", "65755", "65756", "65757", "65759", "65760", "65762", "65767", "65765", "65769", "65772", "65773", "65774", "65775", "65778", "65779", "65787", "65788", "65789", "65790", "65801", "65807", "65804", "66002", "66006", "66007", "66008", "66010", "66075", "66012", "66013", "66085", "66014", "66015", "66032", "66016", "66017", "66087", "66018", "66020", "66066", "66021", "66030", "66023", "66088", "66024", "66025", "66026", "66071", "66027", "66048", "66033", "66035", "66039", "66040", "66041", "66042", "66043", "66044", "66046", "66050", "66073", "66061", "66052", "66053", "66054", "66086", "66056", "66058", "66060", "66062", "66064", "66067", "66070", "66072", "66076", "66078", "66079", "66080", "66083", "66223", "66090", "66091", "66092", "66093", "66094", "66095", "66101", "66104", "66103", "66202", "66106", "66112", "66111", "66203", "66204", "66207", "66208", "66213", "66212", "66215", "66226", "66401", "66402", "66403", "66404", "66406", "66407", "66408", "66542", "66411", "66412", "66413", "66414", "66415", "66416", "66419", "66420", "66422", "66423", "66424", "66425", "66427", "66428", "66550", "66429", "66618", "66431", "66434", "66436", "66439", "66440", "66512", "66441", "66442", "66449", "66451", "66523", "66501", "66502", "66507", "66508", "66509", "66510", "66514", "66515", "66517", "66518", "66520", "66521", "66524", "66526", "66527", "66528", "66531", "66532", "66533", "66534", "66535", "66547", "66536", "66537", "66538", "66539", "66540", "66541", "66543", "66546", "66548", "66549", "66552", "66554", "66603", "66604", "66605", "66608", "66619", "66701", "66710", "66711", "66712", "66713", "66714", "66716", "66717", "66720", "66724", "66725", "66728", "66733", "66736", "66739", "66740", "66742", "66743", "66746", "66771", "66748", "66749", "66751", "66755", "66753", "66754", "66756", "66757", "66758", "66760", "66762", "66763", "66767", "66769", "66779", "66770", "66773", "66775", "66776", "66783", "66780", "66781", "66782", "66801", "66833", "66834", "66835", "66838", "66839", "66840", "66842", "66843", "66861", "66845", "66846", "66849", "66872", "66850", "66851", "66852", "66853", "66854", "66860", "66856", "66857", "66858", "66859", "66863", "66864", "66866", "66868", "66869", "66870", "66871", "66901", "66933", "66935", "66936", "66937", "66938", "66939", "66940", "66941", "66942", "66943", "66944", "66945", "66948", "66949", "66951", "66967", "66952", "66953", "66960", "66956", "66958", "66959", "66962", "66963", "66964", "66966", "66968", "66970", "67001", "67030", "67002", "67003", "67004", "67005", "67008", "67009", "67010", "67013", "67016", "67017", "67018", "67019", "67020", "67056", "67022", "67023", "67024", "67025", "67026", "67124", "67029", "67031", "67035", "67036", "67037", "67039", "67041", "67042", "67045", "67047", "67050", "67051", "67052", "67053", "67054", "67057", "67058", "67059", "67060", "67062", "67063", "67065", "67066", "67067", "67068", "67070", "67072", "67073", "67074", "67101", "67103", "67104", "67106", "67107", "67108", "67109", "67110", "67111", "67112", "67114", "67117", "67118", "67119", "67156", "67120", "67122", "67123", "67127", "67131", "67132", "67133", "67134", "67135", "67147", "67137", "67138", "67140", "67142", "67143", "67144", "67146", "67149", "67151", "67152", "67154", "67155", "67159", "67202", "67204", "67209", "67207", "67208", "67216", "67217", "67276", "67301", "67330", "67333", "67334", "67335", "67336", "67337", "67340", "67341", "67342", "67344", "67345", "67346", "67347", "67349", "67351", "67353", "67354", "67355", "67356", "67357", "67360", "67361", "67363", "67364", "67401", "67410", "67416", "67417", "67418", "67420", "67422", "67423", "67425", "67427", "67428", "67430", "67431", "67432", "67436", "67437", "67449", "67439", "67441", "67442", "67443", "67460", "67444", "67445", "67446", "67447", "67448", "67450", "67451", "67452", "67454", "67455", "67456", "67457", "67458", "67464", "67466", "67467", "67468", "67470", "67473", "67474", "67475", "67476", "67478", "67480", "67481", "67482", "67484", "67485", "67487", "67490", "67491", "67492", "67501", "67510", "67511", "67512", "67513", "67514", "67516", "67519", "67520", "67521", "67522", "67523", "67524", "67525", "67526", "67529", "67530", "67543", "67544", "67546", "67547", "67548", "67550", "67552", "67554", "67556", "67557", "67560", "67561", "67579", "67564", "67565", "67566", "67567", "67570", "67572", "67574", "67575", "67576", "67578", "67581", "67583", "67584", "67585", "67601", "67621", "67622", "67623", "67625", "67626", "67628", "67631", "67632", "67634", "67637", "67638", "67640", "67642", "67643", "67644", "67645", "67654", "67646", "67647", "67648", "67649", "67650", "67651", "67653", "67657", "67658", "67661", "67663", "67664", "67665", "67669", "67671", "67672", "67675", "67701", "67730", "67731", "67756", "67732", "67735", "67736", "67737", "67738", "67739", "67740", "67741", "67745", "67748", "67749", "67752", "67757", "67758", "67762", "67764", "67801", "67831", "67834", "67835", "67836", "67837", "67867", "67838", "67839", "67840", "67841", "67842", "67844", "67846", "67849", "67850", "67851", "67853", "67854", "67855", "67857", "67859", "67860", "67861", "67862", "67871", "67864", "67865", "67869", "67870", "67876", "67877", "67878", "67879", "67880", "67882", "67901", "67950", "67951", "67952", "67953", "67954", "68002", "68003", "68004", "68038", "68005", "68134", "68007", "68008", "68154", "68014", "68015", "68016", "68017", "68018", "68019", "68020", "68022", "68023", "68025", "68028", "68029", "68030", "68031", "68033", "68034", "68037", "68039", "68040", "68041", "68044", "68045", "68046", "68047", "68048", "68050", "68055", "68057", "68058", "68059", "68061", "68062", "68063", "68064", "68065", "68066", "68067", "68071", "68069", "68070", "68073", "68102", "68108", "68104", "68106", "68107", "68112", "68113", "68124", "68127", "68132", "68137", "68301", "68303", "68305", "68307", "68310", "68405", "68313", "68314", "68370", "68316", "68317", "68318", "68319", "68321", "68322", "68323", "68325", "68326", "68327", "68328", "68329", "68330", "68331", "68333", "68335", "68336", "68337", "68338", "68339", "68340", "68341", "68342", "68343", "68344", "68345", "68346", "68347", "68348", "68349", "68350", "68351", "68352", "68354", "68355", "68357", "68358", "68359", "68434", "68361", "68362", "68364", "68365", "68462", "68366", "68367", "68368", "68371", "68372", "68376", "68377", "68378", "68381", "68401", "68402", "68403", "68404", "68406", "68407", "68409", "68410", "68413", "68414", "68415", "68416", "68417", "68418", "68419", "68420", "68421", "68422", "68423", "68424", "68428", "68430", "68436", "68437", "68438", "68439", "68440", "68442", "68445", "68446", "68447", "68448", "68450", "68453", "68454", "68455", "68456", "68457", "68460", "68461", "68463", "68464", "68465", "68466", "68467", "68501", "68502", "68505", "68504", "68506", "68508", "68516", "68507", "68601", "68620", "68622", "68624", "68626", "68627", "68628", "68629", "68631", "68632", "68633", "68634", "68635", "68636", "68637", "68638", "68640", "68641", "68642", "68643", "68644", "68647", "68648", "68649", "68651", "68652", "68653", "68654", "68658", "68660", "68661", "68662", "68663", "68664", "68665", "68666", "68669", "68701", "68710", "68725", "68713", "68714", "68715", "68791", "68716", "68717", "68718", "68719", "68720", "68777", "68722", "68723", "68724", "68726", "68727", "68728", "68729", "68730", "68776", "68731", "68732", "68733", "68735", "68736", "68738", "68739", "68740", "68741", "68742", "68743", "68745", "68746", "68748", "68749", "68752", "68755", "68756", "68757", "68758", "68780", "68760", "68761", "68763", "68764", "68765", "68766", "68767", "68779", "68769", "68770", "68771", "68774", "68778", "68781", "68783", "68784", "68786", "68787", "68788", "68790", "68792", "68803", "68810", "68812", "68813", "68814", "68815", "68817", "68818", "68820", "68822", "68823", "68824", "68825", "68826", "68827", "68828", "68831", "68832", "68833", "68878", "68850", "68835", "68836", "68838", "68840", "68847", "68841", "68842", "68843", "68846", "68852", "68853", "68854", "68855", "68856", "68858", "68859", "68860", "68862", "68863", "68864", "68865", "68866", "68869", "68870", "68871", "68872", "68873", "68874", "68875", "68876", "68882", "68883", "68901", "68920", "68922", "68924", "68925", "68926", "68927", "68928", "68929", "68930", "68932", "68933", "68934", "68935", "68936", "68937", "68938", "68939", "68940", "68941", "68942", "68943", "68944", "68959", "68945", "68946", "68947", "68948", "68949", "68950", "68955", "68956", "68957", "68958", "68961", "68966", "68967", "68970", "68971", "68972", "68973", "68974", "68977", "68978", "68979", "68980", "68981", "68982", "69001", "69020", "69021", "69022", "69023", "69024", "69025", "69026", "69027", "69028", "69029", "69030", "69032", "69033", "69034", "69038", "69039", "69040", "69042", "69043", "69044", "69045", "69046", "69101", "69120", "69121", "69122", "69123", "69125", "69153", "69127", "69128", "69145", "69129", "69130", "69162", "69131", "69132", "69133", "69134", "69138", "69140", "69141", "69142", "69165", "69143", "69144", "69146", "69147", "69148", "69149", "69150", "69151", "69152", "69154", "69155", "69156", "69157", "69161", "69163", "69166", "69167", "69168", "69169", "69170", "69201", "69210", "69211", "69212", "69214", "69217", "69218", "69221", "69301", "69331", "69333", "69350", "69334", "69336", "69337", "69339", "69340", "69361", "69341", "69343", "69345", "69346", "69347", "69348", "69351", "69352", "69353", "69355", "69356", "69357", "69358", "69360", "69365", "69366", "70001", "70002", "70003", "70030", "70031", "70032", "70043", "70036", "70067", "70037", "70041", "70039", "70070", "70040", "70047", "70049", "70051", "70052", "70053", "70005", "70057", "70058", "70062", "70065", "70068", "70071", "70072", "70075", "70078", "70079", "70080", "70082", "70083", "70084", "70085", "70090", "70087", "70094", "70113", "70114", "70115", "70117", "70118", "70119", "70123", "70127", "70122", "70124", "70126", "70301", "70339", "70340", "70341", "70342", "70380", "70343", "70360", "70344", "70345", "70346", "70353", "70354", "70357", "70356", "70358", "70359", "70372", "70373", "70374", "70375", "70377", "70390", "70391", "70392", "70393", "70394", "70395", "70401", "70420", "70422", "70426", "70427", "70431", "70433", "70436", "70441", "70437", "70438", "70442", "70443", "70444", "70445", "70446", "70447", "70471", "70449", "70462", "70450", "70451", "70452", "70453", "70454", "70455", "70456", "70457", "70458", "70460", "70463", "70464", "70465", "70466", "70501", "70506", "70503", "70508", "70510", "70512", "70513", "70514", "70515", "70516", "70517", "70518", "70519", "70520", "70521", "70522", "70523", "70524", "70525", "70526", "70528", "70529", "70531", "70532", "70533", "70534", "70535", "70537", "70546", "70538", "70541", "70542", "70543", "70544", "70548", "70549", "70550", "70551", "70552", "70554", "70555", "70556", "70558", "70559", "70560", "70569", "70570", "70575", "70576", "70577", "70578", "70580", "70581", "70582", "70583", "70584", "70585", "70586", "70589", "70591", "70592", "70601", "70605", "70611", "70615", "70630", "70647", "70631", "70633", "70634", "70637", "70638", "70639", "70640", "70644", "70645", "70663", "70646", "70648", "70650", "70651", "70652", "70657", "70653", "70654", "70655", "70656", "70659", "70660", "70661", "70668", "70669", "70714", "70726", "70737", "70710", "70711", "70712", "70715", "70719", "70767", "70721", "70722", "70723", "70725", "70729", "70730", "70748", "70732", "70755", "70733", "70734", "70739", "70740", "70743", "70744", "70747", "70749", "70750", "70752", "70753", "70754", "70756", "70757", "70759", "70760", "70761", "70762", "70764", "70769", "70770", "70772", "70773", "70774", "70775", "70776", "70777", "70791", "70778", "70780", "70782", "70783", "70784", "70785", "70786", "70787", "70788", "70789", "70801", "70802", "70805", "70806", "70811", "70808", "70810", "70816", "70817", "70815", "70818", "71001", "71002", "71003", "71004", "71006", "71007", "71008", "71009", "71016", "71018", "71019", "71021", "71023", "71024", "71027", "71028", "71029", "71030", "71046", "71031", "71032", "71033", "71034", "71037", "71038", "71039", "71040", "71043", "71044", "71045", "71047", "71048", "71049", "71051", "71052", "71055", "71060", "71061", "71063", "71064", "71065", "71066", "71067", "71068", "71069", "71070", "71071", "71073", "71075", "71078", "71079", "71080", "71082", "71129", "71105", "71106", "71107", "71108", "71112", "71111", "71101", "71102", "71104", "71201", "71203", "71218", "71219", "71220", "71222", "71223", "71225", "71226", "71227", "71270", "71229", "71230", "71232", "71233", "71234", "71235", "71237", "71238", "71240", "71241", "71242", "71243", "71245", "71247", "71249", "71250", "71251", "71253", "71254", "71256", "71259", "71260", "71261", "71263", "71264", "71266", "71268", "71269", "71275", "71276", "71277", "71279", "71280", "71281", "71282", "71286", "71291", "71295", "71301", "71302", "71354", "71320", "71322", "71323", "71324", "71325", "71326", "71327", "71328", "71329", "71330", "71331", "71333", "71334", "71336", "71339", "71340", "71341", "71342", "71343", "71345", "71346", "71348", "71350", "71351", "71353", "71355", "71356", "71357", "71358", "71360", "71362", "71363", "71366", "71367", "71368", "71369", "71371", "71373", "71375", "71378", "71465", "71403", "71404", "71483", "71405", "71406", "71407", "71409", "71410", "71411", "71414", "71415", "71416", "71417", "71418", "71419", "71422", "71423", "71424", "71426", "71447", "71456", "71429", "71430", "71432", "71479", "71433", "71434", "71435", "71438", "71439", "71440", "71441", "71459", "71446", "71448", "71449", "71450", "71469", "71454", "71457", "71460", "71461", "71462", "71463", "71466", "71467", "71468", "71473", "71474", "71475", "71477", "71480", "71485", "71486", "71601", "71602", "71603", "71630", "71631", "71635", "71638", "71639", "71640", "71642", "71643", "71644", "71646", "71647", "71651", "71652", "71653", "71654", "71655", "71658", "71659", "71660", "71661", "71662", "71663", "71665", "71670", "71667", "71671", "71674", "71675", "71676", "71677", "71678", "71701", "71720", "71721", "71722", "71724", "71725", "71726", "71728", "71730", "71740", "71742", "71743", "71744", "71745", "71747", "71748", "71749", "71750", "71751", "71752", "71753", "71758", "71759", "71762", "71763", "71764", "71765", "71766", "71770", "71772", "71801", "71820", "71822", "71823", "71825", "71826", "71827", "71828", "71831", "71832", "71833", "71834", "71835", "71836", "71837", "71838", "71839", "71840", "71841", "71842", "71845", "71846", "71847", "71851", "71852", "71853", "75501", "71855", "71857", "71858", "71859", "71860", "71861", "71862", "71864", "71866", "71913", "71901", "71909", "71921", "71922", "71923", "71929", "71932", "71933", "71935", "71937", "71940", "71941", "71942", "71943", "71944", "71945", "71949", "71950", "71952", "71953", "71956", "71957", "71958", "71959", "71960", "71961", "71962", "71964", "71965", "71968", "71969", "71970", "71971", "71972", "71973", "72001", "72002", "72003", "72004", "72005", "72006", "72007", "72176", "72010", "72011", "72012", "72013", "72014", "72015", "72034", "72017", "72020", "72021", "72023", "72024", "72025", "72026", "72027", "72028", "72029", "72030", "72031", "72032", "72036", "72037", "72038", "72134", "72039", "72040", "72041", "72042", "72043", "72044", "72045", "72046", "72047", "72048", "72051", "72052", "72053", "72055", "72057", "72058", "72059", "72060", "72061", "72063", "72064", "72065", "72066", "72067", "72068", "72069", "72070", "72072", "72073", "72074", "72075", "72076", "72079", "72080", "72081", "72082", "72143", "72083", "72084", "72085", "72086", "72087", "72153", "72088", "72089", "72101", "72102", "72103", "72104", "72106", "72107", "72108", "72110", "72111", "72112", "72113", "72114", "72116", "72117", "72120", "72121", "72122", "72123", "72125", "72126", "72127", "72128", "72129", "72130", "72131", "72132", "72133", "72135", "72136", "72137", "72139", "72140", "72141", "72142", "72150", "72152", "72156", "72157", "72160", "72164", "72165", "72166", "72167", "72168", "72169", "72170", "72173", "72175", "72178", "72179", "72180", "72181", "72182", "72183", "72202", "72204", "72205", "72206", "72207", "72209", "72211", "72223", "72231", "72210", "72301", "72310", "72311", "72312", "72313", "72315", "72320", "72321", "72335", "72324", "72325", "72326", "72327", "72328", "72330", "72331", "72332", "72333", "72338", "72339", "72340", "72341", "72342", "72346", "72347", "72348", "72350", "72351", "72352", "72353", "72354", "72355", "72358", "72359", "72360", "72364", "72365", "72366", "72367", "72368", "72369", "72370", "72372", "72373", "72374", "72376", "72379", "72383", "72384", "72386", "72387", "72389", "72390", "72391", "72392", "72394", "72395", "72396", "72401", "72476", "72411", "72412", "72413", "72414", "72415", "72416", "72417", "72419", "72421", "72422", "72424", "72425", "72426", "72427", "72428", "72429", "72430", "72431", "72432", "72433", "72434", "72435", "72443", "72437", "72438", "72440", "72441", "72442", "72444", "72445", "72447", "72449", "72450", "72453", "72454", "72455", "72456", "72457", "72458", "72459", "72460", "72461", "72462", "72464", "72465", "72466", "72467", "72469", "72470", "72471", "72472", "72473", "72474", "72475", "72479", "72482", "72501", "72536", "72513", "72576", "72517", "72519", "72554", "72520", "72521", "72579", "72523", "72524", "72529", "72526", "72527", "72528", "72542", "72530", "72531", "72532", "72560", "72534", "72537", "72538", "72583", "72539", "72540", "72543", "72544", "72546", "72550", "72553", "72555", "72556", "72561", "72562", "72564", "72565", "72567", "72568", "72569", "72571", "72572", "72573", "72575", "72577", "72578", "72581", "72584", "72587", "72601", "72611", "72613", "72615", "72616", "72617", "72650", "72619", "72623", "72624", "72626", "72628", "72629", "72631", "72632", "72633", "72682", "72634", "72635", "72636", "72638", "72639", "72640", "72641", "72642", "72644", "72645", "72648", "72651", "72653", "72655", "72658", "72660", "72661", "72662", "72663", "72666", "72668", "72669", "72670", "72672", "72675", "72677", "72679", "72680", "72683", "72685", "72686", "72687", "72701", "72703", "72711", "72712", "72714", "72715", "72717", "72718", "72745", "72719", "72721", "72722", "72727", "72728", "72729", "72730", "72732", "72733", "72734", "72735", "72736", "72737", "72738", "72739", "72740", "72742", "72744", "72747", "72749", "72751", "72752", "72753", "72756", "72760", "72761", "72764", "72768", "72769", "72770", "72773", "72774", "72776", "72801", "72802", "72820", "72821", "72823", "72824", "72826", "72827", "72860", "72829", "72830", "72832", "72833", "72834", "72835", "72837", "72838", "72839", "72840", "72841", "72842", "72843", "72845", "72846", "72847", "72851", "72852", "72853", "72854", "72855", "72856", "72857", "72858", "72863", "72865", "72901", "72903", "72904", "72908", "72921", "72923", "72926", "72927", "72928", "72930", "72932", "72933", "72934", "72935", "72936", "72937", "72938", "72940", "72941", "72943", "72944", "72945", "72946", "72947", "72948", "72949", "72950", "72951", "72952", "72955", "72956", "72958", "72959", "73001", "73002", "73003", "73004", "73005", "73006", "73007", "73008", "73009", "73010", "73011", "73013", "73014", "73015", "73016", "73028", "73017", "73018", "73020", "73021", "73022", "73024", "73069", "73027", "73044", "73029", "73030", "73031", "73032", "73033", "73034", "73036", "73038", "73040", "73041", "73062", "73042", "73043", "73045", "73047", "73048", "73049", "73050", "73051", "73052", "73053", "73054", "73055", "73056", "73057", "73058", "73059", "73061", "73063", "73064", "73065", "73066", "73067", "73082", "73068", "73072", "73073", "73074", "73075", "73077", "73078", "73079", "73080", "73084", "73099", "73086", "73089", "73090", "73092", "73093", "73095", "73096", "73097", "73098", "73102", "73117", "73125", "73129", "73110", "73112", "73114", "73118", "73195", "73120", "73132", "73127", "73159", "73162", "73145", "73108", "73160", "73115", "73170", "73401", "73425", "73430", "73448", "73432", "73433", "73434", "73435", "73436", "73437", "73438", "73439", "73440", "73441", "73442", "73443", "73444", "73446", "73447", "73449", "73450", "73453", "73455", "73456", "73458", "73459", "73460", "73461", "73463", "73481", "73487", "73491", "73501", "73503", "73505", "73520", "73521", "73526", "73527", "73528", "73529", "73533", "73530", "73531", "73532", "73554", "73537", "73538", "73539", "73541", "73542", "73543", "73544", "73546", "73547", "73548", "73549", "73550", "73552", "73555", "73556", "73507", "73559", "73566", "73560", "73562", "73564", "73565", "73567", "73568", "73572", "73569", "73570", "73573", "73601", "73620", "73622", "73624", "73625", "73626", "73644", "73627", "73628", "73632", "73639", "73669", "73641", "73660", "73645", "73662", "73646", "73647", "73650", "73651", "73654", "73655", "73658", "73667", "73661", "73663", "73664", "73673", "73701", "73716", "73717", "73718", "73719", "73742", "73722", "73724", "73727", "73728", "73729", "73730", "73731", "73734", "73735", "73736", "73737", "73738", "73739", "73741", "73743", "73744", "73746", "73747", "73749", "73750", "73753", "73754", "73755", "73756", "73758", "73759", "73760", "73761", "73762", "73763", "73768", "73771", "73772", "73773", "73801", "73832", "73834", "73835", "73840", "73841", "73842", "73843", "73844", "73848", "73851", "73852", "73853", "73857", "73858", "73859", "73860", "73901", "73931", "73932", "73933", "73937", "73938", "73939", "73942", "73944", "73945", "73946", "73947", "73949", "73950", "73951", "74001", "74002", "74003", "74006", "74008", "74010", "74012", "74014", "74015", "74016", "74017", "74020", "74035", "74021", "74022", "74023", "74026", "74027", "74028", "74029", "74030", "74031", "74032", "74058", "74033", "74034", "74036", "74037", "74038", "74039", "74041", "74066", "74042", "74044", "74045", "74046", "74047", "74048", "74050", "74051", "74052", "74053", "74054", "74055", "74056", "74059", "74060", "74061", "74062", "74063", "74068", "74070", "74071", "74072", "74073", "74074", "74079", "74080", "74081", "74082", "74083", "74084", "74085", "74103", "74104", "74136", "74106", "74107", "74134", "74115", "74133", "74135", "74145", "74114", "74301", "74330", "74331", "74332", "74333", "74369", "74337", "74338", "74339", "74354", "74340", "74342", "74346", "74343", "74344", "74347", "74349", "74350", "74352", "74358", "74359", "74361", "74363", "74364", "74365", "74366", "74367", "74370", "74401", "74421", "74422", "74423", "74425", "74426", "74427", "74428", "74429", "74430", "74431", "74432", "74434", "74435", "74436", "74437", "74438", "74441", "74442", "74444", "74445", "74447", "74446", "74450", "74451", "74464", "74452", "74454", "74455", "74456", "74457", "74460", "74462", "74463", "74467", "74469", "74470", "74471", "74472", "74501", "74521", "74522", "74523", "74525", "74528", "74530", "74531", "74533", "74535", "74536", "74538", "74569", "74543", "74545", "74546", "74547", "74558", "74552", "74553", "74554", "74555", "74556", "74557", "74559", "74560", "74561", "74562", "74563", "74565", "74567", "74570", "74571", "74572", "74574", "74577", "74578", "74601", "74630", "74631", "74632", "74633", "74637", "74640", "74641", "74643", "74644", "74647", "74650", "74651", "74652", "74653", "74701", "74720", "74721", "74722", "74723", "74724", "74726", "74727", "74728", "74729", "74730", "74731", "74733", "74734", "74735", "74736", "74737", "74738", "74740", "74741", "74743", "74745", "74748", "74750", "74752", "74754", "74755", "74756", "74759", "74761", "74764", "74766", "74801", "74868", "74820", "74824", "74825", "74826", "74827", "74829", "74860", "74830", "74831", "74832", "74833", "74834", "74836", "74837", "74839", "74840", "74842", "74843", "74865", "74844", "74845", "74848", "74849", "74851", "74852", "74854", "74855", "74856", "74857", "74859", "74864", "74866", "74867", "74869", "74871", "74872", "74873", "74875", "74878", "74880", "74881", "74883", "74884", "74901", "74902", "74930", "74931", "74960", "74932", "74935", "74936", "74937", "74939", "74940", "74941", "74942", "74943", "74944", "74945", "74946", "74947", "74948", "74949", "74951", "74953", "74954", "74955", "74956", "74957", "74959", "74962", "74963", "74964", "74965", "74966", "75001", "75013", "75006", "75007", "75009", "75039", "75061", "75038", "75019", "75020", "75028", "75023", "75025", "75075", "75067", "75088", "75087", "75034", "75036", "75035", "75063", "75040", "75041", "75043", "75044", "75051", "75052", "75050", "75056", "75058", "75065", "75057", "75068", "75070", "75071", "75074", "75076", "75078", "75080", "75081", "75090", "75097", "75098", "75101", "75102", "75103", "75104", "75105", "75110", "75114", "75115", "75137", "75117", "75118", "75119", "75121", "75124", "75125", "75126", "75127", "75132", "75146", "75135", "75140", "75141", "75172", "75142", "75143", "75144", "75147", "75148", "75149", "75152", "75153", "75154", "75155", "75157", "75158", "75253", "75160", "75163", "75164", "75165", "75166", "75169", "75173", "75180", "75150", "75189", "75201", "75216", "75215", "75206", "75247", "75208", "75220", "75211", "75214", "75217", "75218", "75219", "75209", "75260", "75232", "75225", "75227", "75228", "75229", "75230", "75231", "75234", "75238", "75240", "75241", "75243", "75248", "75261", "75287", "75401", "75402", "75407", "75409", "75410", "75411", "75412", "75426", "75413", "75414", "75415", "75416", "75417", "75418", "75420", "75421", "75422", "75428", "75423", "75424", "75425", "75431", "75432", "75433", "75434", "75435", "75436", "75437", "75438", "75439", "75440", "75441", "75442", "75443", "75444", "75446", "75447", "75448", "75449", "75450", "75451", "75452", "75453", "75454", "75455", "75457", "75458", "75459", "75460", "75468", "75469", "75470", "75471", "75472", "75473", "75474", "75475", "75476", "75477", "75478", "75479", "75480", "75481", "75482", "75485", "75486", "75487", "75488", "75489", "75490", "75491", "75492", "75493", "75494", "75495", "75496", "75497", "71854", "75550", "75551", "75554", "75555", "75556", "75558", "75559", "75560", "75561", "75562", "75563", "75564", "75565", "75566", "75567", "75568", "75569", "75570", "75571", "75572", "75573", "75574", "75602", "75605", "75601", "75630", "75631", "75633", "75636", "75637", "75638", "75639", "75640", "75642", "75643", "75644", "75647", "75650", "75651", "75654", "75656", "75657", "75658", "75659", "75660", "75661", "75662", "75666", "75667", "75668", "75669", "75681", "75670", "75682", "75683", "75684", "75685", "75686", "75687", "75688", "75689", "75691", "75692", "75693", "75694", "75701", "75702", "75703", "75750", "75751", "75754", "75755", "75756", "75757", "75758", "75759", "75760", "75762", "75763", "75764", "75765", "75766", "75770", "75771", "75772", "75773", "75778", "75779", "75780", "75782", "75783", "75784", "75785", "75788", "75789", "75790", "75791", "75792", "75803", "75831", "75832", "75833", "75835", "75838", "75839", "75840", "75844", "75845", "75846", "75847", "75859", "75849", "75850", "75851", "75852", "75853", "75861", "75855", "75856", "75858", "75860", "75862", "75904", "75901", "75903", "75925", "75926", "75928", "75929", "75930", "75968", "75931", "75932", "75933", "75939", "75935", "75936", "75937", "75938", "75941", "75942", "75943", "75944", "75946", "75948", "75949", "75951", "75954", "75956", "75958", "75959", "75960", "75965", "75966", "75969", "75972", "75973", "75974", "75975", "75976", "75977", "75978", "75979", "75980", "76018", "76017", "76004", "76006", "76010", "76008", "76009", "76012", "76015", "76020", "76021", "76023", "76028", "76033", "76034", "76035", "76036", "76039", "76041", "76043", "76044", "76048", "76049", "76050", "76051", "76052", "76053", "76054", "76055", "76058", "76059", "76060", "76061", "76063", "76064", "76065", "76066", "76067", "76070", "76071", "76073", "76077", "76078", "76082", "76084", "76086", "76092", "76093", "76013", "76102", "76105", "76106", "76109", "76108", "76110", "76111", "76114", "76134", "76116", "76117", "76180", "76119", "76132", "76112", "76126", "76127", "76133", "76135", "76140", "76107", "76148", "76155", "76161", "76164", "76177", "76179", "76118", "76201", "76205", "76225", "76226", "76227", "76228", "76230", "76233", "76234", "76239", "76240", "76248", "76245", "76247", "76249", "76250", "76251", "76252", "76255", "76258", "76259", "76262", "76264", "76265", "76266", "76267", "76268", "76270", "76271", "76272", "76273", "76301", "76308", "76311", "76351", "76352", "76354", "76357", "76360", "76363", "76365", "76366", "76367", "76369", "76370", "76371", "76372", "76373", "76374", "76377", "76379", "76380", "76384", "76388", "76389", "76401", "76424", "76426", "76427", "76429", "76430", "76431", "76432", "76442", "76433", "76435", "76448", "76436", "76437", "76439", "76443", "76444", "76445", "76446", "76449", "76450", "76452", "76453", "76454", "76455", "76457", "76458", "76459", "76460", "76461", "76462", "76463", "76464", "76465", "76466", "76476", "76468", "76469", "76470", "76471", "76472", "76474", "76475", "76481", "76483", "76484", "76485", "76486", "76487", "76490", "76491", "76501", "76511", "76513", "76518", "76570", "76520", "76522", "76523", "76524", "76525", "76526", "76527", "76528", "76530", "76531", "76533", "76534", "76537", "76538", "76539", "76541", "76542", "76544", "76548", "76549", "76550", "76554", "76556", "76557", "76558", "76559", "76561", "76564", "76566", "76567", "76569", "76571", "76573", "76574", "76577", "76578", "76579", "76621", "76622", "76623", "76624", "76626", "76627", "76636", "76645", "76629", "76631", "76632", "76633", "76634", "76635", "76637", "76638", "76639", "76648", "76640", "76641", "76642", "76643", "76702", "76649", "76650", "76651", "76652", "76653", "76654", "76655", "76656", "76657", "76660", "76661", "76664", "76665", "76666", "76667", "76670", "76671", "76673", "76676", "76678", "76679", "76680", "76681", "76682", "76684", "76686", "76687", "76689", "76690", "76691", "76692", "76693", "76706", "76705", "76708", "76710", "76801", "76802", "76820", "76821", "76823", "76824", "76825", "76827", "76828", "76831", "76832", "76834", "76836", "76837", "76841", "76844", "76845", "76848", "76849", "76852", "76853", "76854", "76875", "76856", "76857", "76858", "76859", "76861", "76862", "76864", "76866", "76869", "76870", "76871", "76872", "76873", "76874", "76877", "76878", "76880", "76882", "76884", "76885", "76886", "76887", "76890", "76902", "76904", "76908", "76930", "76932", "76933", "76934", "76935", "76936", "76937", "76939", "76940", "76941", "76943", "76945", "76950", "76951", "76953", "76955", "76957", "76958", "77002", "77023", "77004", "77005", "77006", "77008", "77009", "77013", "77014", "77016", "77017", "77018", "77019", "77020", "77021", "77024", "77025", "77026", "77027", "77054", "77071", "77067", "77051", "77075", "77035", "77074", "77088", "77040", "77080", "77042", "77045", "77055", "77056", "77057", "77062", "77063", "77070", "77072", "77090", "77077", "77079", "77084", "77095", "77098", "77338", "77087", "77034", "77058", "77012", "77301", "77356", "77378", "77340", "77339", "77326", "77327", "77331", "77332", "77334", "77335", "77336", "77320", "77350", "77351", "77355", "77357", "77358", "77359", "77360", "77362", "77363", "77364", "77365", "77367", "77368", "77369", "77371", "77372", "77373", "77374", "77375", "77376", "77379", "77380", "77381", "77401", "77414", "77469", "77429", "77411", "77412", "77413", "77415", "77417", "77461", "77418", "77419", "77420", "77422", "77423", "77426", "77428", "77430", "77432", "77434", "77435", "77436", "77437", "77440", "77441", "77442", "77443", "77444", "77445", "77446", "77447", "77448", "77449", "77451", "77452", "77453", "77454", "77455", "77456", "77483", "77458", "77489", "77459", "77460", "77482", "77464", "77465", "77466", "77467", "77468", "77470", "77471", "77473", "77474", "77475", "77476", "77477", "77478", "77479", "77480", "77484", "77485", "77486", "77488", "77493", "77494", "77501", "77502", "77510", "77511", "77514", "77515", "77518", "77519", "77521", "77530", "77531", "77566", "77532", "77533", "77534", "77535", "77536", "77538", "77539", "77541", "77545", "77546", "77547", "77551", "77550", "77560", "77561", "77562", "77563", "77564", "77565", "77573", "77568", "77571", "77575", "77577", "77578", "77580", "77581", "77582", "77583", "77584", "77585", "77586", "77587", "77590", "77597", "77598", "77611", "77612", "77613", "77614", "77615", "77616", "77650", "77619", "77622", "77623", "77624", "77625", "77656", "77626", "77627", "77630", "77639", "77640", "77651", "77655", "77657", "77659", "77660", "77661", "77662", "77663", "77664", "77665", "77705", "77706", "77701", "77707", "77801", "77830", "77831", "77833", "77835", "77836", "77837", "77838", "77841", "77840", "77852", "77853", "77855", "77856", "77857", "77859", "77861", "77862", "77863", "77864", "77865", "77866", "77868", "77870", "77871", "77872", "77873", "77876", "77878", "77879", "77880", "77881", "77882", "77904", "77901", "77950", "77951", "77954", "77957", "77960", "77961", "77962", "77963", "77964", "77968", "77969", "77970", "77971", "77973", "77974", "77975", "77976", "77977", "77978", "77979", "77982", "77983", "77984", "77987", "77988", "77989", "77990", "77991", "77993", "77994", "77995", "78002", "78003", "78006", "78005", "78007", "78008", "78009", "78010", "78011", "78026", "78012", "78013", "78014", "78016", "78017", "78019", "78022", "78023", "78025", "78028", "78027", "78039", "78041", "78040", "78045", "78050", "78052", "78054", "78055", "78057", "78058", "78059", "78061", "78063", "78064", "78065", "78066", "78067", "78069", "78073", "78070", "78071", "78072", "78074", "78076", "78101", "78121", "78102", "78107", "78108", "78109", "78116", "78112", "78113", "78114", "78155", "78118", "78119", "78122", "78123", "78124", "78125", "78130", "78133", "78140", "78141", "78142", "78143", "78144", "78145", "78146", "78147", "78150", "78148", "78151", "78152", "78154", "78159", "78160", "78161", "78162", "78163", "78164", "78201", "78204", "78210", "78208", "78218", "78209", "78224", "78212", "78216", "78214", "78246", "78217", "78220", "78223", "78227", "78229", "78230", "78232", "78233", "78234", "78236", "78238", "78249", "78245", "78259", "78284", "78205", "78330", "78332", "78336", "78385", "78339", "78340", "78341", "78343", "78363", "78344", "78347", "78349", "78351", "78352", "78353", "78355", "78357", "78358", "78359", "78361", "78362", "78368", "78370", "78371", "78372", "78373", "78374", "78375", "78376", "78377", "78379", "78380", "78382", "78383", "78384", "78387", "78389", "78390", "78391", "78393", "78401", "78404", "78415", "78410", "78411", "78413", "78412", "78418", "78469", "78501", "78504", "78516", "78520", "78521", "78535", "78536", "78537", "78538", "78543", "78539", "78545", "78547", "78548", "78549", "78550", "78557", "78558", "78559", "78560", "78572", "78561", "78563", "78564", "78565", "78566", "78586", "78567", "78568", "78569", "78580", "78570", "78575", "78576", "78577", "78578", "78579", "78582", "78583", "78584", "78585", "78589", "78590", "78591", "78592", "78593", "78594", "78595", "78596", "78597", "78602", "78648", "78605", "78636", "78607", "78608", "78609", "78610", "78611", "78612", "78613", "78614", "78629", "78615", "78616", "78617", "78618", "78624", "78619", "78620", "78621", "78622", "78623", "78626", "78631", "78632", "78634", "78635", "78638", "78639", "78640", "78641", "78642", "78643", "78644", "78645", "78650", "78651", "78652", "78653", "78654", "78655", "78656", "78657", "78659", "78660", "78661", "78662", "78663", "78664", "78666", "78669", "78670", "78671", "78672", "78673", "78674", "78676", "78681", "78744", "78705", "78704", "78757", "78758", "78749", "78701", "78710", "78745", "78746", "78729", "78759", "78752", "78731", "78734", "78703", "78801", "78827", "78828", "78829", "78830", "78832", "78833", "78834", "78837", "78838", "78839", "78840", "78850", "78852", "78860", "78861", "78870", "78871", "78872", "78873", "78877", "78879", "78880", "78881", "78883", "78884", "78885", "78886", "78931", "78932", "78933", "78934", "78938", "78940", "78941", "78942", "78944", "78945", "78946", "78947", "78948", "78950", "78952", "78953", "78954", "78956", "78957", "78959", "78960", "78962", "79001", "79003", "79005", "79007", "79009", "79010", "79092", "79011", "79012", "79013", "79014", "79015", "79018", "79019", "79021", "79022", "79024", "79027", "79029", "79031", "79032", "79033", "79034", "79035", "79036", "79039", "79040", "79041", "79072", "79042", "79043", "79044", "79045", "79046", "79052", "79053", "79054", "79056", "79057", "79059", "79061", "79096", "79062", "79063", "79064", "79065", "79068", "79070", "79078", "79079", "79080", "79081", "79082", "79083", "79084", "79086", "79087", "79088", "79091", "79094", "79095", "79097", "79098", "79120", "79105", "79124", "79109", "79116", "79117", "79201", "79256", "79225", "79226", "79227", "79229", "79231", "79233", "79255", "79235", "79236", "79237", "79239", "79241", "79243", "79244", "79245", "79248", "79250", "79252", "79257", "79258", "79259", "79261", "79311", "79312", "79313", "79314", "79316", "79322", "79323", "79324", "79325", "79339", "79329", "79356", "79331", "79336", "79342", "79343", "79345", "79346", "79347", "79350", "79351", "79353", "79355", "79357", "79358", "79359", "79360", "79363", "79364", "79367", "79369", "79370", "79371", "79372", "79373", "79377", "79378", "79379", "79380", "79381", "79382", "79408", "79407", "79402", "79413", "79490", "79452", "79464", "79423", "79416", "79501", "79502", "79504", "79505", "79506", "79508", "79510", "79511", "79512", "79518", "79520", "79521", "79525", "79526", "79527", "79528", "79529", "79530", "79562", "79532", "79533", "79553", "79534", "79535", "79536", "79537", "79538", "79539", "79540", "79541", "79543", "79546", "79544", "79545", "79547", "79549", "79556", "79560", "79561", "79563", "79565", "79566", "79567", "79601", "79605", "79607", "79701", "79705", "79707", "79711", "79713", "79714", "79718", "79780", "79719", "79720", "79730", "79731", "79733", "79734", "79735", "79738", "79739", "79741", "79742", "79743", "79744", "79745", "79748", "79749", "79752", "79754", "79755", "79756", "79758", "79761", "79762", "79764", "79770", "79772", "79776", "79777", "79778", "79781", "79782", "79783", "79785", "79788", "79789", "88021", "79830", "79834", "79835", "79836", "79837", "79838", "79839", "79842", "79843", "79845", "79848", "79849", "79851", "79852", "79853", "79854", "79855", "79905", "79902", "79904", "79906", "79907", "79912", "79924", "79915", "79903", "79910", "79927", "79936", "79930", "79925", "79901", "80004", "80003", "80011", "80014", "80017", "80015", "80020", "80021", "80022", "80025", "80026", "80027", "80031", "80033", "80030", "80010", "80101", "80105", "80102", "80103", "80104", "80106", "80107", "80110", "80112", "80116", "80117", "80118", "80120", "80122", "80123", "80130", "80127", "80131", "80132", "80133", "80134", "80135", "80136", "80137", "80113", "80202", "80218", "80204", "80206", "80246", "80207", "80209", "80210", "80211", "80212", "80214", "80226", "80216", "80217", "80219", "80220", "80221", "80222", "80227", "80237", "80233", "80234", "80239", "80301", "80302", "80305", "80401", "80403", "80420", "80421", "80422", "80463", "80424", "80425", "80426", "80427", "80428", "80480", "80432", "80433", "80434", "80435", "80436", "80439", "80438", "80440", "80442", "80443", "80444", "80446", "80447", "80475", "80449", "80451", "80452", "80453", "80454", "80455", "80457", "80459", "80461", "80465", "80466", "80467", "80470", "80471", "80473", "80474", "80476", "80487", "80478", "80479", "80481", "80482", "80483", "80497", "80501", "80510", "80511", "80512", "80513", "80514", "80515", "80516", "80517", "80520", "80521", "80525", "80530", "80532", "80533", "80534", "80535", "80536", "80538", "80537", "80540", "80541", "80542", "80543", "80544", "80545", "80546", "80547", "80549", "80550", "80601", "80603", "80610", "80611", "80612", "80614", "80615", "80620", "80621", "80622", "80623", "80624", "80644", "80631", "80634", "80640", "80642", "80643", "80645", "80646", "80648", "80650", "80649", "80651", "80652", "80653", "80654", "80701", "80720", "80721", "80734", "80722", "80723", "80726", "80727", "80728", "80729", "80731", "80732", "80733", "80735", "80736", "80737", "80801", "80741", "80742", "80743", "80744", "80747", "80749", "80750", "80751", "80754", "80755", "80757", "80758", "80759", "80802", "80804", "80805", "80807", "80808", "80809", "80810", "80812", "80813", "80814", "80815", "80816", "80817", "80818", "80819", "80820", "80821", "80822", "80823", "80824", "80825", "80827", "80828", "80829", "80830", "80831", "80832", "80835", "80833", "80864", "80834", "80836", "80840", "80860", "80861", "80862", "80863", "80903", "80913", "80904", "80905", "80907", "80908", "80920", "80909", "80910", "80911", "80914", "80915", "80918", "80919", "81001", "81008", "81003", "81005", "81007", "81019", "81020", "81045", "81022", "81023", "81025", "81027", "81029", "81030", "81033", "81036", "81039", "81040", "81041", "81043", "81044", "81046", "81047", "81049", "81050", "81052", "81054", "81055", "81057", "81058", "81082", "81062", "81063", "81064", "81067", "81069", "81071", "81073", "81076", "81077", "81084", "81087", "81089", "81090", "81091", "81092", "81101", "81120", "81121", "81122", "81123", "81124", "81125", "81129", "81130", "81131", "81132", "81133", "81144", "81136", "81137", "81138", "81140", "81141", "81143", "81146", "81147", "81148", "81149", "81151", "81152", "81154", "81155", "81201", "81210", "81211", "81212", "81220", "81221", "81222", "81223", "81224", "81226", "81230", "81233", "81235", "81236", "81239", "81240", "81241", "81244", "81248", "81252", "81253", "81301", "81320", "81321", "81323", "81324", "81325", "81326", "81327", "81328", "81329", "81330", "81331", "81332", "81334", "81335", "81401", "81410", "81418", "81411", "81413", "81415", "81416", "81419", "81422", "81423", "81424", "81425", "81426", "81427", "81428", "81429", "81430", "81431", "81432", "81433", "81434", "81435", "81501", "81504", "81505", "81520", "81521", "81522", "81524", "81525", "81526", "81527", "81601", "81610", "81611", "81615", "81620", "81621", "81623", "81624", "81625", "81630", "81631", "81632", "81635", "81637", "81638", "81639", "81640", "81641", "81642", "81643", "81645", "81646", "81647", "81648", "81649", "81650", "81652", "81653", "81654", "81655", "81656", "81657", "82009", "82001", "82050", "82070", "82053", "82054", "82055", "82083", "82060", "82072", "82082", "82190", "82201", "82210", "82212", "82213", "82214", "82215", "82217", "82218", "82219", "82221", "82222", "82223", "82227", "82225", "82240", "82243", "82244", "82301", "82321", "82322", "82323", "82324", "82325", "82327", "82329", "82331", "82332", "82334", "82336", "82401", "82410", "82411", "82412", "82414", "82420", "82421", "82422", "82423", "82426", "82428", "82431", "82432", "82433", "82435", "82440", "82441", "82442", "82443", "82450", "82501", "82512", "82513", "82514", "82515", "82516", "82520", "82523", "82524", "82609", "82601", "82620", "82633", "82635", "82636", "82637", "82639", "82640", "82649", "82643", "82644", "82648", "82701", "82720", "82712", "82714", "82716", "82721", "82723", "82725", "82727", "82729", "82730", "82732", "82801", "82831", "82835", "82842", "82833", "82834", "82836", "82837", "82838", "82839", "82901", "82922", "82923", "82925", "82930", "82932", "82933", "82934", "82935", "82939", "82937", "82941", "82942", "82944", "82945", "83002", "83001", "83011", "83012", "83013", "83014", "83025", "83101", "83110", "83111", "83128", "83113", "83114", "83115", "83116", "83118", "83119", "83120", "83123", "83124", "83126", "83127", "83201", "83202", "83203", "83204", "83210", "83211", "83212", "83213", "83214", "83217", "83218", "83221", "83223", "83226", "83227", "83228", "83232", "83254", "83234", "83235", "83236", "83237", "83238", "83239", "83241", "83252", "83244", "83245", "83246", "83250", "83251", "83255", "83256", "83261", "83262", "83263", "83271", "83272", "83274", "83276", "83278", "83281", "83286", "83301", "83311", "83312", "83313", "83314", "83316", "83318", "83320", "83321", "83323", "83325", "83327", "83328", "83330", "83332", "83333", "83334", "83335", "83336", "83338", "83340", "83341", "83342", "83343", "83344", "83346", "83347", "83348", "83349", "83350", "83352", "83353", "83354", "83355", "83401", "83402", "83420", "83421", "83422", "83452", "83423", "83425", "83450", "83427", "83428", "83429", "83431", "83434", "83435", "83436", "83438", "83440", "83442", "83443", "83444", "83445", "83448", "83449", "83451", "83454", "83455", "83462", "83466", "83464", "83465", "83467", "83468", "83501", "83520", "83522", "83523", "83524", "83525", "83526", "83530", "83535", "83536", "83537", "83539", "83540", "83541", "83542", "83543", "83544", "83545", "83546", "83547", "83549", "83552", "83553", "83554", "83555", "83622", "83604", "83605", "83610", "83611", "83612", "83615", "83616", "83617", "83619", "83623", "83624", "83626", "83627", "83628", "83629", "83630", "83631", "83632", "83634", "83638", "83639", "83641", "83642", "83644", "83645", "83647", "83648", "83650", "83651", "83654", "83655", "83656", "83657", "83660", "83661", "83669", "83670", "83672", "83676", "83677", "83702", "83708", "83704", "83705", "83709", "83714", "83716", "83801", "83802", "83803", "83804", "83805", "83806", "83808", "83810", "83850", "83811", "83812", "83813", "83814", "83815", "83821", "83856", "99156", "83823", "83824", "99033", "83825", "83826", "83827", "83830", "83832", "83833", "83834", "83855", "83835", "83836", "83837", "83839", "83840", "83841", "83843", "83845", "83846", "83847", "83848", "83849", "83851", "83876", "83852", "83853", "83854", "83857", "83858", "83860", "83861", "83864", "83866", "83867", "83868", "83869", "83870", "83871", "83873", "84001", "84003", "84043", "84006", "84007", "84095", "84010", "84013", "84014", "84015", "84017", "84020", "84021", "84022", "84023", "84024", "84025", "84026", "84028", "84029", "84072", "84032", "84033", "84083", "84035", "84036", "84037", "84038", "84039", "84041", "84062", "84044", "84046", "84047", "84049", "84050", "84052", "84053", "84054", "84055", "84056", "84057", "84097", "84060", "84064", "84065", "84066", "84067", "84069", "84070", "84071", "84074", "84076", "84078", "84080", "84088", "84082", "84085", "84086", "84093", "84092", "84098", "84199", "84108", "84104", "84106", "84107", "84109", "84101", "84115", "84116", "84117", "84129", "84120", "84121", "84301", "84302", "84305", "84307", "84310", "84311", "84312", "84336", "84313", "84314", "84315", "84316", "84317", "84318", "84319", "84320", "84321", "84325", "84326", "84327", "84328", "84329", "84330", "84332", "84333", "84334", "84335", "84337", "84338", "84339", "84340", "84341", "84401", "84403", "84404", "84501", "84510", "84511", "84512", "84513", "84525", "84523", "84518", "84520", "84521", "84522", "84526", "84528", "84530", "84531", "84532", "84533", "84534", "84535", "84536", "84537", "84539", "84542", "84601", "84606", "84620", "84634", "84646", "84624", "84626", "84627", "84628", "84629", "84647", "84631", "84632", "84633", "84635", "84636", "84637", "84638", "84639", "84640", "84642", "84643", "84644", "84645", "84648", "84649", "84651", "84652", "84653", "84654", "84655", "84656", "84701", "84660", "84662", "84663", "84665", "84710", "84711", "84712", "84740", "84713", "84756", "84715", "84716", "84718", "84719", "84720", "84723", "84724", "84725", "84726", "84728", "84729", "84730", "84765", "84734", "84735", "84736", "84737", "84738", "84741", "84744", "84745", "84746", "84747", "84749", "84750", "84751", "84752", "84754", "84758", "84757", "84759", "84760", "84761", "84763", "84764", "84767", "84770", "84772", "84773", "84774", "84776", "84790", "84780", "84782", "86021", "85004", "85034", "85009", "85018", "85013", "85017", "85031", "85023", "85021", "85027", "85050", "85032", "85026", "85048", "85016", "85042", "85020", "85029", "85044", "85087", "85120", "85121", "85122", "85193", "85142", "85128", "85131", "85132", "85135", "85137", "85138", "85139", "85145", "85147", "85172", "85173", "85191", "85192", "85201", "85202", "85213", "85215", "85206", "85209", "85224", "85225", "85233", "85236", "85248", "85258", "85257", "85260", "85255", "85268", "85281", "85282", "85284", "85296", "85298", "85234", "85301", "85302", "85308", "85320", "85321", "85322", "85338", "85323", "85324", "85325", "85326", "85331", "85329", "85332", "85352", "85334", "85335", "85349", "85337", "85339", "85340", "85341", "85342", "85343", "85344", "85345", "85346", "85356", "85348", "85350", "85351", "85353", "85354", "85355", "85357", "85390", "85360", "85361", "85362", "85363", "85364", "85365", "85367", "85374", "85375", "85377", "85378", "85381", "85501", "85530", "85531", "85532", "85533", "85534", "85536", "85539", "85540", "85541", "85542", "85543", "85544", "85545", "85546", "85550", "85551", "85552", "85553", "85554", "85601", "85602", "85603", "85605", "85606", "85607", "85609", "85610", "85637", "85635", "85614", "85615", "85616", "85617", "85618", "85619", "85620", "85621", "85623", "85624", "85625", "85626", "85627", "85629", "85630", "85631", "85632", "85633", "85634", "85638", "85639", "85640", "85641", "85643", "85645", "85646", "85648", "85652", "85653", "85654", "85613", "85726", "85701", "85705", "85704", "85745", "85706", "85711", "85708", "85710", "85715", "85719", "85718", "85713", "85757", "85737", "85739", "85741", "85901", "85911", "85920", "85922", "85923", "85924", "85925", "85926", "85927", "85928", "85929", "85930", "85931", "85932", "85933", "85934", "85935", "85936", "85937", "85938", "85939", "85940", "85941", "85942", "86004", "86001", "86020", "86017", "86018", "86022", "86023", "86025", "86028", "86029", "86030", "86031", "86032", "86033", "86034", "86036", "86039", "86040", "86042", "86043", "86044", "86045", "86046", "86047", "86053", "86054", "86301", "86303", "86314", "86320", "86321", "86322", "86323", "86324", "86325", "86326", "86327", "86329", "86331", "86332", "86333", "86334", "86335", "86336", "86337", "86338", "86351", "86343", "86401", "86403", "86409", "86442", "86426", "86429", "86431", "86432", "86433", "86434", "86435", "86436", "86438", "86441", "86444", "86440", "86502", "86503", "86504", "86505", "86512", "86507", "86508", "86510", "86511", "86514", "86515", "86520", "86535", "86538", "86540", "86544", "86545", "86556", "87004", "87002", "87005", "87006", "87007", "87008", "87010", "87011", "87012", "87013", "87014", "87015", "87016", "87017", "87037", "87020", "87021", "87022", "87023", "87024", "87025", "87026", "87027", "87028", "87029", "87031", "87032", "87034", "87035", "87036", "87038", "87040", "87041", "87042", "87043", "87044", "87045", "87047", "87048", "87049", "87051", "87052", "87053", "87059", "87060", "87061", "87062", "87063", "87064", "87072", "87101", "87102", "87105", "87106", "87107", "87108", "87109", "87110", "87111", "87112", "87114", "87123", "87124", "87116", "87104", "87301", "87310", "87311", "87312", "87313", "87315", "87316", "87317", "87321", "87322", "87323", "87327", "87328", "87357", "87364", "87365", "87401", "87410", "87412", "87413", "87415", "87416", "87417", "87418", "87419", "87420", "87421", "87455", "87461", "87501", "87505", "87510", "87511", "87512", "87513", "87514", "87515", "87517", "87518", "87519", "87520", "87521", "87567", "87523", "87524", "87527", "87528", "87529", "87530", "87532", "87535", "87539", "87544", "87547", "87548", "87549", "87551", "87552", "87553", "87556", "87557", "87558", "87560", "87562", "87564", "87565", "87566", "87569", "87571", "87574", "87575", "87577", "87578", "87579", "87581", "87582", "87583", "87507", "87701", "87710", "87711", "87712", "87713", "87714", "87715", "87718", "87722", "87723", "87728", "87730", "87731", "87732", "87733", "87734", "87735", "87736", "87740", "87742", "87743", "87746", "87747", "87749", "87752", "87753", "87801", "87821", "87823", "87824", "87825", "87827", "87828", "87829", "87830", "87832", "87901", "87930", "87931", "87933", "87935", "87936", "87937", "87939", "87940", "87941", "87942", "87943", "88001", "88002", "88011", "88003", "88008", "88063", "88020", "88023", "88025", "88026", "88027", "88028", "88029", "88030", "88032", "88033", "88034", "88038", "88039", "88040", "88041", "88042", "88043", "88044", "88045", "88046", "88047", "88048", "88049", "88051", "88052", "88054", "88056", "88058", "88061", "88065", "88101", "88113", "88115", "88116", "88118", "88119", "88120", "88121", "88124", "88126", "88130", "88132", "88134", "88135", "88136", "88203", "88201", "88210", "88220", "88230", "88231", "88232", "88240", "88250", "88252", "88253", "88254", "88255", "88256", "88260", "88263", "88264", "88265", "88267", "88268", "88301", "88310", "88312", "88314", "88316", "88317", "88318", "88321", "88324", "88325", "88330", "88336", "88337", "88338", "88339", "88340", "88341", "88342", "88343", "88344", "88345", "88346", "88347", "88348", "88349", "88351", "88352", "88353", "88401", "88410", "88415", "88416", "88431", "88418", "88421", "88424", "88426", "88427", "88430", "88434", "88435", "88436", "89001", "89015", "89003", "89004", "89005", "89007", "89008", "89010", "89012", "89013", "89014", "89018", "89019", "89020", "89021", "89022", "89023", "89027", "89025", "89029", "89030", "89031", "89046", "89040", "89048", "89061", "89042", "89043", "89052", "89045", "89049", "89047", "89060", "89106", "89102", "89103", "89104", "89123", "89108", "89119", "89115", "89111", "89121", "89113", "89146", "89142", "89199", "89130", "89101", "89128", "89134", "89301", "89310", "89311", "89316", "89317", "89318", "89402", "89403", "89404", "89406", "89408", "89409", "89410", "89411", "89412", "89413", "89414", "89445", "89415", "89418", "89419", "89420", "89421", "89422", "89423", "89424", "89425", "89426", "89427", "89428", "89429", "89430", "89431", "89433", "89434", "89438", "89439", "89440", "89442", "89444", "89447", "89448", "89449", "89451", "89460", "89503", "89510", "89501", "89506", "89511", "89523", "89701", "89706", "89801", "89815", "89820", "89822", "89823", "89825", "89826", "89828", "89830", "89831", "89832", "89835", "89834", "89883", "90001", "90002", "90059", "90004", "90075", "90007", "90008", "90009", "90011", "90012", "90013", "90015", "90016", "90057", "90018", "90021", "90022", "90023", "90049", "90024", "90064", "90025", "90026", "90027", "90028", "90031", "90032", "90033", "90034", "90035", "90036", "90048", "90039", "90040", "90041", "90042", "90043", "90044", "90045", "90093", "90046", "90047", "90058", "90061", "90062", "90063", "90065", "90066", "90067", "90071", "90017", "90037", "90201", "90210", "90209", "90212", "90221", "90220", "90222", "90230", "90232", "90241", "90242", "90245", "90247", "90249", "90250", "90254", "90277", "90255", "90260", "90262", "90265", "90266", "90270", "90272", "90274", "90278", "90280", "90290", "90291", "90292", "90293", "90304", "90303", "90305", "90301", "90401", "90403", "90405", "90503", "90504", "90505", "90501", "90601", "90605", "90603", "90606", "90622", "90621", "90630", "90631", "90638", "90640", "90650", "90660", "91734", "90670", "90680", "90701", "90703", "90704", "90706", "90710", "90714", "90720", "90717", "90723", "90731", "90734", "90740", "90742", "90743", "90744", "90745", "90746", "90809", "90802", "90803", "90804", "90805", "90806", "90807", "90808", "90810", "90815", "90831", "91109", "91006", "91016", "91010", "91011", "91020", "91024", "91030", "91040", "91042", "91046", "91007", "91101", "91108", "91104", "91105", "91106", "91107", "91201", "91205", "91206", "91214", "91202", "91301", "91367", "91304", "91303", "91306", "91307", "91383", "91311", "91316", "91320", "91321", "91356", "91335", "91326", "91344", "91331", "91342", "91340", "91355", "91505", "91352", "91360", "91362", "91302", "91387", "91343", "91406", "91402", "91403", "91401", "91502", "91601", "91604", "91605", "91606", "91607", "91729", "91701", "91702", "91706", "91708", "91709", "91711", "91750", "91715", "91722", "91723", "91733", "91740", "91743", "91744", "91747", "91745", "91746", "91748", "91788", "91752", "91754", "91759", "91761", "91762", "91763", "91765", "91769", "91770", "91773", "91778", "91780", "91785", "91793", "91791", "91802", "91803", "91901", "91902", "91905", "91906", "91911", "91910", "91914", "91916", "91917", "91931", "91932", "91934", "91935", "91977", "91942", "91945", "91948", "91950", "91962", "91963", "91980", "92003", "92004", "92024", "92007", "92008", "92011", "92014", "92020", "92021", "92025", "92027", "92028", "92036", "92122", "92037", "92040", "92054", "92056", "92061", "92059", "92060", "92064", "92065", "92086", "92091", "92058", "92069", "92070", "92071", "92075", "92083", "92082", "92084", "92101", "92114", "92103", "92108", "92105", "92110", "92107", "92111", "92109", "92115", "92117", "92118", "92119", "92120", "92126", "92123", "92128", "92129", "92131", "92139", "92124", "92173", "92199", "92154", "92106", "92116", "92201", "92253", "92260", "92220", "92222", "92223", "92225", "92227", "92230", "92231", "92233", "92234", "92236", "92239", "92240", "92242", "92243", "92249", "92250", "92251", "92252", "92254", "92256", "92258", "92259", "92262", "92264", "92266", "92267", "92268", "92270", "92273", "92274", "92276", "92277", "92278", "92281", "92283", "92284", "92285", "92301", "92304", "92305", "92307", "92309", "92310", "92311", "92324", "92314", "92315", "92316", "92317", "92354", "92320", "92321", "92322", "92325", "92327", "92328", "92371", "92337", "92333", "92335", "92365", "92339", "92345", "92341", "92342", "92346", "92347", "92352", "92356", "92358", "92359", "92363", "92368", "92369", "92372", "92373", "92376", "92378", "92382", "92384", "92385", "92386", "92389", "92391", "92395", "92397", "92398", "92399", "92401", "92404", "92405", "92407", "92411", "92403", "92501", "92503", "92507", "92509", "92504", "92506", "92518", "92530", "92536", "92539", "92543", "92544", "92548", "92586", "92549", "92553", "92555", "92561", "92563", "92562", "92567", "92570", "92583", "92585", "92591", "92590", "92595", "92602", "92619", "92623", "92647", "92607", "92630", "92688", "92615", "92616", "92624", "92629", "92625", "92658", "92628", "92627", "92654", "92648", "92652", "92685", "92655", "92663", "92661", "92662", "92674", "92673", "92690", "92676", "92678", "92684", "92693", "92711", "92702", "92703", "92704", "92706", "92707", "92728", "92735", "92781", "92799", "92803", "92812", "92814", "92816", "92817", "92811", "92815", "92822", "92834", "92837", "92838", "92836", "92842", "92846", "92856", "92863", "92859", "92860", "92871", "92877", "92878", "92885", "93036", "93001", "93003", "93004", "93010", "93013", "93015", "93021", "93022", "93023", "93030", "93033", "93040", "93041", "93060", "93065", "93066", "93067", "93102", "93103", "93105", "93111", "93199", "93108", "93101", "93201", "93202", "93203", "93204", "93205", "93206", "93207", "93210", "93212", "93215", "93218", "93219", "93220", "93221", "93222", "93223", "93268", "93225", "93226", "93227", "93230", "93234", "93235", "93271", "93238", "93239", "93240", "93241", "93242", "93243", "93244", "93245", "93246", "93247", "93249", "93250", "93251", "93252", "93254", "93255", "93256", "93257", "93260", "93261", "93263", "93265", "93266", "93267", "93270", "93272", "93274", "93276", "93277", "93291", "93280", "93283", "93285", "93286", "93287", "93292", "93301", "93304", "93307", "93306", "93308", "93309", "93311", "93380", "93305", "93401", "93402", "93449", "93420", "93422", "93424", "93426", "93427", "93428", "93429", "93430", "93432", "93434", "93436", "93437", "93440", "93441", "93442", "93444", "93446", "93450", "93451", "93452", "93453", "93454", "93455", "93460", "93461", "93463", "93465", "93445", "93433", "93501", "93505", "93510", "93512", "93513", "93514", "93516", "93517", "93518", "93522", "93523", "93526", "93527", "93528", "93529", "93530", "93531", "93532", "93534", "93541", "93543", "93544", "93545", "93546", "93549", "93591", "93550", "93551", "93553", "93555", "93560", "93561", "93563", "93562", "93601", "93602", "93604", "93605", "93606", "93656", "93608", "93609", "93610", "93612", "93614", "93615", "93616", "93618", "93620", "93621", "93622", "93623", "93624", "93625", "93626", "93627", "93630", "93631", "93633", "93634", "93635", "93638", "93640", "93641", "93643", "93644", "93645", "93646", "93647", "93648", "93649", "93650", "93720", "93651", "93652", "93653", "93654", "93657", "93660", "93662", "93664", "93665", "93666", "93667", "93668", "93670", "93673", "93675", "93701", "93725", "93704", "93705", "93721", "93728", "93727", "93706", "93901", "93907", "93905", "93920", "93921", "93923", "93924", "93925", "93926", "93927", "93928", "93930", "93932", "93933", "93940", "93944", "93950", "93953", "93954", "93955", "93960", "93908", "94002", "94005", "94010", "94014", "94015", "94018", "94019", "94020", "94021", "94024", "94022", "94025", "94030", "94035", "94037", "94038", "94041", "94043", "94044", "94060", "94061", "94063", "94062", "94066", "94070", "94074", "94080", "94303", "94087", "94089", "94124", "94103", "94104", "94107", "94109", "94141", "94105", "94112", "94114", "94115", "94116", "94117", "94118", "94188", "94121", "94122", "94123", "94111", "94127", "94129", "94131", "94132", "94133", "94134", "94110", "94102", "94301", "94304", "94306", "94305", "94401", "94402", "94403", "94404", "94501", "94503", "94590", "94505", "94526", "94507", "94508", "94509", "94510", "94511", "94585", "94513", "94514", "94515", "94516", "94517", "94520", "94521", "94523", "94525", "94528", "94530", "94533", "94535", "94536", "94538", "94539", "94544", "94541", "94546", "94547", "94572", "94548", "94549", "94550", "94553", "94556", "94545", "94558", "94559", "94560", "94561", "94599", "94563", "94564", "94565", "94566", "94567", "94574", "94568", "94583", "94569", "94571", "94573", "94577", "94578", "94579", "94580", "94586", "94587", "94588", "94591", "94595", "94596", "94598", "94621", "94601", "94602", "94612", "94605", "94608", "94609", "94610", "94611", "94619", "94615", "94603", "94704", "94702", "94710", "94703", "94705", "94706", "94707", "94709", "94804", "94801", "94803", "94805", "94806", "94901", "94903", "94904", "94920", "94922", "94923", "94924", "94928", "94929", "94960", "94931", "94933", "94937", "94938", "94940", "94941", "94947", "94946", "94949", "94956", "94951", "94954", "94952", "94957", "94963", "94964", "94965", "94970", "94971", "94972", "94973", "94999", "94939", "94930", "95003", "95002", "95004", "95076", "95005", "95006", "95008", "95010", "95012", "95013", "95014", "95017", "95018", "95019", "95020", "95023", "95044", "95030", "95035", "95037", "95039", "95041", "95120", "95043", "95045", "95046", "95050", "95051", "95054", "95060", "95066", "95062", "95070", "95073", "95075", "95113", "95111", "95127", "95117", "95118", "95123", "95125", "95121", "95124", "95134", "95132", "95126", "95101", "95129", "95112", "95122", "95202", "95208", "95204", "95205", "95213", "95207", "95220", "95221", "95222", "95223", "95224", "95225", "95227", "95228", "95247", "95230", "95231", "95232", "95233", "95234", "95236", "95237", "95240", "95245", "95246", "95248", "95249", "95251", "95252", "95253", "95254", "95255", "95257", "95258", "95301", "95303", "95304", "95305", "95306", "95307", "95309", "95310", "95311", "95312", "95313", "95360", "95315", "95316", "95317", "95318", "95319", "95320", "95321", "95322", "95323", "95324", "95325", "95326", "95327", "95328", "95329", "95330", "95333", "95334", "95335", "95336", "95337", "95338", "95340", "95345", "95346", "95350", "95358", "95355", "95361", "95363", "95364", "95365", "95366", "95367", "95368", "95369", "95370", "95372", "95373", "95374", "95376", "95379", "95380", "95383", "95387", "95386", "95388", "95389", "95403", "95404", "95405", "95401", "95407", "95410", "95480", "95415", "95416", "95454", "95418", "95419", "95421", "95422", "95423", "95424", "95425", "95426", "95427", "95428", "95490", "95430", "95442", "95432", "95433", "95435", "95436", "95437", "95439", "95441", "95443", "95444", "95445", "95446", "95448", "95449", "95482", "95450", "95451", "95452", "95453", "95456", "95457", "95458", "95459", "95460", "95461", "95462", "95494", "95464", "95465", "95466", "95468", "95469", "95470", "95472", "95476", "95481", "95485", "95486", "95487", "95492", "95497", "95501", "95511", "95514", "95521", "95519", "95524", "95525", "95526", "95528", "95527", "95531", "95503", "95536", "95537", "95540", "95542", "95543", "95545", "95546", "95547", "95562", "95548", "95551", "95552", "95553", "95554", "95555", "95556", "95558", "95559", "95560", "95563", "95564", "95565", "95567", "95569", "95570", "95571", "95573", "95585", "95589", "95595", "95601", "95603", "95605", "95606", "95608", "95621", "95612", "95613", "95614", "95615", "95616", "95619", "95620", "95623", "95624", "95625", "95626", "95627", "95628", "95629", "95630", "95631", "95632", "95633", "95634", "95635", "95636", "95637", "95638", "95639", "95640", "95641", "95642", "95645", "95648", "95650", "95651", "95660", "95653", "95670", "95656", "95658", "95659", "95661", "95662", "95663", "95664", "95665", "95666", "95667", "95668", "95669", "95672", "95682", "95673", "95674", "95676", "95677", "95678", "95679", "95680", "95681", "95692", "95683", "95684", "95685", "95686", "95687", "95688", "95689", "95690", "95691", "95693", "95694", "95695", "95697", "95698", "95701", "95703", "95709", "95712", "95713", "95714", "95715", "95717", "95720", "95722", "95728", "95726", "95735", "95736", "95746", "95758", "95762", "95799", "95813", "95811", "95816", "95817", "95818", "95819", "95824", "95821", "95822", "95823", "95825", "95827", "95829", "95834", "95838", "95841", "95842", "95901", "95903", "95910", "95912", "95913", "95914", "95984", "95916", "95917", "95918", "95919", "95920", "95922", "95923", "95924", "95925", "95926", "95928", "95930", "95932", "95934", "95935", "95936", "95937", "95938", "95939", "95965", "95941", "95942", "95943", "95944", "95945", "95946", "95947", "95948", "95950", "95951", "95953", "95954", "95969", "95955", "95956", "95957", "95958", "95959", "95960", "95961", "95962", "95963", "95966", "95968", "95970", "95971", "95972", "95974", "95975", "95977", "95978", "95979", "95982", "95983", "95986", "95987", "95988", "95991", "95993", "96001", "96002", "96006", "96007", "96008", "96009", "96010", "96011", "96013", "96014", "96015", "96016", "96017", "96019", "96020", "96021", "96022", "96023", "96024", "96025", "96027", "96028", "96031", "96032", "96033", "96034", "96035", "96037", "96038", "96039", "96040", "96041", "96044", "96046", "96047", "96048", "96050", "96051", "96052", "96054", "96055", "96056", "96057", "96058", "96059", "96062", "96063", "96064", "96065", "96067", "96068", "96069", "96071", "96073", "96074", "96075", "96080", "96076", "96078", "96084", "96085", "96086", "96087", "96088", "96089", "96090", "96091", "96092", "96093", "96094", "96096", "96097", "96101", "96103", "96104", "96105", "96106", "96107", "96108", "96109", "96110", "96112", "96113", "96114", "96115", "96116", "96117", "96118", "96119", "96120", "96121", "96122", "96123", "96124", "96125", "96126", "96130", "96128", "96134", "96137", "96140", "96141", "96142", "96143", "96145", "96146", "96148", "96150", "96161", "96701", "96782", "96703", "96704", "96750", "96705", "96706", "96707", "96797", "96708", "96728", "96712", "96791", "96713", "96714", "96766", "96716", "96717", "96718", "96719", "96720", "96754", "96722", "96725", "96726", "96727", "96729", "96730", "96731", "96762", "96732", "96734", "96737", "96738", "96740", "96741", "96742", "96743", "96744", "96746", "96747", "96748", "96749", "96752", "96753", "96755", "96756", "96757", "96759", "96760", "96761", "96763", "96764", "96765", "96768", "96769", "96770", "96771", "96772", "96773", "96776", "96777", "96778", "96779", "96780", "96781", "96783", "96785", "96786", "96789", "96790", "96792", "96793", "96795", "96796", "96813", "96815", "96816", "96817", "96820", "96819", "96825", "96822", "96821", "96826", "97001", "97002", "97291", "97004", "97005", "97078", "97009", "97010", "97011", "97013", "97014", "97015", "97016", "97017", "97018", "97051", "97019", "97020", "97021", "97022", "97023", "97024", "97026", "97071", "97027", "97028", "97029", "97030", "97031", "97032", "97033", "97034", "97035", "97036", "97037", "97038", "97039", "97040", "97041", "97042", "97044", "97045", "97048", "97049", "97050", "97055", "97056", "97057", "97058", "97060", "97062", "97063", "97064", "97065", "97067", "97068", "97070", "97101", "97110", "97103", "97106", "97107", "97141", "97112", "97111", "97113", "97114", "97115", "97116", "97118", "97119", "97121", "97146", "97122", "97123", "97127", "97128", "97130", "97131", "97132", "97133", "97134", "97135", "97136", "97137", "97138", "97140", "97145", "97147", "97148", "97201", "97202", "97203", "97204", "97286", "97208", "97209", "97211", "97212", "97213", "97214", "97206", "97216", "97217", "97219", "97230", "97225", "97267", "97223", "97220", "97240", "97222", "97266", "97301", "97302", "97304", "97305", "97303", "97321", "97324", "97370", "97325", "97326", "97327", "97345", "97386", "97333", "97335", "97336", "97338", "97341", "97342", "97343", "97344", "97360", "97347", "97348", "97350", "97351", "97352", "97355", "97357", "97380", "97358", "97361", "97362", "97381", "97364", "97365", "97367", "97368", "97371", "97373", "97374", "97375", "97394", "97377", "97378", "97383", "97385", "97388", "97389", "97390", "97391", "97392", "97396", "97401", "97402", "97405", "97404", "97406", "97407", "97408", "97409", "97410", "97411", "97412", "97413", "97414", "97415", "97416", "97417", "97419", "97420", "97423", "97424", "97426", "97429", "97430", "97431", "97432", "97434", "97435", "97436", "97437", "97452", "97439", "97441", "97442", "97443", "97444", "97446", "97447", "97448", "97449", "97450", "97451", "97453", "97454", "97455", "97456", "97457", "97458", "97459", "97461", "97462", "97463", "97464", "97465", "97466", "97467", "97469", "97470", "97473", "97475", "97477", "97478", "97479", "97480", "97481", "97496", "97484", "97486", "97487", "97488", "97489", "97490", "97491", "97492", "97493", "97494", "97495", "97497", "97498", "97499", "97501", "97502", "97503", "97520", "97522", "97523", "97524", "97525", "97526", "97530", "97538", "97532", "97533", "97534", "97535", "97536", "97537", "97539", "97540", "97541", "97543", "97544", "97601", "97620", "97621", "97622", "97623", "97624", "97626", "97627", "97630", "97632", "97633", "97634", "97635", "97636", "97638", "97639", "97640", "97641", "97701", "97702", "97707", "97703", "97720", "97741", "97721", "97730", "97731", "97732", "97733", "97734", "97735", "97737", "97738", "97739", "97750", "97751", "97754", "97752", "97753", "97756", "97758", "97759", "97760", "97761", "97801", "97810", "97812", "97813", "97814", "97869", "97818", "97845", "97820", "97823", "97824", "97825", "97826", "97827", "97828", "97830", "97833", "97834", "97835", "97836", "97838", "97839", "97840", "97841", "97842", "97843", "97844", "97846", "97848", "97850", "97856", "97857", "97862", "97864", "97865", "97867", "97868", "97870", "97873", "97874", "97875", "97876", "97877", "97880", "97882", "97883", "97884", "97885", "97886", "97901", "97902", "97918", "97904", "97905", "97906", "97907", "97909", "97910", "97911", "97913", "97914", "98002", "98023", "98004", "98005", "98008", "98006", "98010", "98051", "98011", "98203", "98070", "98014", "98019", "98020", "98026", "98022", "98024", "98025", "98027", "98028", "98031", "98033", "98032", "98036", "98038", "98042", "98039", "98040", "98043", "98045", "98050", "98052", "98058", "98059", "98057", "98061", "98062", "98003", "98065", "98068", "98072", "98012", "98101", "98134", "98102", "98103", "98105", "98126", "98107", "98108", "98109", "98110", "98104", "98125", "98115", "98116", "98118", "98119", "98133", "98188", "98199", "98121", "98166", "98177", "98178", "98198", "98201", "98220", "98221", "98222", "98223", "98224", "98225", "98226", "98229", "98230", "98232", "98233", "98235", "98236", "98260", "98237", "98238", "98239", "98240", "98241", "98243", "98244", "98245", "98247", "98248", "98249", "98250", "98251", "98252", "98253", "98255", "98256", "98257", "98258", "98259", "98261", "98262", "98263", "98264", "98266", "98267", "98270", "98271", "98272", "98273", "98275", "98277", "98279", "98280", "98281", "98292", "98283", "98284", "98286", "98287", "98288", "98290", "98293", "98294", "98295", "98297", "98327", "98304", "98305", "98310", "98312", "98315", "98320", "98321", "98322", "98323", "98324", "98325", "98326", "98362", "98501", "98328", "98395", "98330", "98331", "98335", "98333", "98336", "98337", "98338", "98339", "98340", "98342", "98343", "98344", "98345", "98346", "98349", "98350", "98353", "98354", "98355", "98356", "98357", "98359", "98360", "98361", "98364", "98365", "98366", "98368", "98370", "98371", "98373", "98376", "98377", "98380", "98381", "98382", "98383", "98384", "98385", "98386", "98387", "98499", "98388", "98390", "98391", "98392", "98393", "98394", "98396", "98402", "98409", "98466", "98407", "98413", "98418", "98424", "98433", "98438", "98444", "98502", "98503", "98520", "98522", "98524", "98526", "98527", "98528", "98530", "98531", "98532", "98533", "98570", "98535", "98536", "98537", "98538", "98539", "98540", "98541", "98544", "98546", "98547", "98548", "98550", "98552", "98554", "98555", "98556", "98557", "98558", "98560", "98561", "98562", "98563", "98564", "98565", "98566", "98568", "98569", "98571", "98572", "98575", "98576", "98577", "98579", "98580", "98581", "98582", "98583", "98584", "98585", "98586", "98587", "98588", "98589", "98590", "98591", "98592", "98593", "98595", "98596", "98597", "98601", "98602", "98603", "98604", "98605", "98672", "98606", "98607", "98609", "98610", "98611", "98612", "98614", "98616", "98617", "98619", "98620", "98643", "98624", "98625", "98626", "98628", "98629", "98631", "98632", "98635", "98640", "98638", "98639", "98641", "98642", "98644", "98649", "98647", "98648", "98650", "98651", "98661", "98684", "98666", "98671", "98673", "98674", "98675", "98682", "98801", "98811", "98812", "98813", "98814", "98815", "98816", "98817", "98819", "98821", "98822", "98823", "98824", "98826", "98855", "98828", "98829", "98830", "98858", "98831", "98832", "98851", "98834", "98836", "98837", "98840", "98841", "98843", "98844", "98850", "98846", "98847", "98848", "98849", "98852", "98853", "98856", "98857", "98859", "98860", "98862", "98903", "98908", "98901", "98920", "98921", "98922", "98923", "98925", "98926", "98930", "98932", "98933", "98934", "98935", "98936", "98937", "98938", "98939", "98940", "98941", "98942", "98943", "98944", "98946", "98947", "98948", "98950", "98951", "98953", "99001", "99003", "99004", "99005", "99006", "99029", "99009", "99011", "99012", "99030", "99013", "99026", "99173", "99014", "99016", "99032", "99018", "99019", "99020", "99021", "99022", "99025", "99027", "99031", "99036", "99037", "99039", "99040", "99101", "99102", "99103", "99169", "99109", "99110", "99148", "99111", "99113", "99114", "99115", "99116", "99133", "99117", "99185", "99118", "99119", "99121", "99122", "99123", "99124", "99125", "99141", "99128", "99137", "99130", "99131", "99134", "99135", "99143", "99138", "99139", "99140", "99146", "99149", "99150", "99151", "99152", "99153", "99155", "99157", "99158", "99159", "99161", "99163", "99166", "99170", "99171", "99179", "99180", "99181", "99201", "99212", "99203", "99205", "99206", "99207", "99218", "99216", "99217", "99224", "99202", "99223", "99208", "99301", "99320", "99321", "99322", "99323", "99324", "99362", "99326", "99328", "99329", "99330", "99333", "99335", "99336", "99341", "99343", "99344", "99345", "99346", "99347", "99348", "99357", "99350", "99352", "99353", "99356", "99359", "99360", "99361", "99363", "99401", "99402", "99403", "99501", "99502", "99503", "99504", "99505", "99507", "99508", "99517", "99515", "99530", "99546", "99547", "99548", "99549", "99550", "99551", "99552", "99553", "99554", "99555", "99556", "99557", "99558", "99559", "99561", "99563", "99564", "99565", "99566", "99567", "99568", "99569", "99571", "99572", "99573", "99588", "99574", "99575", "99576", "99577", "99578", "99579", "99580", "99581", "99583", "99585", "99586", "99587", "99589", "99590", "99591", "99602", "99603", "99604", "99605", "99606", "99607", "99608", "99609", "99610", "99611", "99612", "99613", "99615", "99620", "99621", "99622", "99654", "99624", "99625", "99626", "99627", "99623", "99630", "99631", "99632", "99633", "99634", "99635", "99636", "99637", "99639", "99640", "99641", "99643", "99644", "99645", "99647", "99648", "99649", "99650", "99652", "99653", "99656", "99657", "99658", "99659", "99660", "99661", "99662", "99663", "99664", "99666", "99667", "99668", "99669", "99670", "99671", "99672", "99674", "99675", "99676", "99677", "99678", "99679", "99680", "99682", "99683", "99684", "99685", "99686", "99688", "99689", "99690", "99691", "99692", "99693", "99694", "99709", "99702", "99705", "99703", "99704", "99701", "99712", "99714", "99720", "99721", "99722", "99723", "99724", "99725", "99726", "99727", "99729", "99730", "99731", "99732", "99733", "99734", "99736", "99737", "99738", "99739", "99740", "99741", "99742", "99743", "99744", "99745", "99746", "99748", "99749", "99750", "99751", "99752", "99753", "99754", "99755", "99756", "99757", "99758", "99759", "99760", "99762", "99763", "99764", "99765", "99766", "99767", "99768", "99769", "99770", "99771", "99772", "99773", "99776", "99777", "99778", "99780", "99781", "99782", "99783", "99784", "99785", "99786", "99788", "99789", "99791", "99801", "99820", "99824", "99825", "99826", "99827", "99829", "99830", "99832", "99833", "99835", "99836", "99840", "99841", "99901", "99918", "99919", "99921", "99922", "99923", "99925", "99926", "99927", "99928", "99929", "01347", "01889", "03575", "03589", "04228", "04940", "07699", "10610", "11351", "11599", "17957", "20630", "21020", "21522", "22552", "23105", "23460", "23461", "23709", "23873", "24130", "24570", "27495", "30332", "33112", "33913", "57399", "60199", "75099", "92140", "92145", "98168", "07097", "10199", "23459", "25187", "29292", "32799", "34260", "37227", "37614", "40041", "40049", "40061", "41271", "41352", "42402", "45787", "46355", "46778", "47552", "51432", "51578", "52765", "56022", "59404", "64499", "65299", "65735", "66516", "66830", "67573", "68110", "68332", "69220", "76238", "77315", "84602", "85309", "87325", "87831", "88439", "90052", "92055", "92135", "92899", "95721", "94850", "96857", "96861", "96863", "99545", "99628", "99638", "99655", "99665", "99681", "99747", "99761", "99774")

      if (FALSE %in% geoselect_test) {
        geoselect_vals <- which(geoselect_test == FALSE)

        geoselect_vec <- rep(NA, length(geoselect_vals))

        for (i in 1:length(geoselect_vals)) {
          geoselect_val <- geoselect_vals[i]
          geoselect_vec[i] <- geoselect[geoselect_val]
        }

        stop(paste0("`geoselect` contains the following invalid zip code(s): ", paste(geoselect_vec, collapse = ", "), ". Make sure all zip codes entered are five digits and are located in any of the 50 states or DC."))
      }
    }
  }

  UseMethod("retrieve_point_polygon", features)
}

#' @rdname retrieve_point_polygon
#' @export
retrieve_point_polygon.character <- function(features, yrs = 1999:2024, geog = NULL, geoselect = NULL, dataset_info = TRUE) {
  features_names <- features

  features <- vector(mode = "list", length = length(features_names))

  names(features) <- features_names

  retrieve_point_polygon(features, yrs, geog, geoselect, dataset_info)
}

#' @rdname retrieve_point_polygon
#' @export
retrieve_point_polygon.list <- function(features, yrs = 1999:2024, geog = NULL, geoselect = NULL, dataset_info = TRUE) {
  names_test <- names(features) %in% retrieve_point_polygon_features()$features

  if (FALSE %in% names_test) {
    names_vals <- which(names_test == FALSE)

    names_vec <- rep(NA, length(names_vals))

    for (i in 1:length(names_vals)) {
      names_val <- names_vals[i]
      names_vec[i] <- names(features)[names_val]
    }

    stop(paste0("The following invalid feature set name(s) were used in `features`:", paste(names_vec, collapse = ", "), ". All feature sets available for retrieval through this function are listed in the `features` column of the dataset retrieved by `retrieve_point_polygon_features()`."))
  }

  for (i in 1:length(features)) {
    if (!is.null(features[[i]])) {
      name_current <- names(features)[[i]]

      filtered <- retrieve_point_polygon_features() |>
        dplyr::filter(features == name_current) |>
        dplyr::select(types)

      filtered <- as.character(filtered)

      filtered <- strsplit(filtered, split = "; ")

      filtered <- filtered[[1]]

      features_test <- features[[i]] %in% filtered

      if (FALSE %in% features_test) {
        features_vals <- which(features_test == FALSE)

        features_vec <- rep(NA, length(features_vals))

        for (x in 1:length(features_vals)) {
          features_val <- features_vals[x]
          features_vec[x] <- features[[i]][features_val]
        }

        stop(paste0("The following type(s) specified for filtering under the ", names(features)[[i]], " feature set are not valid to filter to: ", paste(features_vec, collapse = ", "), ". All types available for retrieval through this function for each feature set are listed in the `types` column of the dataset retrieved by `retrieve_point_polygon_features()`, in the row corresponding to a given variable."))
      }
    }
  }

  types <- features

  features <- names(features)


  empty_sf <- sf::st_sf(features = character(), year = numeric(), name = character(), type = character(), address = character(), geometry = list(), crs = 4326)


  if (!is.null(geog)) {
    if (geog == "zip code") {
      zip_code_test <- features %in% c("fatal crashes", "transit stops", "parks")

      if (TRUE %in% zip_code_test) {
        zip_code_vals <- which(zip_code_test == TRUE)

        zip_code_vec <- rep(NA, length(zip_code_vals))

        for (i in 1:length(zip_code_vals)) {
          zip_code_val <- zip_code_vals[i]
          zip_code_vec[i] <- features[zip_code_val]
        }

        warning(paste0("The following feature set(s) requested are not available for the `zip code` geography: `", paste(zip_code_vec, collapse = "`, `"), "`. See the `geogs_available` column of the retrieve_point_polygon_features() dataset for more information."))
      }
    }
  }
  
  if (is.null(geog)) {no_zip_code <- TRUE}
  
  if (!is.null(geog)) {
    no_zip_code <- FALSE
    if (geog != "zip code") {
      no_zip_code <- TRUE
    }
  }


  if (("parks" %in% features) & is.null(yrs) & (no_zip_code == TRUE)) {
    parks <- retrieve_parks(yrs, geog, geoselect, state = NULL, types)

    if (nrow(parks) == 0) {
        message("No parks are currently found corresponding to the given geography and type(s). The inputs provided are valid.")
    }
  } else {parks <- empty_sf}
  
  if ("parks" %in% features & (!is.null(yrs))) {
    warning("Because their data source is continuously updated, the `parks` features are only retrievable when `yrs` is set to `NULL`.")
  }
  
  if (("transit stops" %in% features) & is.null(yrs) & (no_zip_code == TRUE)) {
    transit_stops <- retrieve_transit_stops(yrs, geog, geoselect, state = NULL, types, from_retrieve_aggregated = FALSE)
    
    if (nrow(transit_stops) == 0) {
      message("No transit stops are currently found corresponding to the given geography and type(s). The inputs provided are valid.")
    }
  } else {transit_stops <- empty_sf}
  
  if ("transit stops" %in% features & (!is.null(yrs))) {
    warning("Because their data source is continuously updated, the `transit stops` features are only retrievable when `yrs` is set to `NULL`.")
  }

  if (is.null(yrs)) {
    schools_yrs <- 2024
  } else {
    schools_yrs <- yrs[yrs %in% 2015:2024]
  }

  if ("schools" %in% features & length(schools_yrs) != 0) {
    schools <- retrieve_schools(schools_yrs, geog, geoselect, state = NULL, types) |>
      # filtering out the GEOID column that was added for use with retrieve_aggregated
      dplyr::select(!GEOID)

    if (nrow(schools) == 0) {
      message("No schools were found corresponding to the given year(s), geography, and type(s). The inputs provided are valid.")
    }
  } else {
    if ("schools" %in% features) {
      warning("The `schools` features are not retrievable for any of the given `yrs` values. See the `yrs_available` column of the retrieve_point_polygon_features() dataset for more information.")
    }

    schools <- empty_sf
  }

  if (is.null(yrs)) {
    libraries_yrs <- 2023
  } else {
    libraries_yrs <- yrs[yrs %in% 2008:2023]
  }

  if ("libraries" %in% features & length(libraries_yrs) != 0) {
    libraries <- retrieve_libraries(libraries_yrs, geog, geoselect, state = NULL, types) |>
      # filtering out the GEOID column that was added for use with retrieve_aggregated
      dplyr::select(!GEOID)

    if (nrow(libraries) == 0) {
      message("No libraries were found corresponding to the given year, geography, and type(s). The inputs provided are valid.")
    }
  } else {
    if ("libraries" %in% features) {
      warning("The `libraries` features are not retrievable for any of the given `yrs` values. See the `yrs_available` column of the retrieve_point_polygon_features() dataset for more information.")
    }

    libraries <- empty_sf
  }


  if (is.null(yrs)) {
    nonprofits_yrs <- 2023
  } else {
    nonprofits_yrs <- yrs[yrs %in% 1989:2023]
  }

  if ("nonprofits" %in% features & length(nonprofits_yrs) != 0) {
    nonprofits <- retrieve_nonprofits(nonprofits_yrs, geog, geoselect, state = NULL, types) |>
      # filtering out the GEOID and land_sq_mi columns that were added for use with retrieve_aggregated
      dplyr::select(!c(GEOID, land_sq_mi))

    if (nrow(nonprofits) == 0) {
      message("No nonprofits were found corresponding to the given year, geography, and type(s). The inputs provided are valid.")
    }
  } else {
    if ("nonprofits" %in% features) {
      warning("The `nonprofits` features are not retrievable for any of the given `yrs` values. See the `yrs_available` column of the retrieve_point_polygon_features() dataset for more information.")
    }

    nonprofits <- empty_sf
  }


  if (is.null(yrs)) {
    crashes_yrs <- 2024
  } else {
    crashes_yrs <- yrs[yrs %in% 1999:2024]
  }
  
  not_zip_code <- TRUE
  
  if (!is.null(geog)) {
    if (geog == "zip code") {
      not_zip_code <- FALSE
    }
  }

  if ("fatal crashes" %in% features & length(crashes_yrs) != 0 & not_zip_code == TRUE) {
    crashes <- retrieve_crashes(crashes_yrs, geog, geoselect, state = NULL, types) |>
      # filtering out the GEOID column that was added for use with retrieve_aggregated
      dplyr::select(!GEOID)

    if (nrow(crashes) == 0) {
      message("No fatal crashes were found corresponding to the given year, geography, and type(s). The inputs provided are valid.")
    }
  } else {
    if ("fatal crashes" %in% features & length(crashes_yrs) == 0) {
      warning("The `fatal crashes` features are not retrievable for any of the given `yrs` values. See the `yrs_available` column of the retrieve_point_polygon_features() dataset for more information.")
    }
    crashes <- empty_sf
  }

  if (nrow(parks) == 0 & nrow(transit_stops) == 0 & nrow(schools) == 0 & nrow(libraries) == 0 & nrow(nonprofits) == 0 & nrow(crashes) == 0) {
    sf_all <- empty_sf
  } else {
    sf_all <- rbind(parks, transit_stops, schools, libraries, nonprofits, crashes)
  }

  if (dataset_info == TRUE) {
    dataset_info_df <- retrieve_point_polygon_features() |>
      dplyr::select(c(features, source))

    sf_all <- dplyr::inner_join(sf_all, dataset_info_df, by = dplyr::join_by(features))
  }

  sf_all <- sf_all |>
    dplyr::arrange(features, type, name)

  return(sf_all)
}
