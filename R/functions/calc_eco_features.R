ha_to_acres <- 2.47105

# Period start ----
get_time_period_start <- function(time_period = c("fiscal", "calendar")) {
  time_period <- match.arg(time_period)

  if (time_period == "fiscal") {
    # Fiscal year starts April 1
    floor_date(Sys.Date() %m-% months(3), "year") %m+% months(3)
  } else {
    floor_date(Sys.Date(), "year")
  }
}

# Species of conservation concern filter ----
# Joins species attributes, then drops exotics and common/unranked/uncertain S-ranks
join_scc_attributes <- function(x, spp_list) {
  x |>
    left_join(
      spp_list |>
        select(
          scientific_name,
          common_name,
          taxonomic_group,
          s_rank,
          s_rank_comment,
          sara_status,
          provincial_status
        ),
      join_by(sciname == scientific_name)
    ) |>
    filter_out(s_rank_comment == "Exotic") |>
    select(-s_rank_comment) |>
    mutate(s_rank = str_trim(s_rank)) |>
    filter_out(
      when_any(
        # Common, unranked, historical and extirpated ranks
        str_detect(s_rank, "S5|SNR|SNA|SH|SX"),
        str_detect(s_rank, "^S4"),
        str_detect(s_rank, "^S3\\?"),
        # Unrankable / uncertain ranks
        str_detect(s_rank, "^(SUN|SUB|SUM|SU)$"),
        s_rank == ""
      )
    )
}

# NSNT observation points ----
read_nsnt_observations <- function(
  path = "inputs/Species Observations Point.shp"
) {
  st_read(path, quiet = TRUE) |>
    janitor::clean_names() |>
    st_zm() |>
    select(work_name) |>
    # Remove FECs (e.g. "AB1234")
    filter(!str_detect(work_name, "^[A-Z]{2,3}\\d")) |>
    mutate(
      # Scientific name is the last bracketed term
      sciname = str_trim(str_extract(
        work_name,
        "\\(([^()]*)\\)\\s*$",
        group = 1
      ))
    ) |>
    filter(!is.na(sciname)) |>
    distinct(sciname, work_name, geometry, .keep_all = TRUE)
}

# Species records ----
query_nsnt_records <- function(pids, gis_con, nt_spp_obs, spp_list, ob_year) {
  parcels_sf <- st_read(
    dsn = gis_con,
    query = glue_sql(
      "SELECT pid, geom FROM parcels WHERE pid IN ({pids*})",
      .con = gis_con
    ),
    quiet = TRUE
  )

  parcels_sf |>
    st_join(nt_spp_obs, join = st_intersects) |>
    st_drop_geometry() |>
    filter_out(is.na(sciname)) |>
    select(pid, sciname) |>
    mutate(locuncm = 10, ob_year = ob_year) |>
    join_scc_attributes(spp_list) |>
    as_tibble()
}

query_accdc_records <- function(pids, gis_con, spp_list) {
  dbGetQuery(
    gis_con,
    statement = glue_sql(
      "WITH selected_pids AS (
        SELECT pid, geom FROM parcels WHERE pid IN ({pids*})
      )
      SELECT DISTINCT sp.pid,
                      sr.sciname,
                      sr.locuncm,
                      sr.obdate
      FROM sar_rare AS sr
      JOIN selected_pids AS sp ON ST_Intersects(sr.geom, sp.geom)
      WHERE sr.locuncm <= 350
      ORDER BY sp.pid;",
      .con = gis_con
    )
  ) |>
    as_tibble() |>
    # Remove records with unknown dates
    filter_out(str_detect(obdate, "X")) |>
    # Observation year is the first word of the date
    mutate(ob_year = as.integer(word(obdate, 1, sep = " "))) |>
    select(-obdate) |>
    join_scc_attributes(spp_list) |>
    filter(ob_year >= 1980)
}

# ACCDC + NSNT records combined for a set of PIDs
query_scc_records <- function(pids, gis_con, spp_list, nt_spp_obs, ob_year) {
  bind_rows(
    query_accdc_records(pids, gis_con, spp_list),
    query_nsnt_records(pids, gis_con, nt_spp_obs, spp_list, ob_year)
  ) |>
    filter_out(is.na(s_rank)) |>
    mutate(across(c(sara_status, provincial_status), ~ na_if(., "NA")))
}

# Core habitat ----
query_core_habitat <- function(pids, gis_con) {
  dbGetQuery(
    gis_con,
    statement = glue_sql(
      "
      WITH selected_parcels AS (
        SELECT * FROM parcels WHERE pid IN ({pids*})
      ),
      intersected AS (
        SELECT
          pa.pid,
          co.comm_name,
          co.sci_name,
          ST_Intersection(pa.geom, co.geom) AS geom
        FROM selected_parcels pa
        JOIN scc_core_habitat_dnr co ON ST_Intersects(pa.geom, co.geom)
      )
      SELECT
        pid,
        comm_name,
        sci_name,
        SUM(ST_Area(geom::geography) / 10000.0) AS core_habitat_hectares
      FROM intersected
      GROUP BY pid, comm_name, sci_name
      ",
      .con = gis_con
    )
  ) |>
    as_tibble() |>
    mutate(
      sci_name = as.character(sci_name),
      # Align with species list taxonomy
      sci_name = if_else(
        sci_name == "Thamnophis sauritus",
        "Thamnophis saurita",
        sci_name
      )
    )
}

# Old growth (potential old forest, OFPI rank > 7) ----
query_old_growth_high_potential <- function(pids, gis_con) {
  dbGetQuery(
    gis_con,
    glue_sql(
      "
      WITH selected_parcels AS (
        SELECT * FROM parcels WHERE pid IN ({pids*})
      ),
      intersected AS (
        SELECT
          p.pid,
          ST_Intersection(p.geom, f.geom) AS geom
        FROM selected_parcels p
        JOIN old_forest_potential_index f ON ST_Intersects(p.geom, f.geom)
        WHERE ofpi_rank > 7
      )
      SELECT
        pid,
        SUM(ST_Area(ST_Transform(geom, 2961))) / 10000.0 AS old_growth_forest_hectares
      FROM intersected
      GROUP BY pid;
      ",
      .con = gis_con
    )
  ) |>
    as_tibble()
}

# Orchestrator ----
# props_raw: property_name_public, pid, date_closed, internal_record_id
calc_eco_features <- function(
  period_start,
  props_raw,
  spp_list,
  nt_spp_obs,
  gis_con
) {
  # Property sets (non-conservation lands removed)
  cons_props <- props_raw |>
    filter_out(
      when_any(
        is.na(date_closed),
        str_detect(internal_record_id, "NCL")
      )
    )
  new_props <- cons_props |>
    filter(date_closed >= period_start) |>
    arrange(date_closed)
  old_props <- cons_props |>
    filter(date_closed < period_start)

  if (nrow(new_props) == 0) {
    return(NULL)
  }

  ob_year <- year(period_start)

  ## SCC ----
  # Query all conservation lands once, then split by period
  scc_all <- query_scc_records(
    unique(cons_props$pid),
    gis_con,
    spp_list,
    nt_spp_obs,
    ob_year
  )
  scc_new <- scc_all |>
    filter(pid %in% new_props$pid) |>
    left_join(new_props, join_by(pid))
  scc_old <- scc_all |>
    filter(pid %in% old_props$pid)

  spp_summary_new <- scc_new |>
    summarise(
      n_records = n(),
      recency = max(ob_year),
      .by = c(
        property_name_public,
        common_name,
        sciname,
        taxonomic_group,
        s_rank,
        sara_status,
        provincial_status
      )
    ) |>
    arrange(property_name_public, taxonomic_group, common_name)

  # Species recorded in the period that were not on any earlier property
  new_spp <- tibble(
    scientific_name = setdiff(unique(scc_new$sciname), unique(scc_old$sciname))
  ) |>
    left_join(spp_list, join_by(scientific_name)) |>
    select(
      common_name,
      scientific_name,
      taxonomic_group,
      s_rank,
      sara_status,
      provincial_status
    ) |>
    mutate(across(c(sara_status, provincial_status), ~ na_if(., "NA"))) |>
    arrange(taxonomic_group, common_name)

  ## Core habitat ----
  core_habitat_table <- query_core_habitat(unique(new_props$pid), gis_con) |>
    left_join(
      spp_list |>
        select(
          scientific_name,
          common_name,
          taxonomic_group,
          s_rank,
          sara_status,
          provincial_status
        ),
      join_by(sci_name == scientific_name)
    ) |>
    left_join(new_props, join_by(pid)) |>
    summarise(
      hectares = sum(core_habitat_hectares),
      .by = c(
        property_name_public,
        common_name,
        sci_name,
        taxonomic_group,
        sara_status,
        provincial_status,
        s_rank
      )
    ) |>
    mutate(acres = hectares * ha_to_acres) |>
    arrange(property_name_public, taxonomic_group, common_name)

  ## Old growth ----
  old_growth_table <- query_old_growth_high_potential(
    unique(new_props$pid),
    gis_con
  ) |>
    left_join(new_props, join_by(pid)) |>
    summarise(
      hectares = sum(old_growth_forest_hectares),
      .by = property_name_public
    ) |>
    # Keep properties with no old growth
    right_join(
      new_props |> distinct(property_name_public),
      join_by(property_name_public)
    ) |>
    mutate(
      hectares = replace_na(hectares, 0),
      acres = hectares * ha_to_acres
    ) |>
    arrange(property_name_public)

  list(
    period_start = period_start,
    n_properties = n_distinct(new_props$property_name_public),
    scc = list(
      n_total = n_distinct(scc_all$sciname),
      # Unique species recorded on new properties in the period
      n_period = n_distinct(spp_summary_new$sciname),
      n_new = nrow(new_spp),
      new_spp = new_spp,
      spp_summary = spp_summary_new
    ),
    core_habitat = list(
      total_acres = sum(core_habitat_table$acres),
      table = core_habitat_table
    ),
    old_growth = list(
      total_acres = sum(old_growth_table$acres),
      table = old_growth_table
    )
  )
}
