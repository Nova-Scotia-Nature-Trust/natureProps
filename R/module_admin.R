# UI ----
module_admin_ui <- function(id) {
  ns <- NS(id)

  div(
    actionButton(
      inputId = ns("refresh_mv"),
      label = "Recreate Conservation Lands MV",
      icon = icon("arrows-rotate"),
      class = "btn-primary"
    ),

    hr(style = "margin: 20px 0;"),

    actionButton(
      inputId = ns("create_cons_lands"),
      label = "Update Conservation Lands GIS Table",
      icon = icon("arrows-rotate"),
      class = "btn-primary"
    )
  )
}

# Server ----
module_admin_server <- function(
  id,
  db_con,
  cons_lands_data = NULL
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    ## Event :: Write Cons Lands table ----
    observeEvent(input$create_cons_lands, {
      showPageSpinner()

      gis_con_16 <- create_db_pool("nsnt_gis", port = 5432)
      gis_con_18 <- create_db_pool("nsnt-gis", port = 5433)

      cons_lands_attribs <- prep_view_cons_lands(cons_lands_data(), "spatial")

      custom_easements <- st_read(gis_con_16, "nsnt_easement_boundaries")
      wsp_surveys <- st_read(gis_con_16, "nsnt_wsp_survey_boundaries")

      cons_lands_spatial <- st_read(
        gis_con_16,
        query = glue_sql(
          "SELECT * FROM parcels WHERE pid IN ({cons_lands_attribs$pid*})",
          .con = gis_con_16
        )
      ) |>
        group_by(pid) |>
        summarise() |>
        filter(!pid %in% custom_easements$pid) |>
        filter(!pid %in% wsp_surveys$pid) |>
        bind_rows(custom_easements |> select(pid)) |>
        bind_rows(wsp_surveys |> select(pid)) |>
        left_join(cons_lands_attribs, join_by(pid)) |>
        relocate(pid, .after = property_name_public) |>
        relocate(geom, .after = everything())

      update_spatial_table(
        x = cons_lands_spatial,
        geom_type = NULL,
        table_name = "nsnt_conservation_lands",
        db_con = gis_con_16
      )

      update_spatial_table(
        x = cons_lands_spatial,
        geom_type = NULL,
        table_name = "nsnt_conservation_lands",
        db_con = gis_con_18
      )

      hidePageSpinner()

      shinyalert(
        title = "Success",
        text = str_glue(
          "NSNT Conservation Lands table updated"
        ),
        type = "success",
        closeOnEsc = TRUE,
        closeOnClickOutside = TRUE,
        timer = 10000
      )

      poolClose(gis_con_16)
      poolClose(gis_con_18)
    })

    ## Event :: Refresh MV ----
    observeEvent(input$refresh_mv, {
      shinyalert(
        title = "Refreshing",
        text = "Refreshing materialized view. Please wait...",
        type = "info",
        showConfirmButton = FALSE,
        closeOnEsc = FALSE,
        closeOnClickOutside = FALSE
      )

      DBI::dbExecute(
        gis_con,
        "REFRESH MATERIALIZED VIEW CONCURRENTLY mv_conservation_land_metrics;"
      )

      shinyalert::closeAlert()
      shinyalert(
        title = "Success",
        text = "Materialized view refresh complete",
        type = "success",
        closeOnEsc = TRUE,
        closeOnClickOutside = TRUE,
        timer = 5000
      )
    })
  })
}
