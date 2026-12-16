# UI ----
module_utilities_ui <- function(id) {
  ns <- NS(id)

  div(
    tags$h6("Landscape Shapefiles", style = "font-size: 1.1rem;"),

    selectizeInput(
      ns("property"),
      "Select Property",
      choices = NULL,
      multiple = FALSE
    ),

    selectizeInput(
      ns("pid"),
      "Select PID(s)",
      choices = NULL,
      multiple = TRUE
    ),

    downloadButton(
      ns("download_landscape_pids"),
      "Download",
      class = "btn-primary"
    ),

    hr(style = "margin: 20px 0;"),

    tags$h6("Conservation Lands Shapefiles", style = "font-size: 1.1rem;"),

    bslib::input_switch(
      ns("remove_non_public"),
      "Remove non-public lands",
      value = FALSE
    ),

    downloadButton(
      outputId = ns("download_cons_lands"),
      label = "Download",
      class = "btn-primary"
    )
  )
}

# Server ----
module_utilities_server <- function(
  id,
  db_con,
  db_updated = NULL
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    ## Event :: Download Shapefile ----
    output$download_cons_lands <- downloadHandler(
      filename = function() {
        "nsnt_cons_lands.zip"
      },
      content = function(fname) {
        map_shp_names <- c(
          prop_pub = "property_name_public",
          pid = "pid",
          prop_id = "property_id",
          int_rec_id = "internal_record_id",
          prop_sec = "property_name",
          proj_reg = "project_region",
          focus_area = "focus_area",
          acq_type = "acquisition_securement_type",
          ownership = "ownership_value",
          ecogift = "ecogift_number",
          date_close = "date_closed_fiscal",
          pub_view = "public_view",
          notes_sens = "notes_sensitivity",
          size_cn_ha = "size_confirmed_ha",
          size_cn_ac = "size_confirmed_acres",
          cst_island = "coastal_island",
          island_id = "coastal_island_id",
          coast_len = "coastline_length",
          fw_island = "freshwater_island",
          shore_len = "shoreline_length",
          ogf_ha = "old_growth_forest_area",
          karst_ha = "karst_forest_area",
          colony_id = "waterbird_colony_id",
          geom = "geom"
        )

        # Use a fresh temp directory to avoid stale files
        tmpdir <- normalizePath(tempfile(), winslash = "/", mustWork = FALSE)
        dir.create(tmpdir)
        filepath <- file.path(
          tmpdir,
          str_glue("nsnt_conservation_lands_{Sys.Date()}.shp")
        )

        cons_lands_out <- st_read(gis_con, "nsnt_conservation_lands")

        if (input$remove_non_public) {
          cons_lands_out <- cons_lands_out |>
            filter(public_view == TRUE)
        }

        cons_lands_out |>
          mutate(public_view = if_else(public_view == TRUE, "Yes", "No")) |>
          select(all_of(map_shp_names)) |>
          st_write(
            filepath,
            delete_dsn = TRUE,
            overwrite = TRUE
          )

        shp_files <- list.files(
          path = tmpdir,
          pattern = "conservation_lands",
          full.names = TRUE
        )

        zip::zipr(
          zipfile = fname,
          files = shp_files
        )
      }
    )

    ## Reactive :: Property choices ----
    property_list <- reactive({
      if (!is.null(db_updated)) {
        db_updated()
      }
      dbGetQuery(
        db_con,
        "SELECT property_name, 
                CONCAT_WS(' || ', property_name, property_name_public) AS display_name,
                date_added 
         FROM properties;"
      ) |>
        arrange(property_name)
    })

    observe({
      updateSelectizeInput(
        session,
        "property",
        choices = setNames(
          property_list()$property_name,
          property_list()$display_name
        ),
        selected = isolate(input$property),
        server = TRUE
      )
    })

    ## Reactive :: PIDs for selected property ----
    pids <- reactive({
      req(input$property)
      if (!is.null(db_updated)) {
        db_updated()
      }

      dbGetQuery(
        db_con,
        glue_sql(
          "SELECT pa.pid 
        FROM parcels pa
        JOIN properties pr ON pa.property_id = pr.id
        WHERE pr.property_name = {input$property}
        ORDER BY pa.pid;",
          .con = db_con
        )
      ) |>
        pull(pid)
    })

    ## Update PID dropdown based on selected property ----
    observe({
      req(input$property)

      updateSelectizeInput(
        session,
        inputId = "pid",
        choices = c("", pids()),
        selected = pids(),
        server = TRUE
      )
    }) |>
      bindEvent(input$property)

    ## Download Landscape Shapefiles ----
    output$download_landscape_pids <- downloadHandler(
      filename = function() {
        str_glue("{input$property} Landscape PIDs - {Sys.Date()}.zip")
      },

      content = function(fname) {
        req(input$pid)

        workdir <- tempfile()
        dir.create(workdir)

        pid_zips <- map_chr(
          input$pid,
          function(pid) {
            shp_name <- str_glue("{input$property} PID{pid}")

            # Directory for this PID's shapefile components
            shp_dir <- file.path(workdir, shp_name)
            dir.create(shp_dir)

            st_read(
              dsn = gis_con,
              query = glue_sql(
                "SELECT * FROM parcels WHERE pid = {pid}",
                .con = db_con
              ),
              quiet = TRUE
            ) |>
              st_write(
                file.path(shp_dir, str_glue("{shp_name}.shp")),
                quiet = TRUE
              )

            # Zip this PID's shapefile set
            pid_zip <- file.path(workdir, str_glue("{shp_name}.zip"))

            zip::zipr(
              zipfile = pid_zip,
              files = list.files(
                shp_dir,
                full.names = TRUE
              )
            )

            pid_zip
          }
        )

        # Zip all PID zip files into final download
        zip::zipr(
          zipfile = fname,
          files = pid_zips
        )
      }
    )
  })
}
