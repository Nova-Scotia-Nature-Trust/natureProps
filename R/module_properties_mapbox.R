# R/module_property_mapbox.R

# UI ----
module_properties_mapbox_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      accordion(
        id = ns("map_accordion"),
        open = FALSE,
        multiple = FALSE,
        accordion_panel(
          title = "Property & Parcel Navigation",
          icon = bs_icon("geo-alt"),
          selectizeInput(
            ns("property"),
            label = "Property",
            choices = NULL,
            multiple = FALSE,
            options = list(placeholder = "Select Property")
          ),
          actionButton(
            ns("load_property"),
            "Zoom to Property",
            class = "btn-primary"
          ),
          hr(),
          selectizeInput(
            ns("parcel"),
            label = "Parcel (PID)",
            choices = NULL,
            multiple = FALSE,
            options = list(
              placeholder = "Type to search...",
              maxOptions = 50
            )
          ),
          actionButton(
            ns("load_parcel"),
            "Zoom to Parcel",
            class = "btn-primary"
          )
        ),
        accordion_panel(
          title = "Securement Probability",
          icon = bs_icon("shield-check"),
          selectizeInput(
            ns("sec_prob_filter"),
            label = "Securement Probability",
            choices = c("Secured", "Confirmed", "Expected", "Potential"),
            selected = c("Secured", "Confirmed", "Expected", "Potential"),
            multiple = TRUE,
            options = list(plugins = list("remove_button"))
          ),
          selectizeInput(
            ns("sec_year_filter"),
            label = "Anticipated Closing Year",
            choices = NULL,
            selected = NULL,
            multiple = TRUE,
            options = list(plugins = list("remove_button"))
          ),
          actionButton(
            ns("show_active_projects"),
            "Show Active Projects",
            class = "btn-primary w-100"
          )
        ),
        accordion_panel(
          title = "Phase Filter",
          icon = bs_icon("funnel"),
          selectizeInput(
            inputId = ns("phase_filter"),
            label = "Phase",
            choices = NULL,
            multiple = TRUE,
            options = list(
              placeholder = "Select one or more phases"
            )
          ),
          actionButton(
            inputId = ns("reset_phase_filter"),
            label = "Reset Filter",
            icon = icon("rotate-left"),
            class = "btn-secondary"
          )
        ),
        accordion_panel(
          title = "Map Controls",
          icon = bs_icon("gear"),
          selectInput(
            ns("map_style"),
            label = "Base Map",
            choices = c(
              "Light" = "light",
              "Dark" = "dark",
              "Streets" = "streets",
              "Outdoors" = "outdoors",
              "Satellite" = "satellite",
              "Satellite Streets" = "satellite-streets"
            ),
            selected = "satellite-streets"
          ),
          actionButton(
            ns("show_legends"),
            "Show Legends",
            class = "btn-outline-success"
          ),
          actionButton(
            ns("hide_legends"),
            "Hide Legends",
            class = "btn-outline-warning mt-2"
          )
        )
      ),
      hr(),
      actionButton(
        ns("show_all_layers"),
        "Show All Layers",
        class = "btn-success"
      ),
      actionButton(
        ns("hide_all_layers"),
        "Hide All Layers",
        class = "btn-warning"
      ),
      actionButton(
        ns("reset_view"),
        "Reset Map View",
        icon = icon("rotate-left"),
        class = "btn-secondary"
      )
    ),
    card(
      full_screen = TRUE,
      card_body(
        withSpinner(
          mapboxglOutput(ns("map"), height = "600px"),
          type = 4,
          color = "#0d51c5ff",
          fill = TRUE
        )
      )
    )
  )
}


# Server ----
module_property_mapbox_server <- function(
  id,
  db_con,
  gis_con,
  db_updated = NULL
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ---- Property & Parcel Choices ----
    property_choices <- reactive({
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
        choices = c(
          "",
          setNames(
            property_choices()$property_name,
            property_choices()$display_name
          )
        ),
        selected = "",
        server = TRUE
      )
    })

    parcel_choices <- dbGetQuery(
      gis_con,
      "SELECT pid
       FROM parcels
       WHERE pid != '00000000'
       ORDER BY pid;"
    ) |>
      pull(pid)

    updateSelectizeInput(
      session,
      "parcel",
      choices = parcel_choices,
      selected = character(0),
      server = TRUE
    )

    # ---- Parcel & Property Data ----
    all_parcels_data <- reactive({
      parcel_query <- glue_sql(
        "SELECT
          prop.property_name,
          prop.property_description,
          tl.team_value as team_lead,
          ph.phase_value as phase,
          par.pid,
          par.id,
          ra_eco.ranking_value AS ecological_priority,
          ra_sec.ranking_value AS securement_priority,
          info.area_ha,
          info.area_ha * 2.471 AS area_acres
        FROM parcels par
        LEFT JOIN properties prop
          ON par.property_id = prop.id
        LEFT JOIN team_lead tl
          ON prop.team_lead_id = tl.id
        LEFT JOIN phase ph
          ON prop.phase_id = ph.id
        LEFT JOIN ranking ra_eco
          ON par.priority_ecological_ranking_id = ra_eco.id
        LEFT JOIN ranking ra_sec
          ON par.priority_securement_ranking_id = ra_sec.id
        LEFT JOIN parcel_info info
          ON par.id = info.parcel_id;",
        .con = db_con
      )

      result <- dbGetQuery(
        db_con,
        parcel_query
      )

      # Landowners
      db_owners <- dbGetQuery(
        db_con,
        "SELECT * FROM landowners;"
      ) |>
        as_tibble()

      db_formatted_owners <- db_owners |>
        mutate(
          individual_name = paste(
            owner_name_first,
            owner_name_middle,
            owner_name_last
          ) |>
            str_remove_all("\\bNA\\b") |>
            str_trim() |>
            str_squish(),
          individual_name = na_if(individual_name, ""),
          owner_display = coalesce(
            owner_name_corp,
            individual_name
          )
        ) |>
        filter(!is.na(owner_display)) |>
        select(parcel_id, owner_display)

      db_owners_collapsed <- db_formatted_owners |>
        group_by(parcel_id) |>
        summarize(
          landowner_names = paste(
            owner_display,
            collapse = ", "
          ),
          .groups = "drop"
        )

      result <- left_join(
        result,
        db_owners_collapsed,
        by = c("id" = "parcel_id")
      )

      return(result)
    })

    parcels_sf <- reactive({
      req(all_parcels_data())

      all_pids <- all_parcels_data() |>
        pull(pid) |>
        unique()

      pid_geom_query <- glue_sql(
        "SELECT pid, geom
         FROM parcels
         WHERE pid IN ({all_pids*});",
        .con = gis_con
      )

      result <- st_read(
        gis_con,
        query = pid_geom_query
      ) |>
        left_join(
          all_parcels_data(),
          by = "pid"
        )

      priority_levels <- c(
        "Very High",
        "High",
        "Medium",
        "Low",
        "Very Low"
      )

      result <- result |>
        mutate(
          ecological_priority = factor(
            ecological_priority,
            levels = priority_levels
          ),
          securement_priority = factor(
            securement_priority,
            levels = priority_levels
          ),
          parcel_popup = glue(
            "<div style='font-size: 14px;'>",
            "<b>Property Name:</b> {property_name} <br>",
            "<b>PID:</b> <a href=\"https://pol.novascotia.ca/POL/PropertyDetail/Index?pid={pid}\" target=\"_blank\">{pid}</a><br>",
            "<b>Ecological Priority:</b> {coalesce(as.character(ecological_priority), 'Not assigned')} <br>",
            "<b>Securement Priority:</b> {coalesce(as.character(securement_priority), 'Not assigned')} <br>",
            "<b>Phase:</b> {coalesce(as.character(phase), 'Not assigned')} <br>",
            "<b>Team Lead:</b> {coalesce(as.character(team_lead), 'Not assigned')} <br>",
            "<b>Property Description:</b> {coalesce(property_description, 'N/A')} <br>",
            "<b>Landowner:</b> {coalesce(landowner_names, 'Unknown')} <br>",
            "<b>Size (acres):</b> {coalesce(as.character(round(area_acres, 0)), 'Unknown')} <br>",
            "<b>Size (hectares):</b> {coalesce(as.character(round(area_ha, 0)), 'Unknown')} <br>",
            "</div>"
          ),
          parcel_tooltip = glue(
            "{property_name} - PID: {pid}"
          )
        )

      result
    })

    # ---- Populate Phase Filter Choices ----
    observe({
      phase_choices <- parcels_sf() |>
        st_drop_geometry() |>
        pull(phase) |>
        na.omit() |>
        unique() |>
        sort()

      updateSelectizeInput(
        session,
        "phase_filter",
        choices = phase_choices,
        selected = character(0)
      )
    })

    # ---- Securement Probability Points ----
    prior_fiscal <- str_remove(
      quarter(
        Sys.Date() - 365,
        type = "year_start/end",
        fiscal_start = 4
      ),
      " Q[0-9]"
    )

    securement_prob_sf <- reactive({
      if (!is.null(db_updated)) {
        db_updated()
      }

      # Query db_con: get property info + associated PIDs
      prop_data <- dbGetQuery(
        db_con,
        "SELECT
          pa.pid,
          pr.property_name,
          COALESCE(
            pr.anticipated_closing_year,
            'Unassigned'
          ) AS anticipated_closing_year,
          sp.probability_value
        FROM properties pr
        JOIN securement_probability sp
          ON pr.securement_probability_id = sp.id
        JOIN parcels pa
          ON pa.property_id = pr.id
        WHERE pr.securement_probability_id IS NOT NULL;"
      ) |>
        filter(
          anticipated_closing_year > prior_fiscal
        )

      # Secured properties closed in the current fiscal year or later
      secured_data <- dbGetQuery(
        db_con,
        "SELECT
          pa.pid,
          pr.property_name,
          pr.date_closed_fiscal AS anticipated_closing_year,
          'Secured' AS probability_value
        FROM properties pr
        JOIN phase ph
          ON pr.phase_id = ph.id
        JOIN parcels pa
          ON pa.property_id = pr.id
        WHERE ph.phase_value = 'Secured'
          AND pr.date_closed_fiscal > $1;",
        params = list(prior_fiscal)
      )

      prop_data <- bind_rows(prop_data, secured_data)

      req(nrow(prop_data) > 0)

      pids <- prop_data |>
        pull(pid) |>
        unique()

      pid_query <- glue_sql(
        "SELECT pid, geom
         FROM parcels
         WHERE pid IN ({pids*});",
        .con = gis_con
      )

      parcel_geoms <- st_read(
        gis_con,
        query = pid_query,
        quiet = TRUE
      ) |>
        left_join(
          prop_data,
          by = "pid",
          relationship = "many-to-many"
        )

      # Union parcel geometries per property,
      # then compute centroid
      centroids <- parcel_geoms |>
        group_by(
          property_name,
          probability_value,
          anticipated_closing_year
        ) |>
        summarise(
          geom = st_union(geom),
          .groups = "drop"
        ) |>
        st_centroid(., of_largest_polygon = TRUE)

      centroids |>
        mutate(
          popup_html = glue(
            "<div style='font-size: 14px;'>",
            "<b>Property:</b> {property_name}<br>",
            "<b>Securement Probability:</b> {probability_value}<br>",
            "<b>Anticipated Closing Year:</b> {coalesce(anticipated_closing_year, 'Not set')}",
            "</div>"
          )
        )
    })

    # ---- Map Bounds ----
    ns_bounds <- c(
      -66.4,
      43.5,
      -59.8,
      46.9
    )

    # ---- Map Layer IDs ----
    map_layers <- list(
      "Securement Probability" = "securement_probability_points",
      "Securement Priority" = "securement_priority",
      "Ecological Priority" = "ecological_priority",
      "Nature Trust Conservation Lands" = "nsnt_conservation_lands_layer",
      "Protected Areas" = "papa_layer",
      "Pending Protected Areas" = "papa_pending_layer",
      "NSPRD Parcels" = "nsprd_layer",
      "Crown Land" = "crown_land_layer"
    )

    map_layer_ids <- unname(unlist(map_layers))

    # ---- Layer Palettes ----
    pal_priority <- c(
      "#D7191C",
      "#FDAE61",
      "#FFFF8A",
      "#9D8BD0",
      "#674AB5"
    )

    pal_nsnt <- "#3d9c68"
    pal_crown <- "#FFA500"
    pal_papa_pending <- "#D3D3D3"
    pal_papa <- "#1f4e1c"
    pal_hover <- "#043E8E"
    pal_missing_priority <- "#6d6969"

    # ---- Render Map with All Layers ----
    output$map <- renderMapboxgl({
      mapboxgl(
        mapbox_style("satellite-streets")
      ) |>
        fit_bounds(
          ns_bounds,
          animate = FALSE
        ) |>
        add_geocoder_control(
          position = "top-left",
          placeholder = "Search for a place..."
        ) |>

        # ---- NSPRD ----
        add_vector_source(
          id = "nsprd",
          tiles = "http://192.168.1.51:7800/public.parcels/{z}/{x}/{y}.pbf"
        ) |>
        add_fill_layer(
          id = "nsprd_layer",
          source = "nsprd",
          source_layer = "public.parcels",
          fill_color = "rgba(0,0,0,0)",
          fill_outline_color = "white",
          fill_opacity = 1,
          min_zoom = 10,
          visibility = "none",
          popup = "pol_url_html"
        ) |>

        # ---- Crown Land ----
        add_vector_source(
          id = "crown_land",
          tiles = "http://192.168.1.51:7800/public.crown_land/{z}/{x}/{y}.pbf"
        ) |>
        add_fill_layer(
          id = "crown_land_layer",
          source = "crown_land",
          source_layer = "public.crown_land",
          fill_color = pal_crown,
          fill_opacity = 0.5,
          visibility = "none"
        ) |>

        # ---- Pending Protected Areas ----
        add_vector_source(
          id = "papa_pending",
          tiles = "http://192.168.1.51:7800/public.papa_pending/{z}/{x}/{y}.pbf"
        ) |>
        add_fill_layer(
          id = "papa_pending_layer",
          source = "papa_pending",
          source_layer = "public.papa_pending",
          fill_color = pal_papa_pending,
          fill_opacity = 1,
          tooltip = "int_name"
        ) |>

        # ---- Protected Areas ----
        add_vector_source(
          id = "papa",
          tiles = "http://192.168.1.51:7800/public.papa/{z}/{x}/{y}.pbf"
        ) |>
        add_fill_layer(
          id = "papa_layer",
          source = "papa",
          source_layer = "public.papa",
          fill_color = pal_papa,
          fill_opacity = 1,
          tooltip = "prot_name"
        ) |>

        # ---- Ecological Priority ----
        add_fill_layer(
          id = "ecological_priority",
          source = parcels_sf(),
          fill_color = match_expr(
            column = "ecological_priority",
            values = c(
              "Very High",
              "High",
              "Medium",
              "Low",
              "Very Low"
            ),
            stops = pal_priority,
            default = pal_missing_priority
          ),
          fill_opacity = 0.85,
          popup = "parcel_popup",
          tooltip = "parcel_tooltip",
          hover_options = list(
            fill_color = pal_hover,
            fill_opacity = 0.75
          )
        ) |>

        # ---- Securement Priority ----
        add_line_layer(
          id = "securement_priority",
          source = parcels_sf(),
          line_color = match_expr(
            column = "securement_priority",
            values = c(
              "Very High",
              "High",
              "Medium",
              "Low",
              "Very Low"
            ),
            stops = pal_priority,
            default = pal_missing_priority
          ),
          visibility = "none",
          line_width = 3
        ) |>

        # ---- Securement Probability Points ----
        add_circle_layer(
          id = "securement_probability_points",
          source = securement_prob_sf(),
          circle_radius = 10,
          circle_color = match_expr(
            column = "probability_value",
            values = c(
              "Secured",
              "Confirmed",
              "Expected",
              "Potential"
            ),
            stops = c(
              "#6A1B9A",
              "#2E7D32",
              "#1976D2",
              "#d36912ff"
            )
          ),
          circle_stroke_color = "white",
          circle_stroke_width = 1.5,
          circle_opacity = 0.9,
          popup = "popup_html",
          tooltip = "property_name",
          visibility = "none"
        ) |>

        # ---- NSNT Conservation Lands ----
        add_vector_source(
          id = "nsnt_conservation_lands",
          tiles = "http://192.168.1.51:7800/public.nsnt_conservation_lands/{z}/{x}/{y}.pbf"
        ) |>
        add_fill_layer(
          id = "nsnt_conservation_lands_layer",
          source = "nsnt_conservation_lands",
          source_layer = "public.nsnt_conservation_lands",
          fill_color = pal_nsnt,
          fill_opacity = 1,
          tooltip = "property_name_public"
        ) |>

        # ---- Layers Control ----
        add_layers_control(
          layers = map_layers,
          position = "top-right",
          collapsible = TRUE
        ) |>

        # ---- Reset Control ----
        add_reset_control(
          position = "top-left",
          animate = TRUE
        ) |>

        # ---- Ecological Priority Legend ----
        add_categorical_legend(
          unique_id = "pri_legend",
          legend_title = "Ecological Priority",
          values = c(
            "Very High",
            "High",
            "Medium",
            "Low",
            "Very Low"
          ),
          colors = pal_priority,
          patch_shape = "square",
          position = "bottom-left",
          width = "170px",
          layer_id = "ecological_priority",
          interactive = TRUE,
          style = list(
            background_opacity = 0.95,
            border_width = 1,
            border_color = "gray",
            title_color = "black",
            element_border_color = "black",
            element_border_width = 1
          )
        ) |>

        # ---- General Legend ----
        add_categorical_legend(
          unique_id = "gen_legend",
          add = TRUE,
          legend_title = NULL,
          values = c(
            "Crown Land",
            "NT Conservation Lands",
            "Protected Areas",
            "Pending Protected Areas"
          ),
          colors = c(
            pal_crown,
            pal_nsnt,
            pal_papa,
            pal_papa_pending
          ),
          patch_shape = "square",
          position = "bottom-right",
          width = "210px",
          interactive = FALSE,
          style = list(
            background_opacity = 0.95,
            border_width = 1,
            border_color = "gray",
            title_color = "black",
            element_border_color = "black",
            element_border_width = 1
          )
        ) |>

        # ---- Securement Probability Legend ----
        add_categorical_legend(
          unique_id = "prob_legend",
          add = TRUE,
          legend_title = "Securement Probability",
          values = c(
            "Secured",
            "Confirmed",
            "Expected",
            "Potential"
          ),
          colors = c(
            "#6A1B9A",
            "#2E7D32",
            "#1976D2",
            "#d36912ff"
          ),
          patch_shape = "circle",
          position = "bottom-right",
          width = "210px",
          layer_id = "securement_probability_points",
          interactive = TRUE,
          style = list(
            background_opacity = 0.95,
            border_width = 1,
            border_color = "gray",
            title_color = "black",
            element_border_color = "black",
            element_border_width = 1
          )
        ) |>

        # ---- Screenshot ----
        add_screenshot_control(
          position = "top-left",
          filename = "nsnt-map-screenshot",
          include_legend = TRUE,
          hide_controls = TRUE,
          include_scale_bar = TRUE,
          image_scale = 3,
          button_title = "Capture Screenshot"
        ) |>

        # ---- Scale ----
        add_scale_control(
          position = "top-left",
          unit = "metric",
          max_width = 250
        )
    })

    # ---- Phase Filter ----
    observeEvent(
      input$phase_filter,
      {
        selected <- input$phase_filter

        proxy <- mapboxgl_proxy("map")

        if (is.null(selected) || length(selected) == 0) {
          # Nothing selected = show everything
          proxy |>
            set_filter(
              "ecological_priority",
              NULL
            )
        } else {
          # One or more phases selected = show only those phases
          proxy |>
            set_filter(
              "ecological_priority",
              list(
                "in",
                list("get", "phase"),
                list(
                  "literal",
                  # as.list() keeps a single selection as a JSON array, not a string (avoids substring matching)
                  as.list(selected)
                )
              )
            )
        }
      },
      ignoreNULL = FALSE
    )

    # ---- Change Basemap ----
    observeEvent(input$map_style, {
      mapboxgl_proxy("map") |>
        set_style(
          mapbox_style(input$map_style),
          diff = TRUE,
          preserve_layers = TRUE
        )
    })

    # ---- Zoom to Property ----
    observeEvent(input$load_property, {
      req(input$property != "")

      target <- parcels_sf() |>
        filter(property_name == input$property)

      mapboxgl_proxy("map") |>
        fit_bounds(
          target,
          animate = TRUE
        )
    })

    # ---- Zoom to Parcel ----
    observeEvent(input$load_parcel, {
      req(input$parcel != "")

      target <- st_read(
        dsn = gis_con,
        query = glue_sql(
          "SELECT geom
           FROM parcels
           WHERE pid = {input$parcel};",
          .con = gis_con
        )
      )

      mapboxgl_proxy("map") |>
        fit_bounds(
          target,
          animate = TRUE
        )
    })

    # ---- Show Active Projects ----
    observeEvent(input$show_active_projects, {
      # Change the basemap through the existing
      # map_style observer.
      #
      # IMPORTANT:
      # Do not call set_style() directly here.
      updateSelectInput(
        session,
        "map_style",
        selected = "light"
      )

      # Hide all layers except securement probability points
      proxy <- mapboxgl_proxy("map")

      for (layer_id in map_layer_ids) {
        visibility <- if (layer_id == "securement_probability_points") {
          "visible"
        } else {
          "none"
        }

        proxy <- proxy |>
          set_layout_property(
            layer_id,
            "visibility",
            visibility
          )
      }

      # Show securement probability legend
      proxy |>
        add_categorical_legend(
          unique_id = "prob_legend",
          add = TRUE,
          legend_title = "Securement Probability",
          values = c(
            "Secured",
            "Confirmed",
            "Expected",
            "Potential"
          ),
          colors = c(
            "#6A1B9A",
            "#2E7D32",
            "#1976D2",
            "#d36912ff"
          ),
          patch_shape = "circle",
          position = "bottom-right",
          width = "210px",
          layer_id = "securement_probability_points",
          interactive = TRUE,
          style = list(
            background_opacity = 0.95,
            border_width = 1,
            border_color = "gray",
            title_color = "black",
            element_border_color = "black",
            element_border_width = 1
          )
        )
    })

    # ---- Populate Closing Year Filter Choices ----
    observe({
      req(securement_prob_sf())

      year_choices <- securement_prob_sf() |>
        pull(anticipated_closing_year) |>
        unique() |>
        sort()

      updateSelectizeInput(
        session,
        "sec_year_filter",
        choices = year_choices,
        selected = year_choices
      )
    })

    # ---- Securement Probability Filter ----
    observeEvent(
      list(
        input$sec_prob_filter,
        input$sec_year_filter
      ),
      {
        prob_selected <- input$sec_prob_filter
        year_selected <- input$sec_year_filter

        if (
          is.null(prob_selected) ||
            length(prob_selected) == 0 ||
            is.null(year_selected) ||
            length(year_selected) == 0
        ) {
          # Hide all points when either filter is empty
          mapboxgl_proxy("map") |>
            set_filter(
              "securement_probability_points",
              list(
                "==",
                list("get", "probability_value"),
                ""
              )
            )
        } else {
          mapboxgl_proxy("map") |>
            set_filter(
              "securement_probability_points",
              list(
                "all",
                list(
                  "in",
                  list(
                    "get",
                    "probability_value"
                  ),
                  list(
                    "literal",
                    prob_selected
                  )
                ),
                list(
                  "in",
                  list(
                    "get",
                    "anticipated_closing_year"
                  ),
                  list(
                    "literal",
                    year_selected
                  )
                )
              )
            )
        }
      },
      ignoreNULL = FALSE
    )

    # ---- Hide All Layers ----
    observeEvent(input$hide_all_layers, {
      proxy <- mapboxgl_proxy("map")

      for (layer_id in map_layer_ids) {
        proxy <- proxy |>
          set_layout_property(
            layer_id,
            "visibility",
            "none"
          )
      }

      proxy |>
        clear_controls("layers") |>
        add_layers_control(
          layers = map_layers,
          position = "top-right",
          collapsible = TRUE
        )
    })

    # ---- Show All Layers ----
    observeEvent(input$show_all_layers, {
      proxy <- mapboxgl_proxy("map")

      for (layer_id in map_layer_ids) {
        proxy <- proxy |>
          set_layout_property(
            layer_id,
            "visibility",
            "visible"
          )
      }

      proxy |>
        clear_controls("layers") |>
        add_layers_control(
          layers = map_layers,
          position = "top-right",
          collapsible = TRUE
        )
    })

    # ---- Reset Phase Filter ----
    observeEvent(input$reset_phase_filter, {
      updateSelectizeInput(
        session,
        "phase_filter",
        selected = character(0)
      )
    })

    # ---- Hide All Legends ----
    observeEvent(input$hide_legends, {
      mapboxgl_proxy("map") |>
        clear_legend()
    })

    # ---- Show All Legends ----
    observeEvent(input$show_legends, {
      mapboxgl_proxy("map") |>

        add_categorical_legend(
          unique_id = "pri_legend",
          legend_title = "Ecological Priority",
          values = c(
            "Very High",
            "High",
            "Medium",
            "Low",
            "Very Low"
          ),
          colors = pal_priority,
          patch_shape = "square",
          position = "bottom-left",
          width = "170px",
          layer_id = "ecological_priority",
          interactive = TRUE,
          style = list(
            background_opacity = 0.95,
            border_width = 1,
            border_color = "gray",
            title_color = "black",
            element_border_color = "black",
            element_border_width = 1
          )
        ) |>

        add_categorical_legend(
          unique_id = "gen_legend",
          add = TRUE,
          legend_title = NULL,
          values = c(
            "Crown Land",
            "NT Conservation Lands",
            "Protected Areas",
            "Pending Protected Areas"
          ),
          colors = c(
            pal_crown,
            pal_nsnt,
            pal_papa,
            pal_papa_pending
          ),
          patch_shape = "square",
          position = "bottom-right",
          width = "210px",
          interactive = FALSE,
          style = list(
            background_opacity = 0.95,
            border_width = 1,
            border_color = "gray",
            title_color = "black",
            element_border_color = "black",
            element_border_width = 1
          )
        ) |>

        add_categorical_legend(
          unique_id = "prob_legend",
          add = TRUE,
          legend_title = "Securement Probability",
          values = c(
            "Secured",
            "Confirmed",
            "Expected",
            "Potential"
          ),
          colors = c(
            "#6A1B9A",
            "#2E7D32",
            "#1976D2",
            "#d36912ff"
          ),
          patch_shape = "circle",
          position = "bottom-right",
          width = "210px",
          layer_id = "securement_probability_points",
          interactive = TRUE,
          style = list(
            background_opacity = 0.95,
            border_width = 1,
            border_color = "gray",
            title_color = "black",
            element_border_color = "black",
            element_border_width = 1
          )
        )
    })
    # ---- Reset Map View ----
    observeEvent(input$reset_view, {
      mapboxgl_proxy("map") |>
        fit_bounds(
          ns_bounds,
          animate = TRUE
        )

      updateSelectizeInput(
        session,
        "property",
        selected = ""
      )

      updateSelectizeInput(
        session,
        "parcel",
        selected = ""
      )
    })
  })
}
