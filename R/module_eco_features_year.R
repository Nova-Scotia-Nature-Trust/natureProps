# UI ----
module_eco_features_year_ui <- function(id) {
  ns <- NS(id)

  div(
    style = "height: 100%; display: flex; flex-direction: column;",
    card(
      full_screen = TRUE,
      height = "100%",
      layout_sidebar(
        sidebar = sidebar(
          open = TRUE,
          width = 300,
          radioButtons(
            ns("time_period"),
            "Select Time Period",
            choices = c(
              "Current fiscal year" = "fiscal",
              "Current calendar year" = "calendar"
            ),
            selected = "fiscal"
          ),
          selectInput(
            ns("feature"),
            "Ecological Feature",
            choices = c(
              "Species of Conservation Concern" = "scc",
              "Potential Old Growth Forest" = "old_growth",
              "Core Habitat for SAR" = "core_habitat"
            ),
            width = "100%"
          )
        ),
        card(
          height = "100%",
          card_header(h5(textOutput(ns("title")))),
          card_body(
            min_height = "300px",
            # Fill carrier lets the rendered content stretch to the card height
            as_fill_carrier(uiOutput(ns("content")))
          )
        )
      )
    )
  )
}

# Server ----
module_eco_features_year_server <- function(
  id,
  db_con,
  gis_con,
  db_updated = NULL
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    ## Helper :: table builder ----
    eco_dt <- function(x, acres_cols = NULL) {
      tbl <- DT::datatable(
        x,
        rownames = FALSE,
        options = list(
          pageLength = 10,
          lengthMenu = list(
            c(10, 25, 50, -1),
            c("10", "25", "50", "All")
          ),
          scrollX = TRUE,
          fixedHeader = TRUE
        ),
        class = "compact stripe hover",
        fillContainer = TRUE
      )
      if (!is.null(acres_cols)) {
        tbl <- DT::formatRound(tbl, acres_cols, digits = 1)
      }
      tbl
    }

    ## Reactive :: Source data ----
    props_raw <- reactive({
      if (!is.null(db_updated)) {
        db_updated()
      }
      dbGetQuery(
        db_con,
        "SELECT
          pr.property_name_public,
          pa.pid,
          pr.date_closed,
          pr.internal_record_id
        FROM properties pr
        JOIN parcels pa ON pr.id = pa.property_id;"
      ) |>
        as_tibble() |>
        mutate(date_closed = as.Date(date_closed))
    })

    spp_list <- reactive({
      dbReadTable(gis_con, "ns_species_list") |>
        as_tibble()
    }) |>
      bindCache("spp_list")

    ## Reactive :: Results (all features for the selected period) ----
    results <- reactive({
      req(input$time_period)
      period_start <- get_time_period_start(input$time_period)

      withProgress(message = "Calculating ecological features...", {
        calc_eco_features(
          period_start,
          props_raw(),
          spp_list(),
          gis_con
        )
      })
    })

    ## Output :: Title ----
    output$title <- renderText({
      req(input$feature, input$time_period)
      feature <- c(
        scc = "Species of Conservation Concern",
        old_growth = "Potential Old Growth Forest",
        core_habitat = "Core Habitat for SAR"
      )[[input$feature]]
      period <- if (input$time_period == "fiscal") "Fiscal" else "Calendar"
      paste0(
        feature,
        " (",
        period,
        " year from ",
        format(get_time_period_start(input$time_period), "%B %d, %Y"),
        ")"
      )
    })

    ## Output :: Content ----
    output$content <- renderUI({
      req(input$feature)

      if (is.null(results())) {
        return(p(
          "No secured properties found for this time period.",
          class = "text-muted"
        ))
      }

      switch(
        input$feature,
        scc = layout_columns(
          col_widths = c(12, 12),
          row_heights = c("auto", "1fr"),
          layout_columns(
            fill = FALSE,
            value_box(
              title = "SCC protected across all properties",
              value = textOutput(ns("n_scc_total")),
              max_height = "100px",
              showcase = bs_icon("shield-check", class = "text-success")
            ),
            value_box(
              title = "SCC recorded on new properties during time period",
              value = textOutput(ns("n_scc_period")),
              max_height = "100px",
              showcase = bs_icon("clipboard-data", class = "text-success")
            ),
            value_box(
              title = "SCC not previously protected on earlier properties",
              value = textOutput(ns("n_scc_new")),
              max_height = "100px",
              showcase = bs_icon("calendar-check", class = "text-success")
            )
          ),
          navset_card_tab(
            full_screen = TRUE,
            nav_panel(
              "New species",
              p(
                class = "text-muted small",
                "Species recorded for the first time on Nature Trust properties."
              ),
              tableOutput(ns("new_spp_tbl"))
            ),
            nav_panel(
              "All records by property",
              DT::dataTableOutput(ns("spp_summary_dt"), height = "100%")
            )
          )
        ),
        core_habitat = layout_columns(
          col_widths = c(12, 12),
          row_heights = c("auto", "1fr"),
          value_box(
            title = "Core habitat protected (acres)",
            value = textOutput(ns("core_habitat_total")),
            max_height = "100px",
            showcase = bs_icon("layers", class = "text-success")
          ),
          card(
            full_screen = TRUE,
            card_header("Core habitat by property and species"),
            DT::dataTableOutput(ns("core_habitat_dt"), height = "100%")
          )
        ),
        old_growth = layout_columns(
          col_widths = c(12, 12),
          row_heights = c("auto", "1fr"),
          value_box(
            title = "Total potential old growth forest protected (acres)",
            value = textOutput(ns("old_growth_total")),
            max_height = "100px",
            showcase = bs_icon("tree", class = "text-success")
          ),
          card(
            full_screen = TRUE,
            card_header("Potential old growth forest by property"),
            p(
              class = "text-muted small px-3",
              "Acres are not adjusted for forest disturbance."
            ),
            DT::dataTableOutput(ns("old_growth_dt"), height = "100%")
          )
        )
      )
    })

    ## Outputs :: SCC ----
    output$n_scc_total <- renderText(results()$scc$n_total)
    output$n_scc_new <- renderText(results()$scc$n_new)

    output$n_scc_period <- renderText(results()$scc$n_period)

    # Short list, so a plain table rather than a datatable
    output$new_spp_tbl <- renderTable(
      {
        results()$scc$new_spp |>
          select(
            `Common Name` = common_name,
            `Scientific Name` = scientific_name,
            `Taxonomic Group` = taxonomic_group,
            `S-Rank` = s_rank,
            `SARA Status` = sara_status,
            `Provincial Status` = provincial_status
          )
      },
      striped = TRUE,
      hover = TRUE,
      spacing = "s",
      width = "100%",
      na = ""
    )

    output$spp_summary_dt <- DT::renderDataTable({
      results()$scc$spp_summary |>
        select(
          Property = property_name_public,
          `Common Name` = common_name,
          `Scientific Name` = sciname,
          `Taxonomic Group` = taxonomic_group,
          Records = n_records,
          `Most Recent` = recency,
          `S-Rank` = s_rank,
          `SARA Status` = sara_status,
          `Provincial Status` = provincial_status
        ) |>
        eco_dt()
    })

    ## Outputs :: Core habitat ----
    output$core_habitat_total <- renderText(
      format(round(results()$core_habitat$total_acres, 1), big.mark = ",")
    )

    output$core_habitat_dt <- DT::renderDataTable({
      results()$core_habitat$table |>
        select(
          Property = property_name_public,
          `Common Name` = common_name,
          `Scientific Name` = sci_name,
          `Taxonomic Group` = taxonomic_group,
          Hectares = hectares,
          Acres = acres,
          `SARA Status` = sara_status,
          `Provincial Status` = provincial_status,
          `S-Rank` = s_rank
        ) |>
        eco_dt(acres_cols = c("Hectares", "Acres"))
    })

    ## Outputs :: Old growth ----
    output$old_growth_total <- renderText(
      format(round(results()$old_growth$total_acres, 1), big.mark = ",")
    )

    output$old_growth_dt <- DT::renderDataTable({
      results()$old_growth$table |>
        select(
          Property = property_name_public,
          Hectares = hectares,
          Acres = acres
        ) |>
        eco_dt(acres_cols = c("Hectares", "Acres"))
    })
  })
}
