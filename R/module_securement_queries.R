# UI ----
module_securement_queries_ui <- function(id) {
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
          selectizeInput(
            ns("query_choice"),
            "Select Query",
            choices = c(
              "",
              "Secured properties pricing",
              "Action items for all properties",
              "Action items for closed properties"
            ),
            multiple = FALSE,
            width = "100%"
          ),
          # Conditional UI for additional inputs
          uiOutput(ns("conditional_query_ui")),
          actionButton(
            inputId = ns("clear_inputs"),
            label = "Clear Inputs",
            width = "100%"
          )
        ),
        # Main layout - results card
        card(
          height = "100%",
          card_header(
            class = "d-flex justify-content-between align-items-center",
            h5("Query Result"),
            downloadButton(
              outputId = ns("download_query_data"),
              label = "Download",
              class = "btn-sm"
            )
          ),
          card_body(
            DTOutput(outputId = ns("view_df"), height = "100%")
          )
        )
      )
    )
  )
}

# Server ----
module_securement_queries_server <- function(
  id,
  db_con,
  db_updated = NULL,
  focal_pids_rv
) {
  moduleServer(id, function(input, output, session) {
    iv_create <- InputValidator$new()
    iv_create$add_rule("closing_year", sv_required())
    iv_create$add_rule("securement_probability", sv_required())
    iv_create$enable()

    # Add this reactive value to track table clearing
    table_data <- reactiveVal(NULL)

    ## Conditional UI (based on query select) ----
    output$conditional_query_ui <- renderUI({
      ns <- session$ns

      req(input$query_choice)

      if (input$query_choice == "Secured properties pricing") {
        selectizeInput(
          ns("focal_area"),
          "Select Focal Area",
          choices = NULL,
          multiple = TRUE,
          options = list(
            create = FALSE,
            placeholder = "Select a focal area"
          )
        )
      } else if (input$query_choice == "Action items for all properties") {
        div(
          selectizeInput(
            ns("closing_year"),
            "Select Closing Year",
            choices = NULL,
            multiple = TRUE,
            options = list(
              create = FALSE,
              placeholder = "Select a closing year"
            )
          ),
          selectizeInput(
            ns("securement_probability"),
            "Select Securement Probability",
            choices = NULL,
            multiple = TRUE,
            options = list(
              create = FALSE,
              placeholder = "Select a probability"
            )
          )
          # input_switch(
          #   ns("prop_view"),
          #   "Properties only",
          #   value = FALSE
          # )
        )
      } else if (input$query_choice == "Action items for closed properties") {
        selectizeInput(
          ns("closing_fiscal_year"),
          "Select Closing Fiscal Year",
          choices = NULL,
          multiple = FALSE,
          options = list(
            create = FALSE,
            placeholder = "Select a closing fiscal year"
          )
        )
      } else {
        return(NULL)
      }
    })

    ## Focal area reactive ----
    # Define a reactive for Focal Areas that depends on db_updated, if provided
    focal_areas_reactive <- reactive({
      # Only try to use db_updated if it is not NULL.
      if (!is.null(db_updated)) {
        db_updated() # Creates the reactive dependency; ignore the return value.
      }
      # Query database for Focal Areas
      c(
        "Unassigned",
        dbGetQuery(
          conn = db_con,
          statement = glue_sql(
            "SELECT DISTINCT fa.internal_value 
            FROM focus_area_internal fa
            INNER JOIN properties props ON fa.id = props.focus_area_internal_id
            WHERE props.ownership_id NOT IN (11, 12, 13, 14)
            ORDER BY fa.internal_value;",
            .con = db_con
          )
        ) |>
          pull()
      )
    })

    closing_year_reactive <- reactive({
      if (!is.null(db_updated)) {
        db_updated()
      }
      # Query database for Closing Years
      c(
        dbGetQuery(
          conn = db_con,
          statement = "SELECT DISTINCT anticipated_closing_year
                       FROM properties
                       WHERE anticipated_closing_year IS NOT NULL
                       ORDER BY anticipated_closing_year;"
        ) |>
          pull(),
        "Unassigned"
      )
    })

    closing_fiscal_year_reactive <- reactive({
      if (!is.null(db_updated)) {
        db_updated()
      }
      # Only fiscal years with tracked action items; tracking began in 2024/25
      # Leading "" keeps the single-select empty (no default choice)
      c(
        "",
        dbGetQuery(
          conn = db_con,
          statement = "SELECT DISTINCT pr.date_closed_fiscal
                       FROM properties pr
                       INNER JOIN securement_action_items sai ON sai.property_id = pr.id
                       WHERE pr.date_closed_fiscal >= '2024/25'
                       ORDER BY pr.date_closed_fiscal;"
        ) |>
          pull()
      )
    })

    securement_probability_reactive <- reactive({
      # Query database for Securement Probability values
      dbGetQuery(
        conn = db_con,
        statement = "SELECT DISTINCT probability_value 
                     FROM securement_probability 
                     ORDER BY probability_value;"
      ) |>
        pull()
    })

    ## Initialize inputs ----
    observe({
      req(input$query_choice)

      # Update the focal area selectize input (update whenever focal_areas_reactive() changes)
      updateSelectizeInput(
        session,
        inputId = "focal_area",
        choices = focal_areas_reactive(),
        server = TRUE
      )

      updateSelectizeInput(
        session,
        inputId = "closing_year",
        choices = closing_year_reactive(),
        server = TRUE
      )

      updateSelectizeInput(
        session,
        inputId = "securement_probability",
        choices = securement_probability_reactive(),
        server = TRUE
      )

      updateSelectizeInput(
        session,
        inputId = "closing_fiscal_year",
        choices = closing_fiscal_year_reactive(),
        selected = "",
        server = TRUE
      )
    })

    # Event :: Query or inputs changed (auto-refresh table, no run button) ----
    observeEvent(
      list(
        input$query_choice,
        input$focal_area,
        input$closing_year,
        input$securement_probability,
        input$closing_fiscal_year
      ),
      {
        # Clear stale results so incomplete inputs don't leave an old table showing
        table_data(NULL)

        req(input$query_choice)

        if (input$query_choice == "Secured properties pricing") {
          req(input$focal_area)

          col_name <- "Focus Area (Internal)"

          data <- dbGetQuery(
            db_con,
            glue_sql(
              "SELECT * FROM view_secured_properties_pricing WHERE {`col_name`} IN ({input$focal_area*})",
              .con = db_con
            )
          )
        } else if (input$query_choice == "Action items for all properties") {
          req(input$closing_year)
          req(input$securement_probability)

          data <- dbGetQuery(
            db_con,
            "SELECT * FROM view_securement_action_items;"
          )

          data <- data |>
            select("Property Name", "Action Item", "Status") |>
            pivot_wider(
              id_cols = "Property Name",
              names_from = "Action Item",
              values_from = "Status"
            )
          additional_data <- dbGetQuery(
            conn = db_con,
            statement = '
          SELECT pr.property_name AS "Property Name", 
                 COALESCE(pr.anticipated_closing_year, \'Unassigned\') AS "Closing Year",
                 pr.anticipated_closing_date AS "Closing Date",
                 pr.securement_status AS "Securement Status",
                 se.probability_value AS "Securement Probability",
                 ph.phase_value AS "Phase"
          FROM properties pr
          LEFT JOIN securement_probability se ON pr.securement_probability_id = se.id
          LEFT JOIN phase ph ON pr.phase_id = ph.id
          WHERE se.probability_value IS NOT NULL;'
          )

          data <- data |>
            left_join(additional_data, join_by("Property Name"))

          data <- data |>
            relocate(
              "Property Name",
              "Closing Year",
              "Closing Date",
              "Securement Probability",
              "Phase",
              "Securement Status"
            )

          no_current_action <- additional_data |>
            filter(!`Property Name` %in% data$`Property Name`)

          data <- data |>
            bind_rows(no_current_action) |>
            arrange(`Property Name`)

          data <- data |>
            filter(
              `Securement Probability` %in% input$securement_probability
            ) |>
            filter(`Closing Year` %in% input$closing_year) |>
            arrange(`Property Name`)
        } else if (input$query_choice == "Action items for closed properties") {
          req(input$closing_fiscal_year)

          data <- dbGetQuery(
            db_con,
            glue_sql(
              "SELECT pr.property_name_public AS \"Property Name\",
                    pr.date_closed_fiscal AS \"Closing Fiscal Year\",
                    ait.type_value AS \"Action Item\",
                    ais.status_value AS \"Status\"
             FROM properties pr
             INNER JOIN phase ph ON pr.phase_id = ph.id
             INNER JOIN securement_action_items sai ON sai.property_id = pr.id
             LEFT JOIN action_item_type ait ON sai.action_item_type_id = ait.id
             LEFT JOIN action_item_status ais ON sai.action_item_status_id = ais.id
             WHERE ph.phase_value = 'Secured'
               AND pr.date_closed_fiscal = {input$closing_fiscal_year}
             ORDER BY pr.property_name_public, ait.id;",
              .con = db_con
            )
          )

          data <- data |>
            pivot_wider(
              id_cols = c("Property Name", "Closing Fiscal Year"),
              names_from = "Action Item",
              values_from = "Status"
            ) |>
            arrange(`Property Name`)
        }

        table_data(data)
      },
      ignoreInit = TRUE
    )

    # Event :: Clear inputs ----
    observeEvent(input$clear_inputs, {
      updateSelectizeInput(
        session,
        inputId = "query_choice",
        choices = c(
          "",
          "Secured properties pricing",
          "Action items for all properties",
          "Action items for closed properties"
        ),
        selected = character(0),
        server = TRUE
      )

      updateSelectizeInput(
        session,
        inputId = "focal_area",
        choices = focal_areas_reactive(),
        selected = character(0),
        server = TRUE
      )

      updateSelectizeInput(
        session,
        inputId = "closing_year",
        choices = closing_year_reactive(),
        server = TRUE
      )

      updateSelectizeInput(
        session,
        inputId = "securement_probability",
        choices = securement_probability_reactive(),
        selected = character(0),
        server = TRUE
      )

      updateSelectizeInput(
        session,
        inputId = "closing_fiscal_year",
        choices = closing_fiscal_year_reactive(),
        selected = "",
        server = TRUE
      )

      # Add this line to clear the table data
      table_data(NULL)

      # Clear reactive pids
      focal_pids_rv(NULL)
    })

    # Render data table ----

    output$view_df <- renderDT({
      req(table_data())

      # Convert character columns to factors to get select inputs
      data_for_display <- table_data() |>
        mutate(across(where(is.character), as.factor))

      DT::datatable(
        data_for_display,
        options = list(
          pageLength = 50,
          lengthMenu = list(
            c(10, 25, 50, 100, -1),
            c('10', '25', '50', '100', 'All')
          ),
          scrollX = TRUE,
          scrollY = "400px",
          fixedHeader = TRUE,
          stateSave = FALSE,
          autoWidth = TRUE, # Need this to be set when using custom col widths
          columnDefs = list(
            list(
              width = "400px",
              targets = which(names(data_for_display) == "Securement Status") -
                1
            )
          )
        ),
        filter = list(
          position = "top",
          clear = TRUE,
          plain = TRUE
        ),
        rownames = FALSE,
        selection = "single",
        extensions = c("Buttons"),
        fillContainer = TRUE
      )
    })

    ## Download handler ----
    output$download_query_data <- downloadHandler(
      filename = function() {
        query_name <- input$query_choice
        if (query_name == "") {
          query_name <- "query_results"
        }
        # Clean the query name for filename
        query_name <- str_replace_all(query_name, " ", "_") |>
          str_to_lower()
        glue("{query_name}_{format(Sys.Date(), '%Y%m%d')}.csv")
      },
      content = function(file) {
        data_to_download <- table_data()

        if (!is.null(data_to_download) && nrow(data_to_download) > 0) {
          write_csv(data_to_download, file)
        } else {
          # Write empty file if no data
          write_csv(data.frame(), file)
        }
      }
    )
  })
}
