app_navbar <- navset_bar(
  title = "Rivendell",
  bg = "#31688E",
  id = "main_navbar",
  selected = "Home",
  collapsible = TRUE,
  fillable = TRUE,
  sidebar = sidebar(
    id = "main_sidebar",
    open = FALSE,
    width = 250,
    title = NULL,
    accordion(
      open = FALSE,
      multiple = FALSE,
      accordion_panel(
        title = "Property Online Access",
        icon = bs_icon("link-45deg"),
        module_pol_viewer_ui("pol_webpage")
      ),
      accordion_panel(
        title = "Utilities",
        icon = bs_icon("tools"),
        module_utilities_ui("utilities")
      ),
      accordion_panel(
        title = "Admin",
        icon = bs_icon("folder2"),
        module_admin_ui("admin")
      )
    )
  ),
  nav_panel(
    title = "Home",
    icon = icon("home"),
    navset_card_tab(
      height = "100%",
      nav_panel(
        title = "Overview",
        module_home_page_stats_UI("prop_stats")
      ),
      nav_panel(
        title = "Team Lead Actions",
        module_team_lead_actions_UI("team_lead_actions")
      ),
      nav_panel(
        title = "Team Lead Info",
        module_team_lead_info_UI("team_lead_info")
      )
    )
  ),
  nav_panel(
    title = "Outreach",
    icon = bs_icon("person-lines-fill"),
    navset_card_tab(
      height = "100%",
      nav_panel(
        title = "Add Property Record",
        module_add_property_record_ui("property_details_form")
      ),
      nav_panel(
        title = "Add Property Contact",
        module_add_property_contact_ui("property_contact_form")
      ),
      nav_panel(
        title = "Add Outreach & Communication",
        module_add_property_contact_communication_ui(
          "property_contact_communication"
        )
      ),
      nav_panel(
        title = "Data Viewer",
        module_data_viewer_ui("records_view", panel_id = "outreach_panel")
      ),
      nav_panel(
        title = "Queries",
        module_outreach_queries_ui("outreach_query")
      )
    )
  ),
  nav_panel(
    title = "Securement",
    icon = bs_icon("geo-alt"),
    navset_card_tab(
      height = "100%",
      nav_panel(
        title = "Securement Action Items",
        module_securement_action_items_ui("action_items")
      ),
      nav_panel(
        title = "Assign Securement Values",
        module_assign_securement_values_ui("assign_priorities")
      ),
      nav_panel(
        title = "Add Securement Communication",
        module_add_securement_communication_ui("securement_comms")
      ),
      nav_panel(
        title = "Data Viewer",
        module_data_viewer_ui(
          "securement_records_view",
          panel_id = "securement_panel"
        )
      ),
      nav_panel(
        title = "Queries",
        module_securement_queries_ui("securement_query")
      )
    )
  ),
  nav_panel(
    title = "Project Review",
    icon = bs_icon("clipboard-data"),
    navset_card_tab(
      height = "100%",
      nav_panel(
        title = "Project Overview",
        module_project_overview_ui("project_review")
      ),
      nav_panel(
        title = "Active Projects Review",
        module_active_projects_review_ui("securement_review")
      ),
      nav_panel(
        title = "All Projects Review",
        module_all_projects_review_ui("all_projects")
      ),
      # nav_panel(
      #   title = "Data Viewer",
      #   module_review_data_viewer_ui("review_data")
      # ),
      nav_panel(
        title = "Queries",
        module_project_review_queries_ui("review_queries")
      ),
      nav_panel(
        title = "Data Validation",
        module_securement_actions_data_validation_ui(
          "securement_actions_data_validation"
        )
      )
    )
  ),
  nav_panel(
    title = "Edit Records",
    icon = bs_icon("pencil-square"),
    navset_card_tab(
      height = "100%",
      nav_panel(
        title = "Securement Details (Properties)",
        module_edit_securement_properties_ui("edit_securement_properties"),
      ),
      nav_panel(
        title = "Securement Details (Parcels)",
        module_edit_securement_parcels_ui("edit_securement_parcels"),
      ),
      nav_panel(
        title = "Property Contact Details",
        module_edit_property_contacts_ui("edit_property_contact_details"),
      ),
      nav_panel(
        title = "Team Actions",
        module_edit_team_actions_ui("edit_team"),
      ),
      nav_panel(
        title = "Property Contact Communication",
        module_edit_property_contact_communication_ui(
          "edit_property_contact_communication"
        ),
      ),
      nav_panel(
        title = "Property Pricing",
        module_edit_pricing_ui("edit_pricing")
      ),
      nav_panel(
        title = "Property Closing Details",
        module_edit_closing_details_ui("edit_closing")
      ),
      nav_panel(
        title = "Funding Details",
        module_edit_funding_ui("edit_funding")
      ),
      nav_panel(
        title = "Appraisals",
        module_edit_appraisals_ui("edit_appraisals")
      ),
      nav_panel(
        title = "Surveys",
        module_edit_surveys_ui("edit_surveys")
      ),
      nav_panel(
        title = "LLT",
        module_edit_llt_projects_ui("edit_llt_projects")
      )
    )
  ),
  nav_panel(
    title = "Maps",
    icon = bs_icon("map"),
    navset_card_tab(
      height = "100%",
      nav_panel(
        title = "Database Properties",
        module_properties_mapbox_ui("properties_map")
      ),
      nav_panel(
        title = "Secured Properties",
        module_secured_properties_mapbox_ui("secured_properties_map")
      ),
      nav_panel(
        title = "Ecological Features",
        card(
          full_screen = TRUE,
          card_body(
            tags$iframe(
              src = "https://nsnt.maps.arcgis.com/apps/instant/basic/index.html?appid=0a76af6cb48c4c20acde19ccf286deed",
              style = "width:100%; height:80vh; border:0;"
            )
          )
        )
      ),
      nav_panel(
        title = "Developments and Environmental Assessments",
        card(
          full_screen = TRUE,
          card_body(
            tags$iframe(
              src = "https://arcg.is/1ajP4u1",
              style = "width:100%; height:80vh; border:0;",
              allowfullscreen = NA
            )
          )
        )
      )
    )
  ),
  nav_panel(
    title = "Conservation Lands",
    icon = bs_icon("tree"),
    navset_card_tab(
      height = "100%",
      nav_panel(
        title = "Conservation Lands Details",
        module_data_viewer_ui(
          "cons_lands_view",
          panel_id = "cons_lands_panel"
        )
      ),
      nav_panel(
        title = "Ecological Features",
        module_eco_highlights_ui("ecological_highlights")
      ),
      nav_panel(
        title = "Ecological Features by Year",
        module_eco_features_year_ui("eco_features_year")
      ),
      nav_panel(
        title = "Species Property Lookup",
        module_species_properties_ui("species_properties")
      ),
      nav_panel(
        title = "Securement in Focus Areas",
        module_securement_focus_areas_ui("securement_focus_areas")
      )
    )
  ),
  # nav_panel(
  #   title = "Help",
  #   icon = bs_icon("question-circle"),
  #   card(
  #     full_screen = TRUE,
  #     card_body(
  #       tags$iframe(
  #         id = "help_iframe",
  #         src = "user_guide_fresh.html",
  #         style = "width: 100%; height: calc(100vh - 150px); border: none;"
  #       )
  #     )
  #   )
  # ),
  nav_spacer(),
  nav_item(input_dark_mode(id = "dark_toggle", mode = "light")),
  nav_item(shinyauthr::logoutUI(id = "logout", class = "btn-sm"))
)

# Login screen is shown until authenticated; the app is hidden until then
ui <- page_fillable(
  title = "Nature Trust Property Database Manager",
  theme = bs_theme(
    bootswatch = "sandstone",
    success = "#5c8a1c"
  ),
  padding = 0,
  gap = 0,
  useShinyjs(),
  # Link to CSS stylesheet
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$link(rel = "icon", type = "image/png", href = "favicon.png")
  ),
  div(
    id = "login_page",
    div(
      style = "text-align: center; margin-top: 2rem;",
      tags$img(
        src = "nsnt_logo_horizontal.jpg",
        alt = "Nova Scotia Nature Trust logo",
        style = "max-width: 300px; width: 100%; height: auto;"
      )
    ),
    shinyauthr::loginUI(
      id = "login",
      title = tagList(
        "Rivendell",
        tags$small(
          class = "d-block text-muted fs-6 mt-1",
          "Please log in"
        )
      ),
      user_title = "Username",
      login_title = "Log In",
      error_message = "",
      cookie_expiry = 7
    ),
    shinyjs::hidden(
      div(
        id = "login_error",
        class = "text-center text-danger fw-bold",
        "Invalid username or password!"
      )
    )
  ),
  shinyjs::hidden(
    div(
      id = "app_content",
      class = "html-fill-item html-fill-container",
      app_navbar
    )
  )
)
