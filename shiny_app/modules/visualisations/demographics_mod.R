###########################################################################.
# MODULE: demographics_mod ---- 
# prepares the nav_panel layout displaying demographics module which is part of JSNA profile

###########################################################################.



#######################################################.
## MODULE UI----
#######################################################.



# id = unique id 
demographics_mod_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    layout_sidebar(
      # sidebar for filters ----
      sidebar = sidebar(width = 300,
                        open = list(mobile = "always-above"), # make contents of side collapse on mobiles above main content
                        p("test side bar"),
                        
                        # year filter
                        shinyWidgets::sliderTextInput(
                          inputId = ns("period_filter"),
                          label = "Select year:",
                          grid = TRUE,
                          animate = TRUE,
                          choices = c("2024")
                        ),
                        
                        # age group setting
                        radioButtons(
                          inputId = ns("demog_agegrp_selected"),
                          label = "Select age groups:",
                          choices = c("5 year agebands", "Broad agebands", "Summary agebands"),
                          selected = c("5 year agebands")
                        ),
                        
                        # #scotland comparator filter (only shows when Scotland not the selected geography)
                        checkboxInput(
                          inputId = ns("comp_filter"),
                          label = "Compare against Scotland",
                          value = FALSE)
                        
                        
                        
      ),# close sidebar
      
      layout_column_wrap(
        width = 1/2,
        card(
          card_header("Card 1"),
          plotOutput("plot1")
          
        ),
        card(
          card_header("Card 2"),
          value_box(
            title = textOutput(ns("vb_title")),
            value = textOutput(ns("total_pop")),
            textOutput(ns("perc_pop")),
            showcase = highchartOutput(ns("bars"), height = "70px"),
            showcase_layout = "bottom"
          ))
        
        
      )#clsoe column wrap
    )#close sidebar
  ) #close tag list
} #close ui







#######################################################.
## MODULE SERVER----
#######################################################.


demographics_mod_server <- function(id, dataset, geo_selections, selected_profile, root_session){
  moduleServer(id, function(input, output, session) {
    
    # permits compatibility between shiny and cicerone tours
    ns <- session$ns
    
    
    #######################################################.
    ## Reactive data / values ----
    #######################################################.
    
    # create population pyramid dataframe
    # further filtering dataset (already filtered in server to only include globally selected area and scotland)
    # filtering by globally selected area and selected year from slider
    pyramid_data <- reactive({
      dataset() |>
        filter(year== input$period_filter & areaname == geo_selections()$areaname & areatype == geo_selections()$areatype) |>
        filter(age_category == input$demog_agegrp_selected)
    })
    
    # comparator data (for lines on pop pyramid)
    # filering on scotland for selected year from slider 
    comparator_data <- reactive({
      req(isTRUE(input$comp_filter))
      dataset() |>
        filter(year == input$period_filter & areatype == "Scotland")|>
        filter(age_category== input$demog_agegrp_selected)
    })
    
    
    # further filter pyramid data to get totals info (no age splits)
    # for selected area/year - these are displayed in the value box 
    totals_data <- reactive({
      pyramid_data() |>
        group_by(code) |>
        summarise(
          age = "All ages",
          population_All = (sum(population_Male) + sum(population_Female)),
          population_Male = sum(population_Male),
          population_Female = sum(population_Female),
          percentage_Male = abs(sum(percentage_Male)),
          percentage_Female = sum(percentage_Female),
          .groups = "drop"
        )
    })

    # if user has hovered over an age category in the pyramid
    # chart (causing 'input$pyramid_hover' to update with the name of age age group)
    # then filter on that age group and summarise info to update the value box
    # with age-specific info
    hover_data <- eventReactive(input$pyramid_hover, {
      pyramid_data() |>
        filter(age == input$pyramid_hover) |>
        group_by(code) |>
        summarise(
          age = paste0("Age ", age),
          population_All = (sum(population_Male) + sum(population_Female)),
          population_Male = population_Male,
          population_Female = population_Female,
          percentage_Male = (population_Male / (population_Male + population_Female) * 100),
          percentage_Female = (population_Female / (population_Male + population_Female) * 100),
          .groups = "drop"
        )
    }, ignoreNULL = TRUE)
    
    
    
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # Dynamic filters ------
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    
    
    ## year filter ----
    observe({
      
      # get available def periods for selected indicator AND selected area
      # (important as e.g. Scotland may have more up to date data
      # or have different level of aggregation than selected area)
      choices <- sort(unique(dataset()$year[dataset()$areaname == geo_selections()$areaname]),decreasing = FALSE)
      
      #selected value should be the max value of the population estimates (ie latest official population estimate)
      selected <-max(dataset()$year[dataset()$areaname == geo_selections()$areaname & dataset()$pop_type=="Population Estimates"])
      
      shinyWidgets::updateSliderTextInput(
        session = session,
        inputId = "period_filter",
        choices = choices,
        selected = selected
      )
      
    })
    
    
    # only show scotland checkbox when scotland is not selected
    observeEvent(geo_selections()$areatype, {
      if(geo_selections()$areatype == "Scotland"){
        hide("comp_filter")
      } else {
        show("comp_filter")
      }
    })
    
    
    
    #####################################.
    # DYNAMIC TEXT ----
    ####################################.
    
    
    # Dynamic elements of population pyramid title/subtitles
    output$areaname <- renderText({geo_selections()$areaname})
    output$year <- renderText({input$period_filter})
    
    
    
    
    # Valuebox title
    output$vb_title <- renderText({
      if(is.null(input$pyramid_hover)){
        paste0({geo_selections()$areaname}, " Population, All ages, ",{input$period_filter})
      } else {
        paste0({geo_selections()$areaname}, " Population, Age ", input$pyramid_hover," years, ", {input$period_filter})
      }
    })
    
    
    
    # population size (for value box)
    output$total_pop <- renderText({
      # if user isn't hovered over an age group, show total pop
      if(is.null(input$pyramid_hover)){
        format(totals_data()$population_All, big.mark = ",")
      } else {
        # otherwise show age-specific pop
        format(hover_data()$population_All, big.mark = ",")
      }
    })
    
    
    # percentage of pop (for value box)
    output$perc_pop <- renderText({
      
      # only run if users hovered over an age group in pyramid chart 
      req(!is.null(input$pyramid_hover))
      
      perc <- round(sum(
        pyramid_data()$percentage_Female[pyramid_data()$age == input$pyramid_hover],
        abs(pyramid_data()$percentage_Male[pyramid_data()$age == input$pyramid_hover])
      ), digits = 1)
      
      paste0(perc, "% of total population")
      
    })
    
    
    
    
    
    
    
    
  }) #closer module server
  } #close demographics_mod_server