###############################################.
#
# App main ui script
#
##############################################.

#######################################.
# Initial structure  ------
#######################################.

# this first part of the UI creates a purple navigation bar to place individual tabs in
# it's also where some external script are sourced that are required for different part of the app to work

# need to wrap ui in this function for bookmarking to work
function(request){
page_navbar(
  title = tags$a(
    href = "https://scotpho.org.uk", # Your target webpage URL
    target = "_blank",                  # Optional: Opens the link in a new browser tab
    tags$img(src = "phs-logo-white.png", height = "40px", style = "opacity: 0.7;")
  ),
  fillable = FALSE, # controlling how items grow/shrink when browser different sizes
  window_title = "ScotPHO profiles",
  id = "nav", # id required for profile buttons - works with profile_homepage_btn_mod to control navigation
  lang = "en",
  gap = "2rem",
  theme = phs_theme, # dashboard theme - defined in global script
  navbar_options = navbar_options(
    bg = phs_colours(colourname = "phs-purple"), # background navbar colour
    collapsible = TRUE # collapse tabs on smaller screens
  ),
  # place external scripts in footer argument to avoid warnings as recommended by package developers
  header = tags$head(
    useShinyjs(), # need to declare this to use functions from the shinyjs package, e.g. to show/hide parts of the UI
    use_cicerone(), # required for guided tours
    leafletjs, # required for leaflet maps (see js code in global scipt)
    fullscreen_card_JS, # required for share buttons (see js code in global script)
    tags$script(src = "https://code.highcharts.com/highcharts.js"), # required for spinecharts
    includeCSS("www/styles.css"), # required to specify formatting (particularly of landing page)
    # make sure that any popup modals always stack on top of any other UI elements (high z-index means higher stacking priority)
    # This is to make sure that when a user has a bslib card in fullscreen mode and clicks the 'share' button,
    # the modal that appears with the bookmarked URL is always stacked on top)
    # Note this issue has been raised (https://github.com/rstudio/shiny/issues/4431)
    # Keep an eye out for fix in any new shiny package versions
    tags$style(HTML("
        .modal {
          z-index: 99999 !important;
        }
        .modal-backdrop {
          z-index: 99998 !important;
        }
      "))
    ),

  #######################################.
  # Homepage ----
  ######################################.
  
  # this tab is the homepage of the app. Note that some of the code to create this landing page sits in a seperate HTML file
  # the profile_homepage_btn_mod_UI is a module that creates a button to navigate to the profiles tab of the app.
  # It also updates the profile filter depending on what profile you select
  
  nav_panel(value = "Home", style = "margin: 0; padding:0;", # remove margin so no white space at top of landing page
            title = "Home",
            style = "background-color:#F7F7F7;",
            htmlTemplate("landing-page.html", # sits in separate file in app folder
                         # buttons to navigate to about scotpho, about profiles and indicator definitions tabs
                         additional_info_buttons = div(
                           class = "d-flex gap-3 flex-wrap",
                           navigation_button_modUI(button_id="about_us", button_name = "About us", button_icon = icon("circle-info"), class = "btn-hero"),
                           navigation_button_modUI(button_id="explore_indicators", button_name = "About indicators/updates", button_icon = icon("circle-info"), class = "btn-hero")
                         ),
                         
                         # buttons to navigate to profile tabs
                         # this piece of code goes through the named profiles list from the global script, and for each profile,
                         # generates a profile button using the name of the profile and the homepage description 
                         profile_buttons = layout_column_wrap(
                         #  width = 1/3, # setting width = 1/3 inside layout_column_wrap lays out 3 profile buttons per row
                           gap = "2rem", # add space between boxes
                           width = "20rem",
                           heights_equal = "row", # make boxes in each row same height (change to 'all' to make all boxes same height)
                           #!!! notation required to ensure that parameter values not parameter names injected into functions
                           !!!lapply(names(profiles_list), function(profile) {
                             profile_homepage_btn_modUI(id = profile,
                                                        description = profiles_list[[profile]]$homepage_description,
                                                        active = profiles_list[[profile]]$active,
                                                        new_badge = profiles_list[[profile]]$new
                             )
                           })
                         ),
      ## WHATS NEW TEXT----
            whats_new = layout_columns(
              width = 1,
              card(
                card_header(bs_icon("info-circle-fill", size = "1.2em"), "What's new",class = "info-box-header"),
                card_body(gap = 0,
                          
                          # New NHS board population health profile
                          div(
                            h4("December 2026 : New NHS board population health indicators", class = "profile-header"),
                            p("A new set of indicators designed to support NHS boards in embedding a population health approach within their strategic planning, 
                            decision-making and governance arrangements. The indicators will remain under review to ensure they remain useful and relevant. 
                            We welcome feedback on all aspects of the profile, including the indicator content and presentation, to help inform future updates.")
                          ),
                          hr(),
                          

                          # New mental health inequalities report
                          div(
                            h4("October 2026 : New report on mental health inequalities", class = "profile-header"),
                            p("We have published ",
                              tags$a("Mental health inequalities in Scotland", href = "https://www.scotpho.org.uk/media/2711/mental_health_inequalities_in_scotland_2026.pdf", target = "_blank"),
                              ", which is an exploration of selected indicators from the mental health profiles for adults and for children and young people. 
                              We examine trends and inequalities between the most and least deprived areas: this highlights that population-wide improvements have often not been shared equally. 
                              The findings provide support for primary prevention through policies that address the wider determinants of mental health.")
                          ),
                          hr(),
                          
                          # Widespread rollout of bookmarking/sharing
                          div(
                            h4("September 2026 : Bookmarking and sharing content", class = "profile-header"),
                            p("Dashboard views and indicators can now be bookmarked and shared via direct links, making it easier to signpost to specific information. Look for the 'Bookmark' and 'Share' buttons within the dashboard.")
                          ),
                          hr(),    
                          
                          # transition to 2022 datazones
                          div(
                            h4("September 2026 : Transitioning to 2022 datazones", class = "profile-header"),
                            p("We plan to adopt the 2022 Census datazones as the building blocks for small-area geographies from early 2027. 
                              This transition from the 2011 datazones will affect indicators reported at Intermediate Zone and HSCP Locality level.
                              Where feasible, historical time series will be recalculated and backdated using the revised geographies to support continuity of analysis.
                              The change will also enable future inequalities analyses to be updated using the next Scottish Index of Multiple Deprivation (SIMD) when it becomes available.")
                          ),
                          hr(),  
                          
                          #EXAMPLES OF TEXT USED WHEN ISSUES WITH PUBLISHED DATA ARE CORRECTED - JUST KEEPING SO THAT CAN EASILY EDIT IF SUCH A CORRECTION OCCURS IN FUTURE
                          # Refresh of Male & Female Life Expectancy indicator trend data
                          # div(
                          #   h4("July 2025 : Refresh of Male & Female Life Expectancy indicator trend data", class = "profile-header"),
                          #   p("We have recently refreshed the male and female life expectancy indicator data to ensure that the full time series reflects latest figures published by NRS.
                          # During this refresh an issue was identified with some sub-national (local authority and NHS board) LE figures for the time periods 2020-2021 and 2021-2023 previously published by ScotPHO. 
                          # The issue resulted in some LE figures being matched to the incorrect geography label. A correction now been applied and revised figures are now available in this tool.
                          # If you have any queries regarding this correction please contact ",tags$a("phs.scotpho@phs.scot", href = "mailto:phs.scotpho@phs.scot", target = "_blank"))
                          # ),
                          # hr(), 
                          
                          #Physical Activity Profile
                          div(h4("June 2026: New Physical Activity profile", class = "profile-header"),
                              p("We have published a limited set of indicators as part of a new Physical Activity profile in collaboration with the Physical Activity for Health Research Centre (PAHRC) at the University of Edinburgh.
                                This profile contains council and NHS board level indicators which report on active travel, uptake of the Chief Medical Officer's ",
                                tags$a("Physical Activity Guidelines,", href = "https://www.gov.uk/government/publications/physical-activity-guidelines-uk-chief-medical-officers-report",
                                       target = "_blank")," Active Places & Spaces, Active Places of Learning and Sport & Active Leisure. Over time we will work to expand the number of indicators available. Please get in touch with ScotPHO at ", tags$a("phs.scotpho@phs.scot", href = "mailto:phs.scotpho@phs.scot", target = "_blank"), 
                                "if you would like to feed into development.")
                          ),
                          hr(),
                          
                          # New smoking attributable methodology
                          # div(
                          #   h4("May 2026: Smoking attributable deaths and hospital admissions now available for 2023-2024", class = "profile-header"),
                          #   p("The latest update includes a recalculation of historical data using a new and more accurate methodology. 
                          #     Relative risks are now based on more recent research presented in the", tags$a("Royal College of Physicians' 2018 report.",
                          #     href = "https://www.rcp.ac.uk/resources/hiding-in-plain-sight-treating-tobacco-dependency-in-the-nhs/", 
                          #     target = "_blank")," This change brings Scotland's methodology in line with England and Wales."),
                          #   p("The impact of the new methodology on 2023-2024 (and previously published) data, is a reduction of around 15-20% in admissions and deaths.
                          #     This has been driven primarily by changes to included conditions."),
                          #   p("These indicators are intended to complement the ", tags$a("Public Health Scotland publication",
                          #     href = "https://publichealthscotland.scot/publications/smoking-attributable-hospital-admissions-and-deaths/smoking-attributable-hospital-admissions-and-deaths-scotland-2024/", 
                          #     target = "_blank"), "released in May 2026. While ScotPHO have replicated the methodology used in this publication as closely as possible, 
                          #     presentation of subnational breakdowns in the Profiles Tool necessitates calculation of two-year rolling averages rather than single year estimates."),
                          #   p("For more information on the methodology changes (such as ICD-10 codes included), please see the PHS publication's ", 
                          #     tags$a("Technical Document.", href = "https://publichealthscotland.scot/media/38690/2026-05-19-technical-documentv06_final.pdf", target = "_blank")),
                          # ),
                          # hr(),


                        # Climate profile info
                         # div(
                         #   h4("October 2025 : New Climate Impact profile", class = "profile-header"),
                         #   p("The Climate Profile is the home of indicators highlighting how our changing climate is impacting on population health. There are five domains within the profile each with their own indicators. The first two domains ‘Climate Health Impacts’ and ‘Weather’ are new to ScotPHO.The Climate Health Impacts domain shows the impact of heat on mortality in Scotland at a national and Health Board level. Further impact indicators will be added in the future.")
                         # ),
                         # hr(),
                                            
                          # # CYP Mental Health profile info
                          # div(
                          #   h4("April 2025 : New Mental Health Profile for Children & Young People", class = "profile-header"),
                          #   p("The Mental Health Profile for Children & Young People is the result of Public Health Scotland's", 
                          #     tags$a("Mental Health Indicators project.", href = "https://publichealthscotland.scot/our-areas-of-work/health-and-wellbeing/prevention-of-mental-ill-health-and-improved-wellbeing/mental-health-indicators/overview/", 
                          #     target = "_blank")," The mental health indicators include measures of mental health outcomes, as well as of a wide range 
                          #     of interconnected determinants (risk factors and protective factors) of these outcomes. This profile follows ScotPHO's publication of the adult mental health profile in late 2024.")
                          # ),
                          # hr(),
                  
              #   # Profiles tool re-design info : SEPT 2025 hide text since the 'new' design w as launched a year ago - keep script as a template for future notes
              #   div(
              #     h4("Profiles Tool Redesign", class = "profile-header"),
              #     p("Following user feedback ScotPHO have redesigned this online profiles tool. The new design simplifies navigation between 
              #     different visualisations and over time will allow us to introduce additional visualisations such as indicator splits by 
              #     variables such as age, sex and ethnicity. The changes will also enable ScotPHO to respond to requests for additional profiles.", 
              #   tags$a("Further details", href = "https://www.scotpho.org.uk/comparative-health/profiles/online-profiles-tool", target = "_blank"),
              #        " of the new features and additional user guidance are available.")
              #   ),
              # hr(),
              # Adult Mental Health profile info
              # div(
              #   h4("October 2024 : New Mental Health Profile for Adults", class = "profile-header"),
              #   p("The Mental Health Profile for Adults is the result of Public Health Scotland's", tags$a("Mental Health Indicators project.", 
              #     href = "https://publichealthscotland.scot/our-areas-of-work/health-and-wellbeing/prevention-of-mental-ill-health-and-improved-wellbeing/mental-health-indicators/overview/", 
              #     target = "_blank")," The mental health indicators include measures of mental health outcomes, as well as of a wide range 
              #     of interconnected determinants (risk factors and protective factors) of these outcomes. ScotPHO have 
              #    recently published this profile for indicators in adults and are currently working on the profile for children and young people.")
              #   ),
              # hr(),
              # Feedback info
              div(
                h4("Feedback", class = "profile-header"),
                p("If you have feedback please contact us at ", tags$a("phs.scotpho@phs.scot", href = "mailto:phs.scotpho@phs.scot", target = "_blank"))
              )
              )) # close card
              ) # close what's new section 
  ) # close html template
  ), # close homepage
  
  
  
  ############################################.
  # PROFILES TAB ----
  ############################################.
  nav_panel(title = "Profiles",
            
  # From here down to around line 115 is all the elements that make up the top section of the profiles tab
  # this includes the 2 x headers with buttons next to them, and the filters that appear when the buttons are clicked
  # to allow users to update the profile and geography of interest
  
            
            # profile header with button
              div(class = "header-elements",
                tagAppendAttributes(class = "profile-header", h1(textOutput("profile_header"))),
                actionButton(inputId = "show_profile_filter", label = "Change profile", icon = icon("filter"), class = "btn-sm ms-3 btn-global")
                ),
            # hidden profile filter to display when button clicked 
                hidden(div(id = "prof_filter_hidden",
                      selectizeInput(inputId = "profile_choices", 
                                     label = NULL, 
                                     choices = c("", profile_filter_choices), #declared in global script
                                     selected = ""
                                     )
                    )),
              # geography header with button
                div(class = "header-elements",
                    tagAppendAttributes(class = "geography-header", h2(textOutput("geography_header"))),
                    actionButton("show_geo_filters", label = "Change area", icon = icon("filter"), class = "btn-sm ms-3 btn-global")
                ),
  
  
              # hidden geography filterers to display when button clicked
                hidden(div(id = "geo_filters_hidden",
                
                           # notice to display to users if they select police divisions as they are only 
                           # available for some indicators within the mental health profile.
                           conditionalPanel(condition = "input.areatype == 'Police division'",
                                            br(),
                                            layout_columns(
                                              col_widths = c(8, -4),
                                              card(
                                                card_header(bs_icon("info-circle-fill", size = "1.2em"),"Police divisions",class = "info-box-header"),
                                                card_body("Please note that data split by police division is currently only available for a small subset of indicators within the mental health profile.")
                                              )
                                            )
                           ),         
                           
                           
                  layout_columns(widths = c(4, 4, 2),fillable = FALSE,
                    # area type filter 
                    selectizeInput("areatype", "Area type", choices = areatype_list, selected = "Scotland"),
                    layout_column_wrap(width = 1,
                      # areaname filter 
                      selectizeInput("areaname", "Area name", choices = c("Scotland"), selected = "Scotland"),
                      # parent area filter (only appear when HSC locality or Intermediate zone selected)
                      conditionalPanel(condition = "input.areatype == 'HSC locality' || input.areatype == 'Intermediate zone'",
                                       selectizeInput("parent_area", label = "First select a region for localities or intermediate zones", choices = hscp_list, width = "100%"))
                      ),
                    # button to apply geography filters
                    actionButton("apply_geo_filters", label = "Apply geography filters", class = "btn-apply-geo-filter")
                    ) # close layout columns
                  )), # close hidden div
  
        # bookmark button
       div(class = "d-flex justify-content-end", # locate bookmark button to the right hand side
           style = "margin-bottom: 15px; margin-top: 5px;",
       #p("Save or share your profile and geography selections using the button below."),
       bookmarkButton(class = "white-bg-bookmark" , title = "Save or share your profile and geography selections using this button")
       ),
             br(), # add space between header and sub-tabs

  
  ########################################.
  # Profiles sub-tabs ----
  ########################################.
  
  # the navset_tab() function creates sub-tabs within the profiles tab to allow the users to explore the data in various ways
  # Note that although all the possible sub-tabs that can exist in the app appear here in this UI script, they are not all shown on the dashboard at once
  # the sub-tabs that appear will depend on what profile a user has selected (see the server script for code that conditionally shows/hides some of these tabs)
  # This is achieved by assigning the navset_tab an id (i.e. sub_tabs) and assigning each individual sub-tab a value (i.e. the deprivation tab has a value called 'simd_tab')
  # we can therefore say i.e. when the user selects "Drugs" from the profile filter, hide the sub-tab that's called 'simd_tab' (since drugs data isn't available at SIMD level)
  # Each sub-tab includes a module. A module consists of a UI function and corresponding server function (refer to the visualisations sub- folder within the modules folder)
  
            navset_tab(id ="sub_tabs", 
                       
                       # summary sub-tab
                       nav_panel(title = "Summary", value = "summary_tab",
                                 
                                 # Display message at top of summary tab for specific profiles only
                                 # commenting out Jan 2025 but leaving script as placeholder as new text may come along 
                                 hidden(
                                   card(
                                     id = "CWB_banner",
                                     card_header(bs_icon("info-circle-fill", size = "1.2em"),"About this profile",class = "info-box-header"),
                                     p("The Population Health dashboard has been developed to support the ambitions of Scotland’s Population Health Framework, and the Collaboration 
                                        for Health Equity in Scotland by providing access to the latest data on population health outcomes and inequalities. The indicators are structured 
                                         around the “Marmot Eight” principles as laid out in the Institute of Health Equity’s work on ",
                                      tags$a("Marmot Places", href = "https://www.instituteofhealthequity.org/taking-action/marmot-places", target = "_blank"),". ",
                                                         "We are working with PHS to complete the indicator set and ensure each reflects the latest available data soon.")
                                     )
                                   ),
  
                                 # only display this card when Adult Mental Health profile selected
                                 hidden(
                                   card(
                                     id = "MEN_banner",
                                     card_header(bs_icon("info-circle-fill", size = "1.2em"),"Indicator definition change:",class = "info-box-header"),
                                     p("In Sept 2026 the definition for the adult life satisfaction indicator changed to make it easier to interpret. 
                                       See the indicator metadata for more information.")
                                     )
                                 ),
                                 
                                 # only display this card when Health Board Monitoring profile has been selected
                                  card(
                                    class = "m-3",
                                    id = "HBM_banner",
                                    card_header(bs_icon("info-circle-fill", size = "1.2em"), "Profile in development:", class = "info-box-header"),
                                    card_body(
                                      p("Background information about this profile can be viewed in the ",
                                        actionLink(inputId = "hbm_about_link", label = "About this profile"), ## DOES THIS LINK NEED TO BE HBM EXPLICIT - its working in tool but not sure why
                                        " section or guidance with a full list of the indicators identified can be ",
                                        tags$a(
                                            "downloaded in Excel format",
                                            href = "https://www.scotpho.org.uk/media/2722/nhs-board-population-health-indicators-december-2026.xlsx")),  # also linked to in about profile narrative - excel file hosted in scotpho media library
                                      
                                      p("A small number of indicators included in the 'Adulthood' domain are not available within the ScotPHO profiles tool, these can be accessed using the details below."),
                                      tags$ul(
                                        tags$li(
                                          "NHS Smoking services: Successful quit attempts (Percentage of annual LDP standard achieved) (", 
                                          tags$a(
                                            "Link to publication",
                                            href = "https://publichealthscotland.scot/publications/nhs-stop-smoking-services-scotland/",
                                            target = "_blank"
                                          ),
                                          ")"
                                        ),
                                        # Comment out until robustness of indicator discussions resolved
                                        # tags$li(
                                        #   "Number of referrals into adult weight management and type 2 diabetes prevention and remission (combined) (",
                                        #   tags$a(
                                        #     "Link to publication",
                                        #     href = "https://publichealthscotland.scot/publications/outcomes-of-referrals-to-weight-management-and-type-2-diabetes-prevention-and-remission-services/",
                                        #     target = "_blank"),
                                        #   ")"
                                        # ),
                                        tags$li(
                                          "Number of people initiated on treatment for HCV (",
                                          tags$a(
                                            "Link to publication",
                                            href = "https://publichealthscotland.scot/publications/surveillance-of-hepatitis-c-in-scotland/surveillance-of-hepatitis-c-in-scotland-progress-on-elimination-of-hepatitis-c-as-a-major-public-health-concern-2026-update/",
                                            target = "_blank"),
                                          ")"
                                        ),
                                        )
                                    )
                                 ),
                                 
                                 # only display this card when physical activity profile selected
                                 conditionalPanel(condition = "input.profile_choices == 'Physical Activity'",
                                                  br(),
                                                  card(max_height = 150,
                                                       card_header(bs_icon("info-circle-fill", size = "1.2em"),"Profile in development:",class = "info-box-header"),
                                                       p("The initial launch of this profile contains a limited set of indicators.
                                                         Over time we intend to expand the range of indicators available.",
                                                         "If you would like to feed into this development please contact ",tags$a("phs.scotpho@phs.scot", href = "mailto:phs.scotpho@phs.scot", target = "_blank"))
                                                  )
                                 ),
                                 
                                 summary_table_ui("summary")
                                 ),
                       
                       # trends sub-tab
                       nav_panel(title = "Trends", value = "trends_tab", 
                                 
                                 # only display this when Climate change is selected
                                 # contains links to info about profile and related publication
                                 conditionalPanel(condition = "input.profile_choices == 'Climate'",
                                                  div(style = "padding: 10px; background-color: #F5ECF4;",
                                                      p(bs_icon("info-circle-fill", size = "1.2em"), " Read more about the new",
                                                        actionLink(inputId = "cli_about_link", label = "climate profile"),
                                                        " and access the associated report on the Public Health Scotland website:",
                                                        tags$a("‘Heat impacts on health in Scotland: Deaths 2005-2024’", href = "https://publichealthscotland.scot/publications/heat-impacts-on-health-in-scotland/heat-impacts-on-health-in-scotland-28-october-2025/", target = "_blank")
                                                        )
                                                      )

                                                  ), # close conditional panel
                                                      

                                 trend_mod_ui("trends")),
                       
                       # rank sub-tab 
                       nav_panel(title = "Rank", value = "rank_tab", rank_mod_ui("rank")),
                       
                       # deprivation sub-tab 
                       nav_panel(title = "Deprivation", value = "simd_tab", simd_navpanel_ui("simd")),
                       
                       # population groups sub-tab
                       nav_panel(title = "Population groups", value = "pop_groups_tab", pop_groups_ui("pop_groups")),
                       
                       # demographics sub-tab
                       nav_panel(title = "Demographics", value = "demographics_tab", demographics_mod_ui("demographics")),
                       
                       # About this profile sub tab (text that appears is conditional depending on selected profile)
                       # the text for each profile is defined in the 'narrative' subfolder in the 'about_profiles_narrative.R' script
                       # note there is only text for the 5 profiles listed below at the moment
                       nav_panel(title = "About this profile", value = "about_profile_tab",
                                 br(),
                                 conditionalPanel("input.profile_choices == 'Health & Wellbeing'", about_hwb_text),
                                 conditionalPanel("input.profile_choices == 'Population Health'", about_cwb_text),
                                 conditionalPanel("input.profile_choices == 'Adult Mental Health'", about_men_text),
                                 conditionalPanel("input.profile_choices == 'Children & Young People Mental Health'", about_cmh_text),
                                 conditionalPanel("input.profile_choices == 'Alcohol'", about_alc_text),
                                 conditionalPanel("input.profile_choices == 'Children & Young People'", about_cyp_text),
                                 conditionalPanel("input.profile_choices == 'Climate'", about_cli_text),
                                 conditionalPanel("input.profile_choices == 'Physical Activity'", about_pa_text),
                                 conditionalPanel("input.profile_choices == 'NHS Board population health indicators'", about_hbm_text)
                       )

                       
            ) # close subtabs
            ), # close entire profiles tab
  
  
  ######################################.
  # Health inequalities Menu ------
  ######################################.
  #uncomment below when we're ready to deploy new health inequalities reports
  #Menu for profiles focusing on health inequalities
  #Currently only contains tab for a national profile
  #(which supplements the long-term monitoring of HE in Scotland report)
  #but will eventually include local profiles
  nav_menu(
    title = "Monitoring health inequalities",
    nav_panel(
      title = "National profile",
      value = "shi_tab",
      ltmhi_UI("ltmhi")
    )
  ),

  nav_spacer(), # add space to navbar 
  
  ########################################.
  # Data table tab -------
  ########################################.
  nav_panel("Download data", value = "dt", data_tab_modUI("data_tab")), 
  
  
  ########################################.
  # Link to github repo  -------
  ########################################.
  nav_item(tags$a(icon("github"), "Source Code", href = "https://github.com/Public-Health-Scotland/scotpho-profiles-app", target = "_blank")),
  
  ########################################.
  # Menu with additional tabs  -------
  ########################################.
  
  # this section creates a drop-down menu containing 3 tabs which provide further information on ScotPHO
  # i.e. an about scotpho tab, an indicator definitions tab and an about profiles tab 
  
  nav_menu(
    title = "More information",
    align = "right", # ensures tab names inside the menu are not cut-off
    
    # about scotpho tab
    nav_panel(title = "About ScotPHO", value = "about_scotpho", about_scotpho_text),

    
    # indicator definitions tab
    nav_panel(title = "Indicator Definitions",
              value = "definitions",
              definitions_tab_UI("metadata")
    )
  ) # close nav menu
  
) #close main ui
} # close bookmarking function

### END





