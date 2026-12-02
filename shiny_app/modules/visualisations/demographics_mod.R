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
                        p("test side bar")
                        
                        
      ),# close sidebar
      
      layout_column_wrap(
        width = 1/2,
        card(
          card_header("Card 1"),
          plotOutput("plot1")
          
        ),
        card(
          card_header("Card 2"),
          plotOutput("plot2"))
        
        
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
    
    
    
    
    
  }) #closer module server
  } #close demographics_mod_server