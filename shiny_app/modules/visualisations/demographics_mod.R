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
  p("test")

}



#######################################################.
## MODULE SERVER----
#######################################################.


demographics_mod_server <- function(id, dataset, geo_selections, selected_profile, root_session){
  moduleServer(id, function(input, output, session) {
    
    # permits compatibility between shiny and cicerone tours
    ns <- session$ns
    
    
    
    
    
  }) #closer module server
  } #close demographics_mod_server