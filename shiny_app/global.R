###############################################################################.
#
# Global script ---- 
#
###############################################################################.


# 1. Required packages ----------------------------------------------------------
library(shiny) # for shiny functions (latest version 1.14.0)
library(bslib) # app layout functions/theming (latest version 0.12.0)
library(phsstyles) # for phs colour palette
library(shinyjs) # for various functions to expand/collapse geography filters 
library(htmltools) # for landing page template to read
library(htmlwidgets) # unsure if being used - to be review 
library(purrr) # needed for sourcing modules with map
library(reactable) # data tables
library(highcharter) # visualisations
library(data.table) # faster data wrangling
library(dplyr) # data wrangling
library(shinycssloaders) # for spinners when ui loading
library(jsonlite) # for download data in json format/reading in .json shapefiles
library(reactable) # for data tables
library(leaflet) # for map
library(shinyWidgets) # for various inputs (must be V0.9.1 or above)
library(bsicons) # for icons
library(cicerone) #for guided tours of tabs
library(DT)
library(tidyr) # for pivot longer used in meta data tab
library(nanoparquet) # reading/writing parquet files
library(sf) # for shapefiles
#library(shinymanager) # for PRA apps


# 2. Sourcing modules, narrative text and highchart functions  ------------------------
list.files("modules", full.names = TRUE, recursive = TRUE) |>
  map(~ source(.))

list.files("narrative", full.names = TRUE, recursive = TRUE) |>
  map(~ source(.))

source("highcharter functions.R")

# 3. Required datafiles ------------------------------------------------------------
main_dataset <- setDT(read_parquet("data/main_dataset.parquet")) # main dataset (to do: rename optdata file in data prep script)
simd_dataset <- setDT(read_parquet("data/deprivation_dataset.parquet")) # dataset behind simd panel
popgroup_dataset <- setDT(read_parquet("data/popgroup_dataset.parquet")) # dataset behind popgroup panel

#JSNA datasets
demographic_dataset <- setDT(read_parquet("data/demographic_dataset")) # dataset behind demographics population pyramid
jsna_ethnicity_dataset <- setDT(read_parquet("data/jsna_ethnicity_dataset")) # dataset behind JSNA populations by ethnicity 
jsna_housing_tenure_dataset <- setDT(read_parquet("data/jsna_housing_tenure_dataset")) # dataset behind JSNA housing tenure
jsna_simd_pop_dataset <- setDT(read_parquet("data/jsna_simd_pop_dataset")) #dataset behind JSNA simd populations

# lookups
geo_lookup <- setDT(readRDS("data/profiles_geo_lookup.rds")) # geography lookup
main_data_geo_nodes <- readRDS("data/main_dataset_geography_nodes.rds") # geography nodes for data table tab
techdoc <- read_parquet("data/techdoc.parquet") # technical document
ltmhi_lookup <- read_parquet("data/ltmhi_info.parquet") # lookup for ltmhi indicators 


# shapefiles (for map) 
ca_bound <- readRDS("data/CA_boundary.rds") # Council area
hb_bound <- readRDS("data/HB_boundary.rds") # Health board
hscp_bound <- readRDS("data/HSCP_boundary.rds")# HSC Partnerships
hscloc_bound <- readRDS("data/HSC_locality_boundary.rds") # HSC localities
iz_bound <- readRDS("data/IZ_boundary.rds") # Intermediate zone
pd_bound <- readRDS("data/PD_boundary.rds") # Police divisions




# 4. lists ----------------------------------------------------------

# the unique id for all the possible sub-tabs that can be displayed for a profile in the app
# these match the ids assigned to each sub-tab in the UI script (using the 'value' argument in nav_panel())
# this vector is used in the server script to determine which sub-tabs should be hidden/shown for a selected profile
# i.e. by going through each id and checking if it exists in the profiles_list below for the selected profile
all_subtabs <- c("summary_tab",
                 "trends_tab",
                 "rank_tab", 
                 "simd_tab",
                 "pop_groups_tab", 
                 "about_profile_tab")

# might revist what tabs load/how they are set when development more complete - not sure whats most efficient/quickest loading
jsna_subtabs <- c("demographics_tab",
                  "about_profile_tab")


# this list contains information on each profile within the tool:
# - the name of the profile (this should be spelled how you want it to appear on the landing page button/profile filter)
# short_name =  3 letter profile abbreviation (as assigned in the tech doc) - this is used for filtering data by selected profile
# homepage_description = sentence or 2 to include in the homepage button (wrap specific words in ** **  if you want them to be purple)
# domain_order = use if there's a particular order domains should appear in the indicator filter/summary table (leave as NULL if no order required)
# active = either TRUE or FALSE. Set to FALSE if you want the homepage button to be disabled. Set to TRUE to make profile active for users to explore.
# subtabs = the subtabs you want to include for the profile - either pass 'all_subtabs' from vector above to include all, or select individual subtabs
# new = either TRUE or FALSE. Set to TRUE to add a 'new' badge to the homepage button
# nav_id = the id of the nav_panel that the profile sits on 
# note: to add a new profile to the tool, just add a new section to the list
profiles_list <- list(
 
  # Health & wellbeing info
  "Health & Wellbeing" = list(
    short_name = "HWB",
    homepage_description = markdown("View indicators relating to **Behaviours**, **Crime**, **Economy**, **Life expectancy** and **Mortality, ill health and injury**."),
    domain_order = NULL,
    subtabs = all_subtabs,
    nav_id = "Profiles",
    new = FALSE,
    active = TRUE
  ),

  # Care & wellbeing portfolio info 
  "Population Health" = list(
    short_name = "CWB",
    homepage_description = markdown("View indicators through the lens of the **Marmot principles**. Supporting Scotland's **Population Health Framework**, and 
                                    the **Collaboration for Health Equity in Scotland**"),
    domain_order = c("Over arching indicators","Early years","Education","Work","Living standards",
                     "Healthy places", "Impact of ill health prevention","Discrimination and racism", "Environmental sustainability and health equity"),
    subtabs = all_subtabs,
    nav_id = "Profiles",
    new = FALSE,
    active = TRUE
  ),
  
  # Climate Impact profile 
  "Climate" = list(
    short_name = "CLI",
    homepage_description = markdown("View indicators relating to **Climate Health Impact**, **Weather**, **Air Quality**, **Climate Attitude** and **Demography**"),
    domain_order = c("Climate Health Impact", "Weather", "Air Quality", "Climate Attitude", "Demography"),
    subtabs = c("trends_tab", "rank_tab", "pop_groups_tab", "about_profile_tab"),
    nav_id = "Profiles",
    new = FALSE,
    active = TRUE
  ),
  
  # Joint Strategic Needs Assessment (JSNA)
  "JSNA Minimum Core Dataset" = list(
    short_name = "SNA",
    homepage_description = markdown("View indicators relating to **Overall health outcome measures**, **Demographics**, **Building blocks of health**, **Health & wellbeing** and **Risk factors**"),
    domain_order = c("Overall health outcome measures","Demographics","Building blocks of health","Health and wellbeing","Maternal, Children & young people","Risk factors","Adult social care"),
    subtabs = jsna_subtabs,
    nav_id = "Profiles",
    new = TRUE,
    active = TRUE
  ),
  
  
  
  # Adult Mental health info
  "Adult Mental Health" = list(
    short_name = "MEN",
    homepage_description = markdown("View indicators relating to **Mental health outcomes**, and **Individual**, **Community** and **Structural**  determinants."),
    domain_order = c("Mental health outcomes", "Individual determinants",
                     "Community determinants", "Structural determinants"),
    subtabs = all_subtabs,
    nav_id = "Profiles",
    new = FALSE,
    active = TRUE
  ),

  # CYP Mental health info
  "Children & Young People Mental Health" = list(
    short_name = "CMH",
    homepage_description = markdown("View indicators relating to **Mental health outcomes**, and **Individual**, **Family and friends**, **Learning environment**, **Community** and **Structural**  determinants."),
    domain_order = c("Mental health outcomes", "Individual determinants",
                     "Family and friends", "Learning environment",
                     "Community determinants", "Structural determinants"),
    subtabs = all_subtabs,
    nav_id = "Profiles",
    new = FALSE,
    active = TRUE
  ),
  
  # Scottish Health Inequalities (ie national level reporting on health inequalities)
  # to make visible uncomment below and also around line #310 in ui script which is linked to HI nav menu item
  "Long-term Monitoring of Health Inequalities in Scotland" = list(
    short_name = "SHI",
    homepage_description = markdown("View indicators relating to **long-term monitoring of health inequalities**."),
    domain_order = c("Headline indicators", "Morbidity and mortality", "Self-assessed/self-reported", "Service-use"),
    subtabs = NULL,
    nav_id = "shi_tab",
    new = FALSE,
    active = TRUE
  ),
  
  # Physical Activity info
  "Physical Activity" = list(
    short_name = "PHY",
    homepage_description = markdown("View indicators related to **Active Places & Spaces**, **Active Places of Learning**,  **Active Travel** and **Sport & Active Recreation**"),
    domain_order = c("Overarching", "Active Places and Spaces", "Active Places of Learning", "Active Travel", "Sport and Active Recreation"),
    subtabs = all_subtabs,
    nav_id = "Profiles",
    new = TRUE,
    active = TRUE
  ),
  
  # Children and young people info
  "Children & Young People" = list(
    short_name = "CYP",
    homepage_description = markdown("View indicators relating to **Active**, **Healthy**, **Achieving**, **Safe** and **Nurtured**."),
    domain_order = c("Safe", "Healthy", "Achieving", "Nurtured", "Active", "Respected", "Responsible", "Included"),
    subtabs = c("summary_tab", "trends_tab", "rank_tab", "simd_tab", "about_profile_tab"),
    nav_id = "Profiles",
    new = FALSE,
    active = TRUE
  ),
  
  
  # Tobacco info
  "Tobacco" = list(
    short_name = "TOB",
    homepage_description = markdown("View indicators relating to **Adult prevalence**, **Smoking during and post pregnancy**, **Smoking attributable deaths and diseases** and **Smoking cessation and services.**"),
    domain_order = NULL,
    subtabs = c("summary_tab", "trends_tab", "rank_tab", "simd_tab"),
    nav_id = "Profiles",
    new = FALSE,
    active = TRUE
  ),
  
  # Alcohol info
  "Alcohol" = list(
    short_name = "ALC",
    homepage_description = markdown("View indicators relating to **Community safety**, **Environment**, **Health**, **Prevalence** and **Services**."),
    domain_order = NULL,
    subtabs = all_subtabs,
    nav_id = "Profiles",
    new = FALSE,
    active = TRUE
  ),
  
  # Drugs info
  "Drugs" = list(
    short_name = "DRG",
    homepage_description = markdown("View indicators relating to **Community safety**, **Environment**, **Health**, **Prevalence** and **Services**."),
    domain_order = NULL,
    subtabs = c("summary_tab", "trends_tab", "rank_tab", "simd_tab"),
    nav_id = "Profiles",
    new = FALSE,
    active = TRUE
  ),
  

  # Population info
  "Population" = list(
    short_name = "POP",
    homepage_description = markdown("View **population estimates** for different age groups."),
    domain_order = NULL,
    subtabs = c("summary_tab", "trends_tab", "rank_tab"),
    nav_id = "Profiles",
    new = FALSE,
    active = TRUE
  ),
  
  # All indicators info
  "All Indicators" = list(
    short_name = "ALL",
    homepage_description = markdown("View **all indicators** in this tool from across every profile."),
    domain_order = NULL,
    subtabs = c("trends_tab","rank_tab", "simd_tab", "pop_groups_tab"),
    nav_id = "Profiles",
    new = FALSE,
    active = TRUE
  )

)


# store the name of all active profiles
# (used within profile filters in the data table tab and indicator definitions tab)
active_profiles <- names(Filter(function(x) x$active == TRUE, profiles_list))


# store the names of any active profiles where content sits on the profiles tab
# (used within the profile filter on the profiles tab)
profile_filter_choices <- names(Filter(function(x) x$active == TRUE & x$nav_id == "Profiles", profiles_list))


  
# archived indicators - for removing from the summary tab and separating indicators 
# into 'active' and 'archived' in the indicator filters across the other tabs
archived_indicators <- techdoc$ind_id[techdoc$active == "AR"]


# Area names by geography type  including HB, CA, HSCP, alcohol and drugs partnership
# HSC partnership names - also used as the choices for an additional parent area filter 
# when intermediate zone/localities are selected to reduce the number of IZ/localities
hscp_list <- sort(geo_lookup$areaname[geo_lookup$areatype=="HSC partnership"]) 
hb_list <- sort(geo_lookup$areaname[geo_lookup$areatype=="Health board"])
ca_list <- sort(geo_lookup$areaname[geo_lookup$areatype=="Council area"])
adp_list <- sort(geo_lookup$areaname[geo_lookup$areatype=="Alcohol & drug partnership"])
hsc_loc_list <- sort(geo_lookup$areaname[geo_lookup$areatype== "HSC locality"])
imz_list <- sort(geo_lookup$areaname[geo_lookup$areatype== "Intermediate zone"])
pd_list <- sort(geo_lookup$areaname[geo_lookup$areatype=="Police division"])


# geography areatypes
areatype_list <- c("Alcohol & drug partnership", #S11
                   "Council area", #S12
                   "Health board",  #S08
                   "HSC locality", #S99
                   "HSC partnership",  #S37
                   "Intermediate zone", #S02
                   "Police division", #S32
                   "Scotland") #S00



# 5. Dashboard theme ---------------------------------------------------------------

# see https://rstudio.github.io/bslib/articles/bs5-variables/ for more details
phs_theme <- bs_theme(
  # high level theming
  version = 5, # bootstrap v5 required to use bslib components (like cards etc.)
  bg = "white", # make background white
  fg = "#222", # make foreground darkgrey/black
  bootswatch = "shiny", # use default shiny theme
  primary = "#0078D4", # make primary colour blue - this will change i.e. active pill colour
  "form-label-font-weight" = "550", # font-weight for filter labels
  "theme-colors" = "('phs-purple': #3F3685, 'phs-blue': #0078D4, 'phs-magenta': #9B4393, 'phs-green': #C1DD93)"
  ) |>
  # create colour variables to use below
  bs_add_variables(
    "phs-purple" = "#3F3685",
    "phs-blue" = "#0078D4",
    "phs-magenta" = "#9B4393"
    )|>
  # lower level theming
  bs_add_rules(
    list(
      # header/text styling 
      "h1 {font-weight: 700;}",
      "h2 {font-weight: 700;}",
      "h3 {font-weight: bold;}",
      "h4 {font-weight: bold;}",
      "strong { color: $phs-magenta !important;}", # make the domain names magenta for homepage cards
      ".profile-header {color: $phs-purple;}", # make profile header purple
      ".geography-header {color: $phs-magenta;}", # make geography header magenta
      ".header-elements {display: flex; align-items: center;}", # make profile/geography headers sit on same line as button to open filters
      ".chart-header { font-weight: 700; font-size: 1.2rem;}", # make chart headers bold
      ".methodology-table th{border:thin solid black; background-color:$phs-magenta; color:white; padding:3px; word-break: break-all;}", # for indicator def tab - make nested table headers purple
 
      # buttons styling 
      ".btn-global {background-color: #E0E0E0; border:$phs-blue; color:black; border-radius:15px;}", #  global filter buttons
     # ".btn-download {color:white; background-color:$phs-blue; border:$phs-blue;}", # data download buttons for card footers
     # ".btn-download:hover {background-color: #e0e0e0; color:black; border:#e0e0e0;}", # data download buttons on hover
      ".profile-btn-disabled {background-color:#F4F4F4}",
      ".btn-hero {color:black; background-color:#def4ff; border:none;}", # 2 x landing page hero buttons
      ".profile-btn:hover {cursor: pointer;background-color: #e0e0e0;}", # hover colour for landing page profile buttons
      ".btn-apply-geo-filter {margin-top:20px; background-color: orange; font-weight: bold; border: none; border-radius: 0;}", # orange apply geographies button
      
      # other
      ".info-box-header { background-color: $phs-magenta; color: #FFF;}", # info box header lighter phs purple colour with white text
      ".methodology-table td{ border:thin solid black; padding:3px;}", # for indicator def tab - make nested table cells have black border
      ".rt-tr-details {padding: 24px; box-shadow: inset 0 1px 3px #dbdbdb; background: #FDFDFC;}", # for indicator definitions tab - make expandable panel grey
      ".chart-controls-icon {background-color:$phs-blue; color:white; border-radius:5em; padding:5px;}" # styling of the chart controls icon
      
    )
  )

# phs colours for charts with dynamic number of lines/bars
phs_palette <- unname(unlist(phs_colours()))

# cog icon that goes on the top right-hand side of each chart with additional chart controls (icon links to bslib popover controls)
chart_controls_icon <- function(size = "2em") {
  bsicons::bs_icon(name = "gear-fill",
                   size = size,
                   title = "Click here to view customise chart options", # tooltip/for screenreaders
                   class = "chart-controls-icon")
}


# function to prepare datasets to be used for each sub-tab in the dashboard (called in server script when generating reactive datasets)
prepare_profile_data <- function(dataset, # a dataset (e.g. main,simd or pop_grp) that must be supplied when calling function 
                                 selected_profile, # reactive object created in server script contains short name of selected profile
                                 selected_areaname = NULL, 
                                 selected_areatype = NULL){
  
  dt <- dataset
  
  # filter by areatype
  if(!is.null(selected_areatype)){
    dt <- dt[areatype == selected_areatype]
  }
  
  # filter by areaname
  if(!is.null(selected_areaname)){
    dt <- dt[areaname == selected_areaname]
  }
  
  # get short name of the selected profile from the profiles list
  profile <- pluck(profiles_list, selected_profile, "short_name")
  
  
  # within the technical document indicator can be assigned to one or more profile
  #  filter if the 3-letter profile abbreviation is found in the profile_domain column
  dt <- dt[grepl(profile, profile_domain)]
  

  # create a domain column - this ensures we return the correct domain for the chosen profile in cases where an indicator
  # This code extracts the relevant profile and domain (it looks for the text after the XXX profile code and stops 
  # if a character that isn't a letter or a space is encountered, e.g., a ";")
  dt <- dt[, domain := regmatches(profile_domain, 
                                  regexpr(paste0(profile, "-([a-zA-Z*[[:blank:]]]*)*"), 
                                          profile_domain))
  ][, domain := substr(domain, 5, nchar(domain))] # gets rid of the XXX profile code
  
dt #returns a data table filtered to only contain indicators belonging to selected profile with column added for correct domain

}

  

# 6. guided tour -------------

# guide for when a user still has 'Scotland' selected
# as their areatype and has selected the rank tab
rank_geo_guide <- Cicerone$
  new()$
  step(
    el = "show_geo_filters", # inputId of button from UI (i.e. 'change area' button)
    title = "Select areas to rank",
    description = "You currently have Scotland selected as your geography level.
                   To populate the rank tab, first click the 'change area' 
                   button to select a different area type (e.g. Council areas) 
                   to rank all areas of that type.",
    position = "right"
  )



# 7. map functions -------

# These functions let us alter characteristics of drawn polygons without having 
# to re-render the map each time user input changes which is computationaly expensive. 
# Currently no functions to do this in leaflet package. Functions taken from here:
# https://towardsdatascience.com/eye-catching-animated-maps-in-r-a-simple-introduction-3559d8c33be1/
# also found here: https://github.com/rstudio/leaflet/issues/496 

# helper function for choropleth map
setShapeStyle <- function( map, data = getMapData(map), layerId,
                           stroke = NULL, color = NULL,
                           weight = NULL, opacity = NULL,
                           fill = NULL, fillColor = NULL,
                           fillOpacity = NULL, dashArray = NULL,
                           smoothFactor = NULL, noClip = NULL, label = NULL,
                           options = NULL){
  
  options <- c(list(layerId = layerId),
               options,
               filterNULL(list(stroke = stroke, color = color,
                               weight = weight, opacity = opacity,
                               fill = fill, fillColor = fillColor,
                               fillOpacity = fillOpacity, dashArray = dashArray,
                               smoothFactor = smoothFactor, noClip = noClip, label = label
               )))
  
  options <- evalFormula(options, data = data)
  options <- do.call(data.frame, c(options, list(stringsAsFactors=FALSE)))
  
  layerId <- options[[1]]
  style <- options[-1]
  if("label" %in% colnames(style)){
    labelData = style[,"label", FALSE]
    style = style[,-which(colnames(style)=="label"), FALSE]
    leaflet::invokeMethod(map, data, "setLabel", "shape", layerId, label)
  }
  leaflet::invokeMethod(map, data, "setStyle", "shape", layerId, style);
}



# helper function in JS for choropleth map
leafletjs <-  tags$head(
  tags$script(HTML('
  
window.LeafletWidget.methods.setStyle = function(category, layerId, style){
  var map = this;
  if (!layerId){
    return;
  } else if (!(typeof(layerId) === "object" && layerId.length)){
    layerId = [layerId];
  }
  style = HTMLWidgets.dataframeToD3(style);
  layerId.forEach(function(d,i){
    var layer = map.layerManager.getLayer(category, d);
    if (layer){
      layer.setStyle(style[i]);
    }
  });
};
window.LeafletWidget.methods.setLabel = function(category, layerId, label){
  var map = this;
  if (!layerId){
    return;
  } else if (!(typeof(layerId) === "object" && layerId.length)){
    layerId = [layerId];
  }
  layerId.forEach(function(d,i){
    var layer = map.layerManager.getLayer(category, d);
    if (layer){
      layer.unbindTooltip();
      layer.bindTooltip(label[i])
    }
  });
};
'
  ))
)


# function to force a bslib card into fullscreen mode
# Note: In bslib multi-tab cards (e.g. navset_card_pill() etc.), the `id` arg 
# is the navset's id within the card, not the card's id.
# This function finds that navset element, then the nearest card container,
# then click that card's fullscreen button.
fullscreen_card_JS <- tags$script(HTML("
      Shiny.addCustomMessageHandler('fullscreen_card', function(card_id) {
        var nav = document.getElementById(card_id);
        if (!nav) return;

        var card = nav.closest('.bslib-card, .card');
        if (!card) return;

        var btn = card.querySelector('button.bslib-full-screen-enter');
        if (btn) btn.click();
      });
    "))


# code to enable bookmarking of the app
enableBookmarking(store = "url")

