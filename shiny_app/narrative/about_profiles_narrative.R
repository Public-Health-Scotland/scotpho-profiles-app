###########################################.
# Narrative text for 'about profiles' tab 
###########################################.

###########################################.
### Population Health (formerly Care and Wellbeing) ----

about_cwb_text <- navset_pill_list(
  widths = c(3, 9),
  nav_panel("Population Health dashboard",
  h3("Population Health dashboard"),
  p("The Population Health dashboard is a source of data and intelligence that supports the vision of Scotland’s Population Health Framework: to improve population health 
    and address longstanding health inequalities. The dashboard includes data on both life expectancy and healthy life expectancy, as well as a range of other indicators to 
    monitor population health outcomes."),
  p("The dashboard is also designed to support the Collaboration for Health Equity in Scotland (CHES). Public Health Scotland (PHS) have joined with the Institute for Health
    Equity (IHE) to strengthen and accelerate the action underway to improve Scotland’s health, increase wellbeing, and reduce health inequalities. IHE highlight that reducing 
    health inequity requires action on the “Marmot Eight” principles as laid out in their work on ", 
    tags$a("Marmot Places.", href = "https://www.instituteofhealthequity.org/taking-action/marmot-places", target = "_blank")),
  p("The indicators on the dashboard have been developed through consultation with stakeholders to provide a strategic focus on a shared set of outcomes. The indicator set remains
    under development, and changes will be made in future as new data becomes available, and in response to feedback from users."),
  br()
  ),
  
  nav_panel("Population Health Framework",
            h3("Population Health Framework"),
            p("The Population Health dashboard is one source of data designed to monitor progress against the aims of the Scottish Government’s ten-year Population Health Framework (PHF)."),
            p("As part of the PHF, a high level aim has been set:"),
            p("By 2035 we will improve Scottish life expectancy whilst reducing the life expectancy gap between the most deprived 20% of local areas and the national average."),
            p("The Scottish Government will provide updates on a regular basis offering an assessment of progress towards meeting this aim. This will include discussion of the 
              headline life expectancy measure, along with other measures such as healthy life expectancy."),
            p("The PHF sets out the Scottish Government’s commitment to build a clear and collaborative approach to improving the nation’s health, underpinned by evidence. It 
              is deliberately long-term and focused on prevention, equity, and sustainability by addressing the root causes of poor health."),
            p("The focus of the Framework is prevention. In health, prevention is about keeping people healthy and reducing the risk of poor health, illness, injury, 
            and early death. A key lesson from the pandemic is that our resilience to future health threats is strengthened by creating and sustaining health and preventing 
            avoidable poor health. This can be achieved by strengthening the building blocks referenced above, and creating environments that make it easier to live healthy lives."),
            p("In particular, the Framework focuses on ‘primary prevention’ – action designed to stop problems from emerging in the first instance. This has been a priority in Scotland
            since the Christie Commission on Public Services in 2011. The evidence on forecasted burden of disease, rising service demand, and financial sustainability is clear that 
            prevention of poor health is required now more than ever."),
            p("The Framework is structured around four key ‘primary prevention drivers’ of health and wellbeing which align with the ",
              tags$a("King’s Fund population health pillars.", href = "https://www.kingsfund.org.uk/insight-and-analysis/reports/vision-population-health", target = "_blank"),
              "These population health pillars link to Sir Michael Marmot’s eight principles, which are the “building blocks” that form the structure of the dashboard. The indicators
              included on the dashboard are designed to reflect progress against the aims and priorities of the PHF."),
              br()
  ),
  nav_panel("The Marmot Eight principles",
            h3("The Marmot Eight principles"),
            p("The indicators in the Population Health dashboard are structured around Sir Michael Marmot’s eight principles for health equity – these are policy objectives that create 
              health and reduce inequalities. This globally recognised “Marmot Eight” evidence-based framework was first set out by the Institute of Health Equity in ",
              tags$a("Fair Society, Healthy Lives", href = "https://www.instituteofhealthequity.org/resources-reports/fair-society-healthy-lives-the-marmot-review", target = "_blank"),
              "in 2010, and updated in 2020 as part of the ",
              tags$a("10 years on review report", href = "https://www.health.org.uk/publications/reports/the-marmot-review-10-years-on", target = "_blank"),  
              ". The eight Marmot principles are:",
              tags$ol(
                tags$li(tags$b("Early years")," – Give every child the best start in life."), 
                tags$li(tags$b("Education")," – Enable all children, young people and adults to maximise their capabilities and have control over their lives."), 
                tags$li(tags$b("Work")," – Create fair employment and good work for all."),
                tags$li(tags$b("Living standards")," – Ensure a healthy standard of living for all."),
                tags$li(tags$b("Healthy places")," – Create and develop healthy and sustainable places and communities."),
                tags$li(tags$b("Impact of ill-health prevention")," – Strengthen the role and impact of ill health prevention."),
                tags$li(tags$b("Discrimination and racism")," – Tackle racism, discrimination and their outcomes."),
                tags$li(tags$b("Environmental sustainability and health equity")," – Pursue environmental sustainability and health equity together.")
                )),
              br()
            ),
  nav_panel("Collaboration for Health Equity in Scotland",
            h3("Collaboration for Health Equity in Scotland"),
            p("Public Health Scotland (PHS) has joined with the University College London (UCL) Institute of Health Equity (IHE) for a two-year ",
              tags$a("Collaboration for Health Equity in Scotland (CHES)", href = "https://publichealthscotland.scot/population-health/environmental-health-impacts/collaboration-for-health-equity-in-scotland/", target = "_blank"),
              ". Working with Professor Sir Michael Marmot, the director of the Institute, this collaboration will strengthen and accelerate the action already underway to improve Scotland’s health, promote wellbeing, and address 
              health inequalities. The partnership between PHS and IHE is to support public service reform and will cover two key areas: ",
              tags$ul(
              tags$li("Work at a national level to provide new insights into the most effective ways to progress health equity in Scotland through Marmot’s eight principles."), 
              tags$li("Work in partnership with local authorities and NHS boards across Aberdeen City, North Ayrshire, and South Lanarkshire to develop and implement strategies to enhance health equity.")
              )
              ), 
              p("The ultimate goal is to enable people to live longer, healthier lives by addressing the root causes of health inequalities and preventing illness before it starts. By creating conditions in which communities 
                can thrive, the initiative seeks to drive lasting, positive change."),
              p("The Population Health dashboard provides a set of indicators structured around Marmot’s eight principles to inform progress towards this goal."),
            br()),

  nav_panel("Other resources",
  h3("Other resources"),
  p("The Population Health dashboard draws from existing sources of Population Health information to support policy-making at a national
    and local level. The indicators aim to provide a strategic focus around policy priorities as set out in the Population Health Framework.
    A wider range of indicators can also be accessed through the ScotPHO profiles tool and other existing sources of data. Other sources of data and evidence include:"),

  tags$li(tags$a("Public Health Scotland (PHS).", href = "https://www.publichealthscotland.scot/", target = "_blank"),
          "publishes a wide range of statistics related to public health outcomes, as well as the health and social care system."),
  br(),
  tags$li(tags$a("ScotPHO", href = "https://www.scotpho.org.uk/", target = "_blank"),
          ", as well as the Online Profiles Tool, publish a wide range of reports and analysis on their website. These cover
          a broad range of public health themes, including mental health, substance use, cardiovascular disease, children and young people’s health,
          environmental health, and health inequalities, among others. Together, these resources support evidence-informed decision-making and help
          monitor progress toward improving population health across Scotland."),
  br(),
  tags$li("The ",tags$a("PHS Health & wellbeing Metadata Catalogue ", href = "https://scotland.shinyapps.io/phs-metadata-catalogue/", target = "_blank"),
          "tool provides metadata on easily accessible, publicly available health and wellbeing indicators for Scotland."),
  br(),
  tags$li("The ", tags$a("Improvement Service (IS)",href = "https://www.improvementservice.org.uk/", target = "_blank"),
          " support local government improvement in Scotland providing performance management and benchmarking products and
          services to help councils assess and improve their own performance, and support decision-making in councils and community planning partnerships. This includes the ",
          tags$a("Improvement Service (IS)",href = "https://www.improvementservice.org.uk/benchmarking", target = "_blank"),
          " and ",
          tags$a("Community Planning Outcomes Profile.",href = "https://www.improvementservice.org.uk/products-and-services/data-intelligence-and-benchmarking/community-planning-outcomes-profile", target = "_blank")),
  br()
  ),
  
  nav_panel("Additional links",
            h3("Additional links"),
            p("While the Population Health dashboard provides a strategic focus on a selection of indicators, a wealth of information is already available to provide Scottish 
              insights relating to each of the eight Marmot principles. The following section highlights some key publications:"),
            tags$ol(
              tags$li(tags$b("Early years"),
                      "PHS produce early ",
                      tags$a("child development statistics",href = "https://publichealthscotland.scot/publications/early-child-development/early-child-development-statistics-scotland-2022-to-2023/", target = "_blank"),
                      " annually. This provides data on the development of children aged 0-5 years, including the percentage of children presenting with a developmental concern.",
                      "PHS also publish the ",
                      tags$a("Health in the early years (HEYS) dashboard",href = "https://publichealthscotland.scot/publications/health-in-the-early-years-heys-dashboard/", target = "_blank"),
                      ". This presents data on breastfeeding and early child development, including breakdowns for local areas.",
                      "The Scottish Government regularly gather data on the funded early learning and childcare (ELC) entitlement through the ELC census. This collects information on ELC provisions
                      from services that deliver this entitlement."),
              br(),
              tags$li(tags$b("Education"),
                      "The Scottish Government publishes ",tags$a("school education statistics",href = "https://www.gov.scot/collections/school-education-statistics/", target = "_blank"),
                      " annually. These statistics provide detail on the annual including pupil and teacher characteristics, as well has attainment and qualification 
                      results. This is accompanied by various interactive dashboards that provide breakdowns for local areas."),
              br(),
              tags$li(tags$b("Work"),
                      "The Scottish Government regularly publishes ",
                      tags$a("labour market statistics",href = "https://www.gov.scot/collections/labour-market-statistics/", target = "_blank"),
                      ". This includes Labour Force Survey data relating to employment, unemployment, and economic inactivity trends."),
              br(),
              tags$li(tags$b("Living standards"),
                      "The Scottish Government regularly publish ",tags$a("poverty and income inequality",href = "https://www.gov.scot/collections/poverty-and-income-inequality-statistics/", target = "_blank")," statistics.",
                      "The Scottish Government also regularly publish data on ",tags$a("primary income account and Gross National Income",href = "https://data.gov.scot/primary-income-account/", target = "_blank"),".",
                      "The annual ",tags$a("Scottish Household Survey",href = "https://www.gov.scot/publications/scottish-household-survey-2022-key-findings/pages/5/", target = "_blank")," collects data on household finances.",
                      "The ",tags$a("Scottish House Condition Survey",href = "https://www.gov.scot/collections/scottish-house-condition-survey/", target = "_blank")," collects data on the the physical condition of Scotland’s
                      homes and the experiences of householders."),
              br(),
              tags$li(tags$b("Healthy places"),
                      "The ",tags$a("Scottish Index of Multiple Deprivation",href = "https://simd.scot/#/simd2020/BTTTFTT/7.49077135520893/-4.0132/55.9875/", target = "_blank"),
                      " measures the relative levels of deprivation in specific geographical areas across Scotland. This is based on information collected by the Scottish Government.",
                      "The ",tags$a("Place Standard tool",href = "https://simd.scot/#/simd2020/BTTTFTT/7.49077135520893/-4.0132/55.9875/", target = "_blank"),
                      " was developed by the Place Standard partners, which include the Scottish Government, Public Health Scotland, Architecture and Design Scotland,
                      the Improvement Service and Glasgow City Council. The tool provides a framework for assessing places to inform local planning decisions. The",
                      tags$a("Place and Wellbeing Outcomes",href = "https://www.improvementservice.org.uk/products-and-services/planning-and-place-based-approaches/planning-for-place-programme/place-and-wellbeing-outcomes", target = "_blank"),
                      " were developed alongside the Place Standard tool, with relevant indicators identified to inform against the outcomes. ",
                      tags$a("Understanding Scotland’s Places (USP)",href = "https://www.usp.scot/", target = "_blank"),
                      "helps users to better understand the local areas in which people work and live. Deliberately designed to avoid a simplistic ranking of places as better or worse, USP focuses on the shared characteristics of towns."),
              br(),
              tags$li(tags$b("Impact of ill-health prevention"),
                      "PHS regularly publish ",
                      tags$a("disease prevalence data and statistics",href = "https://publichealthscotland.scot/publications/general-practice-disease-prevalence-data-visualisation/general-practice-disease-prevalence-visualisation-27-june-2023/", target = "_blank"),
                      ". Vaccination is one of the most effective public health interventions to prevent disease and protect against severe disease. PHS’ ",
                      tags$a("Vaccination Surveillance Dashboard",href = "https://scotland.shinyapps.io/phs-vaccination-surveillance/", target = "_blank"),
                      "presents data to monitor trends in vaccination uptake, including equality breakdowns.",
                      "National screening programmes have an important role to play in reducing health inequalities. PHS publish screening statistics for programmes including ",
                      tags$a("bowel",href = "https://publichealthscotland.scot/publications/scottish-bowel-screening-programme-statistics/", target = "_blank"),",",
                      tags$a("breast",href = "https://publichealthscotland.scot/publications/scottish-bowel-screening-programme-statistics/", target = "_blank"),"and ",
                      tags$a("cervical",href = "https://publichealthscotland.scot/publications/scottish-bowel-screening-programme-statistics/", target = "_blank")," screening.",
                      "The ", tags$a("Scottish Health Survey provides",href = "https://www.gov.scot/collections/scottish-health-survey/", target = "_blank"),
                      " a detailed picture of the health of the Scottish population, and is designed to make a major contribution to the monitoring of health in Scotland."),
              br(),
              tags$li(tags$b("Discrimination and racism"),
                      "The Scottish Government’s ",
                      tags$a("Equality Evidence Finder",href = "https://publichealthscotland.scot/publications/scottish-bowel-screening-programme-statistics/", target = "_blank"),
                      " brings together the latest statistics and research for Scotland across different equality characteristics. This includes age, disability, ethnicity, 
                      gender, religion, sexual orientation, socio-economic status, and transgender status."),
              br(),
              tags$li(tags$b("Environmental sustainability and health equity"),
                      "The Scottish Government regularly produces statistics on ",
                      tags$a("greenhouse gas emissions",href = "https://www.gov.scot/publications/scottish-greenhouse-gas-statistics-2022/", target = "_blank"),
                      " and ",
                      tags$a("Scotland's carbon footprint",href = "https://www.gov.scot/publications/scotlands-carbon-footprint-1998-2018/", target = "_blank"),
                      ". The ",
                      tags$a("Scottish Climate Survey",href = "https://www.gov.scot/collections/scottish-climate-survey/", target = "_blank"),
                      "is a nationally representative survey of Scottish adults’ awareness, understanding, and experiences of climate change-related issues. The Scottish Government also produces ",
                      tags$a("energy statistics for Scotland",href = "https://www.gov.scot/collections/quarterly-energy-statistics-scotland/", target = "_blank"),
                      ", which outlines trends in energy usage and energy targets each quarter. ",
                      "The annual ",
                      tags$a("climate change monitoring report",href = "https://www.gov.scot/publications/climate-change-monitoring-report-2024/", target = "_blank"),
                      "is also produced by the Scottish Government, which measures progress against the Scottish Government’s ",
                      tags$a("Scottish Climate Survey",href = "https://www.gov.scot/collections/scottish-climate-survey/", target = "_blank"),
                      tags$a("climate change plan",href = "https://www.gov.scot/publications/securing-green-recovery-path-net-zero-update-climate-change-plan-20182032/", target = "_blank"),
                      ".")
            ), #close ordered list
            br()
  ),#close nav panel
  
  nav_panel("Feedback",
            h3("Feedback"),
            p("The content of the Population Health dashboard will remain under review. We welcome feedback on all aspects of the dashboard including the indicator content and presentation. Please send any feedback to ",
              tags$a("phs.scotpho@phs.scot", href = "mailto:phs.scotpho@phs.scot", target = "_blank")),
            br())
) #close pop health navset

###########################################.
### Health and Wellbeing ----

about_hwb_text <- navset_pill_list(
  widths = c(3, 9),
nav_panel("Overview",
h3("Overview"),
p("The ScotPHO Health and Wellbeing profiles are designed to provide a broad picture of health in Scotland, highlight health and social inequalities and aim
to enable resources to be appropriately targeted to reduce inequalities."),
br()
),
nav_panel("Target audience",
h3("Target audience"),
p("We expect that the following professional groups will find the infmation contained here of particular
interest: public health and health improvement staff; health promotion officers; public health practitioners;
planners and other health professionals within NHS Boards. It will also be of interest to those in government,
local authorities, third sector and academia including planners and policy makers; community planning;
improvement services; researchers and voluntary sector organisations.
Additionally, we hope that a range of national and local organisations will find the profiles useful to
understand local health variations and identify areas in which to target health improvement efforts."),
br()
)
)


###########################################.
### Children and young people ----

about_cyp_text <- navset_pill_list(
  widths = c(3, 9),
  nav_panel("Overview",
  h5("Overview"),
  p("The Scottish Public Health Observatory (ScotPHO) Children and Young People’s Profile presents a wide range of data at national, local authority, NHS board, health & social care partnership and, where available, intermediate zone level.
    These data can be used by a variety of partners across the public and third sectors to highlight inequalities, plan services, target resources effectively and monitor outcomes for children and young
    people at a population level."),
  p("The Children and Young People’s Profile comprises 52 indicators across a wide range of health outcomes and social determinants.
    The indicators within the profile are organised by the eight wellbeing domains, as defined in",
    tags$a("Getting It Right For Every Child (GIRFEC).", href = "https://www.gov.scot/policies/girfec/wellbeing-indicators-shanarri/", target = "_blank"),
    "which is the national approach to improving outcomes for all children and young people.The rights of children and their wellbeing sit at the
    heart of GIRFEC. In recognition that the wellbeing of children and young people is influenced by all of their experiences and everything
    around them, a broad definition of wellbeing has been developed."),
  p("Organisation of the indicators by the SHANARRI domains received overwhelming support during a stakeholder consultation in the
  summer of 2016. In response to this, the SHANARRI approach has been adopted in the profile. In developing the profile it was
  recognised that one indicator may fit into more than one domain.Equally, for some domains, it was difficult to find suitable indicators.
  For presentation within the profile each indicator has been placed into a single wellbeing domain. Users of the profiles may choose
  to use the indicators differently to how they have been presented.Unfortunately, none of the indicators identified for inclusion in the
  profile was a good fit for the ‘respected’ domain."),
  br()
  ),
  nav_panel("Further information",
  h3("Further information"),
  p("For more information on GIRFEC and the wellbeing domains please see: ",
  tags$a("https:://www.gov.scot/Topics/People/Young-People/gettingitright/wellbeing", href = "https:://www.gov.scot/Topics/People/Young-People/gettingitright/wellbeing", target = "_blank")),
  br()
  )
)



###########################################.
### alcohol ----

about_alc_text <- navset_pill_list(
  widths = c(3, 9),
  nav_panel("Overview",
  h3("Overview"),
  p("The Scottish Public Health Observatory (ScotPHO) Alcohol Profile presents a range of data at national, local authority, NHS board, health & social care partnership and, where available, intermediate zone level.
    These data can be used by a variety of partners across the public and third sectors to highlight inequalities, plan services, target resources effectively and monitor outcomes at a population level."),
  br()
  ),
  nav_panel("Further information",
  h3("Futher information"),
  p("Public Health Scotland (PHS) produce an ",
  tags$a("Alcohol consumption and harms dashabord ",href="https://scotland.shinyapps.io/phs-health-achd/", target = "_blank"),
  "which provides further information relating to alcohol."),
  br()
  )
  )

###########################################.
### Physical Activity ----

about_pa_text <- navset_pill_list(
  widths = c(3, 9),
  nav_panel("Overview",
            h3("Overview"),
            p("The Scottish Public Health Observatory (ScotPHO) Physical Activity Profile presents a range of data at national, local authority, NHS board level.
            This dashboard was created in collaboration with PHS colleages and from Edinburgh University 
            The aim of the dashboard is to provide updated information linked to Active Scotland Outcomes Framework"),
            br()
  ),
  nav_panel("Further information",
            h3("Futher information"),
            p("The Scottish Government  ",
              tags$a("Active Scotland Outcomes Framework dashabord ",href="https://scotland.shinyapps.io/sg-active-scotland-outcomes-framework-indicators/", target = "_blank"),
              "which provides further information relating to alcohol."),
            br()
  )
)


###########################################.
### Adult Mental Health ----

about_men_text <-  navset_pill_list(
  widths = c(3, 9),
  nav_panel("Overview",
  h3("Overview"),
  p("The Adult Mental Health Profile is the result of Public Health Scotland's ",
    tags$a("Mental Health Indicators", href = "https://publichealthscotland.scot/our-areas-of-work/health-and-wellbeing/prevention-of-mental-ill-health-and-improved-wellbeing/mental-health-indicators/overview/", target="_blank"),
    "project. "),
  p("The aim of the project is to make relevant data more accessible to local and national users. 
    Better access to timely data will support efforts to improve population mental health, 
    through more effective planning and policies, and more efficient resource allocation. 
    Further information on development of the mental health profile can be found at the link above."),
  p("The mental health indicators include measures of mental health outcomes, as well as of 
    a wide range of interconnected determinants (risk factors and protective factors) of these outcomes. 
    A separate mental health profile for children and young people is available elsewhere on this site. "),
  p("Inequalities in some of the adult mental health indicators have been highlighted in our report ",
    tags$a("Mental health inequalities in Scotland", href = "https://www.scotpho.org.uk/media/2711/mental_health_inequalities_in_scotland_2026.pdf", target = "_blank"),
    ". In this report we examine trends and inequalities between the most and least deprived areas: this highlights that population-wide improvements have often not been shared equally."),
  br()
  ),
  nav_panel("Mental Health Profile for Adults",
  h3("Mental Health Profile for Adults"),
  p("The ",
    tags$a("adult mental health indicator set", href = "https://publichealthscotland.scot/our-areas-of-work/health-and-wellbeing/prevention-of-mental-ill-health-and-improved-wellbeing/mental-health-indicators/adult-mental-health-indicators/", target="_blank"),
    "includes 55 indicators grouped into four high-level \"domains\":"),
  tags$ul(
    tags$li("10 ", tags$b("mental health outcomes")), 
    tags$li("9 ", tags$b("individual-level determinants")), 
    tags$li("11 ", tags$b("community-level determinants")), 
    tags$li("25 ", tags$b("structural-level determinants"))
    ), 
  br(),
  p("Some indicators identified as being important currently have no data, either because a suitable source has not been identified, or a suitable definition has not been developed. These are:"),
  tags$ul(
  tags$li(tags$b("Mental health outcomes:"), " Adult drug use disorders."), 
  tags$li(tags$b("Individual-level determinants:"), " Sleep behaviour, Supportive family unit/relationships, Social media, Spirituality."), 
  tags$li(tags$b("Community-level determinants:"), " Institutional trust."), 
  tags$li(tags$b("Structural-level determinants:"), " Racism, Stigma around mental health, Climate change.")
  ),
  br(),
  p("Adults are defined as individuals aged 16 years and over, unless otherwise stated."),
  br()
  )
  )

###########################################.
### CYP Mental Health ----

about_cmh_text <-  navset_pill_list(
  widths = c(3, 9),
  nav_panel("Overview",
            h3("Overview"),
            p("The Mental Health Profile is the result of Public Health Scotland's ",
              tags$a("Mental Health Indicators", href = "https://publichealthscotland.scot/our-areas-of-work/health-and-wellbeing/prevention-of-mental-ill-health-and-improved-wellbeing/mental-health-indicators/overview/", target="_blank"),
              "project. "),
            p("The aim of the project is to make relevant data more accessible to local and national users. 
    Better access to timely data will support efforts to improve population mental health, 
    through more effective planning and policies, and more efficient resource allocation. 
    Further information on development of the mental health profile can be found at the link above."),
            p("The mental health indicators include measures of mental health outcomes, as well as of 
    a wide range of interconnected determinants (risk factors and protective factors) of these outcomes. 
    A separate mental health profile for adults is available elsewhere on this site. "),
            p("Inequalities in some of the mental health indicators for children and young people have been highlighted in our report ",
              tags$a("Mental health inequalities in Scotland", href = "https://www.scotpho.org.uk/media/2711/mental_health_inequalities_in_scotland_2026.pdf", target = "_blank"),
              ". In this report we examine trends and inequalities between the most and least deprived areas: this highlights that population-wide improvements have often not been shared equally."),
            
            br()
  ),
  nav_panel("Mental Health Profile for Children and Young People",
            h3("Mental Health Profile for Children and Young People"),
            p("The ",
              tags$a("children and young people's mental health indicator set", href = "https://publichealthscotland.scot/our-areas-of-work/health-and-wellbeing/prevention-of-mental-ill-health-and-improved-wellbeing/mental-health-indicators/children-and-young-people-mental-health-indicators/", target="_blank"),
              "includes 70 indicators grouped into six high-level \"domains\":"),
            tags$ul(
            tags$li("11 ", tags$b("mental health outcomes")), 
            tags$li("12 ", tags$b("individual-level determinants")), 
            tags$li("17 ", tags$b("determinants related to family and friends")), 
            tags$li("7 ", tags$b("determinants related to the learning environment")), 
            tags$li("5 ", tags$b("community-level determinants")), 
            tags$li("18 ", tags$b("structural-level determinants"))
            ), 
            p("Some indicators identified as being important currently have no data, either because a suitable source has not been identified, or a suitable definition has not been developed. "),
            p("The indicators cover different periods of childhood, from pre-birth to early adulthood."),
            br()
  )
) 




###########################################.
### Climate----

about_cli_text <- navset_pill_list(
  widths = c(3, 9),
  nav_panel(
    title = "About this profile",
    h3("About this profile"),
    p("The Climate Profile is the home of indicators highlighting how our changing climate is impacting on population health. 
    It contributes towards the PHS climate change and sustainability strategic approach 2023–2026 goal to “Develop our 
    population health surveillance capacity, data and intelligence to understand, measure and monitor the direct and 
    indirect population health and equity impacts of climate change in Scotland”."
      ), 
    
    p("Public Health Scotland (PHS) published the", tags$a("PHS Climate Impact Indicators (CII) Feasibility Report", href = "https://publichealthscotland.scot/publications/phs-climate-impact-indicators-cii-feasibility-report/", target = "_blank"), " in September 2025 which scopes out the foundation 
      for these indicators."
      ),
    
    p("The release of the Climate Profile on ScotPHO coincided with the publication of the associated report ",
     tags$a("‘Heat impacts on health in Scotland: Deaths 2005-2024’", href = "https://publichealthscotland.scot/publications/heat-impacts-on-health-in-scotland/heat-impacts-on-health-in-scotland-28-october-2025/", target = "_blank"), "."),
      
      p("To support stakeholders in identifying at risk groups and areas, there are 5 domains within the profile, each with their 
      own indicators. The first two domains ‘Climate Health Impacts’ and ‘Weather’ are new to ScotPHO. For more information about 
      the new domains, please click on the sections in the left hand menu. The last three domains ‘Attitudes to climate’, ‘Air quality’ 
      and ‘Demography’ contain indicators already existing in other ScotPHO profiles. They have been added to the Climate profile 
      because of their links to Climate. A brief summary of each of the five domains is available below."
        ),
    
    br(),
    accordion(
      open = FALSE,
      accordion_panel(
        title = "Climate Health Impacts",
        p("Provides modelled estimates for the number and rate of deaths attributable to heat, based on PHS’ recent 
        ‘Heat impacts on health in Scotland: Deaths 2005-2024’ publication. It must be noted these indicators are our best estimate for the 
        number of deaths and the rate of deaths per 100,000 population, not the observed number or crude rate.
        Available at Scotland and Health Board Level. Age and Sex breakdowns available at Scotland level.")
        ),
      
      accordion_panel(
        title = "Weather",
        p("To place climate health impacts in context, it is useful to understand the temperature trends around Scotland. 
        We have therefore included two indicators for the mean and maximum summer temperatures. Additionally, we have included 
        an extra indicator of ‘Number of Days at or over 25°C’. Available at Scotland, Health Board, Council Area and Intermediate Zone level."
          )
        ),
      
      accordion_panel(
        title = "Attitudes to climate",
           p("Part of the Population Health profile on ScotPHO, this domain presents two key responses to questions in the Scottish Household Survey 2023 relating to climate change and the environment. The first is the percentage of adults agreeing with the statement 'Climate change is an immediate and urgent problem'. The second is the percentage of adults who 'strongly agree' or 'tend to agree' with the statement 'I understand what actions people like myself should take to help tackle climate change'. Both are available at Scotland and Council Area Level."
             )
           ),
      
      accordion_panel(
           title = "Air quality",
          p("Part of the Population Health profile on ScotPHO, this domain shows the population-weighted annual mean concentrations 
          (µg m-3) of fine particulate matter (PM2.5). Available at Scotland and Local Authority level."
            )
          ),
      
      accordion_panel(
        title = "Demography",
           p("In PHS’ recent ‘Heat impacts on health in Scotland: Deaths 2005-2024’ publication, older people, aged 65 and over were identified as a 
           vulnerable group with a higher rate of deaths attributable to heat than people under 65. To illustrate which regions and 
           small areas have the highest percentage of older people, who are vulnerable to heat, we have included the pre-existing 
           population indicator: Percentage of population aged 65 or over. Available at all geographic breakdowns."
             )
          )
      ),
    br()
    ),
  
  nav_panel("Climate Health Impacts",
            h3("Climate Health Impacts"),
            p("These indicators were revised on 12 May 2026, following an error found in the first release. 
          For details regarding this revision, please see our  ‘Heat impacts on health in Scotland: Deaths 2005-2024’ publication.", class = "text-red"),
            p("The Climate Health Impacts domain includes indicators linked to PHS’ recent",
              tags$a("‘Heat impacts on health in Scotland: Deaths 2005-2024’", href = "https://publichealthscotland.scot/publications/heat-impacts-on-health-in-scotland/heat-impacts-on-health-in-scotland-28-october-2025/", target = "_blank")," publication. They are part of a wider project to develop a full suite for the impacts of Climate on Health, and in the future will include the Health Impacts from cold and flooding. The feasibility of these indicators is explored 
            in the ",
              tags$a("PHS Climate Impact Indicators (CII) Feasibility Report", href = "https://publichealthscotland.scot/publications/phs-climate-impact-indicators-cii-feasibility-report/", target = "_blank"),
            ". At present, there are two ScotPHO Climate indicators from this publication:"),
            tags$ul(
            tags$li("Modelled rate of deaths attributable to heat over the risk increase threshold (20.7°C)"),
            tags$li("Modelled number of deaths attributable to heat over the risk increase threshold (20.7°C)")
            ),
            p("These are calculated using a Distributed Lag Non-linear model and are our best estimate for the number of deaths and the 
              rate of deaths per 100,000 population. 20.7°C has been identified in our publication as the ‘Risk Increase Threshold’, 
              that is ‘the threshold at which the relative risk of death starts to increase significantly (i.e. the lower confidence 
              interval for the relative risk of death is above 1). For detailed methodology, see ‘Health Impacts from Heat: 2005-2024’."),
            br()
  ),
  
  nav_panel(
    title = "Weather",
    h3("Weather"),
    p("To place the Climate health impacts in context, it is useful to understand the temperature trends around Scotland. 
      With the recent publication on the impact of heat on health, we included three associated weather indicators."
      ),
      
    div(
      p("1) Summer mean of highest daily temperature (June to Sept)", style = "font-weight:bold;"),
      p("This indicator looks at the daily maximum temperature by region and calculates the mean over the summer months, from June to September."),
    ),
    
    br(),
    
    div(
      p("2) Summer maximum of highest daily temperature", style = "font-weight:bold;"),
      p("This indicator looks at the daily maximum temperature by region and calculates the maximum temperature observed that summer.")
    ),
    
    br(),
    
    div(
      p("3) Number of days at or above 25°C", style = "font-weight: bold;"),
      p("This third indicator extracts the number of days for a given region that are at or above 25°C. 
        Available at Scotland, Health Board and Intermediate Zone level.")
    ),
    br()
    ),
  
  nav_panel(
    title = "Contact us",
    h3("Contact us"),
    p("We welcome feedback on all aspects of the dashboard including the indicator content and presentation. Please send any feedback to ",
      tags$a("phs.climateanalysis@phs.scot", href = "mailto:phs.climateanalysis@phs.scot")),
    br()
    )
)

##Physical Activity
about_pa_text <- navset_pill_list(
  widths = c(3, 9),
  nav_panel(
    title = "About this profile",
    h3("About this profile"),
    p("The Physical Activity profile, produced in collaboration within the ", 
      tags$a("Physical Activity for Health Research Centre (PAHRC)", href = "https://education-sport.ed.ac.uk/research/centres-groups-networks/physical-activity-for-health", target = "_blank"),
      "at the University of Edinburgh, was developed in alignment with ", 
      tags$a("Scotland’s National Framework on Physical Activity for Health", href = "https://www.gov.scot/publications/physical-activity-health-framework/pages/1/", target = "_blank"),
      ". The indicator domains Active Travel, Active Places & Spaces, Active Places of Learning, Sport and Active Recreation and Overarching Indicators map to the ",
      tags$a("strategic outcome areas of the framework.", href = "https://www.actify.org.uk/scotlandsnationalframework", target = "_blank"),
      "It also monitors uptake of the", tags$a("Chief Medical Officer’s Physical Activity Guidelines", href = "https://www.gov.uk/government/publications/physical-activity-guidelines-uk-chief-medical-officers-report", target = "_blank"),
      "."),
    p("This profile aims to support councils and health boards in understanding 
      how active local adults and children are relative to other areas and the 
      Scotland average. It also seeks to support the use of physical activity data
      in local authority planning and decision making, for example by collating 
      residents’ views on local services and facilities."),
    p("Indicators are available at health board and council level depending on 
      data source. Deprivation splits are available for Scotland, and health boards 
      and councils where available. The  population groups tab contains breakdowns 
      of the indicators for councils and health boards by age group 
      (16-64 and 65+ years), sex, disability status, urban-rural classification 
      and equivalised income. These population group splits aid users in understanding 
      how different groups engage with physical activity and how well local services cater to 
      these groups."),
    p("Indicator data are predominantly sourced from the Scottish Health Survey 
      and the Scottish Household Survey. The data files uploaded to the UK Data 
      Service archives have been used to design the indicators and the breakdowns
      presented. While this allows ScotPHO to report on survey questions unavailable
      through other platforms, such as the ",
      tags$a("Active Scotland Outcomes Framework", href = "https://scotland.shinyapps.io/sg-active-scotland-outcomes-framework-indicators/", target = "_blank"),
      "dashboard, the ",
      tags$a("Scottish Household Survey", href = "https://scotland.shinyapps.io/sg-scottish-household-survey-data-explorer/", target = "_blank"),
      " data explorer or the ",
      tags$a("Scottish Health Survey", href = "https://scotland.shinyapps.io/sg-scottish-health-survey/", target = "_blank"),
      " dashboard, the data may not be available in as timely a manner as other publications affiliated with these surveys.")
  ) #close nav panel
) #close nav pill list


###########################################.
### SHI/Long term monitoring national profile ----

about_shi_text <- 
  #navset_pill_list(
  nav_panel(h4("About"),
            p("Responsibility for long-term monitoring of health inequalities in Scotland by area deprivation has moved from the Scottish Government to ",
            tags$a("Public Health Scotland (PHS)", href = "https://publichealthscotland.scot/", target = "_blank"),
            ". The ",
            tags$a("most recent Scottish Government report", href = "https://www.gov.scot/collections/long-term-monitoring-of-health-inequalities/", target = "_blank"),
            " was published in 2023 and included data to 2021. Public Health Scotland are developing this dashboard and reporting framework to replace the previous reporting arrangements. 
            An ",
            #update this link when we know url of interim report on phs website
            tags$a("interim report", href = "https://publichealthscotland.scot/publications/long-term-monitoring-of-health-inequalities-in-scotland-by-area-deprivation/long-term-monitoring-of-health-inequalities-in-scotland-by-area-deprivation/", target = "_blank"),
            " drawing on existing ScotPHO indicators data within this profile was used to provide evidence on health inequalities in Scotland by area deprivation to support ongoing action to reduce health inequalities.")
  )
#)


#############################################.
# NHS Board Population health indicators ----
# (formerly Health board monitoring indicators) 
#############################################.


about_hbm_text <- navset_pill_list(
  widths = c(3, 9),

  nav_panel("Purpose of the NHS board population health indicators",
            h3("Purpose of the NHS board population health indicators"),
            p("The indicators are designed to support NHS boards in embedding a population health approach within their strategic planning, decision-making and governance arrangements."),

            p("They provide a consistent basis for understanding population health needs, outcomes and inequalities, monitoring change over time, and identifying areas that may require further investigation or action."),

            p("The indicators are intended to support boards in strengthening their focus on prevention, informing priorities and service planning, and contributing to the ambitions of Scotland's Population Health Framework."),

            p("The indicator set should be used alongside existing local intelligence, governance and performance monitoring arrangements, recognising that improving population health requires action across NHS boards, local authorities and wider partners."),
            br()
  ),

  nav_panel("How to access the data",
            h3("How to access the data"),
            p("A complete list of the indicators, including details of their purpose and the decisions they can inform, is included in", 
             tags$a("this Excel Workbook ",href = "https://www.scotpho.org.uk/media/2722/nhs-board-population-health-indicators-december-2026.xlsx"),
            " (on the Indicator list tab).",
            "The majority of the indicators have data available in the public domain, and have been included in this profile.
              For a small number of indicators, the data is available to Boards through other sources, which are detailed in the workbook."),
            p("Data on the ScotPHO Online Profiles Tool is updated annually. Where more regular updates are available, users may wish to access these through the published sources."),
            br()),
  
  
  nav_panel("Understanding the indicators",
            h3("Understanding the indicators"),
            p("The indicators are classified by what they measure (see the Indicators list and Definitions tabs for details):"),
            p("Health profiling indicators provide a broad picture of population health, including ",
              tags$b("health outcomes")," and ",tags$b("risk factors/determinants"),
              ".They help users understand population needs, trends and inequalities, and the wider context in which NHS Boards operate.
              The outcomes they describe are shaped by many factors, largely beyond the direct control of NHS Boards."),
            p(tags$b("Programme performance"), "  indicators relate to outcomes that NHS Board activity may influence more directly, 
              such as access to and uptake of services. They can help users consider whether services are reaching the intended populations
              and whether relevant outcomes are moving in the desired direction. A change in a programme monitoring indicator does not, on its 
              own, show that NHS Board activity caused the change. Other evidence is needed to understand why a trend has occurred and what may 
              have contributed to it."),
            
            # tags$ol(
            #   tags$li(tags$b("Health profiling")," indicators, that provide a broad picture of population health. They help users understand population needs, trends and inequalities, and the wider context in which NHS Boards operate. The outcomes they describe are shaped by many factors, largely beyond the direct control of NHS Boards"),
            #   tags$li(tags$b("Programme monitoring")," indicators relate to outcomes that NHS Board activity may influence more directly, such as access to and uptake of services. They can help users consider whether services are reaching the intended populations and whether relevant outcomes are moving in the desired direction.",
            #           tags$b(" A change in a programme monitoring indicator does not, on its own, show that NHS Board activity caused the change."),
            #           "Other evidence is needed to understand why a trend has occurred and what may have contributed to it.")),

            br()
  ),
  nav_panel("How to use the dashboard",
            h3("How to use the dashboard"),
            p("Use the dashboard to explore patterns in population health and consider what they may mean for local priorities, planning and prevention. You can use it to:"),
            tags$ol(
              tags$li("examine how relevant health determinants or outcomes are changing over time;"),
              tags$li("compare patterns between areas and population groups;"),
              tags$li("identify emerging needs and inequalities;"),
              tags$li("identify outcomes that may require further attention; and"),
              tags$li("inform discussions about priorities, services and preventive action.")),
            br(),
            p("When interpreting the findings, consider the wider social, economic and service context. ",
              tags$b("Use the dashboard as a starting point for discussion and further investigation, "),
              "alongside local intelligence, service data, programme data, research and engagement with communities."),
            br()),



  nav_panel("Feedback and contact",
            h3("Feedback and contact"),
            p("The indicators will remain under review to ensure they remain useful and relevant. We welcome feedback on all aspects of the profile including the indicator content and presentation, to help inform future updates. 
              Please send any feedback to ",tags$a("phs.scotpho@phs.scot", href = "mailto:phs.scotpho@phs.scot", target = "_blank")),
            br())
) #close hbm navset



  
  