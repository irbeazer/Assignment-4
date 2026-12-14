
# Libraries ---------------------------------------------------------------

library(shiny)
library(bslib)
library(bsicons)
library(tidyverse)
library(scales)
library(survey)
options(survey.lonely.psu = "adjust")
# load data
source('load_data.R')

# Variables and stuff -----------------------------------------------------
age.min <- min(dat$RIDAGEYR)
age.max <- max(dat$RIDAGEYR)
## Page 1 ----
app.overview <- list(
  h4('Project', class = 'section-heading'),
  p(
    'This app allows users to explore potential relationships between various demographics and dietary supplement use.'
  ),
  h4('Data', class = 'section-heading'),
  p('The data used in this project comes from the August 2021-August 2023 cycle of the ',
    a('National Health and Nutrition Examination Survey (NHANES).',
      href = 'https://www.cdc.gov/nchs/nhanes/index.html',
      target = '_blank'),
    br(),
    'The NHANES is a survey conducted in two-year cycles throughout the 50 states and Washington D.C. that uses complex multistage probability sampling to represent the general, non-institutionalized United States population. NHANES oversamples certain population subgroups to increase the reliability and precision of health status indicator estimates for these particular subgroups. The survey consists of two portions: an interview, including demographic, socioeconomic, dietary, and health-related questions, and a physical examination, including medical, dental, and physiological measurements and laboratory tests. Survey information includes data on the prevalence of multiple diseases as well as associated risk factors and exposures. The survey was administered to either participants or their proxies. Screeners interviewed participants who were 16 years or older and emancipated minors. For participants who were under the age of 16 years old and for those who could not answer the survey questions, an adult proxy answered on their behalf. Participation in the NHANES was by invitation only.',
    br(),
    br(),
    'The two datasets used for this project are:'
  ),
  tags$ul(
    tags$li('Demographic Variables and Sample Weights'),
    tags$li('Dietary Supplement Use 30-Day - Total Dietary Supplements')
  )
)

gender.plot <- ggplot(dat, aes(x = RIAGENDR, weight = WTINT2YR))+
  geom_bar(aes(y = after_stat(count/sum(count)),  fill = RIAGENDR),
           color = 'black') +
  theme_classic() +
  scale_fill_manual(values = c('Male' = 'lightblue', 'Female' = 'pink')) +
  scale_y_continuous(labels = percent_format())+
  labs(
    title = 'Gender Distribution',
    y = 'Proportion'
  ) +
  theme(legend.position = 'none')

age.plot <- function(fill_color) {
  ggplot(dat, aes(RIDAGEYR, weight = WTINT2YR)) +
    geom_density(colour = 'black', fill = fill_color) +
  theme_classic() +
  labs(
    title = 'Age Distribution',
    y = 'Density'
  )
}

supp.plot <- ggplot(dat, aes(DSD010, fill = DSD010, weight = WTINT2YR)) +
  geom_bar(aes(y = after_stat(count/sum(count))),
           color = 'black')+
  theme_classic() +
  theme(legend.position = 'none') +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = 'Supplement Use',
    y = 'Proportion'
  )

ethn.plot <- ggplot(dat, aes(RIDRETH3, fill = RIDRETH3, weight = WTINT2YR)) +
  geom_bar(aes(y = after_stat(count/sum(count))),
           color = 'black') +
  theme_classic() +
  theme(legend.position = 'none') +
  scale_fill_brewer(palette = 'Set2') +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = 'Race/Ethnicity',
    y = 'Proportion',
    x = 'Race and Hispanic Origin'
  ) +
  coord_flip()
## Page 2 ----

## Page 3 ----
# Nutrient Information
nutrient_info <- list(
  
  # Vitamin D
  "Vitamin D" = list(
    
    overview = tagList(
      p("Vitamin D is a fat-soluble vitamin that we can get 
        through sunlight exposure, certain foods and supplements.
        The two main forms of vitamin D found in supplements are 
        vitamin D2 and D3."),
      h4("Food Sources"),
      p("Fatty fish, egg yolks, fortified milk and cereals.")
    ),
    
    benefits = tags$ul(
      tags$li("Promotes calcium absorption."),
      tags$li("Helps build and maintain strong, healthy bones."),
      tags$li("Supports muscle and nerve function."),
      tags$li("Supports proper immune system function.")
    ),
    
    intake = data.frame(
      "Age Group" = c(
        "Birth to 12 months",
        "1-70 years",
        "71 years and older",
        "Pregnancy and Breastfeeding"
      ),
      "Daily Intake" = c(
        "10 mcg (400 IU)",
        "15 mcg (600 IU)",
        "20 mcg (800 IU)",
        "15 mcg (600 IU)"
      ),
      check.names = FALSE
    ),
    
    risks = tagList(
      h4("Deficiency"),
      p("Not getting enough vitamin D can cause bones to become 
        weak and soft, leading to rickets in children and 
        osteomalacia in adults."),
      
      h4("Excessive Intake"),
      p("Too much vitamin D can lead to high levels of calcium 
        in the blood, which may cause nausea, muscle weakness 
        and kidney stones."),
      
      h4("Adult Upper Limit"),
      p("100 mcg (4,000 IU) a day.")
    ),
    
    references = tagList(
      p("To learn more about vitamin D, visit the following 
        resources from the NIH Office of Dietary Supplements:"),
      tags$a(
        "Consumer Fact Sheet",
        href = "https://ods.od.nih.gov/factsheets/VitaminD-Consumer/",
        target = "_blank"
      ),
      tags$br(),
      tags$a(
        "Health Professional Fact Sheet",
        href = "https://ods.od.nih.gov/factsheets/VitaminD-HealthProfessional/",
        target = "_blank"
      )
    )
  ),
  
  # Vitamin C
  "Vitamin C" = list(
    
    overview = tagList(
      p("Vitamin C is a water-soluble vitamin that plays an 
        important role in our growth, development and overall 
        health. Our bodies cannot produce vitamin C, so we 
        need to get it through food or supplements."),
      h4("Food Sources"),
      p("Citrus fruits such as oranges and grapefruits, 
        strawberries, bell peppers, broccoli and tomatoes.")
    ),
    
    benefits = tags$ul(
      tags$li("Helps the body produce collagen, which is 
              important for healthy skin and wound healing."),
      tags$li("Acts as an antioxidant, helping protect our 
              cells from damage."),
      tags$li("Helps the body absorb iron from plant-based foods."),
      tags$li("Supports proper immune system function.")
    ),
    
    intake = data.frame(
      "Age Group" = c(
        "Birth to 6 months",
        "7-12 months",
        "1-3 years",
        "4-8 years",
        "9-13 years",
        "14-18 years (Male)",
        "14-18 years (Female)",
        "Adults (Male)",
        "Adults (Female)",
        "Pregnancy (Adults)",
        "Breastfeeding (Adults)"
      ),
      "Daily Intake" = c(
        "40 mg",
        "50 mg",
        "15 mg",
        "25 mg",
        "45 mg",
        "75 mg",
        "65 mg",
        "90 mg",
        "75 mg",
        "85 mg",
        "120 mg"
      ),
      check.names = FALSE
    ),
    
    intake_note = p("People who smoke need an additional 
                    35 mg of vitamin C a day."),
    
    risks = tagList(
      h4("Deficiency"),
      p("Not getting enough vitamin C over time can lead to 
        scurvy, which can cause fatigue, bleeding gums and 
        poor wound healing."),
      
      h4("Excessive Intake"),
      p("Too much vitamin C can cause nausea, diarrhea and 
        stomach cramps."),
      
      h4("Adult Upper Limit"),
      p("2,000 mg a day.")
    ),
    
    references = tagList(
      p("To learn more about vitamin C, visit the following 
        resources from the NIH Office of Dietary Supplements:"),
      tags$a(
        "Consumer Fact Sheet",
        href = "https://ods.od.nih.gov/factsheets/VitaminC-Consumer/",
        target = "_blank"
      ),
      tags$br(),
      tags$a(
        "Health Professional Fact Sheet",
        href = "https://ods.od.nih.gov/factsheets/VitaminC-HealthProfessional/",
        target = "_blank"
      )
    )
  ),
  
  # Vitamin B12
  "Vitamin B12" = list(
    
    overview = tagList(
      p("Vitamin B12 is a water-soluble vitamin that plays 
        an important role in keeping our blood and nerve cells 
        healthy. It is naturally found in animal-based foods, 
        but we can also get it through fortified foods and supplements."),
      
      h4("Food Sources"),
      p("Fish, meat, eggs, milk, other dairy products
      and fortified breakfast cereals.")
    ),
    
    benefits = tags$ul(
      tags$li("Supports the production of red blood cells."),
      tags$li("Helps maintain proper nerve function."),
      tags$li("Plays a role in the production of DNA."),
      tags$li("Helps prevent megaloblastic anemia.")
    ),
    
    intake = data.frame(
      "Age Group" = c(
        "Birth to 6 months",
        "7-12 months",
        "1-3 years",
        "4-8 years",
        "9-13 years",
        "14 years and older",
        "Pregnancy",
        "Breastfeeding"
      ),
      "Daily Intake" = c(
        "0.4 mcg",
        "0.5 mcg",
        "0.9 mcg",
        "1.2 mcg",
        "1.8 mcg",
        "2.4 mcg",
        "2.6 mcg",
        "2.8 mcg"
      ),
      check.names = FALSE
    ),
    
    intake_note = p("People who follow a vegan diet may
                  need to include fortified foods or 
                  supplements to meet their vitamin B12 
                    needs."),
    
    risks = tagList(
      h4("Deficiency"),
      p("Not getting enough vitamin B12 can lead to anemia,
      fatigue, muscle weakness, and numbness or tingling
      in the hands and feet."),
      
      h4("Excessive Intake"),
      p("Vitamin B12 is generally considered safe, even in 
        large amounts, as it has a low risk of causing harmful 
        effects."),
      
      h4("Adult Upper Limit"),
      p("There is currently no established upper intake limit for 
        vitamin B12.")
    ),
    
    references = tagList(
      p("To learn more about vitamin B12, visit the following
      resources from the NIH Office of Dietary Supplements:"),
      tags$a(
        "Consumer Fact Sheet",
        href = "https://ods.od.nih.gov/factsheets/VitaminB12-Consumer/",
        target = "_blank"
      ),
      tags$br(),
      tags$a(
        "Health Professional Fact Sheet",
        href = "https://ods.od.nih.gov/factsheets/VitaminB12-HealthProfessional/",
        target = "_blank"
      )
    )
  ),
  # Iron
  "Iron" = list(
    
    overview = tagList(
      p("Iron is an essential mineral that our bodies 
        need for proper growth and development. There 
        are two forms of iron found in food: heme iron, 
        which is found in animal-based foods, and nonheme 
        iron, which is found in both plant-based and 
        animal-based foods."),
      
      h4("Food Sources"),
      p("Red meat, poultry, seafood, spinach, beans,
      lentils and iron-fortified cereals.")
    ),
    
    benefits = tags$ul(
      tags$li("Helps the body produce hemoglobin, a protein
              found in red blood cells."),
      tags$li("Helps carry oxygen throughout the body."),
      tags$li("Supports healthy growth and development."),
      tags$li("Plays a role in the production of certain
            hormones.")
    ),
    
    intake = data.frame(
      "Age Group" = c(
        "Birth to 6 months",
        "7-12 months",
        "1-3 years",
        "4-8 years",
        "9-13 years",
        "14-18 years (Male)",
        "14-18 years (Female)",
        "19-50 years (Male)",
        "19-50 years (Female)",
        "51 years and older",
        "Pregnancy",
        "Breastfeeding (Teens)",
        "Breastfeeding (Adults)"
      ),
      "Daily Intake" = c(
        "0.27 mg",
        "11 mg",
        "7 mg",
        "10 mg",
        "8 mg",
        "11 mg",
        "15 mg",
        "8 mg",
        "18 mg",
        "8 mg",
        "27 mg",
        "10 mg",
        "9 mg"
      ),
      check.names = FALSE
    ),
    
    intake_note = p("Our bodies absorb heme iron more 
                    easily than nonheme iron. Because 
                    of this, people who follow a 
                    vegetarian diet may need nearly 
                    twice as much iron in their diet. 
                    Eating foods rich in vitamin C can 
                    also help our bodies absorb more 
                    iron from plant-based foods."),
    
    risks = tagList(
      h4("Deficiency"),
      p("Not getting enough iron can eventually lead to
      iron deficiency anemia, which may cause fatigue,
      weakness and trouble concentrating."),
      
      h4("Excessive Intake"),
      p("Too much iron can cause nausea, constipation and
      stomach pain. Extremely high amounts of iron can
      also damage organs."),
      
      h4("Adult Upper Limit"),
      p("45 mg a day.")
    ),
    
    references = tagList(
      p("To learn more about iron, visit the following
      resources from the NIH Office of Dietary Supplements:"),
      tags$a(
        "Consumer Fact Sheet",
        href = "https://ods.od.nih.gov/factsheets/Iron-Consumer/",
        target = "_blank"
      ),
      tags$br(),
      tags$a(
        "Health Professional Fact Sheet",
        href = "https://ods.od.nih.gov/factsheets/Iron-HealthProfessional/",
        target = "_blank"
      )
    )
  ),
  # Magnesium
  "Magnesium" = list(
    overview = tagList(
      p("Magnesium is an essential mineral that our bodies
        need to function properly. It is involved in over
        300 enzyme reactions and plays an important role
        in energy production, muscle and nerve function
        and bone health."),
      h4("Food Sources"),
      p("Leafy green vegetables such as spinach, nuts,
        seeds, beans, whole grains and fortified cereals.")
    ),
    
    benefits = tags$ul(
      tags$li("Helps our bodies produce energy."),
      tags$li("Supports proper muscle and nerve function."),
      tags$li("Helps regulate blood sugar and blood pressure."),
      tags$li("Helps build and maintain healthy bones.")
    ),
    
    intake = data.frame(
      "Age Group" = c(
        "Birth to 6 months",
        "7-12 months",
        "1-3 years",
        "4-8 years",
        "9-13 years",
        "14-18 years (Male)",
        "14-18 years (Female)",
        "Adults (Male)",
        "Adults (Female)",
        "Pregnancy (Teens)",
        "Pregnancy (Adults)",
        "Breastfeeding (Teens)",
        "Breastfeeding (Adults)"
      ),
      "Daily Intake" = c(
        "30 mg",
        "75 mg",
        "80 mg",
        "130 mg",
        "240 mg",
        "410 mg",
        "360 mg",
        "400-420 mg",
        "310-320 mg",
        "400 mg",
        "350-360 mg",
        "360 mg",
        "310-320 mg"
      ),
      check.names = FALSE
    ),
    
    intake_note = p("The recommended daily intake includes
                    magnesium from both food and supplements."),
    
    risks = tagList(
      h4("Deficiency"),
      p("Not getting enough magnesium can cause fatigue,
        weakness, nausea and loss of appetite. In more
        severe cases, it can also cause muscle cramps,
        numbness and irregular heart rhythms."),
      
      h4("Excessive Intake"),
      p("Too much magnesium from supplements or medications
        can cause diarrhea, nausea and stomach cramps.
        Extremely high amounts can also affect our heart
        function."),
      
      h4("Adult Upper Limit"),
      p("350 mg a day. Unlike some other nutrients, this
        limit only applies to magnesium from supplements
        and medications, not magnesium found in food.")
    ),
    
    
    references = tagList(
      p("To learn more about magnesium, visit the following
        resources from the NIH Office of Dietary Supplements:"),
      tags$a(
        "Consumer Fact Sheet",
        href = "https://ods.od.nih.gov/factsheets/Magnesium-Consumer/",
        target = "_blank"
      ),
      tags$br(),
      tags$a(
        "Health Professional Fact Sheet",
        href = "https://ods.od.nih.gov/factsheets/Magnesium-HealthProfessional/",
        target = "_blank"
      )
    )
  )
)

# App color palettes
app_palettes <- list(
    "Pastel" = c("palevioletred", "mistyrose", "lavender", "lightcyan"),
    "Blush" = c("palevioletred", "mistyrose", "lightpink", "lavenderblush"),
    "Ocean" = c("steelblue", "lightblue", "aliceblue", "paleturquoise"),
    "Lavender" = c("mediumpurple", "lavender", "thistle", "plum"),
    "Sage" = c("seagreen", "honeydew", "palegreen", "lightyellow"),
    "Peach" = c("coral", "peachpuff", "antiquewhite", "mistyrose"),
    "Sorbet" = c("lightblue", "lightcoral", "palegreen", "lavender"),
    "Bold" = c("firebrick", "tomato", "gold", "royalblue"),
    "Rainbow" = c("red", "orange", "gold", "limegreen",
                  "deepskyblue", "indigo", "violet"),
    "Black & White" = c("black", "white", "gainsboro", "lightgray")
  )

# Define UI for application -----------------------------------------------
ui <- page_sidebar(
  title = fluidRow(
    style = "width: 100%; align-items: center;",
    column(2),
    column(8,
    div("NHANES Supplement Explorer", 
              style = "text-align: center;
              font-size: 24px; font-weight: bold;")),
    column(2,
           div(style = "text-align: right;",
               popover(
                 bs_icon("palette", size = "2em",
                         style = "color: var(--bs-primary);"),
                 radioButtons("app_palette", "App Color Theme",
                              choices = names(app_palettes),
                              selected = "Pastel")
               )))
  ),
  theme = bs_theme(
    version = 5,
    bg = "white",
    fg = "black",
    primary = "palevioletred"
  ),
  
  tags$head(
    tags$link(rel = "stylesheet",
              type = "text/css",
              href = "styles.css")
  ),
  uiOutput("palette_style"),
  
  # Navigation sidebar
  sidebar = sidebar(
    title = "Main Navigation",
    open = TRUE,
    collapsible = TRUE,
    
    navset_pill_list(
      id = "main_nav",
      widths = c(12, 1),
      
      nav_panel(
        "Overview",
        value = "home"
      ),
      
      nav_panel(
        "Data Exploration",
        value = "explore"
      ),
      
      nav_panel(
        "Learn",
        value = "learn"
      )
    )
  ),
  
  # main content
  navset_hidden(
    id = 'main_content',
    
    nav_panel(
      'Overview',
      value = 'home',
      layout_columns(
        col_widths = c(5, 7),
## Page 1 ----
        card(
          card_header('Overview', class = "palette-header"),
          card_body(
            app.overview
          )
        ),
# right panel
        card(
          card_header('Who is Taking Supplements?',
                      class = "palette-header"),
          # top bar
          layout_columns(
            col_widths = c(6, 6),
            div(
              value_box(
                title = 'Total # of Participants',
                textOutput('total_n'),
                showcase = bs_icon('people'),
                theme = value_box_theme(bg = "transparent", fg = "black"),
                class = "palette-box-one"
              )
            ),
            div(
              value_box(
                title = 'Mean Age',
                textOutput('static_age'),
                showcase = bs_icon('cake2'),
                theme = value_box_theme(bg = "transparent", fg = "black"),
                class = "palette-box-two"
              )
            )
          ),
          # plots
          layout_columns(
            col_widths = c(6, 6),
            
            div(plotOutput('gender'),
                plotOutput('age')
                ),
            
            div(plotOutput('supp'),
                plotOutput('ethnic'))
            
           )
        )
      )
    ),
## Page 2 ----    
    nav_panel(
      'data',
      value = 'explore',
      h2('Explore the Data'),
      fluidRow(
        
        #Left section
        column(3,
               # Demographic filters
               card(
                 card_header("Demographic Filters",
                             class = "palette-header"),
                 card_body(
                   gap = "6px",
                   sliderInput(
                     "age.filter",
                     label = "Age (years)",
                     min = age.min,
                     max = age.max,
                     value = c(age.min, age.max)
                   ),
                   selectInput(
                     "gender.filter", label = "Gender",
                     choices = c("No Filter", levels(dat$RIAGENDR))
                   ),
                   selectInput(
                     "ethn.filter", label = "Race/Ethnicity",
                     choices = c("No Filter", levels(dat$RIDRETH3))
                   ),
                   selectInput(
                     "edu.filter", label = "Education Level",
                     choices = c("No Filter", levels(dat$DMDEDUC2))
                   ),
                   selectInput(
                     "mart.filter", label = "Marital Status",
                     choices = c("No Filter", levels(dat$DMDMARTZ))
                   ),
                   
                   hr(style = "margin: 8px 0;"),
                   
                   selectInput(
                     "x.axis", label = "Compare by",
                     choices = c(
                       "Gender" = "RIAGENDR",
                       "Age" = "RIDAGEYR",
                       "Race/Ethnicity" = "RIDRETH3",
                       "Education" = "DMDEDUC2",
                       "Marital Status" = "DMDMARTZ",
                       "Pregnancy Status" = "RIDEXPRG"
                     )
                   ),
                   actionButton("reset_filter", "Reset")
                 )
               ),
               
               # Supplement analysis
               card(
                 card_header("Supplement Analysis",
                             class = "palette-header"),
                 card_body(gap = "6px",
                           uiOutput("supplement_controls"),
                   actionButton("reset_supplements", "Reset"))
               )
        ),
        
        #Right Section
        column(9,
               #Analysis tabs
                tabsetPanel(
                  id = "analysis_type",
                  tabPanel("Supplement Use", value = "use"),
                  tabPanel("Usage Patterns", value = "count"),
                  tabPanel("Nutrient Intake", value = "nutrients"),
                  selected = "use"
                ),
               
               br(),
               
               #Population summary
               fluidRow(
                 column(4,
                        value_box(
                          title = "Survey Participants",
                          value = textOutput("participants"),
                          theme = value_box_theme(bg = "transparent",
                                                  fg = "black"),
                          class = "palette-box-one",
                          height = "140px"
                        )
                 ),
                 column(4,
                        value_box(
                          title = "Population Represented",
                          value = textOutput("population"),
                          theme = value_box_theme(bg = "transparent",
                                                  fg = "black"),
                          class = "palette-box-two",
                          height = "140px"
                        )
                 ),
                 column(4,
                        value_box(
                          title = "Mean Age",
                          value = textOutput("mean_age"),
                          theme = value_box_theme(bg = "transparent",
                                                  fg = "black"),
                          class = "palette-box-three",
                          height = "140px"
                        )
                 )
               ),
               hr(style = "margin: 12px 0;"),
               
               #Visualization
               fluidRow(
                 column(9,
                        h4(textOutput("plot_title"), align = "center"),
                        p(textOutput("plot_description"),
                          style = "text-align: center; font-size: 14px; 
                          color: dimgray;"),
                        plotOutput("main_plot")
                 ),
                 column(3,
                        card(
                          card_header("Chart Options",
                                      class = "palette-header"),
                          card_body(
                            gap = "6px",
                            uiOutput("chart_controls"),
                            selectInput("color.palette", "Chart Color",
                                        choices = c("Pink" = "pink",
                                                    "Blue" = "lightblue",
                                                    "Purple" = "plum",
                                                    "Green" = "palegreen",
                                                    "Orange" = "peachpuff",
                                                    "Yellow" = "khaki",
                                                    "Gray" = "lightgrey",
                                                    "Royal Blue" = "royalblue",
                                                    "Red" = "tomato",
                                                    "Violet" = "violet"
                                                    )),
                            actionButton("reset_chart", "Reset")
                          )
                        ))
                ),
               
               #Results
               tableOutput("summary_table")
        )
      )
    ),
## Page 3 ----    
    nav_panel(
      'Learn',
      value = 'learn',
      h2("Learn About the Nutrients", align = "center"),
      selectInput(
        "nutrient",
        "Select a vitamin or mineral:",
        choices = sort(names(nutrient_info)),
        width = "100%"
      ),
      
      h2(textOutput("nutrient_name"), align = "center"),
      
      # First row
      layout_columns(
        col_widths = c(6, 6),
               card(
                 card_header("Overview & Uses",
                             class = "palette-header"),
                 card_body(uiOutput("overview"))
      ),
        
               card(
                 card_header("Benefits",
                             class = "palette-header"),
                 card_body(uiOutput("benefits"))
              )
      ),
      
      # Second row
      layout_columns(
       col_widths = c(6, 6),
               card(
                 card_header("Recommended Intake",
                             class = "palette-header"),
                 card_body(
                   tableOutput("intake"),
                   uiOutput("intake_note")
               )
        ),

               card(
                 card_header("Risks & Side Effects",
                             class = "palette-header"),
                 card_body(uiOutput("risks"))
               )
      ),
      
      # References
      h3("Research & References"),
      uiOutput("references"),
      
      # Navigation button
      div(
        align = "right",
        actionButton("explore_nutrient", "Explore the Data")
      )
    )
  )
)

# Define server logic -----------------------------------------------------
server <- function(input, output, session) {
  # App color theme
  selected_palette <- reactive({
    app_palettes[[input$app_palette]]
  })
  observe({
    session$setCurrentTheme(
      bs_theme(
        version = 5,
        bg = "white",
        fg = "black",
        primary = selected_palette()[1]
      )
    )
  })
  
  # App palette styling
  output$palette_style <- renderUI({
    req(input$app_palette)
    tags$style(paste0(
      ".palette-header { background-color: ",
      if (input$app_palette == "Rainbow") "deepskyblue" else selected_palette()[2], "; }
     .palette-box-one { background-color: ", selected_palette()[2], " !important; }
     .palette-box-two { background-color: ", selected_palette()[3], " !important; }
     .palette-box-three { background-color: ", selected_palette()[4], " !important; }"
    ))
  })
  
  # Match graph color to app theme
  observeEvent(input$app_palette, {
    updateSelectInput(session, "color.palette",
                      selected = switch(input$app_palette,
                                        "Pastel" = "pink",
                                        "Blush" = "pink",
                                        "Ocean" = "lightblue",
                                        "Lavender" = "plum",
                                        "Sage" = "palegreen",
                                        "Peach" = "peachpuff",
                                        "Sorbet" = "khaki",
                                        "Bold" = "royalblue",
                                        "Rainbow" = "violet",
                                        "Black & White" = "lightgrey"))
  })
  
  #Navigation
  observe({
    nav_select(
      id = "main_content",
      selected = input$main_nav
    )
  })
## Page 1 plots ---- 
  # data for cards
  output$total_n <- renderText(n_distinct(dat$SEQN))
  output$static_age <- renderText({
    static_design <- svydesign(ids = ~SDMVPSU,
                                strata = ~SDMVSTRA,
                                weights = ~WTINT2YR,
                                nest = TRUE,
                                data = dat)
    
    paste(svymean(~RIDAGEYR, design = static_design, na.rm = TRUE)%>%
      round(1), 'years')
          })
  # plots
  output$gender <- renderPlot(gender.plot)
  
  output$age <- renderPlot({
    age.plot(selected_palette()[2])
  })
  
  output$supp <- renderPlot({
    supp.plot +
      scale_fill_manual(values = c("Yes" = selected_palette()[1],
                                   "No" = selected_palette()[3]))
  })
  
  output$ethnic <- renderPlot(ethn.plot)

## Page 2 ----
  # Chart type controls
  output$chart_controls <- renderUI({
    if (input$x.axis == "RIDAGEYR") {
      selectInput("chart.type", "Chart Type",
                  choices = c("Scatter Plot", "Line Plot"))
    } else if (input$x.axis %in% c("RIAGENDR", "RIDEXPRG")) {
      selectInput("chart.type", "Chart Type",
                  choices = c("Bar Chart", "Horizontal Bar Chart"))
    } else {
      selectInput("chart.type", "Chart Type",
                  choices = c("Bar Chart", "Horizontal Bar Chart",
                              "Point Plot"))
    }
  })
  
  # Reset chart options
  observeEvent(input$reset_chart, {
    updateSelectInput(session, "color.palette",
                      selected =  switch(input$app_palette,
                                         "Pastel" = "pink",
                                         "Blush" = "pink",
                                         "Ocean" = "lightblue",
                                         "Lavender" = "plum",
                                         "Sage" = "palegreen",
                                         "Peach" = "peachpuff",
                                         "Sorbet" = "khaki",
                                         "Bold" = "tomato",
                                         "Rainbow" = "violet",
                                         "Black & White" = "lightgrey"))
    if (input$x.axis == "RIDAGEYR") {
      updateSelectInput(session, "chart.type",
                        selected = "Scatter Plot")
    } else {
      updateSelectInput(session, "chart.type",
                        selected = "Bar Chart")
    }
  })
  
  # Supplement Analysis controls
  output$supplement_controls <- renderUI({
    if (input$analysis_type == "use") {
      tagList(
        selectInput("use.measure", "Supplement Use",
                    choices = c("All Participants", "Supplement Users", 
                                "Non-users"))
      )
    } else if (input$analysis_type == "count") {
      tagList(
        tags$div(style = "display: none;",
                 selectInput("y.axis", "Supplement",
                             choices = c("Number of Supplements" 
                                         = "DSDCOUNT"))),
        selectInput("population.filter", "Population",
                    choices = c("All Participants", "Supplement Users"))
      )
    } else {
      tagList(
        selectInput("y.axis", "Nutrient", choices = c(
          "Lycopene" = "DSQTLYCO",
          "Lutein + Zeaxanthin" = "DSQTLZ",
          "Thiamin (Vit B1)" = "DSQTVB1",
          "Riboflavin (Vit B2)" = "DSQTVB2",
          "Niacin" = "DSQTNIAC",
          "Vitamin B6" = "DSQTVB6",
          "Folic Acid" = "DSQTFA",
          "Choline" = "DSQTCHL",
          "Vitamin B12" = "DSQTVB12",
          "Vitamin C" = "DSQTVC",
          "Vitamin K" = "DSQTVK",
          "Vitamin D (D2 + D3)" = "DSQTVD",
          "Calcium" = "DSQTCALC",
          "Phosphorus" = "DSQTPHOS",
          "Magnesium" = "DSQTMAGN",
          "Iron" = "DSQTIRON",
          "Zinc" = "DSQTZINC",
          "Copper" = "DSQTCOPP",
          "Sodium" = "DSQTSODI",
          "Potassium" = "DSQTPOTA",
          "Selenium" = "DSQTSELE",
          "Iodine" = "DSQTIODI",
          "Caffeine" = "DSQTCAFF"
        ), selected = explore_selection()),
        selectInput("population.filter", "Population",
                    choices = c("All Participants", "Supplement Users"))
      )
    }
  })
  #labels
  x.label <- reactive({
    as.character(var_label(use.dat()[[input$x.axis]]))
  })
  
  y.label <- reactive({
    as.character(var_label(use.dat()[[input$y.axis]]))
  })
  
  # Demographic filter reset button
  observeEvent(input$reset_filter,{
    updateSelectInput(session, 'gender.filter', selected = 'No Filter')
    updateSliderInput(session, 'age.filter', value = c(age.min, age.max))
    updateSelectInput(session, 'ethn.filter', selected = 'No Filter')
    updateSelectInput(session, 'edu.filter', selected = 'No Filter')
    updateSelectInput(session, 'mart.filter', selected = 'No Filter')
  })
  # Supplement analysis reset button
  observeEvent(input$reset_supplements, {
    if (input$analysis_type == "use") {
      updateSelectInput(session, "use.measure",
                        selected = "All Participants")
    } else if (input$analysis_type == "count") {
      updateSelectInput(session, "y.axis",
                        selected = "DSDCOUNT")
      updateSelectInput(session, "population.filter",
                        selected = "All Participants")
    } else {
      updateSelectInput(session, "y.axis",
                        selected = "DSQTVD")
      updateSelectInput(session, "population.filter",
                        selected = "All Participants")
    }
  })
  
  ### Data elements ----
  supp.use.dat <- reactive({
    req(input$use.measure)
    dat %>%
      filter(
        (input$gender.filter == "No Filter" | RIAGENDR == input$gender.filter),
        (input$ethn.filter == "No Filter" | RIDRETH3 == input$ethn.filter),
        (input$edu.filter == "No Filter" | DMDEDUC2 == input$edu.filter),
        (input$mart.filter == "No Filter" | DMDMARTZ == input$mart.filter),
        (RIDAGEYR >= input$age.filter[1] & RIDAGEYR <= input$age.filter[2]),
        DSD010 %in% c("Yes", "No")
      ) %>%
      mutate(supp_use = ifelse(
        DSD010 == ifelse(input$use.measure == "Non-users", "No", "Yes"),
        1, 0))
  })
  
  supp.use.design <- reactive({
    svydesign(ids = ~SDMVPSU,
              strata = ~SDMVSTRA,
              weights = ~WTINT2YR,
              nest = TRUE,
              data = supp.use.dat())
  })
  
  supp.use.avg <- reactive({
    if (input$use.measure == "All Participants") {
      return(supp.use.dat() %>%
               filter(!is.na(.data[[input$x.axis]])) %>%
               group_by(.data[[input$x.axis]]) %>%
               summarise(supp_use = sum(WTINT2YR, na.rm = TRUE),
                         .groups = "drop") %>%
               mutate(supp_use = supp_use / sum(supp_use)))
    }
    as.data.frame(
      svybys(
        ~supp_use,
        as.formula(paste("~", input$x.axis)),
        svymean,
        na.rm = TRUE,
        design = supp.use.design()
      )
    )
  })
  
  use.dat <- reactive({
    req(input$y.axis, input$population.filter)
    dat %>%
      filter(
        (input$gender.filter == 'No Filter' | RIAGENDR == input$gender.filter),
        (input$ethn.filter == 'No Filter' | RIDRETH3 == input$ethn.filter),
        (input$edu.filter == 'No Filter' | DMDEDUC2 == input$edu.filter),
        (input$mart.filter == 'No Filter' | DMDMARTZ == input$mart.filter),
        (RIDAGEYR >= input$age.filter[1] & RIDAGEYR <= input$age.filter[2]),
        (!is.na(.data[[input$y.axis]])),
        (input$population.filter == "All Participants" | DSD010 == "Yes")
      )
  })
  
  design <- reactive({
    svydesign(ids = ~SDMVPSU,
              strata = ~SDMVSTRA,
              weights = ~WTINT2YR,
              nest = TRUE,
              data = use.dat())
  })
  
  ### Visualizations ----

  # Visualization title
  output$plot_title <- renderText({
    if (input$analysis_type == "use") {
      "Supplement Use"
    } else if (input$analysis_type == "count") {
      "Usage Patterns"
    } else {
      "Nutrient Intake"
    }
  })
  
  # Visualization description
  output$plot_description <- renderText({
    if (input$analysis_type == "use") {
      "Explore who uses dietary supplements across different demographics."
    } else if (input$analysis_type == "count") {
      "Explore how many dietary supplements people take and how this varies across demographics."
    } else {
      "Explore the amount of individual nutrients people get from dietary supplements."
    }
  })
  
  #Population Summary
  summary.dat <- reactive({
    if (input$analysis_type == "use") {
      supp.use.dat()
    } else {
      use.dat()
    }
  })
  summary.design <- reactive({
    if (input$analysis_type == "use") {
      supp.use.design()
    } else {
      design()
    }
  })
  
  output$participants <- renderText({nrow(summary.dat())})
  
  output$mean_age <- renderText({
    svymean(~RIDAGEYR, summary.design(), na.rm = TRUE) %>%
      round(1)
    })
  
  output$population <- renderText({
    label_number(
      scale = 1e-6,
      prefix = '~ ',
      suffix = " M",
      accuracy = 0.1
      )(sum(summary.dat()$WTINT2YR, na.rm = TRUE))
    })
  
  output$interviewed_examined <- renderText({"TBD"})
  
  #Graph visual
  output$main_plot <- renderPlot({
    req(input$chart.type, input$color.palette)
    if (input$analysis_type == "use") {
      supp.use.avg() %>%
        ggplot(aes(x = .data[[input$x.axis]], y = supp_use)) +
        (if (input$chart.type %in% c("Bar Chart", "Horizontal Bar Chart")) {
          geom_col(fill = input$color.palette, color = "black")
        } else if (input$chart.type == "Line Plot") {
          geom_line(color = input$color.palette)
        } else {
          geom_point(color = input$color.palette, size = 4)
        }) +
        (if (input$chart.type == "Horizontal Bar Chart") {
          coord_flip()
        }) +
        scale_y_continuous(labels = percent_format()) +
        theme_classic() +
        labs(
          title = if (input$use.measure == "All Participants") {
            "Distribution of Participants"
          } else if (input$use.measure == "Non-users") {
            "% of Participants Not Using Supplements"
          } else {
            "% of Participants Using Supplements"
          },
          x = as.character(var_label(dat[[input$x.axis]])),
          y = "Supplement Use (%)"
        )
    } else
    if(input$x.axis == 'RIDAGEYR'){
      tab() %>%
        ggplot(aes(.data[[names(tab()[1])]], mean)) +
        (if (input$chart.type == "Line Plot") {
          geom_line(color = input$color.palette)
        } else {
          geom_point(color = input$color.palette, size = 4)
        }) +
        geom_smooth(method = 'loess', se = TRUE) +
        theme_classic()+
        labs(
          title = paste('Average', y.label(),'by', x.label()),
          x = x.label(),
          y = y.label()
        )
    }else {
    tab() %>%
      filter(!is.na(.data[[names(tab()[1])]]))%>%
    ggplot(aes(.data[[names(tab())[1]]]))+
        (if (input$chart.type %in% c("Bar Chart", "Horizontal Bar Chart")) {
          geom_col(aes(y = mean), color = "black",
                   fill = input$color.palette)
        } else {
          geom_point(aes(y = mean), color = input$color.palette,
                     size = 4)
        }) +
        (if (input$chart.type == "Horizontal Bar Chart") {
          coord_flip()
        }) +
      geom_errorbar(aes(ymin = mean-1.96*se,
                        ymax = mean+1.96*se),
                    color = 'red', width = 0.2
                    ) +
        theme_classic() +
      labs(
        title = paste('Average', y.label(), 'by', x.label()),
        x = x.label(),
        y = y.label(),
        caption = 'Error bars represent 95% CI'
      )+
    NULL
      }
  })
  
  #Results table 
  supp.use.summ <- reactive({
    supp.use.dat() %>%
      filter(input$use.measure == "All Participants" | supp_use == 1,
             !is.na(.data[[input$x.axis]])) %>%
      group_by(.data[[input$x.axis]]) %>%
      summarise(
        `Survey Participants` = n(),
        `Represented Population` = sum(WTINT2YR, na.rm = TRUE),
        .groups = "drop"
      )
  })
  
  summ <- reactive({
    use.dat() %>%
    group_by(.data[[input$x.axis]]) %>%
    summarise(
      `Survey Participants` = sum(!is.na(.data[[input$y.axis]])),
      `Represented Population` = sum(WTINT2YR, na.rm = TRUE),
      min = min(.data[[input$y.axis]], na.rm = TRUE),
      max = max(.data[[input$y.axis]], na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    rename(!!x.label() := any_of(input$x.axis))
  })
  
  avg <- reactive({
    as.data.frame(
    svybys(
      as.formula(paste('~', input$y.axis)),
      as.formula(paste('~', input$x.axis)),
      svymean,
      na.rm = TRUE,
      design = design()
    )) %>%
    rename(!!x.label() := any_of(input$x.axis),
           'mean' = any_of(input$y.axis))
  })
  tab <- reactive(left_join(summ(), avg()))
  
  output$summary_table <- renderTable({
    if(input$x.axis == 'RIDAGEYR'){
      NULL
    }else if(input$analysis_type == "use"){
      left_join(supp.use.summ(), supp.use.avg(),
                by = input$x.axis) %>%
        mutate(supp_use = round(supp_use * 100, 2)) %>%
        select(-any_of("se")) %>%
        rename("Percentage (%)" = supp_use,
               !!as.character(var_label(dat[[input$x.axis]])) :=
                 any_of(input$x.axis))
    }else tab()
  })
  
## Page 3 ----
  # Retrieve selected nutrient information
  selected_nutrient <- reactive({
    nutrient_info[[input$nutrient]]
  })
  
  # Nutrient name
  output$nutrient_name <- renderText({
    input$nutrient
  })
  
  # Overview and uses
  output$overview <- renderUI({
    selected_nutrient()$overview
  })
  
  # Benefits
  output$benefits <- renderUI({
    selected_nutrient()$benefits
  })
  
  # Recommended intake
  output$intake <- renderTable({
    selected_nutrient()$intake
  })
  
  # Additional intake information
  output$intake_note <- renderUI({
    selected_nutrient()$intake_note
  })
  
  # Risks and side effects
  output$risks <- renderUI({
    selected_nutrient()$risks
  })
  
  # Store nutrient selection for Page 2
  explore_selection <- reactiveVal("DSQTVD")
  
  # Navigate to the nutrient exploration page
  observeEvent(input$explore_nutrient, {
    nutrient_variables <- c(
      "Vitamin D" = "DSQTVD",
      "Vitamin C" = "DSQTVC",
      "Vitamin B12" = "DSQTVB12",
      "Iron" = "DSQTIRON",
      "Magnesium" = "DSQTMAGN"
    )
    
    explore_selection(nutrient_variables[[input$nutrient]])
    
    nav_select(
      id = "main_nav",
      selected = "explore"
    )
    updateTabsetPanel(
      session,
      "analysis_type",
      selected = "nutrients"
    )
    updateSelectInput(
      session,
      "y.axis",
      selected = explore_selection()
    )
  })
  
  # References
  output$references <- renderUI({
    selected_nutrient()$references
  })
}

# Run the application -----------------------------------------------------
shinyApp(ui = ui, server = server)

