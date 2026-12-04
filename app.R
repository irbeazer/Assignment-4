
# Libraries ---------------------------------------------------------------

library(shiny)
library(bslib)
library(bsicons)
library(tidyverse)
library(scales)

# load data
source('load_data.R')

# Variables and stuff -----------------------------------------------------

## Page 1 ----
overview <- list(
  h4('Project'),
  p(
    'This app allows users to explore potential relationships between various demographics and dietary supplement use.'
  ),
  h4('Data'),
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

age.plot <- ggplot(dat, aes(RIDAGEYR, weight = WTINT2YR)) +
  geom_density(colour = 'black', fill = 'lightgrey') +
  theme_classic() +
  labs(
    title = 'Age Distribution',
    y = 'Density'
  )

supp.plot <- ggplot(dat, aes(DSD010, fill = DSD010, weight = WTINT2YR)) +
  geom_bar(aes(y = after_stat(count/sum(count))),
           color = 'black')+
  theme_classic() +
  theme(legend.position = 'none') +
  scale_fill_brewer(palette = 'Set2') +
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

# Define UI for application -----------------------------------------------
ui <- page_sidebar(
  
  title = 'NHANES Supplement Explorer',
  # navigation sidebar
  sidebar = sidebar(
    title = "Main Navigation",
    open = FALSE,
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
          card_header('Overview'),
          card_body(
            overview
          )
        ),
# right panel
        card(
          card_header('Who is Taking Supplements?'),
          # top bar
          layout_columns(
            col_widths = c(6, 6),
            div(
              value_box(
                title = 'Total # of Participants',
                textOutput('total_n'),
                showcase = bs_icon('people'),
                theme = 'text-green'
              )
            ),
            div(
              value_box(
                title = 'Mean Age',
                textOutput('mean_age'),
                showcase = bs_icon('cake2'),
                theme = 'text-cyan'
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
      h2('Explore')
    ),
## Page 3 ----    
    nav_panel(
      'Learn',
      value = 'learn',
      h2('Learn')
    )
  )
)

# Define server logic -----------------------------------------------------
server <- function(input, output) {
  observe({
    nav_select(
      id = "main_content",
      selected = input$main_nav
    )
  })
## Page 1 plots ---- 
  # data for cards
  output$total_n <- renderText(n_distinct(dat$SEQN))
  output$mean_age <- renderText({
    round(mean(dat$RIDAGEYR, na.rm = TRUE), 2)
          })
  # plots
  output$gender <- renderPlot(gender.plot)
  
  output$age <- renderPlot(age.plot)
  
  output$supp <- renderPlot(supp.plot)
  
  output$ethnic <- renderPlot(ethn.plot)
}

# Run the application -----------------------------------------------------
shinyApp(ui = ui, server = server)

