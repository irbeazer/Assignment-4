setwd("C:/Users/idara/OneDrive/Desktop/Brown University/Fall 2026/BHDS 2010 - Statistical Reasoning/Assignment-4")
library(shiny)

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
  )
)


# UI
ui <- fluidPage(
  
  titlePanel("Learn About Nutrients"),
  
  selectInput(
    "nutrient",
    "Select a vitamin or mineral:",
    choices = names(nutrient_info),
    width = "100%"
  ),
  
  h2(textOutput("nutrient_name"), align = "center"),
  
  # First row
  fluidRow(
    column(6,
           h3("Overview & Uses"),
           uiOutput("overview")
    ),
    
    column(6,
           h3("Benefits"),
           uiOutput("benefits")
    )
  ),
  
  # Second row
  fluidRow(
    column(6,
           h3("Recommended Intake"),
           tableOutput("intake"),
           uiOutput("intake_note")
    ),
    
    column(6,
           h3("Risks & Side Effects"),
           uiOutput("risks")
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

# Server
server <- function(input, output) {
  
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
  
  # References
  output$references <- renderUI({
    selected_nutrient()$references
  })
}

# Run application
shinyApp(ui = ui, server = server)
