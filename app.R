library(dplyr)
library(ggplot2)
library(readr)
library(shiny)
library(lubridate)
setwd("/Users/georgebarzizza/Desktop/repos/data_story_4")
# Data prep
electric <- read.csv("electric.csv")
gas <- read.csv("gas.csv")

electric <- electric %>%
  rename(DESCRIPTION = X) %>%
  mutate(energy_type = "electric") %>%
  select(DESCRIPTION, start, end, usage, energy_type)

gas <- gas %>%
  rename(start = From, end = To) %>%
  mutate(energy_type = "gas") %>%
  select(DESCRIPTION, start, end, usage, energy_type)

eandg <- rbind(electric, gas) %>%
  filter(DESCRIPTION %in% c("PHI DELTA THETA", "CHAPLAIN HOUSE"),
         !is.na(usage))

eandg$start <- as.Date(eandg$start, format = "%m/%d/%Y")
eandg$year  <- year(eandg$start)

##############
# UI

ui <- fluidPage(
  
  fluidRow(column(12, uiOutput('title'))),
  br(),
  
  fluidRow(
    column(
      6,
      radioButtons(
        inputId = 'house',
        label = 'Select house',
        choices = c('Phi Society of 1883', 'Greenhouse', 'Both'),
        selected = 'Phi Society of 1883',
        inline = TRUE
      )
    )
  ),
  
  fluidRow(
    
    column(
      6,
      
      selectInput(
        inputId = "energy",
        label = "Select energy type",
        choices = c("Electricity", "Natural gas"),
        selected = "Electricity"
      ),
      
      plotOutput("energyPlot"),
      
      br(), br(),
      
      uiOutput("energy_images")
    ),
    
    column(
      6,
      
      uiOutput("top_right_image"),
      
      br(), br(),
      
      uiOutput("energy_text")
    )
  )
)

##############
# Server

server <- function(input, output) {
  
###############
# title
  output$title <- renderUI({
    if (input$house == "Both") {
      h3("Comparing Energy Efficiencies of The Greenhouse and Phi Society of 1883")
    } else {
      h3(paste0("The Energy Inefficiencies of ", input$house))
    }
  })
  
# Inputting data
  
  filtered_data <- reactive({
    
    selected_type <- ifelse(input$energy == "Electricity", "electric", "gas")
    
    houses <- switch(input$house,
                     "Phi Society of 1883" = "PHI DELTA THETA",
                     "Greenhouse" = "CHAPLAIN HOUSE",
                     "Both"= c("PHI DELTA THETA", "CHAPLAIN HOUSE"))
    
    eandg %>%
      filter(
        energy_type == selected_type,
        DESCRIPTION %in% houses
      )
  })
  

# Plot
  
output$energyPlot <- renderPlot({
    
    df <- filtered_data() %>%
      group_by(year, DESCRIPTION) %>%
      summarise(total_usage = sum(usage, na.rm = TRUE), .groups = "drop")
    
    if (input$energy == "Electricity") {
      benchmark <- 13900
      unit_label <- "kWh"
    } else {
      benchmark <- 481
      unit_label <- "CCF"
    }
    ggplot(df, aes(x = year, y = total_usage, color = DESCRIPTION)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      geom_hline(yintercept = benchmark,
                 linetype = "dashed",
                 color = "red") +
      labs(
        title = paste("Annual", input$energy, "Usage"),
        x = "Year",
        y = paste("Usage (", unit_label, ")"),
        color = "House"
      ) +
      theme_minimal()
  })
  
  # Top right

  output$top_right_image <- renderUI({
    img_src <- switch(input$house,
                      "Phi Society of 1883" = "houseenergy.jpg",
                      "Greenhouse" = "houseenergy2.jpg",
                      "Both" = "versus.jpeg")
    img(src = img_src, width = "80%")
  })

  # Bottom left
  
  output$energy_images <- renderUI({
    
    # No images for "Both"
    if (input$house == "Both") return(NULL)
    
    if (input$energy == "Electricity") {
      
      if (input$house == "Greenhouse") {
        imgs <- c("electric3.jpeg", "electric4.jpeg")
      } else {
        imgs <- c("electric1.jpeg", "electric2.jpeg")
      }
      
    } else {
      
      if (input$house == "Greenhouse") {
        imgs <- c("gas4.jpeg", "gas5.jpeg")
      } else {
        imgs <- c("gas1.jpeg", "gas2.jpeg", "gas3.jpeg")
      }
    }
    
    fluidRow(
      lapply(imgs, function(img_path) {
        column(4, img(src = img_path, width = "100%"))
      })
    )
  })
  

# Text box for each input
  
  output$energy_text <- renderUI({
    
    # Both
    if (input$house == "Both") {
      if (input$energy == "Electricity") {
          return(div(
            style = "text-align:center;",
            h4("Electricity Comparison"),
            p("The adjacent chart compares electricity consumption trends between the Greenhouse (Chaplain House) and the Phi Society of 1883 (Phi Delta Theta). As one can observe from the graph, Phi’s electricity consumption exceeds the Greenhouse’s by over 5,000 kWh. Judging by the cleanliness of each house’s driveways, the group of Greenhouse residents are far more eco-conscious than the Phis. Beyond cleanliness, the residents of The Greenhouse practice sustainable routines on a daily basis that allow them to conserve immense amounts of electricity. Turning off lights during the day or when a room is vacant is a great way to save electricity. If the Phis were to follow this positive example set by The Greenhouse, their overconsumption would be greatly mitigated.")
          ))
        } else{
          return(div(
            style = "text-align:center;",
            h4("Natural Gas Comparison"),
            p("The adjacent chart compares natural gas consumption trends between the Greenhouse (Chaplain House) and the Phi Society of 1883 (Phi Delta Theta). The Greenhouse uses approximately 125 CCF more natural gas than Phi. This difference can likely be attributed to The Greenhouse’s demand for hot water. The Greenhouse residents live in total opulence with 3 showers, a dishwasher, and an in-house washing machine. While Phis still overconsume natural gas, they have less of a demand for hot water in their measly 2-shower household that doesn’t have a kitchen.")
          ))
        }
      }
    
    # phi
    if (input$house == "Phi Society of 1883") {
      
      if (input$energy == "Electricity") {
        return(div(
          style = "text-align:center;",
          h4("Electricity Insights"),
          p("Electricity consumption, measured in kilowatt hours (kWh), is primarily driven by appliances, lighting, and HVAC systems (i.e., furnaces, filtration systems, etc.). The Phi house's electrical outlets are outdated and in ill-repair (as pictured), leading to heat loss and in-turn increased electrical consumption. As more and more outlets 'kick the bucket', power consolidation becomes a sticky situation, where several appliances are overloading a single outlet (also pictured). As it relates to energy conservation, these predispositions do not pair well with the Phis' natural predilection toward incessantly loud speakers. These realities ultimately aid to the visible overconsumption of electricity.")
        ))
        
      } else{
        return(div(
          style = "text-align:center;",
          h4("Natural Gas Insights"),
          p("Natural gas consumption, measured in centum cubic feet (CCF), is primarily driven by HVAC systems and hot water usage. The Phi house's filtration system was replaced in 2024, likely contributing to the decrease in natural gas consumption depicted on the graph. But as you can see, well-maintained ducts were a flash in the pan. Between this, suspiciously broken windows allowing for outdoor air conditioning, and long, hot showers enjoyed by my peers (i.e., 'around 30 minutes if I'm hungover'-anonymous Phi resident), there is little hope that natural gas consumption will fall below the regional average.")
        ))
        
      }
    }
    
    # Greenhouse
    if (input$house == "Greenhouse") {
      if (input$energy == "Electricity") {
        return(div(
          style = "text-align:center;",
          h4("Electricity Insights"),
          p("Electricity use in The Greenhouse is extremely conservative. For five college students to produce less output than the average family in the region is incredibly impressive. This level of energy conservation doesn’t happen without being mindful of day-to-day habits. While Greenhouse residents use some high-powered appliances (e.g., the chest freezer pictured), they counteract their footprint by keeping lights off throughout the day, not overloading outlets, and giving up television.")
        ))
      } else {
        return(div(
          style = "text-align:center;",
          h4("Natural Gas Insights"),
          p("The Greenhouse’s overconsumption of natural gas is contingent on their appliances. They do a good job in keeping doors and windows closed during cold weather seasons. But with 3 showers, a dishwasher, and an in-house washing machine, their water heater consumes a great deal of natural gas, pushing them over the regional benchmark.")
        ))
      }
    }
  })
}


# Run app

shinyApp(ui = ui, server = server)