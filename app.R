library(shiny)
library(dplyr)
library(ggplot2)
library(readxl)
library(openxlsx)  # Needed for writing Excel files

# Load your dataset
data <- read_excel("Raw_Data.xlsx")

# Define UI
ui <- fluidPage(
  titlePanel("Strength Assessment Selection Tool"),
  sidebarLayout(
    sidebarPanel(
      selectizeInput(
        "search",
        "Search across all filters or use pre-defined filters:",
        choices = c(
          "",
          unique(
            unlist(
              data %>%
                select(
                  Setting,
                  SettingGroup,
                  Participants,
                  ParticipantGroup,
                  Construct,
                  `Body Area`
                )
            )
          )
        ),
        multiple = TRUE,
        options = list(placeholder = "Type to search...")
      ),
      
      selectInput(
        "setting",
        "Setting as reported in the original study:",
        choices = c("All", unique(data$Setting))
      ),
      selectInput(
        "settingGroup",
        "Setting Group:",
        choices = c("All", unique(data$SettingGroup))
      ),
      selectInput(
        "participants",
        "Participants as reported in the original study:",
        choices = c("All", unique(data$Participants))
      ),
      selectInput(
        "participantGroup",
        "Participant Group:",
        choices = c("All", unique(data$ParticipantGroup))
      ),
      selectInput(
        "construct",
        "Construct:",
        choices = c("All", unique(data$Construct))
      ),
      selectInput(
        "bodyArea",
        "Body Area:",
        choices = c("All", unique(data$`Body Area`))
      ),
      
      tags$hr(),
      
      # Download button for filtered data
      downloadButton("downloadData", "Download Filtered Data"),
      
      tags$hr(),
      tags$p(
        "The Strength Assessment Selection Tool is designed for clinicians, practitioners, and scientists",
        "to identify commonly used strength measures across different populations and settings, with reference",
        "to both the construct being assessed and the relevant body area. The tool allows users to explore and",
        "select assessments depending on their specific needs.", 
      ),
      tags$p(
        "Users can search directly for measures or select from a list of options, with the ability to choose multiple", 
        "selections within a single search. If unsure what to search for, users can apply filters based on settings,",
        "population groups, or broader categories as reported in the literature. It is important to note that applying",
        "multiple filters simultaneously (for example, combining specific settings and setting groups) may result in no",
        "results due to the increased specificity of the search.",
      ),
      tags$p(
        "For example, to identify strength measures used in individuals with cystic fibrosis, a user could use the search",
        "function. To explore measures in broader clinical patient groups, the population filter can be applied. From there,",
        "results can be further refined by construct and body area, allowing users to identify the most relevant strength assessments",
        "for their research or practice context."
      ),
      tags$p(
        "To cite: Hodgson NJ, Goodwin P, Ventre J, Parchment A, Dobbin N. ",
        "Muscle strength assessment methods across diverse populations and settings: ",
        "A scoping review with systematic search informing a new strength assessment selection tool. ",
        "Currently Under Review"
      ),
      tags$p(
        "A copy of the published article can be accessed here: Currently Under Review"
      ),
      tags$p(
        "If you would like any further information or notice any errors, please contact Dr Nick Dobbin at N.Dobbin@mmu.ac.uk"
      )
    ),
    mainPanel(
      h4("Summary Information"),
      tableOutput("summaryTable"),
      br(),
      plotOutput("summaryPlot")
    )
  )
)

# Define server
server <- function(input, output, session) {
  
  filtered_data <- reactive({
    df <- data
    
    # Apply search box filter if used
    if (length(input$search) > 0 && any(input$search != "")) {
      df <- df %>%
        filter(
          apply(., 1, function(row)
            any(input$search %in% as.character(row)))
        )
    }
    
    # Apply individual filters
    if (input$setting != "All") {
      df <- df %>% filter(Setting == input$setting)
    }
    if (input$settingGroup != "All") {
      df <- df %>% filter(SettingGroup == input$settingGroup)
    }
    if (input$participants != "All") {
      df <- df %>% filter(Participants == input$participants)
    }
    if (input$participantGroup != "All") {
      df <- df %>% filter(ParticipantGroup == input$participantGroup)
    }
    if (input$construct != "All") {
      df <- df %>% filter(Construct == input$construct)
    }
    if (input$bodyArea != "All") {
      df <- df %>% filter(`Body Area` == input$bodyArea)
    }
    
    df
  })
  
  # Collapse ranges function
  collapse_ranges <- function(x) {
    x <- suppressWarnings(as.integer(as.character(x)))
    x <- sort(unique(x[!is.na(x)]))
    
    if (length(x) == 0) return("")
    
    ranges <- list()
    start <- x[1]
    end <- x[1]
    
    for (i in 2:length(x)) {
      current <- x[i]
      if (is.na(current) || is.na(end)) {
        ranges <- append(ranges, list(c(start, end)))
        start <- current
        end <- current
        next
      }
      if (current == end + 1) {
        end <- current
      } else {
        ranges <- append(ranges, list(c(start, end)))
        start <- current
        end <- current
      }
    }
    ranges <- append(ranges, list(c(start, end)))
    
    parts <- sapply(ranges, function(r) {
      if (length(r) != 2 || any(is.na(r))) return(NULL)
      if (r[1] == r[2]) {
        as.character(r[1])
      } else {
        paste0(r[1], "-", r[2])
      }
    })
    
    paste(parts[!sapply(parts, is.null)], collapse = ", ")
  }
  
  # Summary Table
  output$summaryTable <- renderTable({
    df <- filtered_data()
    
    df_summary <- df %>%
      group_by(Method) %>%
      summarise(
        `Total Number of Assessments` = sum(Number),
        References_list = list(`Reference Number`),
        .groups = "drop"
      )
    
    df_summary$`References (download for the full reference)` <-
      sapply(df_summary$References_list, collapse_ranges)
    
    df_summary$`Total Number of Assessments` <-
      format(round(df_summary$`Total Number of Assessments`), nsmall = 0)
    
    df_summary %>% select(-References_list)
  })
  
  # Plot
  output$summaryPlot <- renderPlot({
    df_plot <- filtered_data() %>%
      group_by(Method) %>%
      summarise(
        Total = sum(Number),
        .groups = "drop"
      )
    
    ggplot(df_plot, aes(x = Method, y = Total, fill = Method)) +
      geom_col(show.legend = FALSE) +
      labs(
        title = "Total by Method",
        x = "Method",
        y = "Total Number"
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
      )
  })
  
  # Download filtered data as Excel
  output$downloadData <- downloadHandler(
    filename = function() {
      paste("Strength_Assessment_Data_", Sys.Date(), ".xlsx", sep = "")
    },
    content = function(file) {
      write.xlsx(filtered_data(), file)
    }
  )
}

# Run the app
shinyApp(ui = ui, server = server)
