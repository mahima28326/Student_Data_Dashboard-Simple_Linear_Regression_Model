####-----Loading Packages-----####

library(shiny)
library(plotly)
library(ggplot2)

####-----Loading Dataset-----####

SLR <- read.csv("SLR student(cleaned).csv")

####----- User Interface -----####

ui <- fluidPage(
  style ="background-color:white",

    # Setting the Title Web Page
  
    titlePanel("📊 Student Grades - SLR Dashboard(Interactive)"),

    # Sidebar Layout Customization
    
    sidebarLayout(
      
      #---Side Panel (User Inputs)---#
      
      sidebarPanel(
        style ="background-color:azure",
        h4("🔮 Predict a Score"),
        
        #---SliderInput: Captures a value(0-20) from the user
            sliderInput("G2_val",
                        "Select a Grade 2 Score:",
                        min = 1,
                        max = 20,
                        value = 10),
        hr(),
        
        h4("📌 Model Coefficients"),
        
        # Displaying the mathematical constants of the SLR formula
        
        ## Intercept
        wellPanel(
          style ="background-color:aliceblue",
          h5("🟥 Intercept (β₀)"),
          textOutput("intercept_val"),
          p("Predicted G3 when G2 = 0",style = "color:grey, font-size:12px")
        ),
        
        ## Coefficient
        wellPanel(
          style ="background-color:aliceblue",
          h5("🟧 Coefficeint (β₁)"),
          textOutput("coeff_val"),
          p("Points gained per 1 unit of G2", style = "color:grey, font-size:12px")
        ),
        
        ## R^2
        wellPanel(
          style ="background-color:aliceblue",
          h5("🟨 R²"),
          textOutput("r2_val"), # Accuracy of the model
          p("Model fit accuracy", style = "color:grey, font-size:12px")
        ),
        
        hr(),
        
        # Choice of which grade to show in the histogram
        
        radioButtons("hist_var", "Select variable to display:",
                     choices = c("Grade 2" = "G2","Grade 3" = "G3"),
                     selected = ("G2"))
      ),
      
        # Main Panel(Visual Outpus)
      
        mainPanel(
          style ="background-color:white",
          
          # Prediction box with "aliceblue" background and "cornflowerblue" border
          wellPanel(
            h4("🎯 Prediction Result"),
            h3(textOutput("prediction")),
            style = "background-color:aliceblue; border-left:5px solid cornflowerblue;"
          ),
         
          # Placeholders for the interactive plotly charts
          plotlyOutput("scattor_plot", height = "350px"),
          hr(),
          h4("📊 Distribution Histogram"),
          plotlyOutput("histogram_plot", height = "300px")
          )
        )
)

####--------Server Logic--------####

server <- function(input, output) {
  
  # model: Creates the Linear Regression formula for G3 predicted by G2 
  
  model <- reactive({      # reactive() means math only runs when the app starts or data changes
    lm(G3~G2, data = SLR)
  })
  
  # output$scattor_plot:Logic for the interactive Scattor Plot
  
    output$scattor_plot <- renderPlotly({
        m <- model() # getting the regression model
        
        # Calculate the prediction based on the slider input
        
        pred_score <- predict(m, newdata = data.frame(G2 = input$G2_val))

        # Creating the plot with ggplot2
        
        p <- ggplot(SLR, aes(x = G2, y = G3))+
          #Actual student data points in "forestgreen"
          geom_point(color = "forestgreen", size = 2, alpha = 0.5)+
          # Regression line in "cornflowerblue" with lighblue confidence area
          geom_smooth(method = "lm", color = "cornflowerblue", fill = "lightblue")+
          # Vertical line at the user"S selected G2 score in "orange"
          geom_vline(xintercept = input$G2_val, linetype = "dashed", color = "orange")+
          # Single diamond point showing the predicted G3 score in "orange"
          geom_point(aes(x = input$G2_val, y = pred_score),color = "orange", size = 4, shape =18)+
          labs(title = "Linear Regression: Grade 2 vs Grade 3",
               x = "Grade 2 (Input)", y = "Grade 3(Target)")+
          theme_minimal()
        
        # Converting the static chart into interactive plotly
        ggplotly(p)
    })
    
    # ourput$histogram_plot: Logic for the interactive histogram
    
    output$histogram_plot <- renderPlotly({
      var_col <- input$hist_var # Which variable did the user pick?
      
      # Deciding where the orange line should be based on the choice
      
      if(var_col == "G3"){
        m <- model()
        vline_val <- predict(m, newdata = data.frame(G2 = input$G2_val))
      }else{
        vline_val <- input$G2_val
      }
      # Create histogram with "steelblue" bars
      p <- ggplot(SLR, aes_string(x = var_col))+
        geom_histogram(binwidth = 1, fill = "steelblue", color = "white", alpha = 0.8)+
        geom_vline(xintercept = vline_val, linetype = "dashed", color = "orange", size = 1)+
        labs(x = var_col, y = "Number of Students")+
        theme_minimal()
      
      ggplotly(p)
    })
    
    # Outputting the model numbers to sidebar
    # coef()[1] = intercept, coef()[2] = slope
    
    output$intercept_val <- renderText({round(coef(model())[1],2)})
    output$coeff_val <- renderText({paste0(round(coef(model())[2],2),"pts/unit")})
    output$r2_val <- renderText({round(summary(model())$r.squared,4)})
    
    # Text Sentence - Prediction text
    output$prediction <- renderText ({
    pred <- predict(model(), newdata = data.frame(G2 = input$G2_val))
    paste0("If Grade 2 is",input$G2_val,",the predicted Grade 3 is:",round(pred,1))
  })
}

# Run the application 
shinyApp(ui = ui, server = server)








