library(shiny)
source("C:\\Sinne\\ExamineArbitrageOpportunities.R")
shinyServer(function(input, output, session) {
  output$Sinne <- renderImage({
     if (input$OnOff == FALSE) {
         list(src = "C:\\Sinne\\Sinne.jpg", width = 400, height = 400)
     } else {
       jpeg("C:\\Sinne\\lastpict.jpeg", width = 1200, height = 900)
         MainArbitrageTester(input$DateStart, input$DateEnd,
            ifelse(input$Time == 1, "Data", "Data1sec"),
            input$Asset1, input$Asset2, input$Spread, input$Num,
            input$Expir, input$NextDay)
       dev.off()
       list(src = "C:\\Sinne\\lastpict.jpeg", width = 1200, height = 900)
     }
  }, deleteFile = FALSE)
})