library(shiny)
library(plsdepot)
library(shinydashboard)
library(plotly)
library(tidyverse)
library(DT)
library(markdown)
library(shinyWidgets)
library(mdatools)

## example of PLSR2 with the vehicles dataset
data(simdata)
df.x <- as.data.frame(simdata$spectra.c)
df.x$Observation <- rownames(df.x)
df.x <- df.x %>% relocate(Observation)
exampleTextXUni <- capture.output(write.table(df.x, quote = FALSE, row.names = FALSE, sep = ","))
exampleTextXUni <- paste(exampleTextXUni, collapse = "\n")
df.y <- as.data.frame(simdata$conc.c)
df.y$Observation <- rownames(df.y)
df.y <- df.y %>% relocate(Observation)
exampleTextYUni <- capture.output(write.table(df.y[,c(1:2)], quote = FALSE, row.names = FALSE, sep = ","))
exampleTextYUni <- paste(exampleTextYUni, collapse = "\n")

x.multi <- read.csv("x-predictors.csv", header = TRUE)
exampleTextXMulti <- capture.output(write.table(x.multi, quote = FALSE, row.names = FALSE, sep = ","))
exampleTextXMulti <- paste(exampleTextXMulti, collapse = "\n")
y.multi <- read.csv("y-responses.csv", header = TRUE)
exampleTextYMulti <- capture.output(write.table(y.multi, quote = FALSE, row.names = FALSE, sep = ","))
exampleTextYMulti <- paste(exampleTextYMulti, collapse = "\n")

ui <- dashboardPage(
  dashboardHeader(title = "IntegraPLS"),
  
  # Sidebar content
  dashboardSidebar(
    
    sidebarMenu(id = "tabs",
      menuItem("File Upload", tabName = "fileupload"),
      menuItem("PLS1", tabName = "pls1"),
      menuItem("PLS2", tabName = "pls2")
    )
  ),
  
  # Body content
  dashboardBody(
    # Input: Select a file ----
    tabItems(
      tabItem(tabName = "fileupload",
              
              titlePanel("IntegraPLS"),
              
              includeHTML("pls.txt"),
              
              br(), br(),
              
              strong("Step 1) Input numeric predictor variables (X):"),
              
              actionButton("exampleXUni", "Example Univariate"),
              
              actionButton("exampleXMulti", "Example Multivariate"),
              
              actionButton("dataformatX", "Data Format"),
              
              textAreaInput("textX", "", width = "100%", height = "180px"),
              
              fileInput("fileX", "",
                        multiple = FALSE,
                        accept = c(".csv")),
              
              strong("Step 2) Input numeric response variables (Y):"),
              
              actionButton("exampleYUni", "Example Univariate"),
              
              actionButton("exampleYMulti", "Example Multivariate"),
              
              actionButton("dataformatY", "Data Format"),
              
              textAreaInput("textY", "", width = "100%", height = "180px"),
              
              fileInput("fileY", "",
                        multiple = FALSE,
                        accept = c(".csv")),
              
              radioButtons("plschoice", "Step 3) Choose mode:", choices = c("Univariate", "Multivariate"), inline = TRUE),
              
              textAreaInput("ncomp", "Step 4) Number of latent component (min. 2):", height = "30px"),
              
              actionButton("submit", "Submit")
          
              ),
      tabItem(tabName = "pls1",
              fluidRow(width = 12,
                       tabsetPanel(
                         tabPanel("Model Optimization",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Model Optimization"),
                                                includeHTML("modeloptimization.txt"),
                                                plotlyOutput("pls1R2"),
                                                DTOutput("Q2list")
                                              )
                                      )
                                  ),
                         tabPanel("Response Plot",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Response Plot"),
                                                includeHTML("responseplot.txt"),
                                                plotlyOutput("pls1response", height = "700px")
                                              )
                                      )
                                  ),
                         tabPanel("Circle of Correlation",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Circle of Correlation"),
                                                includeHTML("coc.txt"),
                                                plotOutput("pls1coc", height = "700px")
                                              )
                                      )
                                  ),
                         tabPanel("Coefficient Plot",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Coefficient Plot"),
                                                includeHTML("coefficient.txt"),
                                                plotlyOutput("pls1coef", height = "500px"),
                                                plotlyOutput("pls1stdcoef", height = "500px")
                                              )
                                      )
                                  ),
                         tabPanel("Score Plot",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Score Plot"),
                                                includeHTML("scoreplot.txt"),
                                                plotOutput("pls1score", height = "700px")
                                              )
                                    )
                                  ),
                         tabPanel("VIP",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Variable Importance in Projection"),
                                                includeHTML("vip.txt"),
                                                plotlyOutput("pls1vip", height = "700px")
                                              )
                                    )
                                ),
                         tabPanel("Permutation Test",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Permutation Test"),
                                                includeHTML("permtest.txt"), br(),
                                                textAreaInput("nperm", "Input number of permutation:", height = "30px", width = "250px"),
                                                plotOutput("permtest1", height = "900px")
                                                )))
                       )
                )
              ),
      tabItem(tabName = "pls2",
              fluidRow(width = 12,
                       tabsetPanel(
                         tabPanel("Model Optimization",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Model Optimization"),
                                                includeHTML("multimodeloptimization.txt"),
                                                uiOutput("checkboxY"),
                                                column(width = 6,
                                                       plotlyOutput("plsQ2cum", height = "500px")
                                                       ),
                                                column(width = 6,
                                                       plotlyOutput("plsR2cum", height = "500px")
                                                       )
                                                
                                      )
                                  )
                         ),
                         tabPanel("Response Plot",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Response Plot"),
                                                includeHTML("responseplot.txt"),
                                                uiOutput("Yresponse"),
                                                plotlyOutput("pls2response", height = "600px")
                                      )
                                  )
                         ),
                         tabPanel("Circle of Correlation",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Circle of Correlation"),
                                                includeHTML("coc.txt"),
                                                plotOutput("plsvar", height = "700px")
                                      )
                                  )
                         ),
                         tabPanel("Coefficient Plot",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Coefficient Plot"),
                                                includeHTML("coefficient.txt"),
                                                uiOutput("Ycoef"),
                                                plotlyOutput("pls2coef", height = "500px"),
                                                plotlyOutput("pls2stdcoef", height = "500px")
                                      )
                                  )
                         ),
                         tabPanel("Score Plot",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Score Plot"),
                                                includeHTML("scoreplot.txt"),
                                                plotOutput("plsobs", height = "600px")
                                      )
                                  )
                         ),
                         tabPanel("VIP",
                                  box(width = NULL,
                                      fluidPage(width = NULL,
                                                h2("Variable Importance in Projection"),
                                                includeHTML("vip.txt"),
                                                plotlyOutput("plsvip", height = "700px")
                                      )
                                  )
                         )
                         
                       )
                       )
            )
    
  )
  
)
)

# Define server logic required to draw a histogram
server <- function(input, output, session) {
  
  observeEvent(input$exampleXUni, {
    updateTextAreaInput(
      session = session,
      inputId = "textX",
      value = exampleTextXUni
    )
    
  })
  
  observeEvent(input$exampleXMulti, {
    updateTextAreaInput(
      session = session,
      inputId = "textX",
      value = exampleTextXMulti
    )
    
  })
  
  observeEvent(input$exampleYUni, {
    updateTextAreaInput(
      session = session,
      inputId = "textY",
      value = exampleTextYUni
    )
  })
  
  observeEvent(input$exampleYMulti, {
    updateTextAreaInput(
      session = session,
      inputId = "textY",
      value = exampleTextYMulti
    )
  })
  
  observeEvent(input$fileX, {
    inputX <- read.csv(input$fileX$datapath, header = TRUE)
    dataViewX <- capture.output(write.table(inputX, quote = FALSE, row.names = FALSE, sep = ","))
    dataViewX <- paste(dataViewX, collapse = "\n")
    updateTextAreaInput(
      session = session,
      inputId = "textX",
      value = dataViewX
    )
  })
  
  observeEvent(input$dataformatX, {
    showModal(modalDialog(
      title = "Data Format",
      HTML("You can either copy and paste your input into the text field below or select a CSV file to upload. File should be comma delimited, and should at least have 10 observations (rows) and multiple predictors presented in columns. The first row will act as the header.\n Example of input header:<br/> Observations, Predictor 1, Predictor 2, ..., Predictor N"),
      easyClose = TRUE)
      )
  })
  
  observeEvent(input$fileY, {
    inputY <- read.csv(input$fileY$datapath, header = TRUE)
    dataViewY <- capture.output(write.table(inputY, quote = FALSE, row.names = FALSE, sep = ","))
    dataViewY <- paste(dataViewY, collapse = "\n")
    updateTextAreaInput(
      session = session,
      inputId = "textY",
      value = dataViewY
    )
  })
  
  observeEvent(input$dataformatY, {
    showModal(modalDialog(
      title = "Data Format",
      HTML("You can either copy and paste your input into the text field below or select a CSV file to upload. File should be comma delimited, and should at least have 10 observations (rows) that match exactly to X inputs. Each column will represent one Y response. The first row will act as the header. Example of input header:<br/> Observations, Response 1, Response 2, ..., Response N"),
      easyClose = TRUE)
    )
  })
  
  observeEvent(input$submit, {
    if (input$textX == "" || input$textY == "" || input$ncomp == ""){
      showModal(modalDialog(
        title = "Warning",
        "Fields must not be empty.",
        easyClose = TRUE
      ))
    } else if(input$textX != "" && input$textY != "" && input$plschoice == "Univariate"){
      updateTabItems(session, "tabs", selected =  "pls1")
    } else {
      updateTabItems(session,  "tabs", selected =  "pls2")
    }
  })
  
  dataX <- reactive({
    req(input$textX)
    read.table(text = input$textX, header = TRUE, sep = ",")
  })
  
  dataY <- reactive({
    req(input$textY)
    read.table(text = input$textY, header = TRUE, sep = ",")
  })
  
  #---- Tab PLS1
  
  dataInputUni <- reactive({
    if(ncol(dataY()) == 2){
      lenX <- ncol(dataX())-1
      lenY <- 1
      firstColX <- dataX()[,1]
      firstColY <- dataY()[,1]
      firstHeaderX <- colnames(dataX())[1]
      firstHeaderY <- colnames(dataY())[1]
      if (identical(firstColX,firstColY) && firstHeaderX == firstHeaderY) {
        dataXY <- merge(dataX(), dataY(), by = firstHeaderX)
        row.names(dataXY) <- dataXY[,1]
        dataXY <- dataXY[,-1]
        startY <- as.numeric(lenX + 1)
        endY <- as.numeric(lenX + lenY)
        plsreg1(dataXY[,1:lenX], dataXY[,endY], comps=as.numeric(input$ncomp), crosval = TRUE)
      } else {
        showModal(modalDialog(
          title = "Warning",
          "First columns do not match.",
          easyClose = TRUE))
        updateTabItems(session,  "tabs", selected =  "fileupload")
      }
    } else {
      showModal(modalDialog(
        title = "Warning",
        "Please upload appropriate univariate data.",
        easyClose = TRUE))
      updateTabItems(session,  "tabs", selected =  "fileupload")
    }
  })
  
  output$Q2list <- renderDT({
    req(dataInputUni())
    datatable(dataInputUni()$Q2[,-4], selection = "single")})
  
  output$pls1R2 <- renderPlotly({
    req(dataInputUni())
    dfR2 <- as.data.frame(dataInputUni()$R2)
    colnames(dfR2) <- "R2"
    dfR2$Q2 <- dataInputUni()$Q2[,"Q2"]
    dfR2$Latent <- rownames(dfR2)
    dfR2_long <- pivot_longer(dfR2, cols = c("R2", "Q2"),
                              names_to = "Metrics",
                              values_to = "Values")
    R2 <- ggplot(dfR2_long, aes(x=Latent, y=Values)) +
      #geom_line(aes(group = R2)) +
      geom_point(aes(color = Metrics)) +
      geom_vline(xintercept = 0) +
      geom_hline(yintercept = 0) +
      scale_x_discrete(name = "Latent Variables", labels = dfR2$Latent) +
      scale_y_continuous(name = "R-squared") +
      theme_minimal()
    
    ggplotly(R2)
  })
  
  output$pls1response <- renderPlotly({
    req(dataInputUni())
    y.pred <- dataInputUni()$y.pred
    y <- dataInputUni()$y
    df.y <- data.frame(Observed = y, Predicted = y.pred)
    pls1res <- ggplot(df.y, aes(x=Observed, y=Predicted)) +
      #geom_line(aes(group = R2)) +
      geom_point() +
      geom_smooth(method = "lm", col = "dodgerblue") +
      geom_vline(xintercept = 0) +
      geom_hline(yintercept = 0) +
      theme_minimal()
    ggplotly(pls1res)
  })
  
  output$pls1coc <- renderPlot ({
    req(dataInputUni())
    plot(dataInputUni(), what="variables", show.names = TRUE,
         main = "", xlab = "t1", ylab = "t2"
         )
  })
  
  output$pls1coef <- renderPlotly({
    req(dataInputUni())
    coef <- as.data.frame(dataInputUni()$reg.coefs)
    colnames(coef) <- "coefficient"
    coef$predictors <- rownames(coef)
    coefplot <- ggplot(coef[!(rownames(coef)) %in% "Intercept",], aes(x=predictors, y=coefficient)) + #without intercept
      geom_bar(stat = "identity") +
      labs(x="Predictors", y="Coefficients") +
      theme_minimal() +
      theme(axis.text.x = element_blank())
    ggplotly(coefplot)
  })
  
  output$pls1stdcoef <- renderPlotly({
    req(dataInputUni())
    coef <- as.data.frame(dataInputUni()$std.coefs)
    colnames(coef) <- "coefficient"
    coef$predictors <- rownames(coef)
    coefplot <- ggplot(coef, aes(x=predictors, y=coefficient)) +
      geom_bar(stat = "identity") +
      labs(x="Predictors", y="Standardized Coefficients") +
      theme_minimal() +
      theme(axis.text.x = element_blank())
    ggplotly(coefplot)
  })
  
  output$pls1score <- renderPlot({
    req(dataInputUni())
    plot(dataInputUni(), what="observation", show.names = TRUE,
         main = "", xlab = "t1", ylab = "t2"
         )
  })
  
  output$pls1vip <- renderPlotly({
    req(dataInputUni())
    uniWeights <- dataInputUni()$mod.wgs
    uniTXscores <- dataInputUni()$x.scores
    uniQYloadings <- as.matrix(dataInputUni()$y.loads)
    
    uniSSY <- colSums((uniTXscores %*% uniQYloadings)^2)
    unip <- nrow(uniWeights)
    
    uni_vip_from_W <- sqrt(
      p * rowSums(t(t(uniWeights^2) * uniSSY)) / sum(uniSSY)
    )
    
    univipglobaldf <- as.data.frame(uni_vip_from_W)
    univipglobaldf$var <- rownames(univipglobaldf)
    univipplot <- univipglobaldf %>% mutate(var = fct_reorder(var, desc(uni_vip_from_W))) %>% 
      ggplot(aes(x=var, y=uni_vip_from_W)) +
      geom_bar(stat = "identity") +
      labs(x="Predictors", y="VIP") +
      theme_minimal() +
      theme(axis.text.x = element_blank())
    ggplotly(univipplot)
  })
  
  output$permtest1 <- renderPlot({
    req(input$nperm)
    # Turn X var into matrix
    df.X <- as.data.frame(dataX())
    rownames(df.X) <- df.X[,1]
    df.X <- df.X[,-1]
    mdX <- as.matrix(df.X)
    mdX <- prep.snv(mdX) #standard normal variate transformation
    mdY <- dataY()[,ncol(dataY())]
    ## Run the test and show summary
    ## (normally use higher nperm values > 1000)
    r = randtest(mdX, mdY, ncomp = as.numeric(input$ncomp), nperm = as.numeric(input$nperm), silent = FALSE)
    
    ## Show plots
    par(mfrow = c(3, 1))
    plot(r)
    plotHist(r)
    plotCorr(r)
    par(mfrow = c(1, 1))

  })
  
  #---- Tab PLS2
  
  dataInputMulti <- reactive({
    if(ncol(dataY()) > 2){
      req(input$selected_columns)
      subsetDataY <- dataY() %>% select(c(1,all_of(input$selected_columns)))
      lenX <- ncol(dataX())-1
      lenY <- ncol(subsetDataY)-1
      firstColX <- dataX()[,1]
      firstColY <- subsetDataY[,1]
      firstHeaderX <- colnames(dataX())[1]
      firstHeaderY <- colnames(subsetDataY)[1]
      if (identical(firstColX,firstColY) && firstHeaderX == firstHeaderY) {
        dataXY <- merge(dataX(), subsetDataY, by = firstHeaderX)
        row.names(dataXY) <- dataXY[,1]
        dataXY <- dataXY[,-1]
        startY <- as.numeric(lenX + 1)
        endY <- as.numeric(lenX + lenY)
        plsreg2(dataXY[,1:lenX], dataXY[,startY:endY], comps=as.numeric(input$ncomp), crosval = TRUE)
      } else {
        showModal(modalDialog(
          title = "Warning",
          "First columns do not match.",
          easyClose = TRUE))
        updateTabItems(session,  "tabs", selected =  "fileupload")
      }
    } else {
      showModal(modalDialog(
        title = "Warning",
        "Please upload appropriate multivariate data.",
        easyClose = TRUE))
      updateTabItems(session,  "tabs", selected =  "fileupload")
    }
  })
  
  output$plsvar <- renderPlot({
    req(dataInputMulti())
    plot(dataInputMulti(), what="variables", show.names = TRUE,
         main = "", xlab = "t1", ylab = "t2")
  })
  
  output$plsobs <- renderPlot({
    req(dataInputMulti())
    plot(dataInputMulti(), what="observation", show.names = TRUE,
         main = "", xlab = "t1", ylab = "t2")
  })
  
  output$checkboxY <- renderUI({
    req(dataY())
    cols <- colnames(dataY())[-1]
    checkboxGroupInput("selected_columns",
                       "Select responses (min. 2):",
                       choices = cols,
                       selected = cols, # Select all by default
                       inline = TRUE
    )
  })
  
  output$plsQ2cum <- renderPlotly({
    req(dataInputMulti())
    Q2cumdf <- as.data.frame(dataInputMulti()$Q2cum, row.names = FALSE)
    Q2cumdf$Latent <- factor(c(1:nrow(Q2cumdf)))
    Q2colnames <- colnames(Q2cumdf)
    Q2cumdf <- pivot_longer(Q2cumdf, cols = Q2colnames[Q2colnames != "Latent"],
                            names_to = "Responses",
                            values_to = "Values")
    Q2 <- ggplot(Q2cumdf, aes(x=Latent, y=Values, group = Responses)) +
      geom_line(aes(color = Responses)) +
      geom_point(aes(color = Responses)) +
      geom_vline(xintercept = 0) +
      geom_hline(yintercept = 0) +
      scale_x_discrete(name = "Latent Variables", labels = rownames(dataInputMulti()$Q2cum)) +
      scale_y_continuous(name = "Q2 Cumulative") +
      theme_minimal()
    
    ggplotly(Q2)
  })
  
  output$plsR2cum <- renderPlotly({
    req(dataInputMulti())
    R2cumdf <- as.data.frame(dataInputMulti()$expvar, row.names = FALSE)
    R2cumdf$Latent <- factor(c(1:nrow(dataInputMulti()$expvar)))
    R2cumdf <- pivot_longer(R2cumdf, cols = c("R2Xcum", "R2Ycum"),
                            names_to = "Responses",
                            values_to = "Values")
    R2 <- ggplot(R2cumdf, aes(x=Latent, y=Values, group = Responses)) +
      geom_line(aes(color = Responses)) +
      geom_point(aes(color = Responses)) +
      geom_vline(xintercept = 0) +
      geom_hline(yintercept = 0) +
      scale_x_discrete(name = "Latent Variables", labels = rownames(dataInputMulti()$expvar)) +
      scale_y_continuous(name = "R2 Cumulative") +
      theme_minimal()
    
    ggplotly(R2)
  })
  
  output$Yresponse <- renderUI({
    req(dataY())
    cols <- colnames(dataY())[-1]
    radioButtons("radioYresponse",
                "Select response:",
                choices = cols,
                inline = TRUE
    )
  })
  
  output$pls2response <- renderPlotly({
    req(dataInputMulti())
    y.pred <- dataInputMulti()$y.pred
    y <- dataY()
    response <- input$radioYresponse
    df.y <- data.frame(Observed = y[,response], Predicted = y.pred[,response])
    pls2res <- ggplot(df.y, aes(x=Observed, y=Predicted)) +
      #geom_line(aes(group = R2)) +
      geom_point() +
      geom_smooth(method = "lm", col = "dodgerblue") +
      geom_vline(xintercept = 0) +
      geom_hline(yintercept = 0) +
      theme_minimal()
    
    ggplotly(pls2res)
  })
  
  output$Ycoef <- renderUI({
    req(dataY())
    cols <- colnames(dataY())[-1]
    radioButtons("radioYcoef",
                 "Select response:",
                 choices = cols,
                 inline = TRUE
    )
  })
  
  output$pls2coef <- renderPlotly({
    req(dataInputMulti())
    req(input$radioYcoef)
    resname <- input$radioYcoef
    coef <- data.frame(rname = dataInputMulti()$reg.coefs[,resname])
    coef$predictors <- rownames(coef)
    coefplot <- ggplot(coef[!(rownames(coef)) %in% "INTERCEPT",], aes(x=predictors, y=rname)) + #without intercept
      geom_bar(stat = "identity") +
      labs(x="Predictors", y="Coefficients") +
      theme_minimal() +
      theme(axis.text.x = element_blank())
    ggplotly(coefplot)
  })
  
  output$pls2stdcoef <- renderPlotly({
    req(dataInputMulti())
    coefname <- input$radioYcoef
    coef <- data.frame(coefname = dataInputMulti()$std.coefs[,coefname])
    coef$predictors <- rownames(coef)
    coefplot <- ggplot(coef, aes(x=predictors, y=coefname)) +
      geom_bar(stat = "identity") +
      labs(x="Predictors", y="Standardized Coefficients") +
      theme_minimal() +
      theme(axis.text.x = element_blank())
    ggplotly(coefplot)
  })
  
  output$plsvip <- renderPlotly({
    req(dataInputMulti())
    R2cum <- dataInputMulti()$expvar[,"R2Ycum"] # cumulative R2 for Y
    SSY <- diff(c(0, R2cum)) # per-component explained Y variance
    vip_mat <- dataInputMulti()$VIP  # predictors x components
    vip_global <- sqrt(
      rowSums(t(t(vip_mat^2) * SSY)) / sum(SSY)
    )
    vipglobaldf <- as.data.frame(vip_global)
    vipglobaldf$var <- rownames(vipglobaldf)
    vipplot <- vipglobaldf %>% mutate(var = fct_reorder(var, desc(vip_global))) %>% 
      ggplot(aes(x=var, y=vip_global)) +
      geom_bar(stat = "identity") +
      labs(x="Predictors", y="VIP") +
      theme_minimal() +
      theme(axis.text.x = element_blank())
    ggplotly(vipplot)
  })
  
  
}

# Run the application 
shinyApp(ui = ui, server = server)
