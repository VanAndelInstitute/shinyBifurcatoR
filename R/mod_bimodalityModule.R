#' bimodalityModule UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#' @import shinycssloaders
#' @importFrom shiny NS tagList
#'

mod_bimodalityModule_ui <- function(id) {
  ns <- shiny::NS(id)

  shinydashboard::tabItem(
    tabName = 'bimodal',
    shiny::fluidRow(
      shiny::column(
        width = 3,
        
        shinydashboard::box(
          width = NULL,
          title = tagList("Global settings",
                          bsplus::shiny_iconlink() %>%
                            bsplus::bs_embed_popover(
                              title = "What these control", 
                              content =  "Distribution determines what’s simulated. Alpha and nsim control inference threshold and simulation precision  (larger nsim will increase run time).", 
                              placement ="right"
                            )),
          collapsible = T,
          shinyWidgets::pickerInput(
            inputId = ns('dist'),
            label = 'Select Distribution:',
            choices = c('Gaussian' = "norm",
                        'Weibull' = "weibull",
                        'Log-normal' = "lnorm",
                        'Beta' = "beta",
                        'Gamma' = "gamma"),
            selected = 'norm'
          ),
          
          shinyWidgets::sliderTextInput(
            inputId = ns('alpha'),
            label = 'Significance level',
            choices = c(0.00000001,0.0001, 0.001,0.01,0.05,0.1,0.2),
            selected = 0.05
          ),
          
          shinyWidgets::sliderTextInput(
            inputId = ns('nsim'),
            label = 'Number of Simulations',
            choice = c(10,50,100,500,1000,5000),
            selected = 100
          ) 
          
        ),
        
        shinydashboard::box(
          
          width = NULL,
          title = tagList( tags$span("Parameters"),
                           bsplus::shiny_iconlink() %>%
                             bsplus::bs_embed_popover(
                               title = "What these control", 
                               content =  "Mean, standard deviation, and sample size for first and second modes of the bimodal distribution", 
                               placement ="right"
                             )),
          div(class = paste0("param-grid-", 1),
              # Header row
              div(style = "display: flex; align-items: center; gap: 8px;",
                  tags$div(style = "width: 80px;", ""),
                  tags$div(class = "colhead", style = "width: 80px;", "Mean"),
                  tags$div(class = "colhead", style = "width: 80px;", "SD"),
                  tags$div(class = "colhead", style = "width: 80px;", "n")
              ),
              # Mode 1 row
              div(style = "display: flex; align-items: center; gap: 8px;",
                  tags$div(class = "mode-label", style = "width: 80px; margin-bottom: 16px;", "Mode 1"),
                  numericInput(ns("mean1"), label = NULL, value = 0,  step = 0.1, width = "80px"),
                  numericInput(ns("sd1"),   label = NULL, value = 1,  step = 0.1, min = 0.00001, width = "80px"),
                  numericInput(ns("n1"),    label = NULL, value = 15, step = 1,   min = 2, width = "80px")
              ),
              # Mode 2 row
              div(style = "display: flex; align-items: center; gap: 8px;",
                  tags$div(class = "mode-label", style = "width: 80px; margin-bottom: 16px;", "Mode 2"),
                  numericInput(ns("mean2"), label = NULL, value = 4, step = 0.1, width = "80px"),
                  numericInput(ns("sd2"),   label = NULL, value = 4, step = 0.1, min = 0.00001, width = "80px"),
                  numericInput(ns("n2"),    label = NULL, value = 15, step = 1,  min = 2, width = "80px")
              )
          ),collapsible = T),
        
        shinydashboard::box(
          width = NULL,
          title = tagList( tags$span("Test selection"),
                           bsplus::shiny_iconlink() %>%
                             bsplus::bs_embed_popover(
                               title = "What these control", 
                               content =  "Tests of bimodality (null hypothesis is that data come from a unimodal distribution). You may select as many tests as desired, but it will increase run time.", 
                               placement ="right"
                             )),
          checkboxGroupInput(
            ns("checkGroup2"),
            label = ("Must select at least one test"),
            choices = list(
              "Hartigans' dip test" = "dip",
              "Mclust equal variance" = "mclust_E",
              "Mclust unequal variance" = "mclust_V",
              "Normal mixR" = "NmixR",
              "Weibull mixR" = "WmixR",
              "Log normal mixR" = "LNmixR",
              "Gamma mixR" = "GmixR",
              "Bimodality Coefficient" = "mt",
              "Silverman Bandwidth test" = "SI",
              "Hall and York Bandwidth test" = "HY",
              "Cheng and Hall Excess Mass" = "CH",
              "Ameijeiras-Alonso et al. Excess Mass" = "ACR",
              "Fisher and Marron Carmer-von Mises" = "FM"
            ),
            selected = "dip"
          ),

          
         shiny::h5("To run simulations, be sure all of your parameters are set as desired and hit the 'Run Simulation' button. Please be patient as simualtions can take awhile to run."),

         shinyWidgets::actionBttn(inputId = ns("runsim2"),
                                  label = "Run Simulation",
                                  style = "gradient",
                                  color = "primary",
                                  size = "sm"),

         collapsible = T),
        
      shinydashboard::box(
        width = NULL,
          shiny::h5("To save parameters, enter file name and click the Download button:"),

          shiny::textInput(
            inputId = ns("filename"),
            label = "File Name",
            value = "Parameters_Mode1"
          ),

          shinyWidgets::downloadBttn(
            outputId = ns("downloadParams"),
            label = "Download",
            style = "gradient",
            color = "primary",
            size = "sm"
          ),
        collapsible = T
        ) # END box
      ),
      # END column

      shiny::column(
        width = 9,
        shinydashboard::box(width = NULL,
                            title = 'Detecting Bimodality',
                            # verbatimTextOutput(ns('description')),
                            plotly::plotlyOutput(ns("pplt")),
                            DT::dataTableOutput(ns("paramsTable")),
                            shiny::textOutput(ns("testPrint"))
                            ) # END box
      ) # END column
    ) # END fluidRow
  ) # END tabItem
}

mod_bimodalityModule_server <- function(id) {
  moduleServer(id,
               function(input, output, session) {

                 
                 vals <- reactiveValues(ss = data.frame(Test=rep("Example of selected tests",2), "Sample.sizes" = "[n1, n2]",value=c(1,0),variable=c("Power","FP")),
                                        tbl = data.frame(Distribution = "TBD",Mean.Diff = NA,SD_FC = NA,Test="Example of selected tests", "Sample.sizes" = "[n1, n2]",Power=1,FP = 0))
                 
                 #If any params are reset, the output plot should be reset accordingly
                 observeEvent(input$dist ,{vals$ss = data.frame(Test=rep("Example of selected tests",2), "Sample.sizes" = "[n1, n2]",value=c(1,0),variable=c("Power","FP"))
                 mean_min = case_when(input$dist != "norm" ~ 0.00001,
                                      .default = NULL)
                 mean_max = case_when(input$dist == "beta" ~ 0.99999,
                                      .default = NULL)
                 
                 init_mean1 = case_when(input$dist == "norm" ~ 0,
                                        input$dist == "beta" ~ 0.2,
                                        TRUE ~ 1)
                 
                 init_mean2 = case_when(input$dist == "beta" ~ 0.8,
                                        TRUE ~ 4)
                 
                 init_sd1 = case_when(input$dist == "beta" ~ 0.1,
                                      TRUE ~ 1)
                 
                 init_sd2 = case_when(input$dist == "beta" ~ 0.05,
                                      TRUE ~ 2)
                 
                 updateNumericInput(session,"mean1",min = mean_min,max=mean_max,value = init_mean1)
                 updateNumericInput(session,"mean2",min = mean_min,max=mean_max, value = init_mean2)
                 
                 sd1_max = case_when(input$dist == "beta" ~ sqrt(init_mean1*(1-init_mean1))*0.999,
                                     TRUE~ Inf) # For beta: sd^2 must be < mean*(1-mean)
                 sd2_max = case_when(input$dist == "beta" ~ sqrt(init_mean2*(1-init_mean2))*0.999,
                                     TRUE~ Inf) # For beta: sd^2 must be < mean*(1-mean)
                 
                 updateNumericInput(session,"sd1",min = 0.00001,max=sd1_max,value = init_sd1)
                 updateNumericInput(session,"sd2",min = 0.00001,max=sd2_max,value = init_sd2)
                 
                 },ignoreInit = TRUE)
                 
                 observeEvent(c(input$mean1, input$mean2, input$sd1, input$sd2, input$n1, input$n2, input$nsim, input$alpha ),
                              {vals$ss = data.frame(Test=rep("Example of selected tests",2), "Sample.sizes" = "[n1, n2]",value=c(1,0),variable=c("Power","FP"))})
                 
                 
                 observeEvent(input$runsim2,{
                   validate(need(length(input$checkGroup2),"Please select a test"))
                   
                   showPageSpinner()
                   
                   p.try = try(convert_params(dist = input$dist,params = list(list(mean = input$mean1,sd = input$sd1), list(mean = input$mean2,sd = input$sd2))))
                   validate(
                     need(!inherits(p.try,"try-error"),
                          "Need valid distribution parameters")
                   )
                   params = list(list(mean = input$mean1,sd = input$sd1), list(mean = input$mean2,sd = input$sd2))
                   calcs = data.frame(as.data.frame(est_pow_bimodal(n = c(input$n1,input$n2), 
                                                                       alpha = input$alpha, 
                                                                       nsim = input$nsim,
                                                                       dist = input$dist, 
                                                                       params = params,
                                                                       tests = input$checkGroup2)), 
                                      "Sample.sizes" = paste0("[",input$n1,", ", input$n2,"]")
                   )
                   hidePageSpinner()
                   
                   vals$ss = vals$ss[vals$ss$Test != "Example of selected tests",]
                   vals$tbl = vals$tbl[vals$tbl$Test != "Example of selected tests",]
                   vals$ss <- reshape2::melt(calcs,id.vars=c("N","Test","Sample.sizes"))
                   calcs$Distribution = input$dist
                   calcs$'Mean.Diff' = input$mean2 - input$mean1
                   calcs$'SD_FC' = input$sd2/input$sd1
                   vals$tbl <-  rbind(vals$tbl,calcs)

                   })
                 output$pplt <- plotly::renderPlotly({
                   validate(
                     need(is.numeric(input$mean1) ,
                          "Plots will update once all distribution parameters are entered"),
                     need(is.numeric(input$mean2) ,
                          "Plots will update once all distribution parameters are entered"),
                     need(is.numeric(input$sd1) ,
                          "Plots will update once all distribution parameters are entered"),
                     need(is.numeric(input$sd2) ,
                          "Plots will update once all distribution parameters are entered"),
                     need(is.numeric(input$n1) ,
                          "Plots will update once all distribution parameters are entered"),
                     need(is.numeric(input$n2) ,
                          "Plots will update once all distribution parameters are entered")
                   )
                   params = try(convert_params(input$dist,list(list(mean = input$mean1,sd = input$sd1), list(mean = input$mean2,sd = input$sd2))))
                   validate(
                     need(!inherits(params,"try-error"),
                          "Updating initial parameters and constraints- plots will refresh shortly")
                   )
                   p = input$n1/(input$n1 + input$n2)
                   
                   dens_funs <- switch(
                     input$dist,
                     
                     norm = list(
                       f = function(x){ dnorm(x, mean = params[[1]]$mean, sd = params[[1]]$sd)*p +
                              dnorm(x, mean = params[[2]]$mean, sd = params[[2]]$sd)*(1-p)}
                     ),
                     
                     weibull = list(
                       f = function(x){ dweibull(x, shape = params[[1]]$shape, scale = params[[1]]$scale)*p +
                              dweibull(x, shape = params[[2]]$shape, scale = params[[2]]$scale)*(1-p)}
                     ),
                     
                     lnorm = list(
                       f = function(x){ dlnorm(x, meanlog = params[[1]]$meanlog, sdlog = params[[1]]$sdlog)*p +
                              dlnorm(x, meanlog = params[[2]]$meanlog, sdlog = params[[2]]$sdlog)*(1-p)}
                     ),
                     
                     gamma = list(
                       f = function(x){ dgamma(x, shape = params[[1]]$shape, scale = params[[1]]$scale)*p +
                              dgamma(x, shape = params[[2]]$shape, scale = params[[2]]$scale)*(1-p)}
                     ),
                     
                     beta = list(
                       f = function(x){ dbeta(x, shape1 = params[[1]]$shape1, shape2 = params[[1]]$shape2)*p +
                              dbeta(x, shape1 = params[[2]]$shape1, shape2 = params[[2]]$shape2)*(1-p)}
                     )
                     
                   )
                   
                   xmin <- case_when(input$dist == "norm" ~ min(c(input$mean1,input$mean2))-3*max(c(input$sd1,input$sd2)),
                                     TRUE ~ 0.0001)
                   
                   xmax <- case_when(input$dist == "norm" ~ max(c(input$mean1,input$mean2))+3*max(c(input$sd1,input$sd2)),
                                     input$dist == "beta" ~ 1,
                                     TRUE ~ max(c(input$mean1,input$mean2))+5*max(c(input$sd1,input$sd2)))
                   
                    p1 = ggplot2::ggplot() +
                       ggplot2::theme_classic(14) +
                       ggplot2::ylab("Population density") +
                       ggplot2::xlab("Modes")
              
                    p1 <- p1 +
                      ggplot2::stat_function(fun = dens_funs$f,
                                             alpha = 0.5, linewidth = 0.7, color = "black") +
                      scale_x_continuous(limits = c(xmin,xmax))

                  
                   fig1 = plotly::ggplotly(p1)

                   if(vals$ss$Test[1] != "Example of selected tests" ){
                     p2 = plotly::ggplotly(
                       ggplot2::ggplot(data = vals$ss , ggplot2::aes(
                         x = Test, y = value, color = variable
                       )) +
                         ggplot2::geom_point(position = ggplot2::position_dodge(width = .25)) +
                         ggplot2::theme_classic(14) +
                         ggplot2::ylab("Probability") +
                         ggplot2::xlab("Test") +
                         ggplot2::theme(
                           legend.title = ggplot2::element_blank(),
                           axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
                         ) +
                         ggplot2::scale_color_manual(values = c("black", "red")) +
                         ggplot2::coord_cartesian(ylim = c(-.01, 1.01))
                     )
                   } else {
                     p2 = ggplot2::ggplot()+
                       ggplot2::geom_text(ggplot2::aes(1,0.5,label="Please run simulation to plot results",color="darkred"))+
                       ggplot2::theme_classic()+ggplot2::theme(legend.key = ggplot2::element_rect(fill = "white"), legend.text = ggplot2::element_text(color = "white"), legend.title = ggplot2::element_text(color = "white")) +
                       ggplot2::guides(color = ggplot2::guide_legend(override.aes = list(color = NA)))+
                       ggplot2::scale_y_continuous(limits=c(0,1))
                   }

                   fig2 = plotly::ggplotly(p2)

                   plotly::subplot(fig1,
                           fig2,
                           nrows = 1,
                           margin = c(0.02, 0.02, .21, .21))

                 })

                 output$paramsTable <- DT::renderDataTable( vals$tbl )

                 output$testPrint <- shiny::renderPrint( input$checkGroup2 )

                 output$downloadParams <- shiny::downloadHandler(

                   filename = function() {
                     paste0(input$filename, ".csv")
                   },

                   content = function(file) {
                     write.csv(vals$tbl, file, row.names = FALSE)
                   }
                 )

               })
}

## To be copied in the UI
# mod_bimodalityModule_ui("bimodalityModule_1")

## To be copied in the server
# mod_bimodalityModule_server("bimodalityModule_1")
