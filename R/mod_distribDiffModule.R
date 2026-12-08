#' distribDiffModule UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#' @import bsicons
#' @import shinyWidgets
#' @import shinycssloaders
#' @importFrom shiny NS tagList
mod_distribDiffModule_ui <- function(id){
  ns <- NS(id)

  shinydashboard::tabItem(tabName = 'distribdiff',
                          shiny::fluidRow(
                            shinyjs::useShinyjs(),
                            shiny::column(
                              width = 3,
                              shinydashboard::box(
                                width = NULL,
                                title = tagList("Global settings",
                                bsplus::shiny_iconlink() %>%
                                    bsplus::bs_embed_popover(
                                      title = "What these control", 
                                      content =  "Distribution determines what’s simulated. Alpha and nsim control inference threshold and simulation precision (larger nsim will increase run time).", 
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
                                title = tagList( tags$span(style = "color:#5858b9", "Mixture 1"),
                                                bsplus::shiny_iconlink() %>%
                                                  bsplus::bs_embed_popover(
                                                    title = "What these control", 
                                                    content =  "Mean, standard deviation, and sample size for first and second modes of the first mixture/group shown in blue", 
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
                                        numericInput(ns("mean1_1"), label = NULL, value = 0,  step = 0.1, width = "80px"),
                                        numericInput(ns("sd1_1"),   label = NULL, value = 1,  step = 0.1, min = 0.00001, width = "80px"),
                                        numericInput(ns("n1_1"),    label = NULL, value = 15, step = 1,   min = 2, width = "80px")
                                    ),
                                    # Mode 2 row
                                    div(style = "display: flex; align-items: center; gap: 8px;",
                                        tags$div(class = "mode-label", style = "width: 80px; margin-bottom: 16px;", "Mode 2"),
                                        numericInput(ns("mean2_1"), label = NULL, value = 4, step = 0.1, width = "80px"),
                                        numericInput(ns("sd2_1"),   label = NULL, value = 4, step = 0.1, min = 0.00001, width = "80px"),
                                        numericInput(ns("n2_1"),    label = NULL, value = 15, step = 1,  min = 2, width = "80px")
                                    )
                                ),collapsible = T),
                              
                            
                            shinydashboard::box(
                              
                              width = NULL,
                              title = tagList( tags$span(style = "color:#b95858", "Mixture 2"),
                                               bsplus::shiny_iconlink() %>%
                                                 bsplus::bs_embed_popover(
                                                   title = "What these control", 
                                                   content =  "Mean, standard deviation, and sample size for first and second modes of the second mixture/group shown in red", 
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
                                      numericInput(ns("mean1_2"), label = NULL, value = 0,  step = 0.1, width = "80px"),
                                      numericInput(ns("sd1_2"),   label = NULL, value = 4,  step = 0.1, min = 0.00001, width = "80px"),
                                      numericInput(ns("n1_2"),    label = NULL, value = 15, step = 1,   min = 2, width = "80px")
                                  ),
                                  # Mode 2 row
                                  div(style = "display: flex; align-items: center; gap: 8px;",
                                      tags$div(class = "mode-label", style = "width: 80px; margin-bottom: 16px;", "Mode 2"),
                                      numericInput(ns("mean2_2"), label = NULL, value = 4, step = 0.1, width = "80px"),
                                      numericInput(ns("sd2_2"),   label = NULL, value = 0.25, step = 0.1, min = 0.00001, width = "80px"),
                                      numericInput(ns("n2_2"),    label = NULL, value = 15, step = 1,  min = 2, width = "80px")
                                  )
                              ),collapsible = T),
                            
                            
                            shinydashboard::box(
                              
                              width = NULL,
                              title = tagList( "Test selection",
                                               bsplus::shiny_iconlink() %>%
                                                 bsplus::bs_embed_popover(
                                                   title = "What these control", 
                                                   content =  "Three sets of tests to choose from. You may pick as many as you want and you may select more than one type of test (e.g. a mean difference and a variance difference), but it will increase run time.", 
                                                   placement ="right"
                                                 )),
                                shinyWidgets::pickerInput(
                                  inputId = ns('effect'),
                                  label = 'Select Effect:',
                                  choices = c('Mean differences' = "Mean", 'Unequal variances' = "Variance", 'Different distributions' = "Distribution")
                                ),

                                shiny::conditionalPanel(
                                  condition = sprintf('input["%s"] == "Distribution"', ns("effect")),
                                  shiny::checkboxGroupInput(
                                    inputId = ns('meanvar'),
                                    label = 'Select Test(s):',
                                    choices = c('Anderson-Darling' = "ad",
                                               'Kolmogorov–Smirnov' = "ks",
                                               'Cramer-Von Mises' = "cvm",
                                               'DTS' = "dts",
                                               "Wasserstein test" = "wass",
                                               "Kuiper test" = "kuiper")
                                  )
                                  ),

                                shiny::conditionalPanel(
                                  condition = sprintf('input["%s"] == "Mean"', ns('effect')),
                                  shiny::checkboxGroupInput(
                                    inputId = ns('meaneff'),
                                    label = 'Mean Methods',
                                    choices = c("Welch's t-test" = "welch",
                                                "Student's t-test" = 'ANOVA',
                                                "Ranked t-test" = 'Non-parametric ANOVA',
                                                "Permutation test of the mean" = 'Permutations (Raw)')
                                  )
                                ),
                                
                                shiny::conditionalPanel(
                                  condition = sprintf('input["%s"] == "Variance"', ns('effect')),
                                  shiny::checkboxGroupInput(
                                    inputId = ns('vareff'),
                                    label = 'Variance Methods',
                                    choices = c("Levene's test" = "levene",
                                                "Bartlett's test" = "bartlett",
                                                "F-test" = "f_test",
                                                "Fligner-Killeen test" = "fligner",
                                                'Permutations (MAD)',
                                                'Permutations (Gini Index)',
                                                'Permutations (SD)')
                                  )
                                ),
                              shiny::h5("To run simulations, be sure all of your parameters are set as desired and hit the 'Run Simulation' button. Please be patient as simualtions can take awhile to run."),
                              
                              shinyWidgets::actionBttn(inputId = ns("runsim3"),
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
                                  value = "params3"
                                ),

                                shinyWidgets::downloadBttn(
                                  outputId = ns("downloadParams"),
                                  label = "Download",
                                  style = "gradient",
                                  color = "primary",
                                  size = "sm"
                                ),
                              collapsible = T)
                            ), # END FIRST COLUMN

                            shiny::column(
                              width = 9,
                              shinydashboard::box(width = NULL,
                                                  plotly::plotlyOutput(ns("pplt")),
                                                  DT::dataTableOutput(ns("paramsTable"))
                              ) # END box
                            ) # END column
                          ) # END fluidRow
  ) # END tabItem
}

#' distribDiffModule Server Functions
#'
#' @noRd
mod_distribDiffModule_server <- function(id){
  moduleServer( id, function(input, output, session){
    vals <- reactiveValues(ss = data.frame(Test=rep("Example of selected tests",2), Sample.sizes = "[n1, n2]",value=c(1,0),variable=c("Power","FP")),
                           tbl = data.frame(Distribution = "TBD",Parameters_Group_A = c(""),Parameters_Group_B = c(""), Test="Example of selected tests", Power=1,FP = 0, "Sample.sizes" = "[n1, n2]"))

    #If any params are reset, the output plot should be reset accordingly
    observeEvent(c(input$nsim, input$alpha,
                   input$mean1_1, input$sd1_1, input$n1_1,
                   input$mean2_1, input$sd2_1, input$n2_1,
                   input$mean1_2, input$sd1_2, input$n1_2,
                   input$mean2_2, input$sd2_2, input$n2_2),
                 {vals$ss = data.frame(Test=rep("Example of selected tests",2),  "Sample.sizes" = "[n1, n2]", value=c(1,0),variable=c("Power","FP"))})
   
    observeEvent(input$dist,{
      vals$ss = data.frame(Test=rep("Example of selected tests",2),  "Sample.sizes" = "[n1, n2]", value=c(1,0),variable=c("Power","FP"))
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
      
      updateNumericInput(session,"mean1_1",min = mean_min,max=mean_max,value = init_mean1)
      updateNumericInput(session,"mean2_1",min = mean_min,max=mean_max, value = init_mean2)
      
      updateNumericInput(session,"mean1_2",min = mean_min,max=mean_max,value = init_mean1*0.5)
      updateNumericInput(session,"mean2_2",min = mean_min,max=mean_max, value = init_mean2*0.5)
      
      
      sd1_max_1 = case_when(input$dist == "beta" ~ sqrt(init_mean1*(1-init_mean1))*0.999,
                          TRUE~ Inf) # For beta: sd^2 must be < mean*(1-mean)
      sd2_max_1 = case_when(input$dist == "beta" ~ sqrt(init_mean2*(1-init_mean2))*0.999,
                          TRUE~ Inf) # For beta: sd^2 must be < mean*(1-mean)
      sd1_max_2 = case_when(input$dist == "beta" ~ sqrt((init_mean1*0.5)*(1-init_mean1*0.5))*0.999,
                          TRUE~ Inf) # For beta: sd^2 must be < mean*(1-mean)
      sd2_max_2 = case_when(input$dist == "beta" ~ sqrt((init_mean2*0.5)*(1-init_mean2*0.5))*0.999,
                          TRUE~ Inf) # For beta: sd^2 must be < mean*(1-mean)
      
      updateNumericInput(session,"sd1_1",min = 0.00001,max=sd1_max_1,value = init_sd1)
      updateNumericInput(session,"sd2_1",min = 0.00001,max=sd2_max_1,value = init_sd2)
      
      
      updateNumericInput(session,"sd1_2",min = 0.00001,max=sd1_max_2,value = init_sd1*0.5)
      updateNumericInput(session,"sd2_2",min = 0.00001,max=sd2_max_2,value = init_sd2*0.5)
      
      },ignoreInit = TRUE)  
      
      
    
    
    observeEvent(input$runsim3,{
        validate(need(length(c(input$meaneff,
                               input$vareff,
                               input$meanvar)),"Please select a test"))
      
        showPageSpinner()
        params = list(group1 = list(list(mean = input$mean1_1,sd = input$sd1_1),list(mean = input$mean2_1,sd = input$sd2_1)),
                     group2 = list(list(mean = input$mean1_2,sd = input$sd1_2),list(mean = input$mean2_2,sd = input$sd2_2)))

        calcs = data.frame(data.frame(est_pow_2_mixtures(n_group1 = c(input$n1_1,input$n2_1),
                                                            n_group2 = c(input$n1_2,input$n2_2),
                                                            alpha = input$alpha,
                                                            nsim = input$nsim,
                                                            dist = input$dist,
                                                            params = params,
                                                            tests = c(input$meaneff,
                                                             input$vareff,
                                                             input$meanvar))),
                              Sample.sizes = paste0("[",input$n1_1,"/",input$n2_1,", ",input$n1_1,"/",input$n2_1,"]"),
                              Parameters_Group_A = paste(paste(names(unlist(params$group1)), unlist(params$group1), sep = ": "),collapse=" "),
                              Parameters_Group_B = paste(paste(names(unlist(params$group2)), unlist(params$group2), sep = ": "),collapse=" "))
        
      hidePageSpinner()
        
      vals$ss = vals$ss[vals$ss$Test != "Example of selected tests",]
      vals$tbl = vals$tbl[vals$tbl$Test != "Example of selected tests",]
      vals$ss <- reshape2::melt(calcs,id.vars=c("Test","Sample.sizes","Parameters_Group_A","Parameters_Group_B"))
      calcs$Distribution = input$dist
      vals$tbl <-  rbind(vals$tbl,calcs)
    })

    output$pplt <- plotly::renderPlotly({
      
      validate(
        need(is.numeric(input$mean1_1) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$mean2_1) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$mean1_2) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$mean2_2) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$sd1_1) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$sd2_1) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$sd1_2) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$sd2_2) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$n1_1) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$n2_1) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$n1_2) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$n2_2) ,
             "Plots will update once all distribution parameters are entered")
      )
      
      params.all <- list(group1 = list(list(mean = input$mean1_1,sd = input$sd1_1),list(mean = input$mean2_1,sd = input$sd2_1)),
                    group2 = list(list(mean = input$mean1_2,sd = input$sd1_2),list(mean = input$mean2_2,sd = input$sd2_2)))
      
      params <- try(list(group1 = convert_params(input$dist,params.all$group1),
                        group2 = convert_params(input$dist,params.all$group2)))
      
      xmin <- case_when(input$dist == "norm" ~ min(c(input$mean1_1,input$mean2_1,input$mean1_2,input$mean2_2))-
                          3*max(c(input$sd1_1,input$sd2_1,input$sd1_2,input$sd2_2)),
                        TRUE ~ 0.0001)
      
      xmax <- case_when(input$dist == "norm" ~ max(c(input$mean1_1,input$mean2_1,input$mean1_2,input$mean2_2))+
                          3*max(c(input$sd1_1,input$sd2_1,input$sd1_2,input$sd2_2)),
                        input$dist == "beta" ~ 1,
                        TRUE ~ max(c(input$mean1_1,input$mean2_1,input$mean1_2,input$mean2_2))+
                          5*max(c(input$sd1_1,input$sd2_1,input$sd1_2,input$sd2_2)))
      
      p <- list(input$n1_1/(input$n1_1 + input$n2_1), input$n1_2/(input$n1_2 + input$n2_2))

      dens_funs <- switch(
        input$dist,
        
        norm = list(
          f1 = function(x){ dnorm(x, mean = params$group1[[1]]$mean, sd = params$group1[[1]]$sd)*p[[1]] +
              dnorm(x, mean = params$group1[[2]]$mean, sd = params$group1[[2]]$sd)*(1-p[[1]])},
          f2 = function(x){ dnorm(x, mean = params$group2[[1]]$mean, sd = params$group2[[1]]$sd)*p[[2]] +
              dnorm(x, mean = params$group2[[2]]$mean, sd = params$group2[[2]]$sd)*(1-p[[2]])}
        ),
        
        weibull = list(
          f1 = function(x){ dweibull(x, shape = params$group1[[1]]$shape, scale = params$group1[[1]]$scale)*p[[1]] +
              dweibull(x, shape = params$group1[[2]]$shape, scale = params$group1[[2]]$scale)*(1-p[[1]])},
          f2 = function(x){ dweibull(x, shape = params$group2[[1]]$shape, scale = params$group2[[1]]$scale)*p[[2]] +
            dweibull(x, shape = params$group2[[2]]$shape, scale = params$group2[[2]]$scale)*(1-p[[2]])}
        ),
        
        lnorm = list(
          f1 = function(x){ dlnorm(x, meanlog = params$group1[[1]]$meanlog, sdlog = params$group1[[1]]$sdlog)*p[[1]] +
              dlnorm(x, meanlog = params$group1[[2]]$meanlog, sdlog = params$group1[[2]]$sdlog)*(1-p[[1]])},
          f2 = function(x){ dlnorm(x, meanlog = params$group2[[1]]$meanlog, sdlog = params$group2[[1]]$sdlog)*p[[2]] +
              dlnorm(x, meanlog = params$group2[[2]]$meanlog, sdlog = params$group2[[2]]$sdlog)*(1-p[[2]])}
        ),
        
        gamma = list(
          f1 = function(x){ dgamma(x, shape = params$group1[[1]]$shape, scale = params$group1[[1]]$scale)*p[[1]] +
              dgamma(x, shape = params$group1[[2]]$shape, scale = params$group1[[2]]$scale)*(1-p[[1]])},
          f2 = function(x){ dgamma(x, shape = params$group2[[1]]$shape, scale = params$group2[[1]]$scale)*p[[2]] +
              dgamma(x, shape = params$group2[[2]]$shape, scale = params$group2[[2]]$scale)*(1-p[[2]])}
        ),
        
        beta = list(
          f1 = function(x){ dbeta(x, shape1 = params$group1[[1]]$shape1, shape2 = params$group1[[1]]$shape2)*p[[1]] +
              dbeta(x, shape1 = params$group1[[2]]$shape1, shape2 = params$group1[[2]]$shape2)*(1-p[[1]])},
          f2 = function(x){ dbeta(x, shape1 = params$group2[[1]]$shape1, shape2 = params$group2[[1]]$shape2)*p[[2]] +
              dbeta(x, shape1 = params$group2[[2]]$shape1, shape2 = params$group2[[2]]$shape2)*(1-p[[2]])}
        )
      )

      
      p1 <- ggplot2::ggplot() +
        ggplot2::theme_classic(14) +
        ggplot2::ylab("Population density") +
        ggplot2::xlab("Modes") +
        ggplot2::theme(legend.title = ggplot2::element_blank()) +
        ggplot2::scale_color_manual(values =
                                      c("#5858b9", "#b95858"))
      
      p1 <- p1 +
        ggplot2::stat_function(fun = dens_funs$f1,
                               alpha=0.75, linewidth = 0.7, color = "#5858b9" ) +
        ggplot2::stat_function(fun = dens_funs$f2,
                               alpha=0.75, linewidth = 0.7, color = "#b95858") +
        scale_x_continuous(limits = c(xmin,xmax))
      
      
      fig1 = plotly::ggplotly(p1)

      if(vals$ss$Test[1] != "Example of selected tests" ){
        p2 = ggplot2::ggplot(data =vals$ss, ggplot2::aes(
          x = Test, y = value, color = variable
        )) + ggplot2::geom_point(position = ggplot2::position_dodge(width = .25)) +
          ggplot2::theme_classic(14) +
          ggplot2::ylab("Probability") +
          ggplot2::xlab("Test") +
          ggplot2::labs(color=NULL)+
          ggplot2::theme(
            legend.title = ggplot2::element_blank(),
            axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
          ) +
          ggplot2::scale_color_manual(values = c("black", "red")) +
          ggplot2::coord_cartesian(ylim = c(-.01, 1.01))
      }  else {
        p2 = ggplot2::ggplot()+
          ggplot2::theme_classic(14) +
          ggplot2::geom_text(ggplot2::aes(1,0.5,label="Please run simulation to plot results",color="darkred"))+
          ggplot2::theme_classic()+ggplot2::theme(legend.key = ggplot2::element_rect(fill = "white"), legend.text = ggplot2::element_text(color = "white"), legend.title = ggplot2::element_text(color = "white")) +
          ggplot2::guides(color = ggplot2::guide_legend(override.aes = list(color = NA)))+
          ggplot2::scale_y_continuous(limits=c(0,1))
      }

      fig2 = plotly::ggplotly(p2)

      plotly::subplot(fig1, fig2, nrows=1,margin=c(0.02,0.02,.21,.21))

    })



    output$paramsTable <- DT::renderDataTable( vals$tbl )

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
# mod_distribDiffModule_ui("distribDiffModule_1")

## To be copied in the server
# mod_distribDiffModule_server("distribDiffModule_1")
