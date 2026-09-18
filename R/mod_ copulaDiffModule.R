#' copulaDiffModule UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#' @import bsicons
#' @import shinyWidgets
#' @import mvtnorm
#' @import MASS
#' @import shinycssloaders
#' @importFrom shiny NS tagList
mod_copulaDiffModule_ui <- function(id){
  ns <- NS(id)
  
  shinydashboard::tabItem(tabName = 'copuladiff',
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
                                title = tagList( tags$span( "Cluster 1"),
                                                 bsplus::shiny_iconlink() %>%
                                                   bsplus::bs_embed_popover(
                                                     title = "What these control", 
                                                     content =  "Mean, standard deviation of the first cluster. X is the first dimension, Y the second. n and rho apply to both variables; n is the number of samples in cluster 1, rho is the correlation between the two (range -1 to 1).", 
                                                     placement ="right"
                                                   )),
                                div(class = paste0("param-grid-", 1),
                                    # Header row
                                    div(style = "display: flex; align-items: center; gap: 8px;",
                                        tags$div(style = "width: 80px;", ""),
                                        tags$div(class = "colhead", style = "width: 120px;", "n"),
                                        tags$div(class = "colhead", style = "width: 120px;", "rho"),
                                    ),
                                    # Mode 1 row
                                    div(style = "display: flex; align-items: center; gap: 8px;",
                                        tags$div(class = "mode-label", style = "width: 80px; margin-bottom: 16px;", "Both"),
                                        numericInput(ns("n1"), label = NULL, value = 15,  step = 0.1,min = 2, width = "120px"),
                                        numericInput(ns("rho1"),   label = NULL, value = 0,  step = 0.1, min = -1, max = 1, width = "120px"),
                                    ),
                                ),
                                div(class = paste0("param-grid-", 1),
                                    # Header row
                                    div(style = "display: flex; align-items: center; gap: 8px;",
                                        tags$div(style = "width: 80px;", ""),
                                        tags$div(class = "colhead", style = "width: 120px;", "Mean"),
                                        tags$div(class = "colhead", style = "width: 120px;", "SD"),
                                    ),
                                    # X parameters
                                    div(style = "display: flex; align-items: center; gap: 8px;",
                                        tags$div(class = "mode-label", style = "width: 80px; margin-bottom: 16px;", "X"),
                                        numericInput(ns("mean1_1"), label = NULL, value = 0,  step = 0.1, width = "120px"),
                                        numericInput(ns("sd1_1"),   label = NULL, value = 1,  step = 0.1, min = 0.00001, width = "120px"),
                                    ),
                                    # Y parameters
                                    div(style = "display: flex; align-items: center; gap: 8px;",
                                        tags$div(class = "mode-label", style = "width: 80px; margin-bottom: 16px;", "Y"),
                                        numericInput(ns("mean2_1"), label = NULL, value = 4, step = 0.1, width = "120px"),
                                        numericInput(ns("sd2_1"),   label = NULL, value = 4, step = 0.1, min = 0.00001, width = "120px"),
                                    )
                                ),
                                
                                collapsible = T),
                              
                              
                              shinydashboard::box(
                                width = NULL,
                                title = tagList( tags$span( "Cluster 2"),
                                                 bsplus::shiny_iconlink() %>%
                                                   bsplus::bs_embed_popover(
                                                     title = "What these control", 
                                                     content =  "Mean, standard deviation of the first cluster. X is the first dimension, Y the second. n and rho apply to both variables; n is the number of samples in cluster 1, rho is the correlation between the two (range -1 to 1).", 
                                                     placement ="right"
                                                   )),
                                div(class = paste0("param-grid-", 1),
                                    # Header row
                                    div(style = "display: flex; align-items: center; gap: 8px;",
                                        tags$div(style = "width: 80px;", ""),
                                        tags$div(class = "colhead", style = "width: 80px;", "n"),
                                        tags$div(class = "colhead", style = "width: 80px;", "rho"),
                                    ),
                                    # Mode 1 row
                                    div(style = "display: flex; align-items: center; gap: 8px;",
                                        tags$div(class = "mode-label", style = "width: 80px; margin-bottom: 16px;", "Both"),
                                        numericInput(ns("n2"), label = NULL, value = 15,  step = 0.1,min=2, width = "120px"),
                                        numericInput(ns("rho2"),   label = NULL, value = 0,  step = 0.1, min = -1, max = 1, width = "120px"),
                                    ),
                                ),
                                div(class = paste0("param-grid-", 1),
                                    # Header row
                                    div(style = "display: flex; align-items: center; gap: 8px;",
                                        tags$div(style = "width: 80px;", ""),
                                        tags$div(class = "colhead", style = "width: 120px;", "Mean"),
                                        tags$div(class = "colhead", style = "width: 120px;", "SD"),
                                    ),
                                    # X parameters
                                    div(style = "display: flex; align-items: center; gap: 8px;",
                                        tags$div(class = "mode-label", style = "width: 80px; margin-bottom: 16px;", "X"),
                                        numericInput(ns("mean1_2"), label = NULL, value = 4,  step = 0.1, width = "120px"),
                                        numericInput(ns("sd1_2"),   label = NULL, value = 1,  step = 0.1, min = 0.00001, width = "120px"),
                                    ),
                                    # Y parameters
                                    div(style = "display: flex; align-items: center; gap: 8px;",
                                        tags$div(class = "mode-label", style = "width: 80px; margin-bottom: 16px;", "Y"),
                                        numericInput(ns("mean2_2"), label = NULL, value = 10, step = 0.1, width = "120px"),
                                        numericInput(ns("sd2_2"),   label = NULL, value = 2, step = 0.1, min = 0.00001, width = "120px"),
                                    )
                                ),
                                collapsible = T),
                              
                              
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
                                  choices = c('Cluster tests' = "clusters")
                                ),
                                
                                shiny::conditionalPanel(
                                  condition = sprintf('input["%s"] == "clusters"', ns("effect")),
                                  shiny::checkboxGroupInput(
                                    inputId = ns('clust'),
                                    label = 'Select Test(s):',
                                    choices = c( "Spherical, equal volume" = "mclust_EII",
                                                 "Spherical, unequal volume" = "mclust_VII",
                                                  "Diagonal, equal volume" = "mclust_EEI",
                                                  "Diagonal, varying volume, varying shape" = "mclust_VVI",
                                                  "Same volume, shape, orientation" = "mclust_EEE",
                                                  "Varying volume, shape, and volume" = "mclust_VVV",
                                                  "sigclust" = "sigclust")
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

#' copulaDiffModule Server Functions
#'
#' @noRd
mod_copulaDiffModule_server <- function(id){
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
      
      
      sd1_max = case_when(input$dist == "beta" ~ sqrt(input$mean1*(1-input$mean1))*0.999,
                          TRUE~ 0.00001) # For beta: sd^2 must be < mean*(1-mean)
      sd2_max = case_when(input$dist == "beta" ~ sqrt(input$mean2*(1-input$mean2))*0.999,
                          TRUE~ 0.00001) # For beta: sd^2 must be < mean*(1-mean)
      
      updateNumericInput(session,"sd1_1",min = 0.00001,max=sd1_max,value = init_sd1)
      updateNumericInput(session,"sd2_1",min = 0.00001,max=sd2_max,value = init_sd2)
      
      
      updateNumericInput(session,"sd1_2",min = 0.00001,max=sd1_max,value = init_sd1*0.5)
      updateNumericInput(session,"sd2_2",min = 0.00001,max=sd2_max,value = init_sd2*0.5)
      
    },ignoreInit = TRUE)  
    
    
    
    
    observeEvent(input$runsim3,{
      validate(need(length(input$clust),"Please select a test"))
      showPageSpinner()
      params = list(cluster1 = list(list(mean = input$mean1_1,sd = input$sd1_1),list(mean = input$mean2_1,sd = input$sd2_1)),
                    cluster2 = list(list(mean = input$mean1_2,sd = input$sd1_2),list(mean = input$mean2_2,sd = input$sd2_2)))
      

      calcs = data.frame(data.frame(est_pow_2_clust_copula(n = c(input$n1,input$n2),
                                                       alpha = input$alpha,
                                                       nsim = input$nsim,
                                                       dist = input$dist,
                                                       params = params,
                                                       tests = input$clust)),
                         Sample.sizes = paste0("[",input$n1_1,"/",input$n2_1,", ",input$n1_1,"/",input$n2_1,"]"),
                         Parameters_Group_A = paste(paste(names(unlist(params$cluster1)), unlist(params$cluster1), sep = ": "),collapse=" "),
                         Parameters_Group_B = paste(paste(names(unlist(params$cluster2)), unlist(params$cluster2), sep = ": "),collapse=" "))

      print(calcs)
      hidePageSpinner()
      # vals$ss = vals$ss[vals$ss$Test != "Example of selected tests",]
      # vals$tbl = vals$tbl[vals$tbl$Test != "Example of selected tests",]
      # vals$ss <- reshape2::melt(calcs,id.vars=c("Test","Sample.sizes","Parameters_Group_A","Parameters_Group_B"))
      # calcs$Distribution = input$dist
      # vals$tbl <-  rbind(vals$tbl,calcs)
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
        need(is.numeric(input$n1) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$n2) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$rho1) ,
             "Plots will update once all distribution parameters are entered"),
        need(is.numeric(input$rho2) ,
             "Plots will update once all distribution parameters are entered")
      )

      params.all <- list(cluster1 = list(list(mean = input$mean1_1,sd = input$sd1_1),list(mean = input$mean2_1,sd = input$sd2_1)),
                         cluster2 = list(list(mean = input$mean1_2,sd = input$sd1_2),list(mean = input$mean2_2,sd = input$sd2_2)))

      params <- try(list(cluster1 = convert_params(input$dist,params.all$cluster1),
                         cluster2 = convert_params(input$dist,params.all$cluster2)))
      xmin <- case_when(input$dist == "norm" ~ min(c(input$mean1_1,input$mean2_1,input$mean1_2,input$mean2_2))-
                          3*max(c(input$sd1_1,input$sd2_1,input$sd1_2,input$sd2_2)),
                        TRUE ~ 0.0001)

      xmax <- case_when(input$dist == "norm" ~ max(c(input$mean1_1,input$mean2_1,input$mean1_2,input$mean2_2))+
                          3*max(c(input$sd1_1,input$sd2_1,input$sd1_2,input$sd2_2)),
                        input$dist == "beta" ~ 1,
                        TRUE ~ max(c(input$mean1_1,input$mean2_1,input$mean1_2,input$mean2_2))+
                          5*max(c(input$sd1_1,input$sd2_1,input$sd1_2,input$sd2_2)))
      #This is necessary for good kde2d kernel estimation
      p <- input$n1/(input$n1 + input$n2)
      n1_draw = floor(p*5000)
      n_draw.vec = c(n1_draw, 5000-n1_draw)

      get_copula <- function(qmarg1, qmarg2, n_cop, rho){
        R <- rbind(c(1,rho),c(rho,1))
        dat <- mvtnorm::rmvnorm(n_cop, mean = c(0,0), sigma = R)
        dat[,1] <- qmarg1(pnorm(dat[,1]))
        dat[,2] <- qmarg2(pnorm(dat[,2]))
        return(dat)
      }

      draw_cop_norm = function(n_draw, p_list, rho_draw) {
        get_copula(
          qmarg1 = function(u) qnorm(u, mean = p_list[[1]]$mean, sd = p_list[[1]]$sd),
          qmarg2 = function(u) qnorm(u, mean = p_list[[2]]$mean, sd = p_list[[2]]$sd),
          n_cop = n_draw, rho = rho_draw
        )
      }

      draw_cop_weibull = function(n_draw, p_list, rho_draw) {
        get_copula(
          qmarg1 = function(u) qweibull(u, shape = p_list[[1]]$shape, scale = p_list[[1]]$scale),
          qmarg2 = function(u) qweibull(u, shape = p_list[[2]]$shape, scale = p_list[[2]]$scale),
          n_cop = n_draw, rho = rho_draw
        )
      }

      draw_cop_lnorm = function(n_draw, p_list, rho_draw) {
        get_copula(
          qmarg1 = function(u) qlnorm(u, meanlog = p_list[[1]]$meanlog, sdlog = p_list[[1]]$sdlog),
          qmarg2 = function(u) qlnorm(u, meanlog = p_list[[2]]$meanlog, sdlog = p_list[[2]]$sdlog),
          n_cop = n_draw, rho = rho_draw
        )
      }

      draw_cop_gamma = function(n_draw, p_list, rho_draw) {
        get_copula(
          qmarg1 = function(u) qgamma(u, shape = p_list[[1]]$shape, scale = p_list[[1]]$scale),
          qmarg2 = function(u) qgamma(u, shape = p_list[[2]]$shape, scale = p_list[[2]]$scale),
          n_cop = n_draw, rho = rho_draw
        )
      }

      draw_cop_beta = function(n_draw, p_list, rho_draw) {
        get_copula(
          qmarg1 = function(u) qbeta(u, shape1 = p_list[[1]]$shape1, shape2 = p_list[[1]]$shape2),
          qmarg2 = function(u) qbeta(u, shape1 = p_list[[2]]$shape1, shape2= p_list[[2]]$shape2),
          n_cop = n_draw, rho = rho_draw
        )
      }

    draw_fun <- switch(input$dist,
                       norm    = draw_cop_norm,
                       weibull = draw_cop_weibull,
                       lnorm   = draw_cop_lnorm,
                       gamma   = draw_cop_gamma,
                       beta    = draw_cop_beta
    )
    
      dat <- rbind(draw_fun(n_draw = n_draw.vec[1], p_list = params$cluster1, rho_draw = input$rho1),
                   draw_fun(n_draw = n_draw.vec[2], p_list = params$cluster2, rho_draw = input$rho2))

      # Step 2: estimate
      df   <- as.data.frame(dat); colnames(df) <- c("X1", "X2")
      dens <- MASS::kde2d(df$X1, df$X2, n = 200)

      # Step 3: plot
      dens_df         <- expand.grid(X1 = dens$x, X2 = dens$y)
      dens_df$density <- as.vector(dens$z)

      p1 <- ggplot(dens_df, aes(X1, X2, z = density)) +
        geom_contour(aes(color = after_stat(level))) +
        scale_color_viridis_c() +
        theme_minimal() + theme(legend.position = "none")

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
        write.csv(paramsTable(), file, row.names = FALSE)
      }
    )
  })
}

## To be copied in the UI
# mod_copulaDiffModule_ui("copulaDiffModule")

## To be copied in the server
# mod_copulaDiffModule_server("copulaDiffModule")
