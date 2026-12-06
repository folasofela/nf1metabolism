# ShinyR-DAM shiny application for analyzing data recorded by Trikinetics Drosophila Activity Monitor System
# Code developed by Karol Cichewicz, Jay Hirsh lab, University of Virginia, Charlottesville

# You can run the application by clicking
# the 'Run App' button above.

# Loads required libraries

library(shiny)
library(colourpicker)
library(plyr)
library(ggplot2)
library(dplyr)
library(zoo)
library(gtools)
library(scales)
library(gridExtra)
library(data.table)
library(Kmisc)
library(lubridate)
library(grid)
# library(shinyjs)
# jscode <- "shinyjs.closeWindow = function() { window.close(); }"


# Define UI for the application
ui <- fluidPage(
  fluidRow(
    column(1,
      offset = 11,
      # useShinyjs(),
      # extendShinyjs(text = jscode, functions = c("closeWindow")),
      tags$head(
        tags$style(HTML("#close{background-color:#da6d63}"))
      ),
      actionButton("close", "Exit App")
    )
  ),
  # This blocks printing any errors in the Shiny UI. These errors are mostly uninterpretable to a user anyway.
  # Use with Caution, disable during development :)
  tags$style(
    type = "text/css",
    ".shiny-output-error { visibility: hidden; }",
    ".shiny-output-error:before { visibility: hidden; }"
  ),
  actionButton("browser", "Trigger browser()"),
  tabsetPanel(
    tabPanel(
      h4("Settings and Daily Locomotor Activity", style = "color: #2750D6;"),
      source("Settings_and_daily_locomotor_activity_ui.R", local = TRUE)[1]
    ),

    ### Activity Profiles ###

    tabPanel(
      h4("Activity Profiles", style = "color: #2750D6;"),
      tags$br(),
      source("Activity_profiles_ui.R", local = TRUE)[1]
    ),


    ## Sleep analysis ##

    tabPanel(
      h4("Sleep Analysis", style = "color: #2750D6;"),
      tags$br(),
      source("Sleep_analysis_ui.R", local = TRUE)[1]
    ),


    #### Actograms ###
    tabPanel(
      h4("Actograms", style = "color: #2750D6;"),
      tags$br(),
      source("Actograms_ui.R", local = TRUE)[1]
    ),




    #### Circadian Period Analysis ###
    tabPanel(
      h4("Circadian Period Analysis", style = "color: #2750D6;"),
      tags$br(),
      source("Circadian_period_ui.R", local = TRUE)[1]
    )

    ### Documentation ###

    # tabPanel(h4("Documentation", style = "color: #2750D6;"),

    # source("Documentation.R", local = TRUE)[1]
    # ),

    # tabPanel(h5(
    # ))
  )
)

###################################  SERVER  ###################################

# Define server logic
server <- function(input, output, session) {
  # Sets max file upload to 300 MB. Default is 5 MB.
  options(shiny.maxRequestSize = 1000 * 1024^2)

  ## Browser##
  observeEvent(input$browser, {
    browser()
    1 + 1
  })
  ### Initial Data pre-processing, including error messages ###
  source("Settings_and_daily_locomotor_activity_server.R", local = TRUE)


  ### Daily locomotor activity analysis plots ###
  source("Daily_locomotor_activity_plots_server.R", local = TRUE)


  ### Activity Profiles ###
  source("Activity_profiles_server.R", local = TRUE)


  ### Sleep analysis ###

  source("Sleep_analysis_server.R", local = TRUE)


  ### Actograms ####
  source("Actograms_server.R", local = TRUE)


  #### Circadian Period analysis ####
  source("Circadian_period_server.R", local = TRUE)

  ### ZIPPED DOWNLOADER###

  output$downloadZipped <- downloadHandler(
    filename = "MY DATASET.zip",
    content = function(fname) {
      # tmpdir <- tempdir()
      # setwd(tempdir())
      # print(tempdir())
      write.csv(general_summary(), file = "Daily_locomotor_activity.csv")
      write.csv(summary_by_fly_alive(), file = "Average_individual_daily_locomotor_activity.csv")
      write.csv(melted_by_day(), file = "Individual daily locomotor activity data.csv")
      write.csv(summary_by_date(), file = "Locomotor_activity_by_day.csv")
      write.csv(activity_condition_phase(), file = "Daytime_nighttime_activity_in_LD.csv")
      write.csv(Night_Day_ratio(), file = "Nighttime_daytime_activity_ratio.csv")
      write.csv(mean_and_median(), file = "Daily_activity_profiles.csv")
      write.csv(activity_30min_mean(), file = "Average_activity_profiles_in_LD.csv")
      write.csv(individual_slp_act_bout_df(), file = "Individual_sleep_activity_bout_data.csv")
      write.csv(sleep_30min_mean(), file = "Average_sleep_profiles_in_LD.csv")
      write.csv(sleep_per_individual_light_phase(), file = "Individual_day_night_sleep.csv")
      write.csv(mean_of_sleep_per_condition_by_day(), file = "Daily_sleep_profiles.csv")
      write.csv(mean_and_median(), file = "Mean_and_median_actogram_data.csv")
      write.csv(melted(), file = "Individual_actogram_data.csv")
      write.csv(alive(), file = "List_of_alive_flies.csv")
      write.csv(counts_waking(), file = "Activity Index Data.csv")
      write.csv(act_sleep_length(), file = "Activity-Sleep-Length.csv")
      write.csv(sum_of_sleep_per_condition(), file = "sum sleep.csv")
      write.csv(sleep_df_matched_alive_LD_binned(), file = "binned_sleep_indiv.csv")
      write.csv(mean_of_sleep_per_condition_binned(), file = "binned_sleep_average.csv")
      write.csv(mean_of_sleep_per_condition_binned_day2(), file = "binned_sleep_day2.csv")

      print(fs)

      zip(zipfile = fname, files = fs)
      unlink(fs)
    },
    contentType = "application/zip"
  )
  fs <- c(
    "Daily_locomotor_activity.csv",
    "Individual daily locomotor activity data.csv",
    "Average_individual_daily_locomotor_activity.csv",
    "Locomotor_activity_by_day.csv",
    "Daytime_nighttime_activity_in_LD.csv",
    "Nighttime_daytime_activity_ratio.csv",
    "1_Mean activity per day in LD.png", "1_Mean activity per day in DD.png", "2_Activity per day in LD.png", "2_Activity per day in DD.png", "3_Activity distributions in LD.png", "3_Activity distributions in DD.png", "4_Daily Locomotor Activity in LD Stats.png", "4_Daily Locomotor Activity in DD Stats.png", "5_Locomotor Activity by Day.png", "6_Daytime vs nighttime activity.png", "7_Nighttime_Daytime activity ratio.png", "8_Night Day Activity Stats.png", "Daily_activity_profiles.csv", "Average_activity_profiles_in_LD.csv", "10_Average activity profiles.png", "9_Daily activity profiles.png", "11_Daily Sleep Profiles.png", "12_Average Sleep Profiles.png", "13_Total Sleep.png", "14_Total Sleep Stats.png", "15_Daytime Sleep.png", "16_Nighttime Sleep.png", "17_Night Day Sleep Stats.png", "18_Sleep Bout Length.png", "19_Sleep Bout Number.png", "20_Sleep Bout Length Number Stats.png", "21_Activity Bout Length.png", "22_Activity Bout Number.png", "23_Activity Bout Length Number Stats.png", "24_Sleep vs Activity Lengths.png", "25_Sleep vs Activity Length Stats.png", "26_Sleep vs Activity Length Ratio.png", "27_Sleep vs Activity Length Ratio Stats.png", "Mean Actograms.png", "Median Actograms.png", "Individual Actograms.pdf", "Mean_and_median_actogram_data.csv", "Individual_actogram_data.csv", "List_of_alive_flies.csv", "e_Counts Per Waking Ratio.png", "Activity Index Data.csv", "e_Activity histograms.png"
  )
  observeEvent(input$close, {
    # js$closeWindow()
    unlink(fs)
    # stopApp()
  })
  session$onSessionEnded({
    function() {
      observeEvent(session$onSessionEnded, {
        unlink(fs)
        # stopApp()
      })
    }
  })
}

# Run the application
shinyApp(ui = ui, server = server, enableBookmarking = "server")
