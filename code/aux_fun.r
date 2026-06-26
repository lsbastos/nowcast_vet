data.prep <- function(dataset,
                      date_onset,
                      date_report,
                      group_var = NULL,
                      unit = "weeks", # days, weeks, months
                      wdw = 30,
                      Dmax = 10,
                      K = 0
                      ){
  
  if(is.null(group_var)){
    data.clean <- dataset |>
      dplyr::select({{date_report}}, {{date_onset}})  |>
      tidyr::drop_na({{date_report}}) |> 
      dplyr::rename(date_report = {{date_report}},
                    date_onset = {{date_onset}}) 
    
  } else {
    data.clean <- dataset  |>
      dplyr::select({{date_report}}, {{date_onset}}, {{group_var}})  |>
      tidyr::drop_na({{date_report}}) |> 
      dplyr::rename(date_report = {{date_report}},
                    date_onset = {{date_onset}},
                    group_var = {{group_var}}) 
  }
  

  UNIT = case_when(
    # Keeping as it is
    unit == "days" ~ 1, 
    unit == "weeks" ~ 7,
    unit == "months" ~ 30, 
    TRUE ~ stop("Unknown unit! Accepted values are: days, weeks, months")
  )
  
  data.clean = data.clean |> 
    mutate(
      Delay = as.numeric(date_report - date_onset) / UNIT |>  floor(),
      
      date_onset = case_when(
        # Keeping as it is
        unit == "days" ~ date_onset, 
        # Fixing all dates as the Sunday of the week
        unit == "weeks" ~ date_onset - as.numeric(format(date_onset, "%w")),
        # Fixing as the 15th day of the month
        unit == "months" ~ format(Today, "%Y-%m-15") |> dmy(),
        TRUE ~ 0
      ),
    ) |> 
    # Excluindo atrasos negativos
    filter(Delay  < 0 )
    
  ## Parameters of Nowcasting estimate
  Tmax <- max(data.clean |>
                dplyr::pull(var = date_onset),
              data.clean |>
                dplyr::pull(var = date_report))
  
}