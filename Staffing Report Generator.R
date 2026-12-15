# Clear environment
rm(list = ls())

#Libraries
library(dplyr)
library(tidyverse)
library(scales)
library(haven)
library(stringr)
library(ggplot2)
library(kableExtra)
library(ggrepel)
options(scipen = 999)

# Values supplied by report_template.Rmd
select.district <- params$district_name
select.leaid <- params$district_leaid
select.state <- stringr::str_to_title(params$state_name)
set.year <- params$select_year
full.year <- params$full_year_name

select.district <- "Jackson Public Schools"
select.leaid <- 2802190
select.state <- "Mississippi"
set.year <- 2425
full.year <- "2024-25"
#Set the file path to the staffing data tall files
base.dir <- "C:/Users/bgarcia/OneDrive - Council of the Great City Schools/General/Research Requests/Staffing/Staffing-Report-R-Code/Completed Reports"

#Custom colors
color.set <- c(
  "Other Districts" = "#1905CC",
  "CGCS Mean" = "#e53f37",
  "Median" = "#60a862",
  setNames("#de8239", select.district),
  setNames("#f3d854", select.state))

ratio.variables <- c("PCTTCH", "PUPTCH", "PUPSTF", "PUPLEA", "PUPSCH", "PUPADM")

#Function to read in district data
#The creation of columns TOTLEA, TOTSCH, & TOTADM have been added to this function.
read.district.staff.fn <- function(yearx) {
  path <- file.path(base.dir, yearx, paste0("District.Staff.Slim_", yearx, ".csv"))
  dat <- read.csv(path, stringsAsFactors = FALSE)
  needed <- c("SCHOOL_YEAR", "STATENAME", "LEAID", "LEA_NAME", "cgcsflag",
              "Total_Enrollment", "Pre.kindergarten.Teachers", "Kindergarten.Teachers",
              "Elementary.Teachers", "Secondary.Teachers", "Ungraded.Teachers",
              "Teachers", "School.administrators", "School.Administrative.Support.Staff",
              "Paraprofessionals.Instructional.Aides", "Librarians.media.specialists",
              "Library.Media.Support.Staff", "Student.Support.Services.Staff..w.o.Psychology.",
              "School.Psychologists", "School.Staff", "LEA.Administrators",
              "LEA.Administrative.Support.Staff",
              "Instructional.Coordinators.and.Supervisors.to.the.Staff", "LEA.Staff",
              "Elementary.School.Counselors", "Secondary.School.Counselors",
              "School.Counselors", "Guidance.Counselors", "All.Other.Support.Staff", "Other.Staff")
  missing <- setdiff(needed, names(dat))
  if (length(missing)) stop("Missing district columns: ", paste(missing, collapse = ", "))
  dat %>% select(all_of(needed)) %>%
    mutate(TOTLEA = LEA.Administrators + LEA.Administrative.Support.Staff,
           TOTSCH = School.administrators + School.Administrative.Support.Staff,
           TOTADM = TOTLEA + TOTSCH)
}

#function to read in state data
#The creation of columns Teachers, School.Staff, LEA.Staff, Guidance.Counselors, Other.Staff, TOTLEA, TOTSCH, & TOTADM have been added to this function.
read.state.staff.fn <- function(yearx) {
  path <- file.path(base.dir, yearx, paste0("State.Staff.Data_", yearx, ".csv"))
  dat <- read.csv(path, stringsAsFactors = FALSE) %>%
    rename(LEAID = FIPST, LEA_NAME = SEA_NAME, Total_Enrollment = STUDENT_COUNT) %>%
    mutate(STATENAME = str_to_title(STATENAME))
  dat %>%
    mutate(
      Teachers = rowSums(across(all_of(c("Pre.kindergarten.Teachers", "Kindergarten.Teachers",
                                         "Elementary.Teachers", "Secondary.Teachers", "Ungraded.Teachers"))), na.rm = TRUE),
      School.Staff = rowSums(across(all_of(c("School.administrators",
                                             "School.Administrative.Support.Staff", "Paraprofessionals.Instructional.Aides",
                                             "Librarians.media.specialists", "Library.Media.Support.Staff",
                                             "Student.Support.Services.Staff..w.o.Psychology.", "School.Psychologists"))), na.rm = TRUE),
      LEA.Staff = rowSums(across(all_of(c("LEA.Administrators", "LEA.Administrative.Support.Staff",
                                          "Instructional.Coordinators.and.Supervisors.to.the.Staff"))), na.rm = TRUE),
      Guidance.Counselors = rowSums(across(all_of(c("Elementary.School.Counselors",
                                                    "Secondary.School.Counselors", "School.Counselors"))), na.rm = TRUE),
      Other.Staff = All.Other.Support.Staff,
      TOTLEA = LEA.Administrators + LEA.Administrative.Support.Staff,
      TOTSCH = School.administrators + School.Administrative.Support.Staff,
      TOTADM = TOTLEA + TOTSCH,
      cgcsflag = 0
    )
}

#Reading in the csv files once to reduce process time
district_data <- read.district.staff.fn(set.year)
state_data <- read.state.staff.fn(set.year)

#District data and State data are loaded with matching columns.
#The following code is to specify the district and state in the data.
    #dummy variable column that indicates the select district.
    #THe values for the report are calculated next. 
  
  
select.district.data.function <- function(leaidx, districtx, statex, sizex) {

  district <- district_data 
  state <- state.data.final
  
  dd.select <- district %>%
    filter(LEAID == leaidx) %>%
    filter(LEA_NAME == districtx)
  
  dd.other <- district %>%
    filter(LEAID != leaidx) %>%
    filter(Total_Enrollment > sizex)

  selected.state.data <- state %>%
    filter(STATENAME == statex) %>%
    mutate('chart marker' = "State")
  
  dd.select$`chart marker` <- "District"
  dd.other$`chart marker` <- ""
  
  state.district.dataset <- dd.select %>%
    rbind(dd.other) %>%
    rbind(selected.state.data)
  
  total.staff <- state.district.dataset %>%
    mutate(Total_Staff = rowSums(across(c(Teachers,
                                          School.Staff,
                                          LEA.Staff,
                                          Guidance.Counselors,
                                          Other.Staff)),
                                 na.rm = TRUE))
  
  
  selected.state.data.final <- total.staff %>%
    mutate(
      Teachers   = remove_outliers_iqr(Teachers),
      Total_Staff   = remove_outliers_iqr(Total_Staff),
      TOTLEA   = remove_outliers_iqr(TOTLEA),
      TOTSCH   = remove_outliers_iqr(TOTSCH),
      TOTADM   = remove_outliers_iqr(TOTADM)
    )
  
    return(selected.state.data.final)
}

test.1 <- select.district.data.function(
    sizex =  15000,
    districtx =  select.district,
    leaidx =  select.leaid,
    statex =  select.state)

#This function will be used to remove only the values that are identified as an outlier and not the whole row. 
remove_outliers_iqr <- function(x, multiplier = 1.5) {
  
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  
  iqr <- IQR(x, na.rm = TRUE)
  
  lower.bound <- Q1 - multiplier * iqr
  upper.bound <- Q3 + multiplier * iqr
  
  x[x < lower.bound | x > upper.bound] <- NA
  
  return(x)
}

mean.median.calculations <- function(leaidx, districtx, statex, sizex) {

  dd.set.enrollment <- select.district.data.function(
    leaidx = leaidx,
    districtx = districtx,
    statex = statex,
    sizex = sizex)
  
#calculate CGCS Mean and median. add them as separate rows with dummy var markers
  dd.mean <- dd.set.enrollment %>%
    summarise(across(where(is.numeric), ~ mean(.x, na.rm = TRUE)))
  
  dd.mean$SCHOOL_YEAR <- full.year
  dd.mean$STATENAME <- "CGCS Mean"
  dd.mean$LEA_NAME <- "CGCS Mean"
  dd.mean$'chart marker' <- "CGCS Mean"
  dd.mean$LEAID <- 0
  dd.mean$cgcsflag <- 0
  
  dd.median <- dd.set.enrollment %>%
    summarise(across(where(is.numeric), ~ median(.x, na.rm = TRUE)))
  
  dd.median$SCHOOL_YEAR <- full.year
  dd.median$STATENAME <- "Median"
  dd.median$LEA_NAME <- "Median"
  dd.median$'chart marker' <- "Median"
  dd.median$LEAID <- 0
  dd.median$cgcsflag <- 0
  
  #This file will save and be used by future functions to produce charts for designated
  #year.
  
  dd.full.alpha <- dd.set.enrollment %>%
    rbind(dd.mean) %>%
    rbind(dd.median)
  
  return(dd.full.alpha)
}

#Function for the calculation of data for staffing charts.
#District size if filtered before calculations are made
chart.data.calc.fn <- function(datax) {
  
  #Calculations that are required for the charts.
  data <- datax %>%
    mutate(across(any_of(c("Other.Staff", "Guidance.Counselors")),as.numeric))
  
  #Percent of staff that are teachers
  pct.staff.teach <- data %>%
    mutate("PCTTCH" = if_else(Total_Staff > 0, Teachers / Total_Staff, NA_real_))
  
  #Pupil to Teacher Ratio
  #Total Enrollment/Teachers
  pup.tch.ratio <- pct.staff.teach %>%
    mutate("PUPTCH" = if_else(Teachers > 0, Total_Enrollment / Teachers, NA_real_))
  
  #Pupil to Total Staff Ratio
  #total enrollment/total staff
  pup.staff.ratio <- pup.tch.ratio %>%
    mutate("PUPSTF" = if_else(Total_Staff > 0, Total_Enrollment / Total_Staff, NA_real_))
  
  #total enrollment/total lea administrative staff
  pup.lea.admin.ratio <- pup.staff.ratio %>%
    mutate("PUPLEA" = if_else(TOTLEA > 0, Total_Enrollment / TOTLEA, NA_real_))

  #total enrollment/total school administrative staff
  pup.sch.admin.ratio <- pup.lea.admin.ratio %>%
    mutate("PUPSCH" = if_else(TOTSCH > 0, Total_Enrollment / TOTSCH, NA_real_))

  #Total enrollment/total administrative staff
  pup.total.admin.ratio <- pup.sch.admin.ratio %>%
    mutate("PUPADM" = if_else(TOTADM > 0, Total_Enrollment / TOTADM, NA_real_))
  
   full.data.precalc <- pup.total.admin.ratio %>%
    mutate(across(c(Total_Staff:PUPADM), as.numeric))
 
  final.data <- full.data.precalc
  
  return(final.data)
}


test2 <- chart.data.calc.fn(
  mean.median.calculations(
    leaidx = select.leaid,
    districtx = select.district,
    statex = select.state,
    sizex = 15000))

#Setting up a function for generating chart captions

build_caption <- function(chart.data,district_name,variable,percent = FALSE,measure_name) {
  
  district_value <- chart.data %>%
    filter(`chart marker` == "District") %>%
    pull(.data[[variable]])
  
  median_value <- chart.data %>%
    filter(`chart marker` == "Median") %>%
    pull(.data[[variable]])
  
  mean_value <- chart.data %>%
    filter(`chart marker` == "CGCS Mean") %>%
    pull(.data[[variable]])
  
  fmt <- function(x) {
    if (percent) {
      scales::percent(x, accuracy = 0.1)
    } else {
      format(round(x, 2), nsmall = 2)
    }
  }
  
  stringr::str_wrap(
    glue::glue(
      "Y-axis = {measure_name}; X-axis = ranking among all school districts in sample group. Each blue dot represents a school district. {district_name} had {fmt(district_value)}. The median for the Great City Schools was {fmt(median_value)}, and the CGCS Mean was {fmt(mean_value)}."
    ),
    width = 135
  )
}

#Code to dynamically create the narrative paragraphs after each chart.
#Each Chart has it's own function.
#Percent of total staff that are teachers
chart_1_narrative_fn <- function(chart.data, district_name) {

  district_value <- chart.data %>%
    filter(`chart marker` == "District") %>%
    pull(PUPADM)
  
  mean_value <- chart.data %>%
    filter(`chart marker` == "CGCS Mean") %>%
    pull(PUPADM)
  
  direction <- ifelse(
    district_value < mean_value,
    "more",
    "fewer"
  )
  
  diff_pct <- abs(district_value - mean_value) / mean_value
  
  modifier <- dplyr::case_when(
    diff_pct < 0.03 ~ "slightly",
    diff_pct < 0.10 ~ "somewhat",
    TRUE ~ "substantially"
  )
  
  glue::glue(
    "{district_name} had {round(district_value, 1)} students per administrative staff member compared to the Great City School average of {round(mean_value, 1)} students per staff member. ",
    "This indicates that {district_name} had {modifier} {direction} total staff members relative to its student enrollment than the average Great City School District. ",
    "The chart above compares student to staff ratios across Great City School districts using data from the National Center for Education Statistics (NCES);")
}

chart_2_narrative_fn <- function(chart.data, district_name) {
  
  district_value <- chart.data %>%
    filter(`chart marker` == "District") %>%
    pull(PCTTCH)
  
  mean_value <- chart.data %>%
    filter(`chart marker` == "CGCS Mean") %>%
    pull(PCTTCH)
  
  direction <- ifelse(
    district_value > mean_value,
    "higher",
    "lower"
  )
  
  diff_pct <- abs(district_value - mean_value) / mean_value
  
  modifier <- dplyr::case_when(
    diff_pct < 0.03 ~ "slightly",
    diff_pct < 0.10 ~ "somewhat",
    TRUE ~ "substantially"
  )
  
  glue::glue(
    "Teachers accounted for {scales::percent(district_value, accuracy = 0.1)}  of all staff in {district_name} , compared with the Great City School average of {scales::percent(mean_value, 
    accuracy = 0.1)}. ",
    "This indicates that teachers made up a {modifier} {direction} proportion of the district’s total workforce compared to the average Great City School District. ",
    "The chart above compares {district_name} and other Great City School districts with data provided by the National Center for Education Statistics;")
}

chart_3_narrative_fn <- function(chart.data, district_name) {
#Smaller value is better  

  district_value <- chart.data %>%
    filter(`chart marker` == "District") %>%
    pull(PUPTCH)
  
  mean_value <- chart.data %>%
    filter(`chart marker` == "CGCS Mean") %>%
    pull(PUPTCH)
  
  student_direction <- ifelse(
    district_value > mean_value,
    "more",
    "fewer"  )
  
  teacher_direction <- ifelse(
    district_value > mean_value,
    "fewer",
    "more"  )
  
  diff_pct <- abs(district_value - mean_value) / mean_value
  
  modifier <- dplyr::case_when(
    diff_pct < 0.03 ~ "slightly",
    diff_pct < 0.10 ~ "somewhat",
    TRUE ~ "substantially"
  )
  
  glue::glue(
    "{district_name}, there were {round(district_value, 1)} students per teacher, compared with the Great City School average of  {round(mean_value, 1)}. ", 
    "This indicates that {district_name} had {modifier} {teacher_direction} teachers relative to its student enrollment than the average Great City School district. ",
    "The chart above compares student-to-teacher ratios across Great City School districts using data from the National Center for Education Statistics (NCES).")
}

chart_4_narrative_fn <- function(chart.data, district_name) {
  
  district_value <- chart.data %>%
    filter(`chart marker` == "District") %>%
    pull(PUPLEA)
  
  mean_value <- chart.data %>%
    filter(`chart marker` == "CGCS Mean") %>%
    pull(PUPLEA)
  
  student_direction <- ifelse(
    district_value < mean_value,
    "more",
    "fewer"  )
  
  teacher_direction <- ifelse(
    district_value > mean_value,
    "fewer",
    "more"  )
  
  diff_pct <- abs(district_value - mean_value) / mean_value
  
  modifier <- dplyr::case_when(
    diff_pct < 0.03 ~ "slightly",
    diff_pct < 0.10 ~ "somewhat",
    TRUE ~ "substantially"
  )
  
  glue::glue(
    "In {district_name}, there were {round(district_value, 1)} students per central office administrative and support staff member, compared with the Great City School average of {round(mean_value, 1)}. ",
    "This indicates that {district_name} had {modifier} {student_direction} central office administrative and support staff relative to its student enrollment than the average Great City School district. ",
    "The chart above compares central office staffing ratios across Great City School districts using data from the National Center for Education Statistics;")
}

chart_5_narrative_fn <- function(chart.data, district_name) {
  
  district_value <- chart.data %>%
    filter(`chart marker` == "District") %>%
    pull(PUPSCH)
  
  mean_value <- chart.data %>%
    filter(`chart marker` == "CGCS Mean") %>%
    pull(PUPSCH)
  
  student_direction <- ifelse(
    district_value > mean_value,
    "more",
    "fewer"  )
  
  teacher_direction <- ifelse(
    district_value > mean_value,
    "fewer",
    "more"  )
  
  diff_pct <- abs(district_value - mean_value) / mean_value
  
  modifier <- dplyr::case_when(
    diff_pct < 0.03 ~ "slightly",
    diff_pct < 0.10 ~ "somewhat",
    TRUE ~ "substantially"
  )
  
  glue::glue(
    "{district_name} had {modifier} {student_direction} students per school site administrative and support staff than the average Great City School district, ",
    "{round(district_value, 1)} vs. {round(mean_value, 1)}, respectively. ",
    "In other words {district_name} had {modifier} {teacher_direction} total school site administrators and support staff for a district its size than the average Great City School District. ",
    "The chart above compares {district_name} and other Great City School districts with data provided by the National Center for Education Statistics;")
}

chart_6_narrative_fn <- function(chart.data, district_name) {
  
  district_value <- chart.data %>%
    filter(`chart marker` == "District") %>%
    pull(PUPSTF)
  
  mean_value <- chart.data %>%
    filter(`chart marker` == "CGCS Mean") %>%
    pull(PUPSTF)
  
  student_direction <- ifelse(
    district_value > mean_value,
    "more",
    "fewer"  )
  
  teacher_direction <- ifelse(
    district_value > mean_value,
    "fewer",
    "more"  )
  
  diff_pct <- abs(district_value - mean_value) / mean_value
  
  modifier <- dplyr::case_when(
    diff_pct < 0.03 ~ "slightly",
    diff_pct < 0.10 ~ "somewhat",
    TRUE ~ "substantially"
  )
  
  glue::glue(
    "{district_name} had {modifier} {student_direction} students per combined school and central office staff than the average Great City School district, ",
    "{round(district_value, 1)} vs. {round(mean_value, 1)}, respectively. ",
    "In other words {district_name} had {modifier} {teacher_direction} school site and central office administrators and support staff for a district its size the average Great City School District. ",
    "The chart above compares {district_name} and other Great City School districts with data provided by the National Center for Education Statistics;")
}

#Charts for the report
#Global CGCS Theme for charts and legends
cgcs_theme <- function(base_size = 16) {
  theme_classic(base_size = base_size) +
    
    theme(
      # ===== Plot & Panel =====
      plot.background = element_rect(
        fill = "white",
        color = "#D9D9D9",
        linewidth = 1),
      panel.background = element_rect(fill = "white", color = NA),
      panel.border = element_rect(
        fill = NA,
        color = "#BFBFBF",
        linewidth = 0.8),
      # ===== Gridlines =====
      panel.grid.major.y = element_line(color = "#E6E6E6", linewidth = 0.4),
      panel.grid.major.x = element_line(color = "#E6E6E6", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      # ===== Axes =====
      axis.line = element_blank(),
      axis.ticks = element_blank(),
      axis.title.x = element_text(
        size = base_size,
        face = "bold",
        margin = margin(t = 10)),
      axis.title.y = element_text(
        size = base_size,
        face = "bold",
        margin = margin(r = 10)),
      axis.text = element_text(size = 14, color = "#4D4D4D"),
      # ===== Title =====
      plot.title = element_text(
        size = base_size + 4,
        face = "bold",
        hjust = 0.5,
        color = "#1F1F1F"),
      plot.subtitle = element_text(
        size = base_size - 2,
        hjust = 0.5,
        color = "#666666"),
      # ===== Caption =====
      plot.caption.position = "plot",
      plot.caption = element_text(
        hjust = 0,
        size = 12,
        face = "italic",
        colour = "#666666"),
      # ===== Legend =====
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.title = element_blank(),
      legend.text = element_text(size = 12, color = "#404040"),
      legend.background = element_blank(),
      legend.key = element_blank(),
      # ===== Margins =====
      plot.margin = margin(
        t = 15,
        r = 20,
        b = 15,
        l = 20))
}

cgcs_legend <- guides(
  color = guide_legend(
    nrow = 1,
    override.aes = list(size = 5)
  )
)

#Chart Functions
Percent.of.Staff.that.are.Teachers.fn <- function(data.group,size.a,district.a,state.a) {
  
  chart.data <- chart.data.calc.fn(
    mean.median.calculations(
      leaidx = select.leaid,
      districtx = district.a,
      statex = state.a,
      sizex = size.a))
  
  chart.data <- chart.data %>%
    mutate(legend_group = case_when(
        `chart marker` == "District" ~ district.a,
        `chart marker` == "CGCS Mean" ~ "CGCS Mean",
        `chart marker` == "Median" ~ "Median",
        `chart marker` == "State" ~ state.a,
        TRUE ~ "Other Districts")) %>%
    mutate(plot_order = ifelse(legend_group == select.district, 1, 0)) %>%
    arrange(plot_order)
  
  chart.data.plot <- chart.data %>%
    arrange(desc(.data[[data.group]])) %>%
    mutate(rank = row_number())
  
  chart.data.plot <- chart.data.plot %>%
    filter(
      !is.na(rank),
      !is.na(.data[[data.group]])
    )
  
  offset <- max(diff(range(chart.data.plot[[data.group]], na.rm = TRUE)) * 0.10, 0.1 )
  
  caption_text <- build_caption(
    chart.data = chart.data.plot,
    district_name = district.a,
    variable = "PCTTCH",
    percent = TRUE,
    measure_name = "percentage of staff who are teachers")
  
  label_data <- chart.data.plot %>%
    filter(
      legend_group %in% c(
        select.district,
        select.state,
        "CGCS Mean",
        "Median"
      )
    ) %>%
    filter(
      is.finite(rank),
      is.finite(.data[[data.group]])
    )
  
  ggplot(chart.data.plot, aes(x = rank, y = .data[[data.group]], color = legend_group)) +
    # Plot all other districts first to set them at the back
    geom_point(
      data = filter(
        chart.data.plot,
        !legend_group %in% c(select.district, select.state, "CGCS Mean", "Median")
      ),
      size = 2.8,
      alpha = 0.45
    ) +
    # Main point
    geom_point(
      data = filter(
        chart.data.plot,
        legend_group %in% c(select.district, select.state, "CGCS Mean", "Median")
      ),
      size = 6,
      stroke = 1.2
    ) +
    scale_color_manual(values = color.set) +
    scale_x_continuous(breaks = scales::pretty_breaks(n = 10)) +
    scale_y_continuous(labels = scales::percent_format(scale = 100)) +
    labs(x = "District Ranking",
         y = "Percent",
         title = paste0("Teachers as a Percentage of Total Staff in\n ",
                        select.district,
                        "\n and Districts with ",size.a," or Greater Enrollment"),
         caption = caption_text,
         color = NULL) +
    cgcs_theme() +
    cgcs_legend +
  #Plot that overlays the data points for CGCS Mean Median, Select district and State. 
    geom_text_repel(
      data = label_data,
      aes(label = scales::percent(.data[[data.group]], accuracy = 0.1)),
      direction = "y",
      #force = 1,
      min.segment.length = 0,
      segment.color = "grey60",
      segment.size = 0.4,
      point.padding = unit(0.25, "lines"),
      box.padding = unit(0.5, "lines"),
      color = "black",
      fontface = "bold",
      size = 4,
      max.overlaps = 10,
      show.legend = FALSE
    )
  
}

Pupil.to.Teacher.Ratio.fn <- function(data.group,size.a,district.a,state.a) {
  
  chart.data <- chart.data.calc.fn(
    mean.median.calculations(
      leaidx = select.leaid,
      districtx = district.a,
      statex = state.a,
      sizex = size.a))

  chart.data <- chart.data %>%
    mutate(
      legend_group = case_when(
        `chart marker` == "District" ~ district.a,
        `chart marker` == "CGCS Mean" ~ "CGCS Mean",
        `chart marker` == "Median" ~ "Median",
        `chart marker` == "State" ~ state.a,
        TRUE ~ "Other Districts"
      )
    ) %>%
    mutate(plot_order = ifelse(legend_group == select.district, 1, 0)) %>%
    arrange(plot_order)
  
  chart.data.plot <- chart.data %>%
    arrange(desc(.data[[data.group]])) %>%
    mutate(rank = row_number())
  
  chart.data.plot <- chart.data.plot %>%
    filter(
      !is.na(rank),
      !is.na(.data[[data.group]])
    )
  
  offset <- max(   diff(range(chart.data.plot[[data.group]], na.rm = TRUE)) * 0.10,   0.1 )
  
  caption_text <- build_caption(
    chart.data = chart.data.plot,
    district_name = district.a,
    variable = data.group,
    percent = FALSE,
    measure_name = "number of students-to-teachers")
  
  label_data <- chart.data.plot %>%
    filter(
      legend_group %in% c(
        select.district,
        select.state,
        "CGCS Mean",
        "Median"
      )
    ) %>%
    filter(
      is.finite(rank),
      is.finite(.data[[data.group]])
    )
  
  # Plot all other districts first to ensure they are in the back
  ggplot(chart.data.plot, aes(x = -rank, y = .data[[data.group]], color = legend_group)) +
    geom_point(
      data = filter(
        chart.data.plot,
        !legend_group %in% c(select.district, select.state, "CGCS Mean", "Median")
      ),
      size = 3,
      alpha = 0.7
    ) +
    
    # Plot highlighted groups last to ensure they are visible
    geom_point(
      data = filter(
        chart.data.plot,
        legend_group %in% c(select.district, select.state, "CGCS Mean", "Median")
      ),
      size = 5,
      alpha = 1
    ) +
    scale_color_manual(values = color.set) +
    scale_x_continuous(breaks = scales::pretty_breaks(n=10)) +
    scale_y_continuous(breaks = scales::pretty_breaks(n=6)) +
    labs(x = "District Ranking", 
         y = "Ratio",
         title = paste0("Students per Teacher in\n ",
                        select.district,
                        "\nand Districts with ",size.a," or Greater Enrollment"),
         caption = caption_text,
         color = NULL) +
    cgcs_theme() +
    cgcs_legend+
    #Plot that overlays the data points for CGCS Mean Median, Select district and State. 
    geom_text_repel(
      data = label_data,
      aes(label = round(.data[[data.group]], 1)),
      nudge_y = offset,                 # move labels upward
      direction = "y",           #controls direction data labels can go
      min.segment.length = 0,      # always draw segment
      segment.color = "grey50",
      segment.size = 0.5,
      point.padding = 0.1,
      box.padding = 0.1,
      color = "black",
      fontface = "bold",
      size = 4,
      max.overlaps = 10,
      show.legend = FALSE
    )
}

chart.large.to.small.fn <- function(data.group,titlex,size.a,district.a,leaid.a,state.a,measure.a) {
  
  chart.data <- chart.data.calc.fn(
    mean.median.calculations(
      leaidx = select.leaid,
      districtx = district.a,
      statex = state.a,
      sizex = size.a))
  
  chart.data <- chart.data %>%
    mutate(
      legend_group = case_when(
        `chart marker` == "District" ~ select.district,
        `chart marker` == "CGCS Mean" ~ "CGCS Mean",
        `chart marker` == "Median" ~ "Median",
        `chart marker` == "State" ~ select.state,
        TRUE ~ "Other Districts"
      )
    ) %>%
    mutate(plot_order = ifelse(legend_group == select.district, 1, 0)) %>%
    arrange(plot_order)
  
  chart.data.plot <- chart.data %>%
    arrange(desc(.data[[data.group]])) %>%
    mutate(rank = row_number())
  
  offset <- max(   diff(range(chart.data.plot[[data.group]], na.rm = TRUE)) * 0.10,   0.1 )
  
  caption_text <- build_caption(
    chart.data = chart.data.plot,
    district_name = district.a,
    variable = data.group,
    percent = FALSE,
    measure_name = measure.a)
  
  chart.data.plot <- chart.data.plot %>%
    filter(
      !is.na(rank),
      !is.na(.data[[data.group]])
    )
  
  max_rank <- max(chart.data.plot$rank, na.rm = TRUE)
 
  label_data <- chart.data.plot %>%
    filter(
      legend_group %in% c(
        select.district,
        select.state,
        "CGCS Mean",
        "Median"
      )
    ) %>%
    filter(
      is.finite(rank),
      is.finite(.data[[data.group]])
    )
  
  ggplot(chart.data.plot, aes(x = rank, y = .data[[data.group]], color = legend_group)) +
    # Plot all other districts first
    geom_point(
      data = filter(
        chart.data.plot,!legend_group %in% c(select.district, select.state, "CGCS Mean", "Median")),
     size = 2.8,
      alpha = 0.45) +
    # Plot highlighted groups last
    geom_point(
      data = filter(
        chart.data.plot,
        legend_group %in% c(select.district, select.state, "CGCS Mean", "Median")),
      size = 5,
      stroke = 1.2) +
    scale_color_manual(values = color.set) +
    scale_x_continuous(breaks = seq(0, max_rank, by = 50)) +
    scale_y_continuous() +
    labs(x = "District Ranking",
         y = "Ratio", 
         title = titlex,
         subtitle = paste0("Districts with ",size.a," students or more"),
         caption = caption_text,
         color = NULL) +
    cgcs_theme() +
    cgcs_legend+
  #Plot that overlays the data points for CGCS Mean Median, Select district and State. 
    geom_text_repel(
      data = label_data,
      aes(label = round(.data[[data.group]], 1)),
      nudge_y = offset,                 # move labels upward
      direction = "both",           #controls direction data labels can go
      min.segment.length = 0,      # always draw segment
      segment.color = "grey50",
      segment.size = 0.5,
      point.padding = 0.1,
      box.padding = 0.1,
      color = "black",
      fontface = "bold",
      size = 4,
      max.overlaps = 10,
      show.legend = FALSE
    )
}

#Chart 1 Student to Total District Staff Ratio in DISTRICTX and Great City School Districts
fig.1 <- chart.large.to.small.fn(
  data.group = "PUPSTF",
  titlex =  paste0("Student to Total District Staff Ratio in\n ",select.district,"\n and Districts with 15,000 or Greater Enrollment"),
  size.a =  15000,
  district.a =  select.district,
  leaid.a =  select.leaid,
 state.a =  select.state,
 measure.a = "number of students-to-total staff")

fig.1

#Chart 2 Teachers as a Percentage of Total Staff in DISTRICTX and Great City School Districts
fig.2 <- Percent.of.Staff.that.are.Teachers.fn("PCTTCH",  15000, select.district, select.state)

fig.2
#Chart 3 Students per Teacher in DISTRICTX and Great City School Districts
fig.3 <- Pupil.to.Teacher.Ratio.fn("PUPTCH",  15000, select.district, select.state)
fig.3
#Chart 4 Students per Total Central Office Administrative and Support Staff in DISTRICTX and Great City School Districts
fig.4 <- chart.large.to.small.fn(
  "PUPLEA",
  paste0(
    "Students per Total Central Office Administrative and Support Staff in\n ",
    select.district,
    "\n and Districts with 15,000 or Greater Enrollment"
  ),
  
  15000,
  select.district,
  select.leaid,
  select.state,
  "number of students per central office administrative and support staff."
)

fig.4

#Chart 5 Students per Total School Site Administrative and Support Staff in DISTRICTX and Great City School Districts
fig.5 <- chart.large.to.small.fn(
  "PUPSCH",
  paste0(
    "Students per Total School Site Administrative and Support Staff in \n",
    select.district,
    "\n and Districts with 15,000 or Greater Enrollment"
  ),
  
  15000,
  select.district,
  select.leaid,
  select.state,
  "number of students per administrator"
)
fig.5
#Chart 6 Students per Combined School and Central Office Administrative and Support Staff in DISTRICTX and Great City School Districts
fig.6 <- chart.large.to.small.fn(
  "PUPADM",
  paste0(
    "Students per Combined School and Central Office Administrative \n",
    "and Support Staff in \n",
    select.district,"\n and Districts with 15,000 or Greater Enrollment"),
  
  15000,
  select.district,
  select.leaid,
  select.state,
  "number of students per combined school-based and central office administrators and support staff"
)

#Districts with Enrollments of 50K or greater
#Chart 1 Student to Total District Staff Ratio in DISTRICTX and Great City School Districts
fig.7 <- chart.large.to.small.fn(
  "PUPSTF",
  paste0("Student to Total District Staff Ratio in\n ",select.district,"\n and Districts with 15,000 or Greater Enrollment"),
  
  50000,
  select.district,
  select.leaid,
  select.state,
  "number of students-to-total staff"
)


#Chart 2 Teachers as a Percentage of Total Staff in DISTRICTX and Great City School Districts
fig.8 <- Percent.of.Staff.that.are.Teachers.fn("PCTTCH",  50000, select.district, select.state)
#Chart 3 Students per Teacher in DISTRICTX and Great City School Districts
fig.9 <- Pupil.to.Teacher.Ratio.fn("PUPTCH",  50000, select.district, select.state)
#Chart 4 Students per Total Central Office Administrative and Support Staff in DISTRICTX and Great City School Districts
fig.10 <- chart.large.to.small.fn(
  "PUPLEA",
  paste0(
    "Students per Total Central Office Administrative and Support Staff in\n ",
    select.district,
    "\n and Great City School Districts"
  ),
  
  50000,
  select.district,
  select.leaid,
  select.state,
  "number of students per central office administrative and support staff."
)
#Chart 5 Students per Total School Site Administrative and Support Staff in DISTRICTX and Great City School Districts
fig.11 <- chart.large.to.small.fn(
  "PUPSCH",
  paste0(
    "Students per Total School Site Administrative and Support Staff in\n ",
    select.district,
    "\n and Great City School Districts"
  ),
  
  50000,
  select.district,
  select.leaid,
  select.state,
  "number of students per administrator"
)
#Chart 6 Students per Combined School and Central Office Administrative and Support Staff in DISTRICTX and Great City School Districts
fig.12 <- chart.large.to.small.fn(
  "PUPADM",
  paste0(
    "Students per Combined School and Central Office Administrative \n",
    "and Support Staff in \n",
    select.district," and Great City School Districts"),
  
  50000,
  select.district,
  select.leaid,
  select.state,
  "number of students per combined school-based and central office administrators and support staff"
)

#Districts with enrollments over 100k
#Chart 1 Student to Total District Staff Ratio in DISTRICTX and Great City School Districts
fig.13 <- chart.large.to.small.fn(
  "PUPSTF",
  paste0(
    "Student to Total District Staff Ratio in\n ",
    select.district,
    "\n and Great City School Districts"
  ),
  
  100000,
  select.district,
  select.leaid,
  select.state,
  "number of students-to-total staff"
)
#Chart 2 Teachers as a Percentage of Total Staff in DISTRICTX and Great City School Districts
fig.14 <- Percent.of.Staff.that.are.Teachers.fn("PCTTCH",  100000, select.district, select.state)
#Chart 3 Students per Teacher in DISTRICTX and Great City School Districts
fig.15 <- Pupil.to.Teacher.Ratio.fn("PUPTCH",  100000, select.district, select.state)
#Chart 4 Students per Total Central Office Administrative and Support Staff in DISTRICTX and Great City School Districts
fig.16 <- chart.large.to.small.fn(
  "PUPLEA",
  paste0(
    "Students per Total Central Office Administrative and Support Staff in\n ",
    select.district,
    "\n and Great City School Districts"
  ),
  
  100000,
  select.district,
  select.leaid,
  select.state,
  "number of students per central office administrative and support staff."
)
#Chart 5 Students per Total School Site Administrative and Support Staff in DISTRICTX and Great City School Districts
fig.17 <- chart.large.to.small.fn(
  "PUPSCH",
  paste0(
    "Students per Total School Site Administrative and Support Staff in\n ",
    select.district,
    "\n and Great City School Districts"
  ),
  
  100000,
  select.district,
  select.leaid,
  select.state,
  "number of students per administrator"
)
#Chart 6 Students per Combined School and Central Office Administrative and Support Staff in DISTRICTX and Great City School Districts
fig.18 <- chart.large.to.small.fn(
  "PUPADM",
  paste0(
    "Students per Combined School and Central Office Administrative \n",
    "and Support Staff in \n",
    select.district," and Great City School Districts"),
  
  100000,
  select.district,
  select.leaid,
  select.state,
  "number of students per combined school-based and central office administrators and support staff"
)

#CGCS Districts only
#A number of the functions have to be modified to filter for just Council
#District filtering sill takes place in district.data.filter renamed to cgcs.data.function
#Function filters for cgcs only districts
CGCS.data.function <- function(yearx) {
  district.data <- district_data %>%
    select(
      c("SCHOOL_YEAR",
        "STATENAME",
        "LEAID",
        "LEA_NAME",
        "cgcsflag",
        "Total_Enrollment",
        "Pre.kindergarten.Teachers",
        "Kindergarten.Teachers",
        "Elementary.Teachers",
        "Secondary.Teachers",
        "Ungraded.Teachers",
        "Teachers",
        "School.administrators",
        "School.Administrative.Support.Staff",
        "Paraprofessionals.Instructional.Aides",
        "Librarians.media.specialists",
        "Library.Media.Support.Staff",
        "Student.Support.Services.Staff..w.o.Psychology.",
        "School.Psychologists",
        "School.Staff",
        "LEA.Administrators",
        "LEA.Administrative.Support.Staff",
        "Instructional.Coordinators.and.Supervisors.to.the.Staff",
        "LEA.Staff",
        "Elementary.School.Counselors",
        "Secondary.School.Counselors",
        "School.Counselors",
        "Guidance.Counselors",
        "All.Other.Support.Staff",
        "Other.Staff"))
  
  #Sum Lea Admin + LEA Admin Support Staff
  total.lea.admin <- district.data %>%
    mutate("TOTLEA" = LEA.Administrators + LEA.Administrative.Support.Staff)
  #Sum School Administrators + School Administrative Staff
  total.sch.admin <- total.lea.admin %>%
    mutate("TOTSCH" = School.administrators + School.Administrative.Support.Staff)
  #Total Administrative Staff = TOTSCH + TOTLEA
  dd.calc.clean <- total.sch.admin %>%
    mutate("TOTADM" = TOTLEA + TOTSCH)
  
  dd.set.enrollment <- dd.calc.clean %>%
    filter(cgcsflag == 1)
  
  dd.set.enrollment$LEAID <- as.numeric(dd.set.enrollment$LEAID)
  
  dd.set.enrollment$`chart marker` <- ""

  dd.set.enrollment <- dd.set.enrollment %>%
    mutate(
      Total_Staff = rowSums(
        across(c(Teachers,
                 School.Staff,
                 LEA.Staff,
                 Guidance.Counselors,
                 Other.Staff)),
        na.rm = TRUE))
  
  return(dd.set.enrollment)  
}

#District data and State data are complete. The following code is to specify the district and state in the data.
#dummy variable column that indicates the select district.
select.cgcs.state.data.function <- function(leaidx, districtx, statex) {
  district <- CGCS.data.function(set.year)

  dd.select <- district %>%
    filter(LEAID == leaidx) %>%
    filter(LEA_NAME == districtx) %>%
    filter(cgcsflag == 1)

  dd.select$`chart marker` <- "District"
  
  dd.other <- district %>%
    filter(LEAID != leaidx) %>%
    filter(cgcsflag == 1)
  
  dd.other$`chart marker` <- ""
  
  state <- state.data.final %>%
    mutate(
      Total_Staff = rowSums(
        across(c(Teachers,
                 School.Staff,
                 LEA.Staff,
                 Guidance.Counselors,
                 Other.Staff)),
        na.rm = TRUE))
  
  selected.state.data <- state %>%
    filter(STATENAME == statex) %>%
    mutate('chart marker' = "State")

  state.district.dataset <- dd.select %>%
    rbind(dd.other) %>%
    rbind(selected.state.data)
  
  state.district.dataset <- state.district.dataset %>%
    mutate(
      Teachers   = remove_outliers_iqr(Teachers),
      Total_Staff = remove_outliers_iqr(Total_Staff),
      TOTLEA     = remove_outliers_iqr(TOTLEA),
      TOTSCH     = remove_outliers_iqr(TOTSCH),
      TOTADM     = remove_outliers_iqr(TOTADM))
  
  return(state.district.dataset)
 }

CGCS.mean.median.calculations <- function(leaidx, districtx, statex) {
  
  dd.set.enrollment <- select.cgcs.state.data.function(
    leaidx = leaidx,
    districtx = districtx,
    statex = statex)
  
#calculate CGCS Mean and median. add them as separate rows with dummy var markers
  dd.mean <- dd.set.enrollment %>%
    summarise(across(where(is.numeric), ~ mean(.x, na.rm = TRUE)))
  
  dd.mean$SCHOOL_YEAR <- full.year
  dd.mean$STATENAME <- "CGCS Mean"
  dd.mean$LEA_NAME <- "CGCS Mean"
  dd.mean$'chart marker' <- "CGCS Mean"
  dd.mean$LEAID <- 0
  dd.mean$cgcsflag <- 0
  
  dd.median <- dd.set.enrollment %>%
    summarise(across(where(is.numeric), ~ median(.x, na.rm = TRUE)))
  
  dd.median$SCHOOL_YEAR <- full.year
  dd.median$STATENAME <- "Median"
  dd.median$LEA_NAME <- "Median"
  dd.median$'chart marker' <- "Median"
  dd.median$LEAID <- 0
  dd.median$cgcsflag <- 0
  
  #This file will save and be used by future functions to produce charts for designated
  #year.
  
  dd.full.alpha <- dd.set.enrollment %>%
    rbind(dd.mean) %>%
    rbind(dd.median)
  
  return(dd.full.alpha)
}
#Charts for the report
#Chart Functions
#Chart Functions
CGCS.Percent.of.Staff.that.are.Teachers.fn <- function(data.group,district.a,state.a) {
  
  chart.data <- chart.data.calc.fn(
    CGCS.mean.median.calculations(
      leaidx = select.leaid,
      districtx = district.a,
      statex = state.a))
  
  chart.data <- chart.data %>%
    mutate(legend_group = case_when(
      `chart marker` == "District" ~ district.a,
      `chart marker` == "CGCS Mean" ~ "CGCS Mean",
      `chart marker` == "Median" ~ "Median",
      `chart marker` == "State" ~ state.a,
      TRUE ~ "Other Districts")) %>%
    mutate(plot_order = ifelse(legend_group == select.district, 1, 0)) %>%
    arrange(plot_order)
  
  chart.data.plot <- chart.data %>%
    arrange(desc(.data[[data.group]])) %>%
    mutate(rank = row_number())
  
  chart.data.plot <- chart.data.plot %>%
    filter(
      !is.na(rank),
      !is.na(.data[[data.group]])
    )
  
  offset <- max(diff(range(chart.data.plot[[data.group]], na.rm = TRUE)) * 0.10, 0.1 )
  
  caption_text <- build_caption(
    chart.data = chart.data.plot,
    district_name = district.a,
    variable = "PCTTCH",
    percent = TRUE,
    measure_name = "percentage of staff who are teachers")
  
  label_data <- chart.data.plot %>%
    filter(
      legend_group %in% c(
        select.district,
        select.state,
        "CGCS Mean",
        "Median"
      )
    ) %>%
    filter(
      is.finite(rank),
      is.finite(.data[[data.group]])
    )
  
  ggplot(chart.data.plot, aes(x = rank, y = .data[[data.group]], color = legend_group)) +
    # Plot all other districts first to set them at the back
    geom_point(
      data = filter(
        chart.data.plot,
        !legend_group %in% c(select.district, select.state, "CGCS Mean", "Median")
      ),
      size = 2.8,
      alpha = 0.45
    ) +
    # Main point
    geom_point(
      data = filter(
        chart.data.plot,
        legend_group %in% c(select.district, select.state, "CGCS Mean", "Median")
      ),
      size = 6,
      stroke = 1.2
    ) +
    scale_color_manual(values = color.set) +
    scale_x_continuous(breaks = scales::pretty_breaks(n = 10)) +
    scale_y_continuous(labels = scales::percent_format(scale = 100)) +
    labs(x = "District Ranking",
         y = "Percent",
         title = paste0("Teachers as a Percentage of Total Staff in\n ",
                        select.district,
                        "\n and Great City School Districts"),
         caption = caption_text,
         color = NULL) +
    cgcs_theme() +
    cgcs_legend +
    #Plot that overlays the data points for CGCS Mean Median, Select district and State. 
    geom_text_repel(
      data = label_data,
      aes(label = scales::percent(.data[[data.group]], accuracy = 0.1)),
      direction = "y",
      force = 1,
      min.segment.length = 0,
      segment.color = "grey60",
      segment.size = 0.4,
      point.padding = unit(0.25, "lines"),
      box.padding = unit(0.5, "lines"),
      color = "black",
      fontface = "bold",
      size = 4,
      max.overlaps = 10,
      show.legend = FALSE
    )
  
}

CGCS.Pupil.to.Teacher.Ratio.fn <- function(data.group,district.a,state.a) {
  
  chart.data <- chart.data.calc.fn(
    CGCS.mean.median.calculations(
      leaidx = select.leaid,
      districtx = district.a,
      statex = state.a))
  
  chart.data <- chart.data %>%
    mutate(
      legend_group = case_when(
        `chart marker` == "District" ~ district.a,
        `chart marker` == "CGCS Mean" ~ "CGCS Mean",
        `chart marker` == "Median" ~ "Median",
        `chart marker` == "State" ~ state.a,
        TRUE ~ "Other Districts"
      )
    ) %>%
    mutate(plot_order = ifelse(legend_group == select.district, 1, 0)) %>%
    arrange(plot_order)
  
  chart.data.plot <- chart.data %>%
    arrange(desc(.data[[data.group]])) %>%
    mutate(rank = row_number())
  
  chart.data.plot <- chart.data.plot %>%
    filter(
      !is.na(rank),
      !is.na(.data[[data.group]])
    )
  
  offset <- max(   diff(range(chart.data.plot[[data.group]], na.rm = TRUE)) * 0.10,   0.1 )
  
  caption_text <- build_caption(
    chart.data = chart.data.plot,
    district_name = district.a,
    variable = data.group,
    percent = FALSE,
    measure_name = "number of students-to-teachers")
  
  label_data <- chart.data.plot %>%
    filter(
      legend_group %in% c(
        select.district,
        select.state,
        "CGCS Mean",
        "Median"
      )
    ) %>%
    filter(
      is.finite(rank),
      is.finite(.data[[data.group]])
    )
  
  # Plot all other districts first to ensure they are in the back
  ggplot(chart.data.plot, aes(x = -rank, y = .data[[data.group]], color = legend_group)) +
    geom_point(
      data = filter(
        chart.data.plot,
        !legend_group %in% c(select.district, select.state, "CGCS Mean", "Median")
      ),
      size = 3,
      alpha = 0.7
    ) +
    
    # Plot highlighted groups last to ensure they are visible
    geom_point(
      data = filter(
        chart.data.plot,
        legend_group %in% c(select.district, select.state, "CGCS Mean", "Median")
      ),
      size = 5,
      alpha = 1
    ) +
    scale_color_manual(values = color.set) +
    scale_x_continuous(breaks = scales::pretty_breaks(n=10)) +
    scale_y_continuous(breaks = scales::pretty_breaks(n=6)) +
    labs(x = "District Ranking", 
         y = "Ratio",
         title = paste0("Students per Teacher in\n ",
                        select.district,
                        "\nand Great City School Districts"),
         caption = caption_text,
         color = NULL) +
    cgcs_theme() +
    cgcs_legend+
    #Plot that overlays the data points for CGCS Mean Median, Select district and State. 
    geom_text_repel(
      data = label_data,
      aes(label = round(.data[[data.group]], 1)),
      nudge_y = offset,                 # move labels upward
      direction = "y",           #controls direction data labels can go
      min.segment.length = 0,      # always draw segment
      segment.color = "grey50",
      segment.size = 0.5,
      point.padding = 0.1,
      box.padding = 0.1,
      color = "black",
      fontface = "bold",
      size = 4,
      max.overlaps = 10,
      show.legend = FALSE
    )
}

CGCS.chart.large.to.small.fn <- function(data.group,titlex,district.a,leaid.a,state.a,measure.a) {
  
  chart.data <- chart.data.calc.fn(
    CGCS.mean.median.calculations(
      leaidx = select.leaid,
      districtx = district.a,
      statex = state.a))
  
  chart.data <- chart.data %>%
    mutate(
      legend_group = case_when(
        `chart marker` == "District" ~ select.district,
        `chart marker` == "CGCS Mean" ~ "CGCS Mean",
        `chart marker` == "Median" ~ "Median",
        `chart marker` == "State" ~ select.state,
        TRUE ~ "Other Districts"
      )
    ) %>%
    mutate(plot_order = ifelse(legend_group == select.district, 1, 0)) %>%
    arrange(plot_order)
  
  chart.data.plot <- chart.data %>%
    arrange(desc(.data[[data.group]])) %>%
    mutate(rank = row_number())
  
  offset <- max(   diff(range(chart.data.plot[[data.group]], na.rm = TRUE)) * 0.10,   0.1 )
  
  caption_text <- build_caption(
    chart.data = chart.data.plot,
    district_name = district.a,
    variable = data.group,
    percent = FALSE,
    measure_name = measure.a)
  
  chart.data.plot <- chart.data.plot %>%
    filter(
      !is.na(rank),
      !is.na(.data[[data.group]])
    )
  
  max_rank <- max(chart.data.plot$rank, na.rm = TRUE)
  
  label_data <- chart.data.plot %>%
    filter(
      legend_group %in% c(
        select.district,
        select.state,
        "CGCS Mean",
        "Median"
      )
    ) %>%
    filter(
      is.finite(rank),
      is.finite(.data[[data.group]])
    )
  
  ggplot(chart.data.plot, aes(x = rank, y = .data[[data.group]], color = legend_group)) +
    # Plot all other districts first
    geom_point(
      data = filter(
        chart.data.plot,!legend_group %in% c(select.district, select.state, "CGCS Mean", "Median")),
      size = 2.8,
      alpha = 0.45) +
    # Plot highlighted groups last
    geom_point(
      data = filter(
        chart.data.plot,
        legend_group %in% c(select.district, select.state, "CGCS Mean", "Median")),
      size = 5,
      stroke = 1.2) +
    scale_color_manual(values = color.set) +
    scale_x_continuous(breaks = seq(0, max_rank, by = 50)) +
    scale_y_continuous() +
    labs(x = "District Ranking",
         y = "Ratio", 
         title = titlex,
         caption = caption_text,
         color = NULL) +
    cgcs_theme() +
    cgcs_legend+
    #Plot that overlays the data points for CGCS Mean Median, Select district and State. 
    geom_text_repel(
      data = label_data,
      aes(label = round(.data[[data.group]], 1)),
      nudge_y = offset,                 # move labels upward
      direction = "y",           #controls direction data labels can go
      min.segment.length = 0,      # always draw segment
      segment.color = "grey50",
      segment.size = 0.5,
      point.padding = 0.1,
      box.padding = 0.1,
      color = "black",
      fontface = "bold",
      size = 4,
      max.overlaps = 10,
      show.legend = FALSE
    )
}

#Chart 1 Student to Total District Staff Ratio in DISTRICTX and Great City School Districts
fig.19 <- CGCS.chart.large.to.small.fn(
  data.group = "PUPSTF",
  titlex =  paste0("Student to Total District Staff Ratio in\n ",select.district,"\n and Great City School Districts"),
  district.a =  select.district,
  leaid.a =  select.leaid,
  state.a =  select.state,
  measure.a = "number of students-to-total staff")

fig.19

#Chart 2 Teachers as a Percentage of Total Staff in DISTRICTX and Great City School Districts
fig.20 <- CGCS.Percent.of.Staff.that.are.Teachers.fn("PCTTCH",  select.district, select.state)

fig.20
#Chart 3 Students per Teacher in DISTRICTX and Great City School Districts
fig.21 <- CGCS.Pupil.to.Teacher.Ratio.fn("PUPTCH",  select.district, select.state)
fig.21
#Chart 4 Students per Total Central Office Administrative and Support Staff in DISTRICTX and Great City School Districts
fig.22 <- CGCS.chart.large.to.small.fn(
  "PUPLEA",
  paste0(
    "Students per Total Central Office Administrative and Support Staff in\n ",
    select.district,
    "\n and Great City School Districts"
  ),
  
  select.district,
  select.leaid,
  select.state,
  "number of students per central office administrative and support staff."
)
#Chart 5 Students per Total School Site Administrative and Support Staff in DISTRICTX and Great City School Districts
fig.23 <- CGCS.chart.large.to.small.fn(
  "PUPSCH",
  paste0(
    "Students per Total School Site Administrative and Support Staff in \n",
    select.district,
    "\n and Great City School Districts"
  ),
  
  select.district,
  select.leaid,
  select.state,
  "number of students per administrator"
)
#Chart 6 Students per Combined School and Central Office Administrative and Support Staff in DISTRICTX and Great City School Districts
fig.24 <- CGCS.chart.large.to.small.fn(
  "PUPADM",
  paste0(
    "Students per Combined School and Central Office Administrative \n",
    "and Support Staff in \n",
    select.district," and Great City School Districts"),
  
  select.district,
  select.leaid,
  select.state,
  "number of students per combined school-based and central office administrators and support staff"
)
#Pull data together for the tables in the appendix
CGCS.appendix.table.fn <- function(yearx) {
  
  cgcs_table <- chart.data.calc.fn(CGCS.data.function(yearx)) %>%
    # Remove the Mean and Median rows
    filter(!LEA_NAME %in% c("CGCS Mean", "Median")) %>%
    select(
      District = LEA_NAME,
      Enrollment = Total_Enrollment,
      Total_Staff,
      Pupil_Teacher_Ratio = PUPTCH,
      Pupil_Total_Staff_Ratio = PUPSTF,
      Pupil_LEA_Admin_Ratio = PUPLEA,
      Pupil_School_Admin_Ratio = PUPSCH,
      Pupil_Total_Admin_Ratio = PUPADM) %>%
    arrange(desc(Enrollment)) %>%
    mutate(
      Enrollment = scales::comma(round(Enrollment, 0)),
      Total_Staff = round(Total_Staff, 1),
      Pupil_Teacher_Ratio = round(Pupil_Teacher_Ratio, 2),
      Pupil_Total_Staff_Ratio = round(Pupil_Total_Staff_Ratio, 2),
      Pupil_LEA_Admin_Ratio = round(Pupil_LEA_Admin_Ratio, 2),
      Pupil_School_Admin_Ratio = round(Pupil_School_Admin_Ratio, 2),
      Pupil_Total_Admin_Ratio = round(Pupil_Total_Admin_Ratio, 2) )
  
  return(cgcs_table)
  
}

#Appendix creation
appendix_cgcs_table <- CGCS.appendix.table.fn(set.year)
