timeoutside <- read.csv("/Users/emiluenglander/Desktop/data viz/TimeOutisde.csv")
data <- head(timeoutside, -2)
timeoutside$Date <- as.Date(timeoutside$Date , format = "%m/%d/%y")

# Scatterplot of Hours and Mood
timeoutside$mood_level <- cut(timeoutside$mood, breaks = c(-Inf, 3, 6, Inf), labels = c("Low", "Moderate", "High"))

hours_and_mood <- ggplot(timeoutside, aes(x = hrs_outside, y = mood, color = mood_level)) +
  geom_point(size = 3, alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, color = "black", linewidth = .7) +
  scale_color_manual(values = c("Low" = "grey", "Moderate" = "#48542f", "High" = "#329e94")) +
  labs(title = "Hours Spent Outside and Mood",
       x = "Hours Spent Outside",
       y = "Mood (scale of 10)", color = "Mood Level") + theme_light() +
  theme(plot.title = element_text(hjust = 0.5)) + ylim(c(0, 11)) + guides(color = guide_legend(reverse = TRUE)) # adding regression line and changing y-axis range and reversing legend so high is above moderate

# Grouped bar chart
timeoutside$Date <- as.Date(timeoutside$Date)
timeoutside$Day_of_Week <- weekdays(timeoutside$Date)

avg_mood_time_grouped <- timeoutside %>%
  group_by(Day_of_Week) %>%
  summarise(avg_mood = mean(mood), avg_time_outside = mean(hrs_outside)) %>%
  plot_ly(x = ~Day_of_Week, type = 'bar', name = 'Average Mood', y = ~avg_mood, marker = list(color = "#849b6c")) %>%
  add_trace(x = ~Day_of_Week, type = 'bar', name = 'Average Time Outside', y = ~avg_time_outside, marker = list(color = "#2b5b87")) %>%
  layout(title = "Average Mood and Time Spent Outside by Day of the Week",
         xaxis = list(title = "Day of the Week"),
         yaxis = list(title = "Average (hours/mood)"),
         barmode = 'group',
         showlegend = TRUE)
avg_mood_time_grouped

# Boxplots
greenspace_boxplot <- ggplot(timeoutside, aes(x = visit_to_greenspace, y = mood)) +
  geom_boxplot(fill="#4ba4a0") +
  labs(title = "Relationship between Greenspace Visits and Mood",
       x = "Visit to Greenspace",
       y = "Mood") + theme_light()
greenspace_boxplot + theme(plot.title = element_text(hjust = 0.5))

# Alluvial Plot Highlighting Socializing Activity
timeoutside$is_social <- grepl("social", timeoutside$activity)

timeoutside <- timeoutside %>%
  mutate(hrs_outside_category = ifelse(hrs_outside < 5.2, "below avg", "above avg")) # 5.2 = avg time spent outside 

timeoutside <- timeoutside %>%
  mutate(mood_levels2 = case_when(
    mood %in% 4:6 ~ "moderate",
    mood %in% 7:8 ~ "fairly high",
    mood >= 9 ~ "very high"))

custom_colors2 <- c("very high" = "#e39436", "fairly high" = "#57adb8", "moderate" = "#849b6c")


library(ggalluvial)
ggplot(as.data.frame(timeoutside),aes(axis1 = hrs_outside_category, axis2 = is_social, axis3 = mood_levels2)) +
  geom_alluvium(aes(fill = mood_levels2),
                width = 0, knot.pos = 1/4, reverse = FALSE) +
  guides(fill = 'none') +
  geom_stratum(width = 1/8, reverse = FALSE) +
  geom_text(stat = "stratum", aes(label= after_stat(stratum)), reverse = FALSE) +
  scale_fill_manual(values = custom_colors2) +
  scale_x_continuous(breaks = 1:3, labels = c("Time Outside", "Socializing Outside", "Mood")) +
  ggtitle("Mood by Time Spend Outside and Socializing Activity") + theme_minimal() + theme(plot.title = element_text(hjust = 0.5))


# Patchwork Plot of Greenspace Distribution
greenspace_sep <- timeoutside %>%
  filter(greenspace_type != 'N/A') %>%
  separate_rows(greenspace_type, sep = ", ")

greenspace_prop <- greenspace_sep %>%
  count(greenspace_type) %>%
  mutate(proportion = n / sum(n))

pans_greenspace_type <- read.csv("/Users/emiluenglander/Desktop/data viz/PANS_greenspace_type.csv")
pans_greenspace_type <- pans_greenspace_type[,colSums(is.na(pans_greenspace_type))<nrow(pans_greenspace_type)]
pans_greenspace_type <- pans_greenspace_type[!apply(pans_greenspace_type == "", 1, all),]
names(pans_greenspace_type)[names(pans_greenspace_type) == 'Base..All.adults..16...with.any.visits.to.green.and.natural.spaces.in.the.last.12.months'] <- 'greenspace_type'
pans_greenspace_type <- pans_greenspace_type %>%
  filter(X. != "0%")

pans_greenspace_table <- pans_greenspace_type %>%
  spread(key = "greenspace_type", value = "X.") %>%
  mutate(across(everything(), ~as.numeric(ifelse(grepl("%", .), gsub("%", "", .), NA)) / 100))
pans_greenspace_table <- pans_greenspace_table[ -c(10, 8) ] # removing column with 0% and no visit to green space

pans_greenspace_transposed <- t(pans_greenspace_table)
pans_greenspace_long <- as.data.frame(pans_greenspace_transposed) %>%
  tibble::rownames_to_column("greenspace_type") %>%
  pivot_longer(cols = -greenspace_type, names_to = "Frequency_Type", values_to = "V1")
pans_greenspace_type <- pans_greenspace_long [ -c(2) ]

pans_greenspace_combined <- pans_greenspace_type %>%
  mutate(greenspace_combined = case_when(
    greenspace_type %in% c("Hill, mountain or moorland ", "Nature / wildlife reserve", "Woodland or forest") ~ "nature / wildlife reserve",
    greenspace_type %in% c("Beach / other coastline / sea  ", "River, lake or canal ") ~ "body of water",
    greenspace_type %in% c("Urban green space (such as a park, field or playground)") ~ "urban green space",
    greenspace_type %in% c("Another green and natural space (specify) ") ~ "other",
    greenspace_type %in% c("Grounds of a historic property or country park ") ~ "historic property",
    greenspace_type %in% c("Fields / farmland / countryside ") ~ "farmland / countryside",
    greenspace_type %in% c("Allotment or community garden") ~ "yard / community garden",
    TRUE ~ as.character(greenspace_type)  # Keep other types as is
  ))
pans_greenspace_type2 <- pans_greenspace_combined %>%
  group_by(greenspace_combined) %>%
  summarise(total_visits = sum(V1))


desired_order1 <- c("backyard", "farm", "Grounds", "park", "other")
desired_order2 <- c("yard / community garden", "farmland / countryside", "historic property", "nature / wildlife reserve", "other", "urban green space", "body of water")

desired_order <- c(7, 2, 3, 4, 5, 6, 1)
reordered_betterplot2 <- pans_greenspace_type2 %>%
  slice(desired_order)

greenspace_colors <- c("#93ede4", "#f7eea6", "#d6c5fa", "#f58e9d", "#83b6e6", "#f7ad68", "#bff288")

betterplot1 <- ggplot(greenspace_prop, aes(x = factor(greenspace_type, levels = desired_order1), y = proportion, fill = greenspace_type)) +
  geom_bar(stat="identity") +
  labs(title = "Emi's Frequency of Greenspaces",
       x = "Greenspace Type",
       y = "Frequency",
       fill = "Visit to Greenspace") + theme_light() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position="none") + scale_fill_manual(values = greenspace_colors)

betterplot2 <- ggplot(reordered_betterplot2, aes(x = factor(greenspace_combined, levels = desired_order2), y = total_visits, fill = greenspace_combined)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "English Frequency of Greenspaces",
       x = "Greenspace Type",
       y = "Frequency") + theme_light() + theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position="none") + scale_fill_manual(values = greenspace_colors)

patchwork_plot3 <- betterplot1 + betterplot2

# Animation
pans_reasons_time <- read.csv("/Users/emiluenglander/Desktop/data viz/pans_reasons_time.csv")

pans_reasons_time_long <- reshape2::melt(pans_reasons_time, id.vars = "Reasons")

season_dates <- data.frame(
  season = c("Spring..20", "Summer..20", "Autumn..20", "Winter..20..21", 
             "Spring..21", "Summer..21", "Autumn..21", "Winter..21..22",
             "Spring..22", "Summer..22", "Autumn..22", "Winter..22..23",
             "Spring..23"),
  start_date = as.Date(c("2020-03-01", "2020-06-01", "2020-09-01", "2020-12-01",
                         "2021-03-01", "2021-06-01", "2021-09-01", "2021-12-01",
                         "2022-03-01", "2022-06-01", "2022-09-01", "2022-12-01",
                         "2023-03-01"))
)

pans_reasons_time_long$start_date <- season_dates$start_date[match(pans_reasons_time_long$variable, season_dates$season)]


pans_reasons_time_long <- pans_reasons_time_long %>%
  mutate(value = as.numeric(gsub("%", "", value)))

reasons_time <- ggplot(pans_reasons_time_long, aes(x = start_date, y = value, group = Reasons, color = Reasons)) +
  geom_line() +
  labs(title = "Change in Reasons for Spending Time Outside Over Time",
       x = "Season",
       y = "Percentage") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  transition_reveal(start_date)

animate(reasons_time, height=365,width=608,fps=30,duration=10,end_pause = 120,res=100,rewind=F)
anim_save("reasons_time.gif")

# Reported Benefits Bar Chart
pans_benefits <- read.csv("/Users/emiluenglander/Desktop/data viz/pans_benefits.csv")
pans_frequency <- read.csv("/Users/emiluenglander/Desktop/data viz/pans_frequency.csv")

pans_benefits <- pans_benefits[ , colSums(is.na(pans_benefits))==0]
pans_frequency <-  pans_frequency[ , colSums(is.na(pans_frequency))==0]

names(pans_benefits)[names(pans_benefits) == "X"] <- "Response"
names(pans_benefits)[names(pans_benefits) == "Physical.Health"] <- "Physical Health"

names(pans_frequency)[names(pans_frequency) == "X"] <- "Frequency"
names(pans_frequency)[names(pans_frequency) == "X.1"] <- "Percentage"

benefits_data_long <- pans_benefits %>%
  pivot_longer(cols = c("Physical Health", "Happiness"), names_to = "Aspect", values_to = "Percentage")

benefits_data_long <- benefits_data_long %>%
  mutate(Percentage = as.numeric(gsub("%", "", Percentage)))

benefits_data_long <- benefits_data_long %>%
  filter(!grepl("Agree \\(NET\\)|Disagree \\(NET\\)", Response))

response_order <- c("Strongly agree", "Agree", "Neither agree nor disagree", "Disagree", "Strongly disagree")


benefits_plot <- ggplot(benefits_data_long, aes(x = factor(Response, levels = response_order), y = Percentage, fill = Aspect)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +  # Adjust width for spacing
  labs(title = "English Reported Benefits",
       x = "Response",
       y = "Frequency",
       fill = "Aspect") +
  scale_y_continuous(labels = scales::percent_format(scale = 1)) +  
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), plot.title = element_text(hjust = 0.5)) +  
  scale_fill_manual(values = c("Physical Health" = "#80bcbf", "Happiness" = "#9dbb6a"))

# Shiny App
pans_frequency_time <- read.csv("/Users/emiluenglander/Desktop/data viz/pans_frequency_time.csv")
pans_enviro_attitudes_time <- read.csv("/Users/emiluenglander/Desktop/data viz/pans_enviro_attitudes_time.csv")

merged_data <- merge(pans_frequency_time, pans_enviro_attitudes_time, by = "Date")

merged_data$Date <- as.Date(merged_data$Date)

merged_data <- merged_data %>%
  mutate(Daily = as.numeric(gsub("%", "", Daily))) %>%
  mutate(Weekly = as.numeric(gsub("%", "", Weekly))) %>%
  mutate(Monthly = as.numeric(gsub("%", "", Monthly))) %>%
  mutate(Less.often = as.numeric(gsub("%", "", Less.often))) %>%
  mutate(Never = as.numeric(gsub("%", "", Never))) %>%
  mutate(Compost = as.numeric(gsub("%", "", Compost))) %>%
  mutate(Switch.off.lights = as.numeric(gsub("%", "", Switch.off.lights))) %>%
  mutate(Recycle = as.numeric(gsub("%", "", Recycle))) %>%
  mutate(Reusable.bags = as.numeric(gsub("%", "", Reusable.bags))) %>%
  mutate(Local.produce = as.numeric(gsub("%", "", Local.produce)))

merged_data <- merged_data %>% 
  rename("Less often" = "Less.often") %>%
  rename("Switch off lights" = "Switch.off.lights") %>%
  rename("Reusable bags" = "Reusable.bags") %>%
  rename("Local produce" = "Local.produce")


ui <- fluidPage(
  titlePanel("Greenspace Visits and Environmental Actions"),
  sidebarLayout(
    sidebarPanel(
      dateRangeInput("date_range", "Select Date Range", 
                     start = min(merged_data$Date), end = max(merged_data$Date),
                     min = min(merged_data$Date), max = max(merged_data$Date),
                     separator = " - "),
      radioButtons("outdoor_visits", "Select Outdoor Visits Category",
                   choices = c("Daily", "Weekly", "Monthly", "Less often", "Never"),
                   selected = "Daily"),
      radioButtons("enviro_attitudes", "Select Environmental Attitude Category",
                   choices = c("Compost", "Switch off lights", "Recycle", "Reusable bags", "Local produce"),
                   selected = "Compost"),
      actionButton("update_button", "Update Plots")
    ),
    mainPanel(
      plotOutput("combined_plot")
    )
  )
)

server <- function(input, output) {
  # Filter based on user inputs
  filtered_data <- reactive({
    filter_data <- merged_data %>%
      filter(Date >= input$date_range[1] & Date <= input$date_range[2])
    return(filter_data)
  })
  
  output$combined_plot <- renderPlot({
    ggplot(filtered_data(), aes(x = Date)) +
      geom_line(aes(y = .data[[input$outdoor_visits]], color = input$outdoor_visits)) +
      geom_line(aes(y = .data[[input$enviro_attitudes]], color = input$enviro_attitudes)) +
      labs(y = "Percentage",
           color = "Category") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
}

shinyApp(ui, server)
