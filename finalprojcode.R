csv = read_csv("~/Downloads/HSLS_2009-16_PETS_Pear_v1_0_CSV_Datasets/finalproj.csv")
library(tidyverse)
library(skimr)
students = csv %>%
  dplyr::select(
    student_id = STU_ID,
    tuition = X5PFYTUITION,
    grant_ratio = X5PFYRATIOGRTTUIT,
    net_tuition = X5PFYNETPRICEGRT,
    merit_aid = X5PFYMERITAID,
    need_aid = X5PFYNEEDAID,
    pell_grant = X5PFYPELLAMT,
    institutional_grants = X5PFYINGRTAMT,
    athletic_aid = X5PFYINATHAMT,
    state_grants = X5PFYSTGTAMT,
    federal_grants = X5PFYT4GRTAMT,
    student_loans = X5PFYTOTLOAN,
    hs_gpa = X3TGPATOT,
    first_year_gpa = X5YR1GPA,
    gpa_1314 = X5AY1314GPA,
    gpa_1415 = X5AY1415GPA,
    gpa_1516 = X5AY1516GPA,
    cumulative_gpa = X5TOTEDGPA,
    credits_attempted = X5TOTEDATT,
    credits_earned = X5TOTEDERN,
    credit_ratio = X5TOTEDRAT,
    family_income = X2FAMINCOME,
    family_size = X2HHNUMBER,
    poverty = X2POVERTY,
    institution_type = X5PFYSEC,
    enrollment_status = X5PFYENRLSTAT,
    degree_program = X5PFYDEGREE,
    first_year = X5PFYEAR,
    attainment = X5ENRATT,
    highest_degree = X5HIGHDEG,
    bachelors = X5BACCRED,
    months_enrolled = X5MONENROL,
    stopped_out = X5STOPGT4M,
    survey_weight = W5PSRECORDS
  )
dim(students)
summary(students)

table(students$family_income)

table(students$first_year)

summary(students$grant_ratio)

students_clean = students %>%
  mutate(across(
    c(tuition, grant_ratio, merit_aid, need_aid,
      hs_gpa, first_year_gpa, gpa_1314, gpa_1415,
      gpa_1516, cumulative_gpa, family_income,
      first_year, degree_program),
    ~ replace(.x, .x < 0, NA_real_)
  )) %>%
  filter(
    tuition > 0,
    !is.na(grant_ratio),
    !is.na(cumulative_gpa)
  )

dim(students_clean)

summary(students_clean)

quantile(students_clean$grant_ratio,
         probs = c(0, .25, .5, .75, .9, .95, .99, 1))

table(students_clean$degree_program)

table(students_clean$first_year)


students_clean = students_clean %>%
  filter(first_year == 2014) %>%
  mutate(
    tuition_burden = pmax(0, 100 - grant_ratio),
    grant_coverage = pmin(grant_ratio, 100),
    gpa_change = gpa_1516 - gpa_1314,
    aid_type = case_when(
      merit_aid > 0 & need_aid > 0 ~ "Both",
      merit_aid > 0 & need_aid == 0 ~ "Merit Only",
      merit_aid == 0 & need_aid > 0 ~ "Need Only",
      merit_aid == 0 & need_aid == 0 ~ "Neither",
      TRUE ~ NA_character_
    ),
    coverage_group = cut(
      grant_coverage,
      breaks = c(-1, 0, 25, 50, 75, 99.999, 100),
      labels = c("0%", "1-25%", "26-50%",
                 "51-75%", "76-99%", "100%")
    )
  )

dim(students_clean)

table(students_clean$coverage_group)

table(students_clean$aid_type)

summary(students_clean$tuition_burden)

summary(students_clean$gpa_change)

students_clean %>%
  group_by(coverage_group) %>%
  summarize(
    students = n(),
    avg_hs_gpa = mean(hs_gpa, na.rm = TRUE),
    avg_first_year_gpa = mean(first_year_gpa, na.rm = TRUE),
    avg_cumulative_gpa = mean(cumulative_gpa, na.rm = TRUE),
    avg_gpa_change = mean(gpa_change, na.rm = TRUE),
    paired_students = sum(!is.na(gpa_change))
  )

students_clean %>%
  group_by(aid_type) %>%
  summarize(
    students = n(),
    avg_hs_gpa = mean(hs_gpa, na.rm = TRUE),
    avg_cumulative_gpa = mean(cumulative_gpa, na.rm = TRUE),
    avg_gpa_change = mean(gpa_change, na.rm = TRUE),
    avg_tuition_burden = mean(tuition_burden)
  )

students_clean %>%
  filter(!is.na(family_income)) %>%
  group_by(family_income) %>%
  summarize(
    students = n(),
    avg_tuition_burden = mean(tuition_burden),
    avg_hs_gpa = mean(hs_gpa, na.rm = TRUE),
    avg_cumulative_gpa = mean(cumulative_gpa)
  )

students_clean = students_clean %>%
  mutate(
    income_group = case_when(
      family_income <= 4 ~ "Lower Income",
      family_income <= 8 ~ "Middle Income",
      family_income <= 13 ~ "Higher Income",
      TRUE ~ NA_character_
    ),
    income_group = factor(
      income_group,
      levels = c("Lower Income", "Middle Income", "Higher Income")
    )
  )

income_summary = students_clean %>%
  filter(!is.na(income_group)) %>%
  group_by(income_group, coverage_group) %>%
  summarize(
    students = n(),
    avg_gpa = mean(cumulative_gpa),
    avg_hs_gpa = mean(hs_gpa, na.rm = TRUE),
    .groups = "drop"
  )

print(income_summary, n = 18)

ggplot(income_summary,
       aes(x = coverage_group, y = avg_gpa,
           color = income_group, group = income_group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_y_continuous(limits = c(0, 4)) +
  labs(
    title = "Scholarship Coverage and Academic Performance by Family Income",
    x = "Percentage of Tuition Covered by Grants",
    y = "Average College GPA",
    color = "Family Income"
  ) +
  theme_minimal()



aid_summary = students_clean %>%
  filter(!is.na(hs_gpa), !is.na(cumulative_gpa),
         !is.na(aid_type)) %>%
  group_by(aid_type) %>%
  summarize(
    hs = mean(hs_gpa),
    college = mean(cumulative_gpa),
    .groups = "drop"
  )

#dumbbell plot
ggplot(aid_summary,
       aes(y = reorder(aid_type, college))) +
  geom_segment(aes(x = college, xend = hs,
                   yend = reorder(aid_type, college)),
               color ="grey", linewidth = 2) +
  geom_point(aes(x = hs, color = "High School"), size = 5) +
  geom_point(aes(x = college, color = "College"), size = 5) +
  geom_text(aes(x = hs, label = round(hs, 2)),
            vjust = -1.2, size = 3.5) +
  geom_text(aes(x = college, label = round(college, 2)),
            vjust = -1.2, size = 3.5) +
  scale_color_manual(values = c("High School" = "#18453B",
                                "College" = "#D4A94E")) +
  scale_y_discrete(labels = c(
    "Merit Only" = "Merit-Based Aid Only",
    "Need Only" = "Need-Based Aid Only",
    "Both" = "Merit and Need-Based Aid",
    "Neither" = "Neither Aid Type"
  )) +
  coord_cartesian(xlim = c(2, 4)) +
  labs(
    title = "The Academic Gap Before and During College",
    subtitle = "Comparing students by first-year financial aid type",
    x = "Average GPA", y = NULL, color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top",
        panel.grid.major.y = element_blank())

# bubble plot
bubble_data = students_clean %>%
  filter(!is.na(family_income)) %>%
  group_by(family_income, income_group) %>%
  summarize(
    burden = mean(tuition_burden),
    gpa = mean(cumulative_gpa),
    students = n(),
    .groups = "drop"
  )

ggplot(bubble_data,
       aes(x = burden, y = gpa,
           size = students, color = income_group)) +
  geom_point(alpha = .85) +
  scale_size_area(max_size = 17) +
  scale_color_manual(values = c(
    "Lower Income" = "#D4A94E",
    "Middle Income" = "#8BAA91",
    "Higher Income" = "#18453B"
  )) +
  scale_x_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title = "The Financial Aid Paradox",
    subtitle = "Tuition coverage and academic performance across income categories",
    x = "Percentage of Tuition Not Covered by Grants",
    y = "Average College GPA",
    color = "Family Income",
    size = "Students"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", color = "#18453B")
  )

#heatmap
heatmap_data = students_clean %>%
  filter(!is.na(income_group)) %>%
  group_by(income_group, coverage_group) %>%
  summarize(
    avg_gpa = mean(cumulative_gpa),
    students = n(),
    .groups = "drop"
  )

ggplot(heatmap_data,
       aes(x = coverage_group, y = income_group,
           fill = avg_gpa)) +
  geom_tile(color = "white", linewidth = 2) +
  geom_text(aes(
    label = sprintf("%.2f\n(n = %d)", avg_gpa, students),
    color = avg_gpa > mean(avg_gpa)
  ), size = 3.5) +
  scale_color_manual(
    values = c("TRUE" = "white", "FALSE" = "#222222"),
    guide = "none"
  ) +
  scale_fill_gradient(
    low = "#E8F5E9",
    high = "#18453B"
  ) +
  labs(
    title = "Academic Performance Across Income Groups",
    subtitle = "Average cumulative GPA by income and grant coverage",
    x = "Percentage of Tuition Covered by Grants",
    y = NULL,
    fill = "Average GPA"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    legend.position = "bottom",
    plot.title = element_text(face = "bold", color = "#18453B")
  )

grep("IPEDS", names(csv), value = TRUE)

students_clean = students_clean %>%
  left_join(
    csv %>%
      select(student_id = STU_ID,
             UNITID = X6PS1IPEDS),
    by = "student_id"
  ) %>%
  mutate(UNITID = ifelse(UNITID > 0, UNITID, NA))

summary(students_clean$UNITID)

n_distinct(students_clean$UNITID, na.rm = TRUE)

sum(is.na(students_clean$UNITID))

students_clean %>%
  count(UNITID, sort = TRUE) %>%
  head(15)

csv %>%
  select(contains("IPEDS")) %>%
  summarize(across(everything(),
                   ~ sum(.x > 0, na.rm = TRUE)))

table(csv$X6PS1IPEDS, useNA = "ifany")
grep("STATE|FIPS|REGION|ZIP|GEO",
     names(csv),
     value = TRUE)
shef = read_csv("~/Downloads/shefdata.csv")

names(shef) = trimws(names(shef))

shef_clean = shef %>%
  select(
    state = State,
    year = FY,
    appropriations = `Education Appropriations`,
    public_operations = `General Public Operations`,
    state_aid = `State Public Financial Aid`,
    tuition_revenue = `Net Tuition and Fee Revenue`,
    education_revenue = `Total Education Revenue`,
    enrollment = `Net FTE Enrollment`,
    student_share = `Student Share`,
    state_support = `Total State Support`
  ) %>%
  mutate(across(
    -c(state, year),
    ~ parse_number(
      ifelse(trimws(as.character(.x)) %in% c("$-", "-"),
             "0", as.character(.x))
    )
  )) %>%
  filter(state %in% state.name) %>%
  mutate(
    appropriations_per_student = appropriations / enrollment,
    aid_per_student = state_aid / enrollment,
    tuition_per_student = tuition_revenue / enrollment,
    revenue_per_student = education_revenue / enrollment,
    operations_per_student = public_operations / enrollment
  )

shef_2014 = shef_clean %>%
  filter(year == 2014)

dim(shef_clean)
dim(shef_2014)
summary(shef_2014)

#us fnding map

us_map = map_data("state")

funding_map = us_map %>%
  left_join(
    shef_2014 %>%
      mutate(region = tolower(state)),
    by = "region"
  )

ggplot(funding_map,
       aes(x = long, y = lat, group = group,
           fill = appropriations_per_student)) +
  geom_polygon(color = "white", linewidth = .3) +
  coord_fixed(1.3) +
  scale_fill_gradient(
    low = "#E8F5E9",
    high = "#18453B",
    breaks = c(5000, 10000, 15000),
    labels = scales::label_dollar(),
    guide = guide_colorbar(
      barwidth = unit(10, "cm"),
      barheight = unit(0.4, "cm"),
      title.position = "top",
      title.hjust = 0.5
    )
  )  +
  labs(
    title = "State Investment in Higher Education",
    subtitle = "Education appropriations per full-time equivalent student, 2014",
    fill = "Funding per Student",
    caption = "Source: State Higher Education Finance"
  ) +
  theme_void(base_size = 13) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", color = "#18453B"),
    plot.subtitle = element_text(color = "grey40")
  )

#funding as share of revenue
funding_history %>%
  filter(source == "Net Tuition Revenue") %>%
  ggplot(aes(x = year, y = share)) +
  geom_area(fill = "#18453B", alpha = .15) +
  geom_line(color = "#18453B", linewidth = 1.3) +
  geom_vline(xintercept = 2014, linetype = "dashed") +
  scale_y_continuous(
    labels = scales::label_percent(),
    limits = c(0, .6)
  ) +
  scale_x_continuous(breaks = seq(1980, 2025, 5)) +
  labs(
    title = "The Growing Reliance on Tuition Revenue",
    subtitle = "Tuition's share of public higher education funding",
    x = NULL,
    y = "Tuition Share",
    caption = "Source: SHEF"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", color = "#18453B")
  )


#merge
csv %>%
  filter(STU_ID %in% students_clean$student_id) %>%
  select(X1STATE, X2STATE, X3STATE, X4STATE,
         X1REGION, X2REGION, X3REGION, X4REGION,
         S3CLGSTATE, S3FALLSTATE) %>%
  summarize(across(everything(),
                   ~ sum(.x > 0, na.rm = TRUE))) %>%
  pivot_longer(everything()) %>%
  arrange(desc(value))

table(csv$X1REGION)
table(csv$X3REGION)
table(csv$X4REGION)

state_regions = tibble(
  state = state.name,
  region = as.character(state.region)
)

shef_regional = shef_2014 %>%
  left_join(state_regions, by = "state") %>%
  group_by(region) %>%
  summarize(
    states = n(),
    enrollment = sum(enrollment),
    appropriations_per_student = sum(appropriations) / sum(enrollment),
    aid_per_student = sum(state_aid) / sum(enrollment),
    tuition_per_student = sum(tuition_revenue) / sum(enrollment),
    revenue_per_student = sum(education_revenue) / sum(enrollment),
    operations_per_student = sum(public_operations) / sum(enrollment),
    student_share = 100 * sum(tuition_revenue) / sum(education_revenue),
    .groups = "drop"
  )

shef_regional

students_merged = students_clean %>%
  select(-any_of("UNITID")) %>%
  left_join(
    csv %>%
      select(student_id = STU_ID,
             region_code = X3REGION),
    by = "student_id"
  ) %>%
  mutate(
    region = case_when(
      region_code == 1 ~ "Northeast",
      region_code == 2 ~ "North Central",
      region_code == 3 ~ "South",
      region_code == 4 ~ "West",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(region)) %>%
  left_join(shef_regional, by = "region")

dim(students_merged)

students_merged %>%
  group_by(region) %>%
  summarize(
    students = n(),
    hs_gpa = mean(hs_gpa, na.rm = TRUE),
    college_gpa = mean(cumulative_gpa, na.rm = TRUE),
    avg_tuition_burden = mean(tuition_burden, na.rm = TRUE),
    avg_grant_coverage = mean(grant_coverage, na.rm = TRUE),
    public_funding = first(appropriations_per_student),
    regional_aid = first(aid_per_student),
    .groups = "drop"
  ) %>%
  print(width = Inf)

sum(is.na(students_merged$aid_per_student))

regional_summary = students_merged %>%
  group_by(region) %>%
  summarize(
    students = n(),
    tuition_burden = mean(tuition_burden, na.rm = TRUE),
    regional_aid = first(aid_per_student),
    .groups = "drop"
  ) %>%
  mutate(region = ifelse(region == "North Central", "Midwest", region))

ggplot(regional_summary,
       aes(x = regional_aid, y = tuition_burden)) +
  geom_point(aes(size = students),
             color = "#18453B", alpha = .8) +
  geom_text(aes(label = region), vjust = -2) +
  scale_size_continuous(range = c(5, 12)) +
  scale_x_continuous(labels = scales::label_dollar()) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1),
    limits = c(40, 60)
  ) +
  labs(
    title = "Does Greater Regional Aid Reduce Tuition Burden?",
    subtitle = "Comparing regional financial aid and individual grant coverage",
    x = "Regional Financial Aid per Student",
    y = "Average Tuition Burden",
    size = "Students",
    caption = "Sources: HSLS:09 and SHEF, 2014"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", color = "#18453B")
  )
