library(tidyverse)
library(janitor)
library(survey)
library(ggplot2)

# There are total of four different data sets, but we will only use the first as the other three do not have weights clearly stated.

df <- read_csv("nonprofit-survey-spring-2021-puf.csv")%>%
  clean_names()

# ref <- read.xlsx("National Survey of Nonprofit Trends and Impacts Spring 2021 Codebook.xlsx")

# Let's use the weight for the full data.
df_revised <- df %>%
  mutate(weight = weight_complete_partials) %>%
  select(-weight_complete_only, -weight_complete_partials)



# Also, we want to categorize the sizes of the organizations. But before that, we have to collect the total number of employees within the three years of 2019, 2020, and 2021.
staff_num_vars <- names(df_revised)[
  str_detect(names(df_revised), "^staff_[1-3]_\\d+_\\d+$")
]

# Then, we will change the -99 to NAs and add up the columns
df_revised <- df_revised %>%
  mutate(across(all_of(staff_num_vars), ~ na_if(., -99))) %>%
  mutate(staff_total_3years = rowSums(
    select(., all_of(staff_num_vars)),
    na.rm = TRUE))

# With the total column, we can categorize the size of the organization.

# However, before proceeding, we could save the total of each year into new columns for any potential future use.

staff_num_vars_2019 <- names(df_revised)[
  str_detect(names(df_revised), "^staff_1_\\d+_\\d+$")
]
staff_num_vars_2020 <- names(df_revised)[
  str_detect(names(df_revised), "^staff_2_\\d+_\\d+$")
]
staff_num_vars_2021 <- names(df_revised)[
  str_detect(names(df_revised), "^staff_3_\\d+_\\d+$")
]

df_revised <- df_revised %>%
  mutate(staff_total_2019 = rowSums(
    select(., all_of(staff_num_vars_2019)),
    na.rm = TRUE)) %>%
  mutate(staff_total_2020 = rowSums(
    select(., all_of(staff_num_vars_2020)),
    na.rm = TRUE)) %>%
  mutate(staff_total_2021 = rowSums(
    select(., all_of(staff_num_vars_2021)),
    na.rm = TRUE))

# Then, we can drop the original variables

df_revised <- df_revised %>%
  select(-all_of(staff_num_vars))

# Now, we will rename the organization activities and combine them to a single column of categories instead of binary variables.

ntee_vars <- names(df_revised)[str_detect(names(df_revised), "^ntee_\\d+$")]

org_act <- c("Arts", 
             "Education", 
             "Environment",
             "Animal-Related", 
             "Health Care", 
             "Mental Health & Crisis Intervention",
             "Voluntary Health Associations and Medical Disciplines",
             "Medical Research",
             "Legal-Related",
             "Employment",
             "Agriculture & Nutrition",
             "Housing and Shelter",
             "Public Safety, Disaster Preparedness & Relief",
             "Recreation & Sports",
             "Youth Development",
             "Human Services",
             "International, Foreign Affairs & National Security",
             "Civil Rights, Social Action & Advocacy",
             "Community Improvement & Capacity Building",
             "Philanthropy, Volunteerism & Grantmaking Foundations",
             "Science & Technology",
             "Social Science",
             "Societal Benefit",
             "Religion-Related",
             "Mutual & Membership Benefit",
             "Other")

df_revised <- df_revised %>%
  rename(!!!setNames(ntee_vars, org_act)) 

# Last, before setting up diversity calculations, we would address total funding of the organizations as well.

finances_num_vars <- names(df_revised)[
  str_detect(names(df_revised), "^finances_[1-3]_\\d+_\\d+$")
]

df_revised <- df_revised %>%
  mutate(across(all_of(finances_num_vars), ~ na_if(., -99)))

# Then, we will add up the columns

df_revised <- df_revised %>%
  mutate(finances_total_3years = rowSums(
    select(., all_of(finances_num_vars)),
    na.rm = TRUE))

# However, before proceeding, we could save the total of each year into new columns for any potential future use.

finances_num_vars_2019 <- names(df_revised)[
  str_detect(names(df_revised), "^finances_1_\\d+_\\d+$")
]
finances_num_vars_2020 <- names(df_revised)[
  str_detect(names(df_revised), "^finances_2_\\d+_\\d+$")
]
finances_num_vars_2021 <- names(df_revised)[
  str_detect(names(df_revised), "^finances_3_\\d+_\\d+$")
]

df_revised <- df_revised %>%
  mutate(finances_total_2019 = rowSums(
    select(., all_of(finances_num_vars_2019)),
    na.rm = TRUE)) %>%
  mutate(finances_total_2020 = rowSums(
    select(., all_of(finances_num_vars_2020)),
    na.rm = TRUE)) %>%
  mutate(finances_total_2021 = rowSums(
    select(., all_of(finances_num_vars_2021)),
    na.rm = TRUE))

# I was planning to use the Simpson's Diversity Index but the data does have constraints that no more specification in the percentages of identities among staff members, which made the variables with binary response.
# Instead, I directly modeled the percentage of specific staff identity against the CEO identities and the percentage of Board staffs identities.
# Also, I would try to create a scale diversity index summing up the scales of all identities of staff and model that against the same aspects of CEO and Board staffs.

identities <- c("people_of_color", "women", "lgbtq", "people_with_disabilities",
                "household_income_below_40000_year", "people_under_35_years_old",
                "people_who_receive_or_have_received_services_from_the_organization")
boarddem_vars <- names(df_revised)[
  str_detect(names(df_revised), "^board_staff_dem_1_\\d+$")
]
identities_board <- paste(rep("board_", length(identities)), identities, sep = "")
staffdem_vars <- names(df_revised)[
  str_detect(names(df_revised), "^board_staff_dem_2_\\d+$")
]
identities_staff <- paste(rep("staff_", length(identities)), identities, sep = "")

df_revised <- df_revised %>%
  rename(!!!setNames(boarddem_vars, identities_board)) %>%
  rename(!!!setNames(staffdem_vars, identities_staff)) %>%
  rename(ceo_race = ce_orace,
         ceo_gender = ce_ogender,
         bc_race = b_crace,
         bc_gender = b_cgender,
         ceo_lgbtq = ceob_cdem_1_1,
         bc_lgbtq = ceob_cdem_1_2,
         ceo_disab = ceob_cdem_2_1,
         bc_disab = ceob_cdem_2_2,
         ceo_age = ceob_cdem_3_1,
         bc_age = ceob_cdem_3_2)

# Before finalizing the selected data points, we should reassign values to -99 as either NAs in numerical columns and 0s in binary or categorical columns.
# We may also wanna change 98 and 99s.

df_revised <- df_revised %>%
  mutate(
    across(
      all_of(org_act),
      ~ if_else(. == -99, 0, .)
    )
  )

df_revised <- df_revised %>%
  mutate(
    across(
      where(is.numeric),
      ~ replace(., . %in% c(-99, 98, 99), NA)
    )
  )

df_final <- df_revised %>%
  select(weight, 
         ceo_race,
         ceo_gender,
         bc_race,
         bc_gender,
         ceo_lgbtq,
         bc_lgbtq,
         ceo_disab,
         bc_disab,
         ceo_age,
         bc_age, 
         all_of(identities_board), 
         all_of(identities_staff), 
         all_of(org_act), 
         staff_total_2019, staff_total_2020, staff_total_2021, staff_total_3years,
         finances_total_2019, finances_total_2020, finances_total_2021, finances_total_3years)

# After selecting data, we should change some of the numeric answers to characters indicating which category that any aspect of the organization falls in.

df_final <- df_final%>%
  mutate(ceo_race = factor(ceo_race, levels = 1:7, labels = c("Asian/Pacific Islander",
                                                             "Black/African American",
                                                             "Latino/Hispanic",
                                                             "Native American/American",
                                                             "White",
                                                             "Bi/Multi-racial",
                                                             "Other"))) %>%
  mutate(bc_race = factor(bc_race, levels = 1:7, labels = c("Asian/Pacific Islander",
                                                              "Black/African American",
                                                              "Latino/Hispanic",
                                                              "Native American/American",
                                                              "White",
                                                              "Bi/Multi-racial",
                                                              "Other"))) %>%
  mutate(ceo_gender = factor(ceo_gender, levels = 1:5, labels = c("Male",
                                                                  "Female",
                                                                  "Trans Gender",
                                                                  "non-conforming/Non-Binary",
                                                                  "Other"))) %>%
  mutate(bc_gender = factor(bc_gender, levels = 1:5, labels = c("Male",
                                                                  "Female",
                                                                  "Trans Gender",
                                                                  "non-conforming/Non-Binary",
                                                                  "Other"))) %>%
  mutate(ceo_age = factor(ceo_age, levels = 1:8, labels = c("18-24",
                                                            "25-34",
                                                            "35-44",
                                                            "45-54",
                                                            "55-64",
                                                            "65-74",
                                                            "75-84",
                                                            "85-94"))) %>%
  mutate(bc_age = factor(bc_age, levels = 1:8, labels = c("18-24",
                                                          "25-34",
                                                          "35-44",
                                                          "45-54",                                                       
                                                          "55-64",
                                                          "65-74",
                                                          "75-84",
                                                          "85-94"))) %>%
  mutate(
    across(
      all_of(c(identities_board, identities_staff)),
      ~ factor(.,
               levels = 1:12,
               labels = c("0%", "1-10%", "11-20%", "21-30%", "31-40%", "41-50%", "51-60%", "61-70%", "71-80%", "81-90%", "91-100%", "100%"))
    )
  )

pct_to_prop <- function(x) {
  recode(as.character(x),
         "0%" = 0.00,
         "1-10%" = 0.05,
         "11-20%" = 0.15,
         "21-30%" = 0.25,
         "31-40%" = 0.35,
         "41-50%" = 0.45,
         "51-60%" = 0.55,
         "61-70%" = 0.65,
         "71-80%" = 0.75,
         "81-90%" = 0.85,
         "91-100%" = 0.95,
         "100%" = 1.00,
         .default = NA_real_
  )
}

board_p_vars <- paste0(identities_board, "_p")
staff_p_vars <- paste0(identities_staff, "_p")

df_final <- df_final %>%
  mutate(across(all_of(identities_board), pct_to_prop, .names = "{.col}_p")) %>%
  mutate(across(all_of(identities_staff), pct_to_prop, .names = "{.col}_p"))

des <- svydesign(
  ids = ~1,
  weights = ~weight,
  data = df_final
)

activity_terms <- paste("`", org_act, "`", sep = "", collapse = "+")

fit_race <- svyglm(as.formula(paste0(
  "staff_people_of_color_p ~ ceo_race + bc_race + board_people_of_color_p + ",
  "log(staff_total_3years/3 + 1) + log(finances_total_3years/3 + 1) + ",
  activity_terms
)), design = des)

summary(fit_race)

fit_women <- svyglm(as.formula(paste0(
  "staff_women_p ~ ceo_gender + bc_gender + board_women_p + ",
  "log(staff_total_3years/3 + 1) + log(finances_total_3years/3 + 1) + ",
  activity_terms
)), design = des)

summary(fit_women)

fit_lgbtq <- svyglm(as.formula(paste0(
  "staff_lgbtq_p ~ ceo_lgbtq + bc_lgbtq + board_lgbtq_p + ",
  "log(staff_total_3years/3 + 1) + log(finances_total_3years/3 + 1) + ",
  activity_terms
)), design = des)

summary(fit_lgbtq)

fit_disab <- svyglm(as.formula(paste0(
  "staff_people_with_disabilities_p ~ ceo_disab + bc_disab + board_people_with_disabilities_p + ",
  "log(staff_total_3years/3 + 1) + log(finances_total_3years/3 + 1) + ",
  activity_terms
)), design = des)

summary(fit_disab)

fit_age <- svyglm(as.formula(paste0(
  "staff_people_under_35_years_old_p ~ ceo_age + bc_age + board_people_with_disabilities_p + ",
  "log(staff_total_3years/3 + 1) + log(finances_total_3years/3 + 1) + ",
  activity_terms
)), design = des)

summary(fit_age)

## We can see that there are two identities from staffs not matching any of ceo or board chairs, which are household income under 40000 per year and people who receive or have received services from the organization. In this case, we will just include all identities of the ceo and the board chair.

fit_salary40000 <- svyglm(as.formula(paste0(
  "staff_household_income_below_40000_year_p ~ ceo_race + bc_race + ceo_gender + bc_gender + ceo_lgbtq + bc_lgbtq + ceo_disab + bc_disab + ceo_age + bc_age + board_household_income_below_40000_year_p + ",
  "log(staff_total_3years/3 + 1) + log(finances_total_3years/3 + 1) + ",
  activity_terms
)), design = des)

summary(fit_salary40000)

fit_services <- svyglm(as.formula(paste0(
  "staff_people_who_receive_or_have_received_services_from_the_organization_p ~ ceo_race + bc_race + ceo_gender + bc_gender + ceo_lgbtq + bc_lgbtq + ceo_disab + bc_disab + ceo_age + bc_age + board_people_who_receive_or_have_received_services_from_the_organization_p + ",
  "log(staff_total_3years/3 + 1) + log(finances_total_3years/3 + 1) + ",
  activity_terms
)), design = des)

summary(fit_services)

# Here is our diversity scale index. However, it is not the Simpson's Diversity index as we mentioned, but still could potentially deliver some critical information to our research question.
# Since the scaled index is the sum of different scale identity percentages. The potential issue that when one of the components is not at all significantly explaining the variation of the response, the additional numerical value of this predictor that adheres to the scaled index could be misinterpreted or at least redundant.
# This also addresses our limitations in exploring leadership groups' identity diversity's actual influence to that of the general staffs.

df_final <- df_final %>%
  mutate(
    staff_scale_index = rowSums(scale(select(., all_of(paste(identities_staff, "_p", sep = "")))), na.rm = TRUE),
    board_scale_index = rowSums(scale(select(., all_of(paste(identities_board, "_p", sep = "")))), na.rm = TRUE)
  )

des2 <- svydesign(
  ids = ~1,
  weights = ~weight,
  data = df_final
)

fit_scale <- svyglm(as.formula(paste0(
  "staff_scale_index ~ ceo_race + bc_race + ceo_gender + bc_gender + ceo_lgbtq + bc_lgbtq + ceo_disab + bc_disab + ceo_age + bc_age + board_scale_index + ",
  "log(staff_total_3years/3 + 1) + log(finances_total_3years/3 + 1) + ",
  activity_terms
)), design = des2)

summary(fit_scale)

plot(staff_scale_index ~ board_scale_index, data = df_final)

ggplot(df_final, aes(x = board_scale_index, y = staff_scale_index)) +
  geom_point() +
  labs(x = "Board Scaled Identity Index",
       y = "Staff Scaled Identity Index",
       title = "Staff vs. Board Scaled Identity Index") +
  theme_minimal()+
  geom_smooth(se = FALSE)

fit_ceo_race <- svyglm(
  staff_people_of_color_p ~ ceo_race,
  design = des
)

ggplot(df_final, aes(x = ceo_age, y = as.numeric(`staff_people_under_35_years_old`))) +
  geom_boxplot() +
  labs(x = "CEO age",
       y = "Staff Age under 35",
       title = "Staff Age Composition by CEO Age") +
  theme_minimal()

regTermTest(fit_age, ~ ceo_age)

regTermTest(fit_race, ~ ceo_race + bc_race)

ggplot(df_final, aes(x = ceo_race, y = as.numeric(`staff_people_of_color_p`))) +
  geom_boxplot() +
  labs(x = "CEO Race",
       y = "Staff People of Color Percentage(%)",
       title = "Staff Racial Composition by CEO Race") +
  theme_minimal()

ggplot(df_final, aes(x = ceo_race, y = staff_scale_index)) +
  geom_boxplot()  +
  labs(x = "CEO Race",
       y = "Staff Scaled Identity Index",
       title = "Staff Scaled Identity Index by CEO Race") +
  theme_minimal()

