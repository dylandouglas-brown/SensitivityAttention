library(readxl)
library(tidyverse)
#reading in necessary packages 

abcDemos <- read.csv("abc_demographics_longform_20260119.csv")
careDemos <- read.csv("care_demographics_longform_20251101_correctedDOB.csv")
participantKey <- read.csv("pptList.csv")
#reading in demographics files 

#Couple of sanity checks for CARE 12mo CG and Child DOB from Demographics + Behavioral Session Date 
## this is why file is named ....correctedDOB.csv

# 14065 CG2 looks like accidentally input kids DOB, 0 years of age at 12mo  
#.        (correct DOB 01-21-1987 from contact info, he put today's date in demos at 12mo)
# 14026 CG1 looks like accidentally input kids DOB, 1 years of age at 12mo
#.        (correct DOB 11-19-1986 from contact info, looks like she put kids DOB in demos at 12mo)
# 14003 CG1 and CG2 looks like kid bday is only a month or two before 12mo session?
#         (correct DOB is 10-05-2023 from cg1 12mo demos, contact info has 2024 for DOB year)
# 14014 CG2 also looks like kid bday is close to the 12mo
#.      (correct DOB is 10-04-2023 from cg1 12mo demos, contact info has 2024 for DOB year)
# Why does 14016 have two rows in careDemos? they are identical except one is missing child bday


######## CLEAN UP ABC DEMOS 

(abcDemos12moCG1 <- abcDemos %>% 
  filter(timepoint == "12mo") %>% 
  select(id, sex_cg1, gender_cg1, 
         hispanic_cg1,race_AIAN_cg1, race_asian_cg1,
         race_black_cg1, race_NHPI_cg1,race_white_cg1, 
         race_multi_cg1,race_other_cg1,educ_txt_cg1,
         indivincome_txt_cg1_preg, dob_cg1, child_dob) %>% 
  mutate(Race = case_when(race_AIAN_cg1 == 1 ~ "American Indian / Alaskan Native",
                          race_asian_cg1 == 1 ~ "Asian",
                          race_black_cg1 == 1 ~"Black",
                          race_NHPI_cg1 == 1 ~ "Native Hawaiin / Pacific Islander",
                          race_white_cg1 == 1 ~ "White",
                          race_multi_cg1 == 1 ~ "Multiple",
                          race_other_cg1 == 1 ~"Other"),
         Ethnicity = case_when(hispanic_cg1 == 1 ~ "Hispanic",
                               hispanic_cg1 == 0 ~ "Not Hispanic"),
         IndIncome = case_when(indivincome_txt_cg1_preg == ">$150,000" ~ 150000,
                            indivincome_txt_cg1_preg == "$0-5,000" ~ 2500,
                            indivincome_txt_cg1_preg == "$15,001-30,000" ~ 22500,
                            indivincome_txt_cg1_preg == "$30,001-60,000" ~ 45000,
                            indivincome_txt_cg1_preg == "$5,001-15,000" ~ 10000,
                            indivincome_txt_cg1_preg == "$60,001-90,000" ~ 75000,
                            indivincome_txt_cg1_preg == "$90,001-150,000" ~ 120000,
                            indivincome_txt_cg1_preg == "Prefer not to answer" ~ NA),
         ChildDOB = as.Date(str_replace(child_dob,"T00:00:00Z","")),
         DOB = as.Date(dob_cg1),
         relationID = paste0(id,"_CG1")) %>% 
  rename(ID = id, Sex = sex_cg1, Gender = gender_cg1, Education = educ_txt_cg1) %>% 
  select(ID,relationID, DOB, Sex, Gender, Ethnicity, Race, IndIncome, Education, ChildDOB))
#making a simple df with cleaned up demographics
#going to have to add child DOB to the parent demo tables so we can calc child age at session if they came in on diff days


(abcDemos12moCG2 <- abcDemos %>% 
  filter(timepoint == "12mo") %>% 
  select(id, sex_cg2, gender_cg2, 
         hispanic_cg2,race_AIAN_cg2, race_asian_cg2,
         race_black_cg2, race_NHPI_cg2,race_white_cg2, 
         race_multi_cg2,race_other_cg2,educ_txt_cg2,
         indivincome_txt_cg2_preg, dob_cg2,child_dob) %>% 
  mutate(Race = case_when(race_AIAN_cg2 == 1 ~ "American Indian / Alaskan Native",
                          race_asian_cg2 == 1 ~ "Asian",
                          race_black_cg2 == 1 ~"Black",
                          race_NHPI_cg2 == 1 ~ "Native Hawaiin / Pacific Islander",
                          race_white_cg2 == 1 ~ "White",
                          race_multi_cg2 == 1 ~ "Multiple",
                          race_other_cg2 == 1 ~"Other"),
         Ethnicity = case_when(hispanic_cg2 == 1 ~ "Hispanic",
                               hispanic_cg2 == 0 ~ "Not Hispanic"),
         IndIncome = case_when(indivincome_txt_cg2_preg == ">$150,000" ~ 150000,
                            indivincome_txt_cg2_preg == "$0-5,000" ~ 2500,
                            indivincome_txt_cg2_preg == "$15,001-30,000" ~ 22500,
                            indivincome_txt_cg2_preg == "$30,001-60,000" ~ 45000,
                            indivincome_txt_cg2_preg == "$5,001-15,000" ~ 10000,
                            indivincome_txt_cg2_preg == "$60,001-90,000" ~ 75000,
                            indivincome_txt_cg2_preg == "$90,001-150,000" ~ 120000,
                            indivincome_txt_cg2_preg == "Prefer not to answer" ~ NA),
         ChildDOB = as.Date(str_replace(child_dob,"T00:00:00Z","")),
         DOB = as.Date(dob_cg2), 
         relationID = paste0(id,"_CG2")) %>% 
  rename(ID = id, Sex = sex_cg2, Gender = gender_cg2, Education = educ_txt_cg2) %>% 
  select(ID,relationID, DOB, Sex, Gender, Ethnicity, Race, IndIncome, Education, ChildDOB))
#making a simple df with cleaned up demographics for CG2 


(abcDemos12moCGs <- abcDemos12moCG1 %>% 
    rbind(abcDemos12moCG2) %>% 
    arrange(ID))
#stacking abc cleaned demos for all caregivers


(abcDemos12moChild <- abcDemos %>% 
    filter(timepoint == "12mo") %>% 
    select(id, child_dob, child_sex) %>% 
    mutate(relationID = paste0(id,"_Child"),
           DOB = as.Date(str_replace(child_dob,"T00:00:00Z","")),
           Gender = NA, Ethnicity = NA, Race = NA, IndIncome = NA, Education = NA, ChildDOB = as.Date(NA)) %>% 
    rename(ID = id, Sex = child_sex) %>% 
    select(ID, relationID,DOB,Sex, Gender, Ethnicity, Race, IndIncome, Education, ChildDOB) %>% 
    rbind(abcDemos12moCGs) %>% 
    mutate(Role = str_extract(relationID,"_.*") %>% 
             str_replace("_","")) %>% 
    group_by(ID) %>% 
    mutate(Race = case_when(Role == "Child" & is.na(Race) & 
                              n_distinct(Race[Role != "Child"], na.rm = FALSE) == 1 ~ Race[Role == "CG1"],
                            Role == "Child" & is.na(Race) & 
                              n_distinct(Race[Role != "Child"], na.rm = T) > 1  ~ "Multiple",
                            TRUE ~ Race),
           Ethnicity = case_when(Role == "Child" & is.na(Ethnicity) &
                                   any(Ethnicity[Role != "Child"] == "Hispanic") ~ "Hispanic",
                                 Role == "Child" & is.na(Ethnicity) & 
                                   n_distinct(Ethnicity[Role != "Child"], na.rm = FALSE) == 1 ~ Ethnicity[Role == "CG1"],
                                 TRUE ~ Ethnicity),
           HouseholdIncome = sum(IndIncome[Role != "Child"])) %>% 
    filter(Role == "Child"))
#creating a df for child demos, filling in race and ethnicity for children if their caregivers have matching info - should i do multiple for known mismatches? 
#household income is just a sum of cg1 and cg2 income, making some big assumptions here, but thats okie for preliminary 

(ABCdemosAll <- abcDemos12moCGs %>% 
  mutate(Role = str_extract(relationID,"_.*") %>% 
           str_replace("_","")) %>% 
  group_by(ID) %>% 
  mutate(HouseholdIncome = sum(IndIncome)) %>% 
  rbind(abcDemos12moChild) %>% 
  mutate(Study = "ABC"))
#joining everything together! this can be subset for caregiver, dyad, etc. splits
#adding an ABC study column for us to use / keep in mind when rbinding to care 
#had to calc household income by summing ind incomes for ABC because no ppts had two 
         
  
############ CLEAN UP CARE DEMOS - repeating above steps! 

(careDemos12moCG1 <- careDemos %>% 
  select(record_id, sex_cg1, gender_cg1, 
         hispanic_cg1,race_AIAN_cg1, race_asian_cg1,
         race_black_cg1, race_NHPI_cg1,race_white_cg1, 
         race_multi_cg1,race_other_cg1,educ_cg1,
         indivincome_cg1, houseincome_num, dob_cg1, child_dob) %>% 
  mutate(Race = case_when(race_AIAN_cg1 == 1 ~ "American Indian / Alaskan Native",
                          race_asian_cg1 == 1 ~ "Asian",
                          race_black_cg1 == 1 ~"Black",
                          race_NHPI_cg1 == 1 ~ "Native Hawaiin / Pacific Islander",
                          race_white_cg1 == 1 ~ "White",
                          race_multi_cg1 == 1 ~ "Multiple",
                          race_other_cg1 == 1 ~"Other"),
         Ethnicity = case_when(hispanic_cg1 == 1 ~ "Hispanic",
                               hispanic_cg1 == 0 ~ "Not Hispanic"),
         Sex = case_when(sex_cg1 == 1 ~ "Female",
                         sex_cg1 == 0 ~ "Male"),
         IndIncome = case_when(indivincome_cg1 == ">$150,000" ~ 150000,
                            indivincome_cg1 == "$0-5,000" ~ 2500,
                            indivincome_cg1 == "$15,001-30,000" ~ 22500,
                            indivincome_cg1 == "$30,001-60,000" ~ 45000,
                            indivincome_cg1 == "$5,001-15,000" ~ 10000,
                            indivincome_cg1 == "$60,001-90,000" ~ 75000,
                            indivincome_cg1 == "$90,001-150,000" ~ 120000,
                            indivincome_cg1 == "Prefer not to answer" ~ NA),
         ChildDOB = as.Date(str_replace(child_dob,"T00:00:00Z","")),
         DOB = as.Date(dob_cg1,format = "%m/%d/%y"),
         relationID = paste0(record_id,"_CG1")) %>% 
  rename(ID = record_id, Gender = gender_cg1, Education = educ_cg1, HouseholdIncome = houseincome_num) %>% 
  select(ID,relationID, DOB, Sex, Gender, Ethnicity, Race, IndIncome, Education, HouseholdIncome, ChildDOB))
#making a simple df with cleaned up demographics
#COMMAND OPTION SHIFT M FOR REPLACING ALL INSTANCES

(careDemos12moCG2 <- careDemos %>% 
    select(record_id, sex_cg2, gender_cg2, 
           hispanic_cg2,race_AIAN_cg2, race_asian_cg2,
           race_black_cg2, race_NHPI_cg2,race_white_cg2, 
           race_multi_cg2,race_other_cg2,educ_cg2,
           indivincome_cg2, houseincome_num, dob_cg2, child_dob) %>% 
    mutate(Race = case_when(race_AIAN_cg2 == 1 ~ "American Indian / Alaskan Native",
                            race_asian_cg2 == 1 ~ "Asian",
                            race_black_cg2 == 1 ~"Black",
                            race_NHPI_cg2 == 1 ~ "Native Hawaiin / Pacific Islander",
                            race_white_cg2 == 1 ~ "White",
                            race_multi_cg2 == 1 ~ "Multiple",
                            race_other_cg2 == 1 ~"Other"),
           Ethnicity = case_when(hispanic_cg2 == 1 ~ "Hispanic",
                                 hispanic_cg2 == 0 ~ "Not Hispanic"),
           IndIncome = case_when(indivincome_cg2 == ">$150,000" ~ 150000,
                              indivincome_cg2 == "$0-5,000" ~ 2500,
                              indivincome_cg2 == "$15,001-30,000" ~ 22500,
                              indivincome_cg2 == "$30,001-60,000" ~ 45000,
                              indivincome_cg2 == "$5,001-15,000" ~ 10000,
                              indivincome_cg2 == "$60,001-90,000" ~ 75000,
                              indivincome_cg2 == "$90,001-150,000" ~ 120000,
                              indivincome_cg2 == "Prefer not to answer" ~ NA),
           ChildDOB = as.Date(str_replace(child_dob,"T00:00:00Z","")),
           DOB = as.Date(dob_cg2, format = "%m/%d/%y"),
           relationID = paste0(record_id,"_CG2")) %>% 
    rename(ID = record_id, Sex = sex_cg2, Gender = gender_cg2, HouseholdIncome = houseincome_num,Education = educ_cg2) %>% 
    select(ID,relationID, DOB, Sex, Gender, Ethnicity, Race, IndIncome, Education, HouseholdIncome, ChildDOB))
#making a simple df with cleaned up demographics for CG2 


(careDemos12moCGs <- careDemos12moCG1 %>% 
    rbind(careDemos12moCG2) %>% 
    arrange(ID))
#stacking care cleaned demos for all caregivers


(careDemos12moChild <- careDemos %>% 
    select(record_id, child_dob, child_sex, houseincome_num) %>% 
    mutate(relationID = paste0(record_id,"_Child"),
           DOB = as.Date(str_replace(child_dob,"T00:00:00Z","")),
           Gender = NA, Ethnicity = NA, Race = NA, IndIncome = NA, Education = NA, ChildDOB = as.Date(NA)) %>% 
    rename(ID = record_id, Sex = child_sex, HouseholdIncome = houseincome_num) %>% 
    select(ID, relationID,DOB,Sex, Gender, Ethnicity, Race, IndIncome, Education, HouseholdIncome, ChildDOB) %>% 
    rbind(careDemos12moCGs) %>% 
    mutate(Role = str_extract(relationID,"_.*") %>% 
             str_replace("_","")) %>% 
    group_by(ID) %>% 
    mutate(Race = case_when(Role == "Child" & is.na(Race) & 
                              n_distinct(Race[Role != "Child"], na.rm = FALSE) == 1 ~ Race[Role == "CG1"],
                            Role == "Child" & is.na(Race) & 
                              n_distinct(Race[Role != "Child"], na.rm = T) > 1  ~ "Multiple",
                            TRUE ~ Race),
           Ethnicity = case_when(Role == "Child" & is.na(Ethnicity) &
                                   any(Ethnicity[Role != "Child"] == "Hispanic") ~ "Hispanic",
                                 Role == "Child" & is.na(Ethnicity) & 
                                   n_distinct(Ethnicity[Role != "Child"], na.rm = FALSE) == 1 ~ Ethnicity[Role == "CG1"],
                                 TRUE ~ Ethnicity)) %>% 
    filter(Role == "Child"))
#creating a df for child demos, filling in race and ethnicity for children if their caregivers have matching info - 
# child is multiple races if caregivers have mismatching races; child hispanic if atleast 1 parent is hispanic 
# How can we impute race/ethnicity for our children who only have CG1 data? can't really make as many assumptions 
#household income is from the RedCAP here because we actiually have it, unlike the 12mo ABC

(CAREdemosAll <- careDemos12moCGs %>% 
    mutate(Role = str_extract(relationID,"_.*") %>% 
             str_replace("_","")) %>% 
    rbind(careDemos12moChild) %>% 
    mutate(Study = "CARE"))
#joining everything together! this can be subset for caregiver, dyad, etc. splits


##### Pulling and joining session dates to calculate age! 
### Note to future self when pulling - dateOfSession is the query in REDCap data export 
######### need to adjust the arm of choice, and instrument (12mo versus ABC+CARE 12mo to get these combos)
######### one might be redundant, but thats okie 

careCG1sessionDate <- read.csv("careOnlyDateOfSession_correctedDOT.csv") %>% 
  mutate(relationID = paste0(Record.ID,"_CG1"))

careCG2sessionDate <- read.csv("careOnlyCG2_DateOfSession_correctedDOT.csv") %>% 
  mutate(relationID = paste0(Record.ID,"_CG2"))

abcCG1sessionDate <- read.csv("abcCG1dateOfSession.csv") %>% 
  mutate(relationID = paste0(Record.ID,"_CG1"))

abcCG2sessionDate <- read.csv("abcCG2dateOfSession.csv") %>% 
  mutate(relationID = paste0(Record.ID,"_CG2"))

abcCareCG1sessionDate <- read.csv("abcCareCG1dateOfSession.csv") %>% 
  mutate(relationID = paste0(Record.ID,"_CG1"))

abcCareCG2sessionDate <- read.csv("abcCareCG2dateOfSession.csv") %>% 
  mutate(relationID = paste0(Record.ID,"_CG2"))

ABCcareMoreSessionDatesCG1 <- read.csv("ABCcareMoreSessionDatesCG1.csv") %>% 
  mutate(relationID = paste0(Record.ID,"_CG1")) %>% 
  select(-7)

ABCcareMoreSessionDatesCG2 <- read.csv("ABCcareMoreSessionDatesCG2.csv") %>% 
  mutate(relationID = paste0(Record.ID,"_CG2")) %>% 
  select(-7)
#reading in csv files from REDCap, adding detail for relationship ID
#files for CG1 and CG2 for CARE Only, ABC only, ABC+CARE combos? 

(sessionDates1 <- careCG1sessionDate %>% 
    rbind(careCG2sessionDate, abcCG1sessionDate, abcCG2sessionDate,
          abcCareCG1sessionDate, abcCareCG2sessionDate,
          ABCcareMoreSessionDatesCG2, ABCcareMoreSessionDatesCG1) %>% 
    rename(ID = 1, DOT = 6) %>% 
    mutate(DOT = parse_date_time(DOT, orders = c("mdy", "ymd")) %>% as.Date()) %>%
    select(ID, relationID, DOT) %>%          # use names not positions
    arrange(relationID, desc(!is.na(DOT))) %>%  # non-NA DOT rows first
    distinct(relationID, .keep_all = TRUE))     # one row per person, keeping best
  

######## YAY! Let's join things now 

(allDemos <- ABCdemosAll %>% 
  rbind(CAREdemosAll) %>% 
  mutate(ID = as.factor(ID)))
#attaching all to one another 

(allDemosDOT <- participantKey %>% 
  bind_rows(participantKey %>% 
              distinct(ID) %>% 
              mutate(CG = "Child")) %>% 
  arrange(ID, CG) %>% 
  mutate(relationID = paste0(ID,"_",CG),
         ID = as.factor(ID)) %>% 
  left_join(allDemos) %>% 
  left_join(sessionDates1) %>% 
  mutate(ChildAgeAtTestingMonths = as.numeric((DOT - ChildDOB)/30.4375),
           ParentAgeAtTestingYears = as.numeric((DOT - DOB)/365.25)) %>% 
    arrange(relationID, desc(!is.na(DOT))) %>% 
    distinct(relationID,.keep_all = TRUE)) %>% 
  view()
#adding in dates of testing and calculating age
#woooooohoooooooooo we have 201 rows now, 116 sessions (CG1 and 2 role lines), and 85 ind kids (child role lines)



###### Making separate df's to calculate child versus adult/dyadic demos 

(childDemos <- allDemosDOT %>% 
  filter(Role == "Child"))
#filtering out our kids of interest - yay 85 rows

(caregiverDemos <- allDemosDOT %>% 
    filter(Role != "Child"))
#filtering out parents - yay 116 rows 




###### claude simple tables 

# CHILDREN
childDemos %>% 
  summarise(n = n(),
    Age_mean = mean(ChildAgeAtTestingMonths, na.rm = T),
    Age_sd   = sd(ChildAgeAtTestingMonths, na.rm = T),
    Female_n = sum(Sex == "Female", na.rm = T),
    Female_pct = mean(Sex == "Female", na.rm = T) * 100,
    WhiteRace_pct = mean(Race == "White", na.rm = T) * 100,
    HispanicEthnicity_pct = mean(Ethnicity == "Hispanic", na.rm = T) * 100)

# CAREGIVERS
caregiverDemos %>% 
  mutate(Education1 = case_when(Education == "Associate's Degree" ~ "Associate's Degree",
                                Education == "Bachelor's Degree" | Education == "Bachelor's degree" ~ "Bachelor's degree",
                                Education == "Graduate Degree" | Education == "Graduate degree" ~ "Graduate degree",
                                Education == "Some College Credit, No Degree" | Education == "Some college credit, no degree" ~ "Some college credit, no degree",
                                Education == "High School Graduate, Diploma or the Equivalent (i.e. GED)" ~ "High School Graduate, Diploma or the Equivalent (i.e. GED)",
                                Education == "Other" ~ "Other",
                                Education == "Trade/Technical/Vocational Training" | Education == "Trade/technical/vocational training" ~ "Trade/technical/vocational training"),
         EducationBinary = case_when(Education1 == "Associate's Degree" | Education1 == "Bachelor's degree" | 
                                       Education1 == "Graduate degree"  ~ "College Degree",
                                     Education1 == "High School Graduate, Diploma or the Equivalent (i.e. GED)" | Education1 == "Trade/technical/vocational training"|
                                       Education1 == "Other" | Education1 == "Some college credit, no degree" ~ "Less")) %>% 
  summarise(n = n(),
            Age_mean = mean(ParentAgeAtTestingYears, na.rm = T),
            Age_sd   = sd(ParentAgeAtTestingYears, na.rm = T),
            Female_n = sum(Sex == "Female", na.rm = T),
            Female_pct = mean(Sex == "Female", na.rm = T) * 100,
            WhiteRace_pct = mean(Race == "White", na.rm = T) * 100,
            HispanicEthnicity_pct = mean(Ethnicity == "Hispanic", na.rm = T) * 100,
            medianIncome = median(HouseholdIncome, na.rm = T),
            SomeCollege_pct = mean(EducationBinary == "College Degree", na.rm = T) * 100)


levels(factor(caregiverDemos$Education))






#### claude tables

library(gtsummary)

# --- CHILD TABLE ---
demoChildren %>%
  select(Sex, Race, Ethnicity) %>%
  tbl_summary(
    statistic = list(all_categorical() ~ "{n} ({p}%)"),
    missing = "ifany"
  ) %>%
  add_n() %>%
  bold_labels() %>%
  modify_caption("**Table 1. Child Demographics**")


# --- CAREGIVER TABLE ---
demoCaregivers %>%
  select(Role, Sex, Gender, Race, Ethnicity, Education, IndIncome, AgeAtSession) %>%
  tbl_summary(
    by = Role,                                        # splits into CG1 / CG2 columns
    statistic = list(
      all_continuous()  ~ "{mean} ({sd})",            # mean (sd) for age
      IndIncome         ~ "{median} ({p25}, {p75})",  # median (IQR) for income
      all_categorical() ~ "{n} ({p}%)"
    ),
    label = list(
      AgeAtSession ~ "Age at session (years)",
      IndIncome    ~ "Individual income",
      Education    ~ "Education"
    ),
    missing = "ifany"
  ) %>%
  add_overall() %>%                                   # adds an "Overall" column
  add_n() %>%
  bold_labels() %>%
  modify_caption("**Table 2. Caregiver Demographics**")










