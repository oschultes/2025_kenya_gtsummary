

######################
# EFGH Phase C Data Core
# Kenya In-Person Orientation
# gtsummary Tutorial
# August 19, 2025
# Author: Olivia Schultes
######################


rm(list = ls())

if (!require(pacman)) {install.packages("pacman"); require(pacman)}
pacman::p_load(tidyverse, gtsummary, gt, geepack)


# read in data

# create a list of files in your working directory 
# (this assumes your working directory is 2025_kenya_gtsummary)
rds_list <- list.files(path = , pattern = "*.rds", full.names = TRUE)

# create a list of names you would like the imported files to have
name_list <- sub("./", "", rds_list)
name_list <- sub(".rds", "", name_list)

# use a for loop to read in the files and assign them the appropriate names
for (i in 1:length(rds_list)) {  
  assign(name_list[i], readRDS(rds_list[i]))
}







##################
# GTSUMMARY BASICS



### tbl_summary

# tbl_summary is useful for creating a table 1 for your project
# let's create a simple table 1 using our scrambled EFGH data
# we have to specify which variables to include; by default, it will include all variables in the dataset

tbl_summary(data = scrambled_data,
            include = c(enr_age_months, enr_mo3_delta_haz, dysentery, mvs_classification, enroll_cg_moth_ed))


# let's add nicer labels to each of our variables using the "label" argument
# notice that since gtsummary is part of tidyverse, we can use the piping syntax

scrambled_data |>
  tbl_summary(include = c(enr_age_months, enr_mo3_delta_haz, dysentery, mvs_classification, enroll_cg_moth_ed),
              label = c(enr_age_months ~ "Age (months)",
                        enr_mo3_delta_haz ~ "Change in HAZ, enrollment to month 3",
                        dysentery ~ "Dysentery",
                        mvs_classification ~ "Modified Vesikari Score classification",
                        enroll_cg_moth_ed ~ "Caregiver education"))


# by default, tbl_summary guesses each type of variable
    # variables coded T/F, yes/no, or 1/0 are interpreted as binary and are presented as percentages in one line (the T, yes or 1 values)
    # numeric variables with >10 unique values are treated as continuous and presented as Median (IQR)
    # numeric variables with <10 unique values are treated as categorical; you may need to tell tbl_summary to treat these as continuous
# tbl_summary has many aesthetic defaults for tables, but these can be changed
# let's customize the aesthetics to our liking!

scrambled_data |>
  tbl_summary(include = c(enr_age_months, enr_mo3_delta_haz, dysentery, mvs_classification, enroll_cg_moth_ed),
              label = c(enr_age_months ~ "Age (months)",
                        enr_mo3_delta_haz ~ "Change in HAZ, enrollment to month 3",
                        dysentery ~ "Dysentery",
                        mvs_classification ~ "Modified Vesikari Score classification",
                        enroll_cg_moth_ed ~ "Caregiver education"),
              statistic = list(all_continuous() ~ "{mean} ({sd})",    # changing continuous variables from median (iqr) to mean (sd)
                               all_categorical() ~ "{n} ({p})"),      # getting rid of percentage sign in cells
              digits = all_categorical() ~ 1,                         # printing 1 decimal place for all categorical variables
              type = list(dysentery ~ "categorical",                  # changing dysentery to display like a categorical variable instead of a binary one
                          enroll_cg_moth_ed ~ "continuous")) |>       # change caregiver education to display like a continuous variable instead of categorical
  add_stat_label() |>                                                 # place statistics labels after each variable name instead of in footnote
  remove_row_type(type = "missing")                                   # remove rows denoting how many missing values there are per variable
  

# what if we want to present table 1 stratified by a key variable? 
# Let's look at participants by country
# note: the add_overall command must come directly after the tbl_summary command in the pipe

scrambled_data |>
  tbl_summary(include = c(enr_age_months, enr_mo3_delta_haz, dysentery, mvs_classification),
              by = enroll_site,
              label = c(enr_age_months ~ "Age (months)",
                        enr_mo3_delta_haz ~ "Change in HAZ, enrollment to month 3",
                        dysentery ~ "Dysentery",
                        mvs_classification ~ "Modified Vesikari Score classification"),
              statistic = list(all_categorical() ~ "{n} ({p})")) |>     
  add_overall(last = TRUE) |>   
  remove_row_type(type = "missing") 


# to provide further customization, we can set themes by specifying a theme prior to creating a table
# themes can be stacked on each other
# let's call two themes at once

theme_gtsummary_journal("lancet")
theme_gtsummary_compact()

scrambled_data |>
  tbl_summary(include = c(enr_age_months, enr_mo3_delta_haz, dysentery, mvs_classification),
              by = enroll_site,
              label = c(enr_age_months ~ "Age (months)",
                        enr_mo3_delta_haz ~ "Change in HAZ, enrollment to month 3",
                        dysentery ~ "Dysentery",
                        mvs_classification ~ "Modified Vesikari Score classification"),
              statistic = list(all_categorical() ~ "{n} ({p})")) |>     
  add_overall(last = TRUE) |>   
  remove_row_type(type = "missing") 


# we can clear all themes using the following command

reset_gtsummary_theme()






###################
# REGRESSION MODELS


### tbl_uvregression

# we can perform statistical analyses within the functions that produce nicely formatted gtsummary tables
# tbl_uvregression allows us to run the same univariate regression on a set of predictors

# let's start with a simple linear regression
# what is the association between child sex and change in HAZ from enrollment to month 3 follow-up?

scrambled_data |>
  tbl_uvregression(method = glm,
                   y = enr_mo3_delta_haz,
                   include = c(sex))


# note that above, the variable sex is coded as an ordered factor (Male = 1, Female = 2) 
# In a regression with a categorical predictor variable, the reference group will be the first group of a factored variable (group with the lowest numerical value)

# for categorical predictors coded as strings (character variables), the first group in alphabetical order is automatically considered the reference group
# this is demonstrated below; it is always recommended to code categorical variables as factors when performing analysis in R
# in addition to setting the reference group in a model, it allows you to specify nice aesthetic labels for the table (i.e., capitalization, spaces between words)

scrambled_data |>
  mutate(sex = as.character(sex)) |>
  tbl_uvregression(method = glm,
                   y = enr_mo3_delta_haz,
                   include = c(sex), 
                   label = c(sex ~ "Sex"))


# now let's look at a set of predictors
# tbl_uvregression is convenient because we can list multiple predictor variables and the function will automatically run a series of univariate regressions
scrambled_data |>
  tbl_uvregression(method = glm,
                   y = enr_mo3_delta_haz,
                   include = c(sex, enr_age_months, enr_haz),
                   label = c(sex ~ "Sex",
                             enr_age_months ~ "Age (months)",
                             enr_haz ~ "Enrollment HAZ/LAZ"))


# while less common, we can also do the opposite: 
# specify a constant predictor variable using the argument x instead of y and perform a series of univariate regressions with changing outcomes
# NOTE that the output table looks IDENTICAL when we specify x and y, so be careful and make sure you know which way your model is running!!
scrambled_data |>
  tbl_uvregression(method = glm,
                   x = enr_mo3_delta_haz,
                   include = c(enr_age_months, enr_haz), 
                   label = c(enr_age_months ~ "Age (months)",
                             enr_haz ~ "Enrollment HAZ/LAZ"))



# we can manipulate how the results are presented using helper functions after the table is created
# it can be helpful to check column names when using these functions
# let's save the table object then check the column names
uni_reg_table = scrambled_data |>
  tbl_uvregression(method = glm,
                   y = enr_mo3_delta_haz,
                   include = c(sex, enr_age_months, enr_haz), 
                   label = c(sex ~ "Sex",
                             enr_age_months ~ "Age (months)",
                             enr_haz ~ "Enrollment HAZ/LAZ"))

show_header_names(uni_reg_table)


# now let's make some more aesthetic changes
# combining beta & CI into one column, relabeling, removing ci and N columns, and consistent number of digits for p-values
scrambled_data |>
  tbl_uvregression(method = glm,
                   y = enr_mo3_delta_haz,
                   include = c(sex, enr_age_months, enr_haz), 
                   label = c(sex ~ "Sex",
                             enr_age_months ~ "Age (months)",
                             enr_haz ~ "Enrollment HAZ/LAZ"),
                   pvalue_fun = ~style_sigfig(., digits = 3)) |>  # 3 decimal places for p-value column
  modify_table_styling(column = estimate,                         # combining beta and ci into 1 column
                       rows = !is.na(estimate),
                       cols_merge_pattern = "{estimate} ({conf.low}, {conf.high})") |>
  modify_column_hide(c(ci, stat_n)) |>                            # hiding ci and n columns (note this data is still in the table object, just hidden)
  modify_header(estimate ~ "**Mean difference (CI)**")            # new label for combined column



# if we are interested in examining a multi-level categorical predictor, the default statistical hypothesis test will test each group against the reference group and report separate p-values
scrambled_data |>
  tbl_uvregression(method = glm,
                   y = enr_mo3_delta_haz,
                   include = c(enroll_site), 
                   pvalue_fun = ~style_sigfig(., digits = 3)) |>   # 3 decimal places for p-value column
  modify_table_styling(column = estimate,                     
                       rows = !is.na(estimate),
                       cols_merge_pattern = "{estimate} ({conf.low}, {conf.high})") |>
  modify_column_hide(c(ci, stat_n)) |>                      
  modify_header(estimate ~ "**Mean difference (CI)**") 


# alternatively, we can test a global anova hypothesis to check for any significant difference between all groups using the function add_global_p()
scrambled_data |>
  tbl_uvregression(method = glm,
                   y = enr_mo3_delta_haz,
                   include = c(enroll_site), 
                   pvalue_fun = ~style_sigfig(., digits = 3)) |>   # 3 decimal places for p-value column
  modify_table_styling(column = estimate,                     
                       rows = !is.na(estimate),
                       cols_merge_pattern = "{estimate} ({conf.low}, {conf.high})") |>
  modify_column_hide(c(ci, stat_n)) |>                      
  modify_header(estimate ~ "**Mean difference (CI)**") |>
  add_global_p()





### tbl_regression

# we can also use the more flexible command tbl_regression to run models
# first, we'll look at how child sex predicts whether the child is Shigella positive or not

tbl_regression(x = glm(positive_tac_or_culture ~ sex, 
                           data = scrambled_data, 
                           family = binomial(link = "logit")),  # assuming a normal distribution (gaussian) is the default
               pvalue_fun = ~style_sigfig(., digits = 3),
               label = c(sex ~ "Sex"))


# adding the argument exponentiate = TRUE so OR is displayed rather than log(OR)
tbl_regression(x = glm(positive_tac_or_culture ~ sex, 
                       data = scrambled_data, 
                       family = binomial(link = "logit")),
               exponentiate = TRUE,
               pvalue_fun = ~style_sigfig(., digits = 3),
               label = c(sex ~ "Sex"))


# as above we can use piping syntax to create this table, but for tbl_regression we need to feed the function the data and model, not just the  data
glm(positive_tac_or_culture ~ sex, 
    data = scrambled_data, 
    family = binomial(link = "logit")) |>
  tbl_regression(exponentiate = TRUE,
                 pvalue_fun = ~style_sigfig(., digits = 3),
                 label = c(sex ~ "Sex"))


# we can add covariates to our model; let's add age and enrollment site
tbl_regression(glm(positive_tac_or_culture ~ sex + enr_age_months + enroll_site, 
                   data = scrambled_data,
                   family = binomial),
               exponentiate = TRUE,
               pvalue_fun = ~ style_sigfig(., digits = 3),
               label = c(sex ~ "Sex",
                         enr_age_months ~ "Age (months)",
                         enroll_site ~ "Site")) |>
  add_global_p()


# NOTE that the table outputs for tbl_regression and tbl_uvregression can appear exactly the same!
# output tables do not specify the outcome variable or the model
# it is up to you as the analyst to keep your output tables organized and correctly labelled
# example of an output table of univariate models that looks exactly like the above multivariate table:
tbl_uvregression(data = scrambled_data,
                 method = glm,
                 method.args = list(family = binomial),
                 y = positive_tac_or_culture,
                 exponentiate = TRUE,
                 hide_n = TRUE,
                 pvalue_fun = ~ style_sigfig(., digits = 3),
                 include = c(sex, enr_age_months, enroll_site),
                 label = c(sex ~ "Sex",
                           enr_age_months ~ "Age (months)",
                           enroll_site ~ "Site")) |>
  modify_table_body(
    ~ .x |>
      arrange(desc(variable == "enr_age_months")) |>
      arrange(desc(variable == "sex"))
  ) |>
  add_global_p()



# we can also look at more complex types of models
# for instance, if we wanted to account for clustering at the child level, we can use a gee model with child-level clustering
# we would use the geeglm() function to specify the model rather than glm()

# reminders for geeglm: 
    # geeglm won't automatically drop observations with missing value (NAs must be removed)
    # observations must be sorted by cluster variable
    # function prefers if id variable is a factor or numeric variable (character id variables will take longer to run)

# combine child_id variable
scrambled_repeat = scrambled_data |>
  left_join(repeat_enrollments, by = "pid") |>
  arrange(child_id)

# run model & produce table
tbl_regression(geeglm(positive_tac_or_culture ~ sex + enr_age_months + enroll_site, 
                      data = scrambled_repeat |> filter(!is.na(sex)),
                      id = child_id,
                      family = binomial,
                      corstr = "exchangeable",
                      std.err = "san.se"),
               exponentiate = TRUE,
               pvalue_fun = ~ style_sigfig(., digits = 3),
               label = c(sex ~ "Sex",
                         enr_age_months ~ "Age (months)",
                         enroll_site ~ "Site"))










#######################
# COMPLEX TABLE FORMATS



# for the next part of this tutorial, we will recreate a table from an EFGH analysis using scrambled data
# the purpose of this table was to examine correlates of Shigella positivity among children presenting to care with diarrhea

# there are three table components: a descriptive summary of the variables, univariate models, and multivariate models
# we will create each part of the table and then combine them together


### part 1: summary (n (%))

table2_summary = efgh_analysis %>% 
  tbl_summary(include = c(age_fac, sex, aav_fac, enr_stunting_fac, dysentery_fac),
              by = shig_fac,
              type = list(dysentery_fac ~ "categorical"),
              label = list(age_fac ~ "Age (months)",
                           sex ~ "Sex",
                           aav_fac ~ "Age-appropriate vaccination",
                           enr_stunting_fac ~ "Stunting",
                           dysentery_fac ~ "Dysentery")) |>
  remove_row_type(type = "missing") %>%
  modify_table_body(~.x %>% relocate(stat_1, .after = stat_2))






### part 2: univariate regression

# we might want to loop through a set of predictors to run multiple models with the same outcome
# we could do this with tbl_uvregression, but only with univariate models
# creating a function with tbl_regression will give us more flexibility


# in this case, our outcome is Shigella positivity
# we are interested in four predictors:
    # age_fac, child age
    # sex, child sex
    # aav_fac, age-appropriate vaccination indicator variable
    # enr_stunting_fac, stunting at enrollment indicator variable
    # dysentery, dysentery indicator variable


# set up function
make_tab_univar = function(predictor) {
  
  # data
  func_dat = efgh_analysis %>%
    filter(!is.na(UQ(sym(predictor)))) 
  
  # formula, model
  formula <- as.formula(paste0("positive_tac_or_culture ~ ", predictor))
  model <- geeglm(formula, 
                  data = func_dat, 
                  id = child_id,
                  family = poisson,
                  corstr = "exchangeable",
                  std.err = "san.se",
                  scale.fix = TRUE)
  
  # label
  if(predictor=="age_fac") {label = "Age (months)"
  } else if(predictor=="sex") {label = "Sex"
  } else if(predictor=="aav_fac") {label = "Age-appropriate vaccination"
  } else if(predictor=="enr_stunting_fac") {label = "Stunting"
  } else if(predictor=="dysentery_fac") {label = "Dysentery"
  } else("Error: incorrect predictor argument.")
  
  # table
  if(predictor %in% c("age_fac")) {
    tbl_univar = tbl_regression(model, 
                                include = paste0(predictor),
                                exponentiate = TRUE,
                                pvalue_fun = ~ style_sigfig(., digits = 3),
                                label = predictor ~ label) %>%
      modify_footnote(everything() ~ NA, abbreviation = TRUE) %>%
      add_global_p(anova_fun = tidy_wald_test)
  } else {
    tbl_univar = tbl_regression(model,
                                include = paste0(predictor),
                                exponentiate = TRUE,
                                pvalue_fun = ~ style_sigfig(., digits = 3),
                                label = predictor ~ label) %>%
      modify_footnote(everything() ~ NA, abbreviation = TRUE)
  }
  return(tbl_univar)
}

# to test our function, let's see what happens when we use the first predictor of interest
make_tab_univar("age_fac")

# the table looks good!
# now let's create a vector with all the predictors of interest and loop through them using lapply
predictors = c("age_fac", "sex", "aav_fac", "enr_stunting_fac", "dysentery_fac")
univariate_results_tab2 <- lapply(predictors, make_tab_univar)

# now we have a list of the tables from each regression we ran
# we can combine results into one table vertically using tbl_stack
# tbl_stack will only work if all the tables being combined have the same column types and names
# after combining, we can edit some of the aesthetics of the nearly-final table
table2_uvregression = tbl_stack(univariate_results_tab2) %>%
  modify_header(estimate = "**PR**") %>%
  modify_footnote(c(estimate, ci) ~ "PR = Prevalence Ratio, CI = Confidence Interval")





### part 3: multivariate regression

# set up function
make_tab_multivar <- function(predictor) {
  
  # data
  func_dat = efgh_analysis %>%
    filter(!is.na(UQ(sym(predictor))) & !is.na(age_fac) & !is.na(aav_fac)) 
  
  # formula
  if(predictor=="age_fac") {formula = as.formula(paste("positive_tac_or_culture ~ ", predictor, " + aav_fac"))
  } else if (predictor=="aav_fac") {formula = as.formula(paste("positive_tac_or_culture ~ ", predictor, " + age_fac"))
  } else {formula = as.formula(paste("positive_tac_or_culture ~ ", predictor, " + age_fac + aav_fac"))}
  
  # model
  model <- geeglm(formula, 
                  data = func_dat, 
                  id = child_id,
                  family = poisson,
                  corstr = "exchangeable",
                  std.err = "san.se",
                  scale.fix = TRUE)
  
  # label
  if(predictor=="age_fac") {label = "Age (months)"
  } else if(predictor=="sex") {label = "Sex"
  } else if(predictor=="aav_fac") {label = "Age-appropriate vaccination"
  } else if(predictor=="enr_stunting_fac") {label = "Stunting"
  } else if(predictor=="dysentery_fac") {label = "Dysentery"
  } else("Error: incorrect predictor argument.")
  
  # table
  if(predictor %in% c("age_fac")) {
    tbl_multivar = tbl_regression(model, 
                                   include = paste0(predictor),
                                   exponentiate = TRUE,
                                   pvalue_fun = ~ style_sigfig(., digits = 3),
                                   label = predictor ~ label) %>%
      modify_footnote(everything() ~ NA, abbreviation = TRUE) %>%
      add_global_p(anova_fun = tidy_wald_test)
  } else {
    tbl_multivar = tbl_regression(model,
                                   include = paste0(predictor),
                                   exponentiate = TRUE,
                                   pvalue_fun = ~ style_sigfig(., digits = 3),
                                   label = predictor ~ label) %>%
      modify_footnote(everything() ~ NA, abbreviation = TRUE)
  }
  return(tbl_multivar)
}

# let's again test our function
make_tab_multivar("age_fac")

# perfect! looks like there is one row of output for this predictor, which is what we want
# note that the other two variables we controlled for are still included in the model; we just specifically told tbl_regression to only show us the coefficients for the variable of interest (the predictor)

# loop through predictors
multivariate_results_tab2 <- lapply(predictors, make_tab_multivar)

# combine results in one table
# A reminder that tbl_stack (used previously) combines tables vertically, while tbl_merge (used here) combines them horizontally. Tables must have the same row names and labels in order for tbl_merge to work properly.

table2_mvregression = tbl_stack(multivariate_results_tab2) %>%
  modify_header(estimate = "**PR**") %>%
  modify_footnote(c(estimate, ci) ~ "PR = Prevalence Ratio, CI = Confidence Interval")





### merge and export final table

table2 = tbl_merge(list(table2_summary, table2_uvregression, table2_mvregression),
                   tab_spanner = c(NA_character_, "**Univariate**", "**Multivariate**"))



# convert gtsummary to gt to add footnote to spanning header

# the footnote capabilities are pretty good within the gtsummary package, but there are some things that are currently not possible
# for instance, gtsummary currently doesn't support putting footnotes in the labels of a particular variable
# if you run into trouble placing footnotes or making other aesthetic changes, I would recommend converting to gt and then modifying
# the gt package is older and has additional footnote/aesthetic capabilities

# note that it is not possible to convert gt tables back to gtsummary tables, so this change is a one-way transformation

table2_gt = table2 %>% 
  as_gt() %>% 
  tab_footnote(footnote = "Multivariate models adjusted for age and age-appropriate vaccination",
               locations = cells_column_spanners(spanners = "**Multivariate**"))


# looks great! now let's export
# several options for export

# option 1: export as an .rtf file, which can be re-saved as a Word document
    # pros: formatting is nice with no vertical lines, looks clean and professional. easily shared & added to word documents (analysis memos, manuscript drafts, etc.)
    # cons: indenting is a little wonky; need to replace a-hat symbols with "" using find and replace in word. also likely need to change font in word
    # 
table2_gt %>%
  gtsave(., paste0("efgh_analysis_table.rtf"))

# option 2: export as .docx file  
    # pros: easily shared & added to word documents (analysis memos, manuscript drafts, etc.). acceptable formatting with no additional manipulation
    # cons: vertical lines are distracting and not recommended for manuscript submission
table2_gt %>%
  gtsave(., paste0("efgh_analysis_table.docx"))

# option 3: export as pdf
    # pros: nice clean formatting, a good way to share tables with a broader audience when you don't want them changed or manipulated
    # cons: not able to edit or leave comments (sharing with collaborators more difficult)
table2_gt %>%
  gtsave(., paste0("efgh_analysis_table.pdf"))

# option 4: export as html
    # pros: nice clean formatting, a good way to share tables with a broader audience when you don't want them changed or manipulated
    # cons: not able to edit or leave comments, some folks may have more difficulty figuring out how to open compared to a .pdf file
table2_gt %>%
  gtsave(., paste0("efgh_analysis_table.html"))


# for any of these options, we first needed to change the gtsummary table to a gt table
# it is not currently possible to directly export a gtsummary table, it must be converted to another type of object first
# additional options aside from gt include flextable, huxtable, kable, kableExtra, and tibble



