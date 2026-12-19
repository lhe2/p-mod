# wrangle mod dev data
# 2026-12-03

# summary fns and etc for mod data

## load math fns
source(here("scripts/math_utils.R"))


# data prep --------------------------------------------------------------------

# pivot for dev

TidyToLong <- function(wide_df){
  wide_df %>%
    # originally from the tidy script...
    # (add extra cols to pivot around as needed?)
    pivot_longer(cols = c(starts_with(c("jdate", "mass", "tt",
                                      "ratio", "n."
                                      )), 
                          -jdate.transfer
                          ),
                 names_to = c(".value", "instar"),
                 #values_drop_na = TRUE, # messes w sub-stage n() calcs/pivots if TRUE
                 names_pattern = ("([a-z]*\\d*)\\.(\\d*[a-z|A-Z]*\\d*)")
    ) %>%
    filter(!(instar %in% c("10", "15", "cup", "to25"
                           #"ppd"
                           )))
}

# pivot for SS (avg, se, etc)
SSToLong <- function(wide_ss){
  wide_ss %>%
    pivot_longer(starts_with(c("avg.", "se.", "prop")),
                 names_to = c(".value", "response"),
                 names_sep = "\\.")
}

# some factor-making on the fly
VarsToFactor <- function(df){
  df %>%
    mutate(across(starts_with("trt"), as.factor))
}

# dev summaries -----------------------------------------------------------

CalcDevSS <- function(long_df){
  long_df %>%
    #filter(trt.type == "dev") %>%
    
    # calc main dev stats/summarise
    group_by(across(c(starts_with("trt"), instar, #is.sup
                      )), .add = TRUE) %>%
    mutate(logmass = log(mass),
           mass_g = mass/1000,
           # mass = case_when(instar %in% c("pupa", "eclose") ~ mass/1000,
           #                  TRUE ~ mass),
           # N = n(),
           # # TODO only works if n alrdy exists...
           # n = case_when(!is.na(n) ~ n,
           #               TRUE ~ N),
    ) %>%
    summarise(N = n(),
              n = mean(n), # should be a whole number...
              across(.cols = c(contains(c("mass", "ratio")), tt),
                     .fns = list(avg = ~ mean(.x, na.rm = TRUE),
                                 se = se),
                     .names = "{.fn}.{.col}"),
              ) %>%
    ####
    # # futzing
    # mutate(across(.cols = c(contains(c("mass", "ratio")), tt),
    #               .fns = list(avg = ~ mean(.x, na.rm = TRUE),
    #                           se = se),
    #               .names = "{.fn}.{.col}"),
    #        # per instar stuff for exptal bugs
    #        across(.cols = c("mass.0h", "mass.24h", "mass.48h"),
    #               .fns = list(n = n()),
    #               .names = "{sub('mass', 'n', col)}")
    #        ) %>%
    # select(c(starts_with("trt"), instar, "N", "n",
    #                      starts_with(c("avg.", "se.")))) %>%
    # distinct() %>%
    # # # skip the summarise to account for per-instar n
    # # summarise(
    # #           # n = case_when(!is.na(n) ~ n,
    # #           #               TRUE ~ n()), # TODO doesnt rly work correctly stages w dead bugs..
    # #           across(.cols = c(contains(c("mass", "ratio")), tt),
    # #                  .fns = list(avg = ~ mean(.x, na.rm = TRUE),
    # #                              se = se),
    # #                  .names = "{.fn}.{.col}")
    # # ) %>%
    ungroup() %>%
    mutate(n = case_when(is.na(n) ~ N,
                         TRUE ~ n))
    # mutate(instar = factor(instar, levels = c("pmd","hatch", "2nd", "3rd", "4th", "5th", "6th", "wander", "pupa", "eclose",
    #                                           "0h", "24h", "48h", "overall")))
}

CalcSurvSS <- function(wide_df){
  wide_df %>%
    #filter(trt.type == "dev") %>%
    group_by(across(starts_with("trt")), .add = TRUE) %>%
    summarise(N = n(),
              N.pupa = sum(is.pup > 0), # to pivot later
              n.3rd = sum(!is.na(jdate.3rd)),
              n.5th = sum(!is.na(jdate.5th)),
              n.pupa = sum(is.pup > 0), # incls LPIs
              n.eclose = sum(is.ec == 1, na.rm = TRUE), # TODO: omit the pupae that got moved?
              
              prop.3rd = n.3rd/N,
              se.3rd = seprop(prop.3rd, N),
              prop.5th = n.5th/N,
              se.5th = seprop(prop.5th, N),
              prop.pupa = sum(is.pup > 0)/N,
              se.pupa = seprop(prop.pupa, N),
              prop.eclose = sum(is.ec == 1, na.rm = TRUE)/n.pupa,
              se.eclose = seprop(prop.eclose, n.pupa)) %>%
    ungroup() %>% 
    pivot_longer(cols = starts_with(c("n.", "prop.", "se."), ignore.case = FALSE),
                 names_to = c(".value", "instar"),
                 names_sep = "\\.") %>%
    rename(avg = prop) %>%
    mutate(instar = factor(instar, levels = c("3rd", "5th", "pupa", "eclose")),
           N = case_when(instar == "eclose" ~ N.pupa,
                         TRUE ~ N)
           # # drop data pts for prop ec where 0 pupa survived
           # across(c("prop", "se"), ~ case_when(instar == "ec" & trt == 433 ~ NA_real_,
           #                                     TRUE ~ as.numeric(.x)))
    ) %>%
    select(-N.pupa)
}


# tdt summaries ---------------------------------------------------------------

# CalcTDTSS <- function(wide_df){
#   wide_df %>%
#     filter(!is.na(jdate.transfer)) %>%
#     select(c("cohort", starts_with("trt"), contains(c("pmd", "0h", "24h", "48h")))) %>%
#     pivot_longer(cols = ends_with(c("0h", "24h", "48h")),
#                  names_to = c(".value", "instar"),
#                  names_sep = "\\.") %>%
#     rename(exit = tt.pmd) %>%
#     # TODO group by cohort?
#     group_by(across(c(starts_with("trt"), "instar", #"cohort"
#     )),
#     .add = TRUE) %>%
#     summarise(n = n(),
#               across(.cols = c(mass, exit),
#                      .fns = list(avg = ~ mean(.x, na.rm = TRUE),
#                                  se = se),
#                      .names = "{.fn}.{.col}")
#     ) %>%
#     ungroup()
# }
