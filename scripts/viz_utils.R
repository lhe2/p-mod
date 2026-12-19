# mod 2026 viz utils
# 2026-05-26

## SCALE OBJECTS ##
p_scales <- list(
  # labels
  ## axes
  lab_maxT = "maximum temperature (°C)",
  lab_flucT = "fluctuation (±°C)",
  lab_meanT = "mean temperature (°C)",
  
  labs_trtmean = c("26±7°C", "29.5±3.5°C", "33±7°C", "36.5±3.5°C"),
  labs_mean = c(`26` = "26±7°C (33)", 
               `29.5` = "29.5±3.5°C (33)", 
               `33` = "33±7°C (40)", 
               `36.5` = "36.5±3.5°C (40)"),
  
  ## facets
  # facs_trttype = c("ctrl" = "control", # "stay @ 3rd" ??
  #                  "expt" = "40C at 3rd"),
  facs_instars = c("3rd" = "hatch to 3rd",
                   "5th" = "hatch to 5th",
                   "pupa" = "hatch to\npupation",
                   "eclose" = "pupa to\neclosion",
                   "exit40" = "transfer to death"),
  facs_trt = c(`319` = "33-19°C\n(26±7°C)",
               `326` = "33-26°C\n(29.5±3.5°C)",
               `426` = "40-26°C\n(33±7°C)",
               `433` = "40-33°C\n(36.5±3.5°C)"),
  
  # values
  ## for 2x2 graphs
  shp_flucT = c(`3.5` = 16, `7` = 1), # regular shapes
  #shp_flucT = c(`3.5` = 21, `7` = 24), # fillable shapes
  lty_flucT = c(`3.5` = "solid", `7` = "dashed"),
  
  ## for non-2x2
  shp_maxT = c(`33` = 16, `40` = 17),
  
  ## TODO try some other cols lol (magmaish???)
  # for guide overrides
  pal_meanT = c("#FCA50A", "#DD513A", "#932667", "#420A68"), #c("#BDD7E7", "#6BAED6", "#FDBE85", "#FD8D3C"), 
  fill_meanT = c(`26` = "#FCA50A", `29.5` = "#DD513A", `33` = "#932667", `36.5` = "#420A68") #c(`26` = "#BDD7E7", `29.5` = "#6BAED6", `33` = "#FDBE85", `36.5` = "#FD8D3C")

)
