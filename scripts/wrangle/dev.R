# ntw wrangle dev fns
# 2026-03-12

## making ntw wrangle more like tdt wrangle.
## just the wrangle/summary fns are here -- the filtering/grouping is in analysis-viz

## load math fns
source(here("scripts/wrangle/utils.R"))

## TODO lowkey just make better names lol (esp for the "default" fns)
## TODO move ToLong() in here?
##      also make a "toLongSS" fn or sth to pivot all the responses lol so can just do avg + se, avg - se


# pivoting ----------------------------------------------------------------

# see wrangle/utils for SSToLong
DevToLong <- function(wide_df){
  wide_df %>%
    pivot_longer(cols = starts_with(c("jdate", "mass", "tt")),
                 names_to = c(".value", "instar"),
                 values_drop_na = TRUE,
                 names_pattern = ("([a-z]*\\d*)\\.(\\d*[a-z]*)")) %>%
    
    # drop longevity durations for short-lived eclosed bugs/culled on eclosion
    filter(!(instar == "long" & tt == 0))
}


# dev calcs -----------------------------------------------------------------
## df prep
# establish some "default" filters and groups for larval and adult dev,
# with some extra manipulations depending on the life stage.

PrepLarvalSS <- function(long_df){
  long_df %>%
    filter(pop != "col",
           !instar %in% c("eclose", "long"
                          #"exit", # NOTE breaks groups. too many unique exit dates
                          #"fridge", # NOTE omit for now. not that useful
           )) %>%
    group_by(across(c(year, pop, diet, starts_with("trt"), instar)), .add = TRUE) # default groupings
}

PrepAdultSS <- function(long_df){
  long_df %>%
    # optionally remove colony bugs later (bc longevity)
    filter(instar %in% c("pupa", "eclose", "long"
                         #"fridge"
    )) %>%
    group_by(across(c(year, pop, diet, starts_with("trt"), instar)), .add = TRUE) %>%
    mutate(mass = mass/1000) # mass in g
}

# development summary stats
CalcDevSS <- function(long_df){
  long_df %>%
    mutate(logmass = log(mass),
           devrate = 1/tt) %>%
    summarise(n = n(),
              across(.cols = c(mass, logmass,
                               tt, devrate),
                     .fns = list(avg = ~ mean(.x, na.rm = TRUE),
                                 se = se),
                     .names = "{.fn}.{.col}")) %>%
    ungroup()
}

# combined fns
## uses "default" groupings
CalcDevSS_ad <- function(long_df){
  long_df %>%
    PrepAdultSS() %>%
    CalcDevSS()
}

CalcDevSS_la <- function(long_df){
  long_df %>%
    PrepLarvalSS() %>%
    CalcDevSS()
}


# proportions calcs --------------------------------------------------------------------

## survival proportions
PrepSurvProps <- function(wide_df){
  wide_df %>% 
    filter(pop != "col",
           !is.na(is.pup), # drop culled
           ) %>% 
    group_by(across(c(year, pop, diet, starts_with("trt"))), .add = TRUE)
}

CalcSurvProps <- function(wide_df){
  wide_df %>%
    summarise(#n = n(),
              n = sum(!is.na(is.pup)), # drop culled if Prep fn wasnt used upstream
              prop.pup = sum(is.pup > 0, na.rm = TRUE)/n, # any pups
              se.pup = seprop(prop.pup, n),
              
              n.pup = sum(is.pup == 1, na.rm = TRUE), # omit LPIs for ec
              n.ec = sum(is.ec == 1, na.rm = TRUE),
              prop.ec = n.ec/n.pup,
              se.ec = seprop(prop.ec, n.pup)) %>%
    ungroup()
}

## combined fn
CalcSurvProps_def <- function(wide_df){
  wide_df %>%
    PrepSurvProps() %>%
    CalcSurvProps()
}

