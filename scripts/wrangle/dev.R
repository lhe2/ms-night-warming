# development data wrangle functions

## some convenience functions for data wrangling & summary stats

# load math fns
source(here("scripts/wrangle/summary.R"))

# pivoting ----------------------------------------------------------------

# see wrangle/utils for SSToLong

#' DevToLong():
#' pivots wide developmental data to long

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
# df prep
## establish some "default" filters and groups for larval and adult dev,
## with some extra manipulations depending on the life stage.

#' Prep<Stage>SS():
#' takes a long development df and does some preliminary filtering + grouping for
#' a downstream summarise() or Calc<Stage>SS()

PrepLarvalSS <- function(long_df){
  long_df %>%
    filter(pop != "col",
           !instar %in% c("eclose", "long"
           )) %>%
    group_by(across(c(year, pop, diet, starts_with("trt"), instar)), .add = TRUE) # default groupings
}

PrepAdultSS <- function(long_df){
  long_df %>%
    filter(instar %in% c("pupa", "eclose", "long"
    )) %>%
    group_by(across(c(year, pop, diet, starts_with("trt"), instar)), .add = TRUE) %>%
    mutate(mass = mass/1000) # mass in g
}

# development summary stats

#' CalcDevSS():
#' typically downsteam of Prep<Stage>SS(), crunches summary stats
#' 
#' CalcDevSS_<stage>():
#' combines the Prep<Stage>() and Calc() fns into 1 for convenience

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


# survival props --------------------------------------------------------------------

#' see above for function naming

# df prep
PrepSurvProps <- function(wide_df){
  wide_df %>% 
    filter(pop != "col",
           !is.na(is.pup), # drop culled
           ) %>% 
    group_by(across(c(year, pop, diet, starts_with("trt"))), .add = TRUE)
}

# calc summary stats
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

