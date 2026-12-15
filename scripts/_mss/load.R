# ntw mss analysis loading.R
# 2026-05-24

# purpose:
## for loading libs, data, utilities, etc collated viz/stats analysis
## for ntw mss.
## also sets factor levels, etc for plotting/stats



# libs ----------------------------------------------------------
library(tidyverse)

# viz
library(patchwork) # plot_layout

# stats
library(lme4) # lmer, glmer
library(lmerTest) # overload lme4::lmer to get p-vals on fixed effs 
  ## drop1/anova(type=2) for lmms
library(car) # type II, III ANOVAs


conflicted::conflicts_prefer(
  dplyr::select(),
  dplyr::filter(),
  lmerTest::lmer() # to make things of class lmerModLmerTest
  )

# utils ----------------------------------------------------------
library(here)

source(here("scripts/wrangle/dev.R"))
source(here("scripts/wrangle/tents.R"))

source(here("scripts/analysis/utils/viz.R"))

# development data --------------------------------------------------------

# load + tidy dfs
dfs_tidy <- list(
  wide = 
    read.csv(here("data/mss_dev.csv"), header = TRUE) %>%
    mutate(across(starts_with("date."),  ~ as.Date(.x, format = "%Y-%m-%d")),
           across(starts_with("date."), ~ as.numeric(.x))) %>%
    rename_with(., ~paste0("j", .), starts_with("date.")) %>%
    mutate(tt.3rd = jdate.3rd - jdate.hatch,
           tt.4th = jdate.4th - jdate.hatch,
           tt.5th = jdate.5th - jdate.hatch,
           tt.6th = jdate.6th - jdate.hatch,
           tt.7th = jdate.7th - jdate.hatch,
           tt.8th = jdate.8th - jdate.hatch,
           tt.wander = jdate.wander - jdate.hatch,
           tt.pupa = case_when(!is.na(jdate.pupa) ~ jdate.pupa - jdate.hatch,
                               !is.na(jdate.LPI) ~ jdate.LPI - jdate.hatch),
           tt.eclose = jdate.eclose - jdate.pupa,
           tt.long = jdate.long - jdate.eclose
    )
)

dfs_tidy <- list_modify(
  dfs_tidy,
  long = dfs_tidy$wide %>%
    DevToLong()
)

# viz dfs: drop colony bugs + factorise for graphing
dfs_viz <- list(
  wide = dfs_tidy$wide,
  long = dfs_tidy$long
) %>%
  lapply(., \(df) {
    df %>%
      filter(!(pop == "lab" & diet == "TB"),
             pop != "col") %>%
      mutate(across(c(starts_with("trt"), "year"), ~ as.factor(.x)),
             pop = factor(pop, levels = c("lab", "field")))
  })

# stats dfs: subset into ctrl+ntw bugs and just ntw bugs (omit col bugs)
## focus on pop, minT
dfs_stats <- list(
  # TODO maybe include just a ctrl bug subset...
  dev_all = dfs_tidy$wide,
  dev_expt = dfs_tidy$wide %>% filter(trt != 260)
) %>%
  lapply(., \(x) {
    x %>%
      filter(!(pop == "lab" & diet == "TB"),
             pop != "col",
             !is.na(is.pup), # drop culled bugs
      ) %>%
      # LPIs: treat like pups (but drop mass bc not accurate)
      mutate(is.pup = case_when(!is.na(jdate.LPI) ~ 1,
                                TRUE ~ is.pup)) %>%
      # factorise and set reference levels
      mutate(across(c("year", "trt.minT", "trt.type", "trt"), ~ as.factor(.x)),
             pop = factor(pop, levels = c("lab", "field")))
  })

# egg data ----------------------------------------------------------------

# load + prep tidy df
dfs_tidy <- list_modify(
  dfs_tidy,
  tents = 
    read.csv(here("data/mss_tents.csv"), header = TRUE) %>%
    mutate(date = as.Date(date, format = "%Y-%m-%d"),
           date = as.numeric(date)) %>%
    rename(jdate = date)
)


dfs_viz <- list_modify(
  dfs_viz,
  eggs_n = dfs_tidy$tents %>% 
    # pre-filter pops
    filter(trt.pop != "col", # drop colony-only tents
           mate.pop != "field", mate.type != "virgin" # drop field, 2024 stuff, unmated tents
    ) %>% 
    # remove colony-mating stuff
    ## (not that relevant if all bugs are lab)
    # mutate(mate.pop = case_when(mate.pop == "col" ~ "lab",
    #                             TRUE ~ as.character(mate.pop))) %>%
    select(-c(mate.col, trt.pop, mate.pop)) %>%
    CalcTentCounts()
)

dfs_viz <- list_modify(
  dfs_viz,
  eggs_ss = dfs_viz$eggs_n %>%
    group_by(across(c("year", starts_with(c("mate", "trt"))))) %>%
    CalcTentSS()
    )


# make factors
dfs_viz[c("eggs_n", "eggs_ss")] <- dfs_viz[c("eggs_n", "eggs_ss")] %>%
  lapply(., \(x){
    x %>%
    mutate(trt.minT = case_when(mate.trt == 419 ~ 19,
                                mate.trt == 433 ~ 33,
                                TRUE ~ 26),
           across(c("year", "mate.trt", starts_with("trt")), ~ as.factor(.x)),
           mate.type = factor(mate.type, levels = c("within", "between")),
           trt.mate = factor(trt.mate, levels = c("neither", "both", "f", "m"))
    )
  })
    


# stats dfs
dfs_stats <- list_modify(
  dfs_stats,
  eggs = dfs_tidy$tents %>%
    filter(mate.pop != "field", mate.type != "virgin", # drop 2024 stuff
           trt.pop != "col", # drop colony-only tents
           year != 2024,
    ) %>% 
    select(-c(mate.col, mate.pop, 
              trt.pop # not needed once everything is lab
    )) %>% 
    CalcTentCounts() %>%
    mutate(trt.minT = case_when(mate.trt == 419 ~ 19,
                                mate.trt == 433 ~ 33,
                                TRUE ~ 26),
           across(c("year", starts_with(c("trt", "mate"))), ~ as.factor(.x)),
           # relevel for stats comparisons
           mate.ishs = factor(mate.ishs, levels = c("none", "both", "f", "m")),
           mate.trt = recode_factor(mate.trt, `260` = "26", `419` = "19", `426` = "26", `433` = "33")
    )
)

# cleanup -----------------------------------------------------------------

rm(dfs_tidy)
