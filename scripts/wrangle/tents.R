# ntw wrangle tents fns
# 2026-03-16

# utility fns for grouping + summary stats calcing
# (so can make custom subsets on the fly)

## load
source(here("scripts/wrangle/utils.R"))

#' CalcTentCounts:
#' for modeling dfs (#s at the cage level) + SS for viz (to group by trt later)
#' misc TODO:
#' - should calc tent duration here, but would need to do the following:
#'  - need to do this with a df containing f.added and
#'    f.removed. (i.e. 1st day = 1st day of f.addition and 
#'    last day = day (after?) the final f was removed)
#'  - just doing `n()` ≠ days a tent existed, bc only counts the # of rows 
#'    that egg collection/hatch and m/f data are available for.
#'  - doing `last(jdate)-first(jdate)` isnt right either, bc
#'    some of the `jdate` rows are for hatch days that occur after the 
#'    tent was closed (i.e. last f was removed)

CalcTentCounts <- function(raw_df){
  raw_df %>%
    group_by(across(c("year", "cage", starts_with(c("mate", "trt")))), .add = TRUE) %>%
    summarise(
      n.f = sum(f.added),
      n.m = sum(m.added),
      n.coll = sum(eggs.coll),
      n.coll.perf = n.coll/n.f,
      sqrt.coll.perf = sqrt(n.coll.perf),
      
      n.hatch = sum(eggs.hatched),
      n.hatch.perf = n.hatch/n.f,
      sqrt.hatch.perf = sqrt(n.hatch.perf),
      p.hatch.perc = n.hatch/n.coll
    ) %>%
    ungroup()
}

#' CalcTentSS:
#' for mate type combo SS (for viz). 
#' 
#' USAGE:
#' grpd_df: need to run CalcTentCounts beforehand and regroup at the `mate` and `trt` level.
#' 
CalcTentSS <- function(grpd_df){
  
  grpd_df %>%
    summarise(
      # grand totals
      n.cages.total = n(),
      n.f.total = sum(n.f),
      n.total.coll = sum(n.coll),
      n.total.hatch = sum(n.hatch),
      
      # eggs collected
      avg.coll.total = mean(n.coll, na.rm = TRUE),
      se.coll.total = se(n.coll),
      avg.coll.perf = mean(n.coll.perf, na.rm = TRUE),
      se.coll.perf = se(n.coll.perf),
      ## transformed
      avg.sqrt.coll.perf = mean(sqrt.coll.perf, na.rm = TRUE),
      se.sqrt.coll.perf = se(sqrt.coll.perf),
      avg.sqrt.hatch.perf = mean(sqrt.hatch.perf, na.rm = TRUE),
      se.sqrt.hatch.perf = se(sqrt.hatch.perf),
      
      # eggs hatched (overall count)
      avg.hatch = mean(n.hatch),
      se.hatch = se(n.hatch),
      
      # eggs hatched (props)
      ## per cage for each trt group (sample mean)
      avg.p.hatch.perc = mean(p.hatch.perc, na.rm = TRUE), 
      se.p.hatch.perc = seprop(avg.p.hatch.perc, n.cages.total),
      ## per trt group (population mean)
      avg.p.hatch.pop = n.total.hatch/n.total.coll,
      se.p.hatch.pop = seprop(avg.p.hatch.pop, n.total.coll),
    ) %>% 
    mutate(across(.cols = everything(), 
                  ~ replace(.x, is.nan(.x), NA))) %>% 
    ungroup()
}


