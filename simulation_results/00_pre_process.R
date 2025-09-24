library(tidyverse)
library(SimDesign)

xtarget_esem_sim_sub <- readRDS("simulation_results/xtarget_esem_sim_sub.rds")

xtarget_esem_sim_sub_results <- SimResults(xtarget_esem_sim_sub, 
                                           wd = "simulation_results/") 

xtarget_esem_sim_sub_results <- xtarget_esem_sim_sub_results |> 
  select(!(contains("lambda") | contains("phi")))

xtarget_esem_sim_sub2 <- readRDS("simulation_results/xtarget_esem_sim_sub2.rds")

xtarget_esem_sim_sub2_results <- SimResults(xtarget_esem_sim_sub2, 
                                           wd = "simulation_results/") 

xtarget_esem_sim_sub2_results <- xtarget_esem_sim_sub2_results |> 
  select(!(contains("lambda") | contains("phi")))


xtarget_esem_sim_joined <- bind_rows(
  xtarget_esem_sim_sub,
  xtarget_esem_sim_sub2
)

xtarget_esem_sim_joined_results <- bind_rows(
  xtarget_esem_sim_sub_results,
  xtarget_esem_sim_sub2_results
)

save(
  xtarget_esem_sim_joined,
  xtarget_esem_sim_joined_results,
  file = "simulation_results/xtarget_esem_sim_joined.RData"
)
