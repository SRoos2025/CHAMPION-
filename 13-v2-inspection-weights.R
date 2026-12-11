#13.0 inspecting_weights
#by S. Roos
#last updated on 11-12-2026
#we use the data with both clones and only imputed data ranging from .imp 1 to .imp 10, as created in 11-v2-imputation
#0. set up----
##load packages----
pacman::p_load( "rio", #load data
                "purrr", #data untangling
                "magrittr", #untangle data
                "dplyr", #untangle data
                "tidyr", #untangle data
                "ggplot2", #for plotting
                "cobalt",
                "ggh4x",
                "patchwork")

##define path to save any output to, and path import to import data
path <- "..."

#load functions
walk(list.files(paste0(path, "funs/")), \(x)source(paste0(path, "funs/", x)))

#for mortality outcomes standard HDF----
load(paste0(path, "data_ps.Rdata"))

make_figures_any_hdf(data = data_ps, outcome = "", inf_cens = "inf_cens")


#for hospitalization outcomes standard HDF----
load(paste0(path, "data_ps_hosp.Rdata"))

make_figures_any_hdf(data = data_ps_hosp, outcome = "hosp", inf_cens = "inf_cens_incl_death")

#cardiovascular mortality with normal strategy----
make_figures_any_hdf(data = data_ps_cardiovasc, outcome ="cardiovasc.pdf",inf_cens = "inf_cens_cardiovasc_death")


#for mortality within high-volume strategy----
load(paste0(path, "data_ps_high_volume.Rdata"))

plots_high_volume_mort(data = data_ps_high_volume)

#for hospitalization within high-volume strategy----
load(paste0(path, "data_ps_hosp_high.Rdata"))

data_ps_high_volume_hosp <- data_ps_hosp_high #rename

make_figures_any_hdf(data = data_ps_high_volume_hosp, outcome = "high_hosp.pdf", inf_cens ="inf_cens_incl_death")
