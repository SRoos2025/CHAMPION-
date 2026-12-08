#show convection volumes descriptively
#last updated 08-12-2026
##load packages----
pacman::p_load( "rio", #load data
                "purrr", #data untangling
                "magrittr", #efficient pipelines
                "dplyr", #untangle data
                "scales",
                "tidyr",
                "here", #to define path to extract and save files
                "ggplot2",
                "patchwork",
                "eurostat",
                "leaflet",
                "sf",
                "cowplot",
                "ggthemes",
                "rnaturalearth"
)

path <- "..."

#load functions
walk(list.files(paste0(path, "funs_datacleaning/")), \(x)source(paste0(path, "funs_datacleaning/", x)))

load(paste0(path, "cohort_hdf_reduced.Rdata"))

#we would like to descriptively see the convection volume in HDF clone over each visit, in conventional versus high volume strategy
hdf_treat <- cohort_hdf_reduced %>%
  filter(modality == 1) %>%
  mutate(convect_vol = txt_substitution_volume + txt_ufv,
         hdf_group = 0)#make identifier for normal volume strategy

hdf_treat <- hdf_treat %>%
  ungroup()%>%
  filter(!is.na(convect_vol), !is.na(visit)) %>%
  filter(txt_pre_post_dilution == "Post") #only the post dilution treatments

#and now for the high volume strategy
high <- cohort_hdf_reduced %>%
  group_by(id) %>%
  mutate(
    remove = if_else(days_from_fdd > cens_time_high_convol, 1, 0)
  ) %>%
  ungroup() %>%
  filter(remove != 1 & txt_pre_post_dilution == "Post")

high <- high %>%
  filter(modality == 1) %>%
  mutate(convect_vol = txt_substitution_volume + txt_ufv,
         hdf_group = 1)#make identifier for high volume group

high <- high %>%
  ungroup()%>%
  filter(!is.na(convect_vol), !is.na(visit))



combine <- bind_rows(high, hdf_treat)

combine <- combine %>%
  mutate(
    hdf_group = factor(hdf_group, levels = c(0, 1), labels = c("Post dilution treatments in HDF strategy", "Post dilution treatments in High-volume HDF strategy")) #use factor instead of as.factor to determine labels ourselvels
  )

plots <- combine %>%
  group_split(visit) %>%
  lapply(function(d) {
    
    ggplot(d, aes(x = convect_vol, fill = hdf_group)) +
      
      geom_density(
        aes(y = after_stat(density)),
        binwidth = 1,
        position = "identity",
        alpha = 0.5,
        colour = "white"
      ) +
      
      geom_vline(
        xintercept = 23,
        linetype = "dashed",
        colour = "red"
      ) +
      
      scale_fill_manual(
        values = c(
         "Post dilution treatments in High-volume HDF strategy" = "#FE6100",
         "Post dilution treatments in HDF strategy" = "#648FFF"
        )
      ) +
      
      scale_x_continuous(
        breaks = sort(unique(c(seq(0, 40, by = 5), 23))),
        expand = expansion(mult = c(0, 0))
      ) +
      
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.05))
      ) +
      coord_cartesian(
        xlim = c(0, 40),
        expand = FALSE
      ) +
      
      ggh4x::facet_wrap2(
        ~ factor(visit, levels = as.character(0:12)),
        ncol = 3,
        scales = "free_x",
        axes = "all",
        remove_labels = "y",
        labeller = as_labeller(
          c(
            "0" = "Weighting moment 0 (day 0-13)",
            "1" = "Weighting moment 1 (day 14-27)",
            "2" = "Weighting moment 2 (day 28-41)",
            "3" = "Weighting moment 3 (day 42-55)",
            "4" = "Weighting moment 4 (day 56-69)",
            "5" = "Weighting moment 5 (day 70-83)",
            "6" = "Weighting moment 6 (day 84-90)",
            "7" = "Weighting moment 7 (day 91-359)",
            "8" = "Weighting moment 8 (day 360-719)",
            "9" = "Weighting moment 9 (day 720-1079)",
            "10" = "Weighting moment 10 (day 1080-1439)",
            "11" = "Weighting moment 11 (day 1440-1799)",
            "12" = "Weighting moment 12 (day 1800-1860)"
          )
        )
      ) +
      
      labs(
        x = "Convection Volume (L)",
        y = "Density",
        fill = NULL
      ) +
      
      theme_minimal() +
      
      theme(
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        axis.title.y = element_text(size = 16),
        axis.text.x = element_text(size = 15),
        axis.title.x = element_text(size = 18),
        legend.position = "bottom",
        legend.text = element_text(size = 20),
        strip.text = element_text(size = 18)
      )
  })


plot <- wrap_plots(plots, ncol = 2) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

plot

ggsave("convection_densities.pdf", plot, width = 25, height = 27, dpi = 1200)


convect_table <- combine %>%
  mutate(
    convect_category = if_else(
      convect_vol >= 23 & txt_pre_post_dilution == "Post", 
      "≥23 L",
      "<23 L"
    )
  ) %>%
  group_by(visit, hdf_group, convect_category) %>%
  summarise(
    n = n()
  ) %>%
  ungroup()%>%
  group_by(visit, hdf_group) %>%
  mutate(
    percentage = n / sum(n) * 100
  ) %>%
  ungroup() %>%
  select(visit, hdf_group, convect_category, percentage) %>%
  pivot_wider(
    names_from = c(hdf_group, convect_category),
    values_from = c(percentage)
  ) %>%
  arrange(visit) %>%
  select(c("High-volume HDF strategy_≥23 L", "Standard HDF strategy_≥23 L"))

print(convect_table)


#we would also like a country heatmap
distr <- cohort_hdf_reduced %>%
  group_by(id)%>%
  slice_head(n =1)%>% #make sure one row per individual
  select(id, country) #keep only ids and country

distr %<>%
  group_by(country) %>%
  summarise(unique_id = n_distinct(id)) #count the amount of unique ids per country

distr %<>%
  mutate(
    #rename serbia to match the world map database
   country = if_else(country == "Serbia", "Republic of Serbia", country),
   country = if_else(country == "Slovak Republic", "Slovakia", country))
 
 distr <- rename(distr, sovereignt= country) #rename country to soverignt to match name in world dataset

 #we also need Russia so we use rnaturalearth package: https://stackoverflow.com/questions/75556807/how-to-create-a-map-of-europe-with-the-european-part-of-russia-included-in-r
world <- ne_countries(scale = 50, returnclass = 'sf') #get world dataset

world <- left_join(world, distr, by = "sovereignt") # add our sum of patients per country to world map dataset


ibm <- c("#FFB000", "#FE6100","#DC267F") #define IBM colourpalette, colourblind friendly https://www.color-hex.com/color-palette/1044488
ibm_pal <- gradient_n_pal(ibm) #make gradient (scales package required)

plot3 <- ggplot(world) +
  labs(title = "Geographical distribution of included patients") +
  geom_sf(aes(fill = unique_id), color = "black") +
  coord_sf(crs = st_crs(3035),
           xlim = c(2000000, 6200000),
           ylim = c(1500000, 5500000)) + #zoom in on relevent geographical region
  scale_fill_gradientn(
    colours = ibm_pal(seq(0, 1, length.out = 100)),
    na.value = "white", #make countries without patients included white
    name = "Number of included patients (N)",
    labels = label_comma()
  ) +
  theme_void() +  #do not add coordinates
  theme(
    title = element_text(size =22),
    legend.text = element_text(size = 22)
  )

plot3

ggsave("worldmap.pdf", plot3, width = 25, height = 27, dpi = 1200)
