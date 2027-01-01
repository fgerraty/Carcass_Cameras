##########################################################################
# Carcass Cameras ########################################################
# Author: Frankie Gerraty (frankiegerraty@gmail.com; fgerraty@ucsc.edu) ##
##########################################################################
# Script 05: Diel Activity ###############################################
#-------------------------------------------------------------------------

set.seed(999)

carcass_camera_data <- read_csv("data/processed/carcass_camera_data.csv")

# Apply 10min temporal filter to nighttime detections ####
assign_events <- function(times, window_min) {
  n <- length(times)
  event_id <- integer(n)
  event_id[1] <- 1
  event_start <- times[1]
  current <- 1
  
  if (n > 1) {
    for (i in seq_len(n)[-1]) {
      if (as.numeric(difftime(times[i], event_start, units = "mins")) < window_min) {
        event_id[i] <- current
      } else {
        current <- current + 1
        event_start <- times[i]
        event_id[i] <- current}}}
  event_id
}

independent_nocturnal <- carcass_camera_data |> 
  filter(str_detect(file_name, "MT")) |> 
  filter(event_type == "scavenging") |>  
  arrange(ccam_num, deployment, species_1, date_time)  |> 
  group_by(ccam_num, deployment, species_1) |> 
  mutate(event_id = assign_events(date_time, 10)) |> 
  group_by(ccam_num, deployment, species_1, event_id) |> 
  mutate(n_lumped = n(), lumped = n_lumped > 1,
         lumped_files = paste(file_name, collapse = "; ")) |> 
  slice_max(count, n = 1, with_ties = FALSE) |> 
  ungroup() |> 
  select(-event_id, -n_lumped, -lumped, -lumped_files)


#################################################################################
# Plot diel activity patterns for the two dominant clades: birds and mammals ####
#################################################################################

diel_activity_clade <- carcass_camera_data |> 
  filter(event_type == "scavenging") |>   #Remove species interactions
  filter(!str_detect(file_name, "MT")) |> 
  filter(timelapse == TRUE) |> 
  bind_rows(independent_nocturnal) |> 
  filter(!species_1 == "northern elephant seal") |> 
  #Convert to solar time and extract hour
  mutate(date_time = force_tz(date_time, "America/Los_Angeles"),
         solartime = solartime(date_time, lat = 37.11, lon = -122.33,
                               tz = if_else(dst(date_time), -7, -8))$solar,
         hour = floor(solartime * 24 / (2 * pi))) |> 
  #Append clade to spp
  mutate(clade = case_when(
    species_1 %in% c("brush rabbit", "coyote", "deer mouse", "gray fox",
                     "mule deer", "rodent", "virginia opossum", "woodrat") ~ "mammal",
    species_1 == "western fence lizard" ~ "reptile",
    TRUE ~ "bird")) |> 
  group_by(clade, hour) |> 
  summarize(freq = n()) |> 
  filter(clade %in% c("bird", "mammal"))



#Create temporary dataframe with all clade/hour combinations with "freq", the frequency of recorded scavenging events
temp_df <- data.frame(clade = rep(unique(diel_activity_clade$clade), each = 24),
                      hour = rep(0:23, n_distinct(diel_activity_clade$clade)),
                      freq = 0)

#Combine temporary dataframe with "activity_df" and filter to that there is a value (>= 0) for each species/hour combination
activity_df <- rbind(temp_df, diel_activity_clade)|> #combine dataframes
  group_by(clade, hour) |> #group by species + hour
  mutate(freq = max(freq)) |> #keep the maximum value for each species/hour combo
  distinct() #remove duplicates


#Set up polar coordinate system for plotting
cp <- coord_polar(start=0)
cp$is_free <- function() TRUE

# Plot by clade
activity_plot_clade <- ggplot(data = activity_df, 
                                aes(x = hour, y = freq, 
                                    fill = clade, color=clade)) +
  geom_bar(stat = "identity",
           position = position_nudge (x=.5),
           width = 1
          )+
  cp+
  facet_wrap("clade", scales="free",
             labeller = labeller(clade = c(
               "bird" = "Birds",
               "mammal" = "Mammals")))+
  theme_bw()+
  theme(aspect.ratio = 1)+
  scale_x_continuous(limits = c(-.0001, 24), breaks = 0:23)+
  scale_fill_manual(values =c("#D5AD36", "#4488BF"))+
  scale_color_manual(values = c("#9E7502", "#1A3E6B"))+
  labs(x = "", 
       y = "Number of Scavenging Events")+
  theme(panel.border = element_rect(colour = "grey30", linewidth = 1.2),
        strip.background = element_rect(colour = "grey30",fill=NA, linewidth = 1.2),
        strip.text = element_text(face = "bold"),
        axis.title = element_text(face = "bold"),
        axis.text = element_text(face = "bold", colour = "grey30"),
        legend.position = "none")
activity_plot_clade

ggsave("output/extra_plots/diel_activity_clade.png", 
       width = 6, height = 3, units = "in", dpi = 600)


#############################################################
# Plot diel activity patterns for all individual species ####
#############################################################


diel_activity_spp <- carcass_camera_data |> 
  filter(event_type == "scavenging") |>   #Remove species interactions
  filter(!str_detect(file_name, "MT")) |> 
  filter(timelapse == TRUE) |> 
  bind_rows(independent_nocturnal) |> 
  filter(!species_1 == "northern elephant seal") |> 
  #Convert to solar time and extract hour
  mutate(date_time = force_tz(date_time, "America/Los_Angeles"),
         solartime = solartime(date_time, lat = 37.11, lon = -122.33,
                               tz = if_else(dst(date_time), -7, -8))$solar,
         hour = floor(solartime * 24 / (2 * pi))) |> 
  group_by(species_1, hour) |> 
  summarize(freq = n(), .groups = "drop")



#Create temporary dataframe with all clade/hour combinations with "freq", the frequency of recorded scavenging events
temp_df2 <- data.frame(species_1 = rep(unique(diel_activity_spp$species_1), each = 24),
                      hour = rep(0:23, n_distinct(diel_activity_spp$species_1)),
                      freq = 0)

#Combine temporary dataframe with "activity_df" and filter to that there is a value (>= 0) for each species/hour combination
activity_df2 <- rbind(temp_df2, diel_activity_spp)|> #combine dataframes
  group_by(species_1, hour) |> #group by species + hour
  mutate(freq = max(freq)) |> #keep the maximum value for each species/hour combo
  distinct() |>  #remove duplicates
  mutate(clade = case_when(
    species_1 %in% c("brush rabbit", "coyote", "deer mouse", "gray fox",
                     "mule deer", "rodent", "virginia opossum", "woodrat") ~ "mammal",
    species_1 == "western fence lizard" ~ "reptile",
    TRUE ~ "bird")) |> 
  #remove photos not identified to species
  filter(!species_1 %in% c("bird", "plover", "rodent", "turkey vulture/common raven/American crow"))


# Plot by clade
activity_plot_spp <- ggplot(data = activity_df2, 
                              aes(x = hour, y = freq, 
                                  fill = clade, color=clade)) +
  geom_bar(stat = "identity",
           position = position_nudge (x=.5),
           width = 1
  )+
  cp+
  facet_wrap("species_1", scales="free", ncol=5)+
  theme_bw()+
  theme(aspect.ratio = 1)+
  scale_x_continuous(limits = c(-.0001, 24), breaks = 0:23)+
  scale_y_continuous(breaks = scales::pretty_breaks(n = 3))+
  scale_fill_manual(values =c("#D5AD36", "#4488BF", "#A56CB9"))+
  scale_color_manual(values = c("#9E7502", "#1A3E6B", "#602A80"))+
  labs(x = "", 
       y = "No. Recorded Scavenging Events",
       fill = "Clade", color = "Clade")+
  theme(strip.background = element_rect(fill = "transparent"),
        strip.text = element_text(face = "bold", color = "black"),
        legend.position = "inside",
        legend.position.inside = c(.7, .1))
activity_plot_spp

ggsave( "output/supplementary_figures/diel_activity_spp.png", activity_plot_spp,
       width = 9, height = 10, units = "in", dpi = 600)


#######################################################
# Assess TUVU impacts on CORA + UNGU diel activity ####
#######################################################

diel_patterns <- carcass_camera_data |> 
  filter(timelapse == TRUE) |> 
  filter(!event_type %in% c("poor image quality", "disturbance", "other")) |>
  group_by(ccam_num, day_num) |> 
  mutate(n_photos = n_distinct(photo_num),
         n_tuvu = n_distinct(photo_num[species_1 %in% "turkey vulture" |
                                         species_2 %in% "turkey vulture"]),
         tuvu_use = n_tuvu / n_photos,
         tuvu_threshold = if_else(tuvu_use > .19999, TRUE, FALSE),
         date_time = force_tz(date_time, "America/Los_Angeles")) |> 
  ungroup() |> 
  filter(n_photos>36) |>  #filter for only days w/ >6 hours of monitoring
  filter(event_type == "scavenging",
         species_1 %in% c("turkey vulture", "common raven", "gull")) |> 
  distinct(ccam_num, day_num, photo_num, date_time, species_1, tuvu_threshold) |> 
  mutate(time_rad = 2 * pi * (hour(date_time) + minute(date_time) / 60) / 24,
         utc_offset = if_else(dst(date_time), -7, -8),
         solartime = solartime(date_time, lat = 37.11, lon = -122.33,
                           tz = utc_offset)$solar)




#How many days above/below threshold?
table((diel_patterns |> 
        select(ccam_num, day_num, tuvu_threshold) |> 
        unique())$tuvu_threshold)

count(diel_patterns, species_1, tuvu_threshold)


# Overlap with vultures, carcass-level bootstrap
delta <- function(df, sp, high, type) {
  a <- df$solartime[df$species_1 == sp & df$tuvu_threshold == high]
  b <- df$solartime[df$species_1 == "turkey vulture" & df$tuvu_threshold == high]
  if (min(length(a), length(b)) < 2) return(NA_real_)
  unname(overlapEst(a, b, type = type))
}

compare_overlap <- function(sp, n_boot = 10000) {
  n <- diel_patterns |> 
    filter(species_1 %in% c(sp, "turkey vulture")) |> 
    count(species_1, tuvu_threshold)
  type <- if (min(n$n) < 75) "Dhat1" else "Dhat4"
  ids <- unique(diel_patterns$ccam_num)
  
  boot_diff <- replicate(n_boot, {
    b <- tibble(ccam_num = sample(ids, replace = TRUE)) |> 
      left_join(diel_patterns, by = "ccam_num", relationship = "many-to-many")
    delta(b, sp, TRUE, type) - delta(b, sp, FALSE, type)
  })
  
  tibble(species_1 = sp,
         high = delta(diel_patterns, sp, TRUE, type),
         low = delta(diel_patterns, sp, FALSE, type),
         diff = high - low,
         lwr = quantile(boot_diff, 0.025, na.rm = TRUE),
         upr = quantile(boot_diff, 0.975, na.rm = TRUE))
}


results <- bind_rows(compare_overlap("gull"), compare_overlap("common raven"))
results


# Plot

grid <- seq(0, 2 * pi, length.out = 512)

dens <- diel_patterns |> 
  group_by(species_1, tuvu_threshold) |> 
  reframe(hour = grid * 24 / (2 * pi),
          density = densityFit(solartime, grid,
                               getBandWidth(solartime, kmax = 3)) * 2 * pi / 24)

ggplot(dens, aes(hour, density, colour = tuvu_threshold)) +
  geom_line(linewidth = 1) +
  facet_wrap(~species_1, ncol = 1) +
  scale_x_continuous(breaks = seq(0, 24, 4)) +
  labs(x = "Solar time (h)", y = "Density", colour = "High vulture activity") +
  theme_classic()



labs_act <- c(`FALSE` = "Low vulture activity", `TRUE` = "High vulture activity")

subs <- dens |> filter(species_1 != "turkey vulture")
tuvu <- dens |> filter(species_1 == "turkey vulture") |> select(-species_1)

delta_labs <- results |> 
  select(species_1, high, low) |> 
  pivot_longer(c(high, low), names_to = "level", values_to = "d") |> 
  mutate(tuvu_threshold = level == "high",
         label = sprintf("∆ = %.2f", d))

sp_cols <- c("turkey vulture" = "#d95f02",
             "common raven"   = "#1b9e77",
             "gull"           = "#7570b3")

competition_shift_plot <- ggplot(subs, aes(hour, density)) +
  geom_area(data = tuvu,
            aes(fill = "turkey vulture", colour = "turkey vulture"),
            alpha = 0.3, linewidth = 1) +
  geom_area(aes(fill = species_1, colour = species_1),
            alpha = 0.3, linewidth = 1, position = "identity") +
  geom_text(data = delta_labs, aes(x = 0.5, y = Inf, label = label),
            hjust = 0, vjust = 2, size = 3.5) +
  facet_grid(species_1 ~ tuvu_threshold,
             labeller = labeller(tuvu_threshold = labs_act,
                                 species_1 = str_to_sentence)) +
  scale_fill_manual(values = sp_cols, labels = str_to_sentence) +
  scale_colour_manual(values = sp_cols, labels = str_to_sentence) +
  scale_x_continuous(breaks = seq(0, 24, 4)) +
  labs(x = "Solar time (h)", y = "Density", fill = NULL, colour = NULL) +
  theme_bw(base_size = 12) +
  theme(panel.grid = element_blank(),
        panel.border = element_rect(colour = "grey30", linewidth = 1.2),
        strip.background = element_blank(),
        strip.text = element_text(face = "bold"),
        axis.title = element_text(face = "bold"),
        axis.text = element_text(face = "bold", colour = "grey30"),
        legend.box.spacing = unit(2, "pt"),     # gap between x-axis title and legend
        legend.position = "bottom")
competition_shift_plot

ggsave("output/extra_plots/competition_shift_plot.png", competition_shift_plot,
       width = 5.7, height = 4, units = "in", dpi = 600)
