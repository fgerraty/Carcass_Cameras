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
  mutate(hour = hour(date_time)) |> 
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
  theme(strip.background = element_rect(fill = "transparent"),
        strip.text = element_text(face = "bold", color = "black"),
        panel.border = element_rect(color = "black", fill = NA),
        axis.title = element_text(face = "bold"),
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
  mutate(hour = hour(date_time)) |> 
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
       width = 8.5, height = 10, units = "in", dpi = 600)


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
         tuvu_threshold = if_else(tuvu_use > .19999, TRUE, FALSE)) |> 
  ungroup() |> 
  filter(n_photos>36) |>  #filter for only days w/ >6 hours of monitoring
  filter(event_type == "scavenging",
         species_1 %in% c("turkey vulture", "common raven", "gull")) |> 
  distinct(ccam_num, day_num, photo_num, date_time, species_1, tuvu_threshold) |> 
  mutate(time_rad = 2 * pi * (hour(date_time) + minute(date_time) / 60) / 24)

tuvu <- diel_patterns$time_rad[diel_patterns$species_1 == "turkey vulture"]

cora_low  <- diel_patterns$time_rad[diel_patterns$species_1 == "common raven" &
                                   !diel_patterns$tuvu_threshold]
cora_high <- diel_patterns$time_rad[diel_patterns$species_1 == "common raven" &
                                      diel_patterns$tuvu_threshold]
gull_low  <- diel_patterns$time_rad[diel_patterns$species_1 == "gull" &
                                      !diel_patterns$tuvu_threshold]
gull_high <- diel_patterns$time_rad[diel_patterns$species_1 == "gull" &
                                      diel_patterns$tuvu_threshold]

length(cora_low); length(cora_high); length(gull_low); length(gull_high)


overlapPlot(tuvu, cora_low, xcenter = "noon", main = "Raven, low TUVU use")
overlapEst(tuvu, cora_low, type = "Dhat4")
overlapPlot(tuvu, cora_high, xcenter = "noon", main = "Raven, high TUVU use")
overlapEst(tuvu, cora_high, type = "Dhat4")
overlapEst(cora_low, cora_high, type = "Dhat4")

# gulls
overlapPlot(tuvu, gull_low, xcenter = "noon", main = "Gull, low TUVU use")
overlapEst(tuvu, gull_low, type = "Dhat4")
overlapPlot(tuvu, gull_high, xcenter = "noon", main = "Gull, high TUVU use")
overlapEst(tuvu, gull_high, type = "Dhat4")
overlapEst(gull_low, gull_high, type = "Dhat4")

