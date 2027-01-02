##########################################################################
# Carcass Cameras ########################################################
# Author: Frankie Gerraty (frankiegerraty@gmail.com; fgerraty@ucsc.edu) ##
##########################################################################
# Script 04: Succession ##################################################
#-------------------------------------------------------------------------

scavenging_assemblage_rates <- read_csv("data/processed/scavenging_assemblage_rates.csv") |>
  mutate(carcass_age = factor(carcass_age)) |> 
  mutate(insectivorous_bird = killdeer+savannah_sparrow+song_sparrow+
                                  white_crowned_sparrow+european_starling+ 
                                  semipalmated_plover+black_phoebe)

scavenging_assemblage_counts <- read_csv("data/processed/scavenging_assemblage_counts.csv") |> 
  mutate(insectivorous_bird = killdeer+savannah_sparrow+song_sparrow+
           white_crowned_sparrow+european_starling+ 
           semipalmated_plover+black_phoebe)

########################################
# Assess succession using PERMANOVA ####
########################################

# All Carcasses ####

set.seed(999)

scav_assemblage <- scavenging_assemblage_rates |> 
  select(common_raven:mule_deer)

predictors <- scavenging_assemblage_rates |> 
  select(1:2) |> 
  mutate(ccam_num = factor(ccam_num))

#Generate bray-curtis dissimilarity matrix
distance_matrix <- vegdist(scav_assemblage, method = "bray")

#Betadisper assessment
disp_age  <- betadisper(distance_matrix, predictors$carcass_age)
permutest(disp_age, permutations = 9999)

#Succession model
m1 <- adonis2(distance_matrix ~ carcass_age, data = predictors,
              permutations = 9999, by = "terms",
              strata = predictors$ccam_num)
m1



# Only repeatedly-observed carcasses ####

multi <- predictors |> 
  mutate(row = row_number()) |> 
  group_by(ccam_num) |> 
  filter(n_distinct(carcass_age) > 1) |> 
  ungroup()

n_distinct(multi$ccam_num) # number repeatedly observed carcasses
nrow(multi) # number of unique carcass-stage combos

adonis2(vegdist(scav_assemblage[multi$row, ], method = "bray") ~ carcass_age,
        data = multi, permutations = 9999, by = "terms",
        strata = multi$ccam_num)



##########################
# Visualize with NMDS ####
##########################

nMDS <- metaMDS(scav_assemblage, k=2, trymax = 1000, maxit = 10000,
                distance = "bray", autotransform = FALSE)

#Check stress
nMDS$stress

#Extract coordinates of nMDS points
nMDS_coords <- nMDS$points

#combine nMDS coordinates with site name
nMDS_coords <- cbind(predictors, nMDS_coords)

nmds_carcass_age <- ggplot(data = nMDS_coords, aes(x = MDS1, y = MDS2, 
                                               color = carcass_age)) +
  geom_point(size = 4, shape=16, alpha=.85) +
  annotate("text", x = 2.2, y = 1.9, hjust = 0, size = 4,
           label = sprintf("Stress = %.2f", nMDS$stress))+
  scale_color_manual(labels = c("Fresh", "Moderate", "Old"), 
                     values = c("#648fff", "#ffb000", "#dc267f"))+
  labs(x="NMDS1", y="NMDS2", color = "Carcass Age")+
  coord_cartesian(xlim = c(-2, 5))+
  theme_few()+
  theme(panel.border = element_rect(color = "black", linewidth = 2),
        axis.title = element_text(face = "bold"),
        legend.title = element_text(face = "bold"),
        legend.background = element_rect(color = "black", linewidth = 1),
        legend.position = "inside", 
        legend.position.inside = (c(.88, .858)))
nmds_carcass_age
  
ggsave("output/Figure_5.png", nmds_carcass_age, 
       width = 6, height = 5, units = "in", dpi = 600)

###########################################
# Individual glmms for primary taxa #######
###########################################            

#Turkey vulture model
tuvu_mod <- glmmTMB(turkey_vulture ~ carcass_age + 
                      offset(log(n_photos)) +
                      (1 | ccam_num),
                    family = nbinom2,
                    data = scavenging_assemblage_counts)
summary(tuvu_mod)


# Check assumptions with DHARMa package
tuvu_mod_res = simulateResiduals(tuvu_mod)
plot(tuvu_mod_res, rank = T)
testDispersion(tuvu_mod_res)
plotResiduals(tuvu_mod_res, factor(scavenging_assemblage_counts$ccam_num), xlab = "carcass #", main=NULL)

#emmeans model summary
tuvu_model_means <- emmeans(tuvu_mod, ~ carcass_age, type = "response",
                            at = list(n_photos = 1)) |>
  as.data.frame()
tuvu_model_means
pairs(emmeans(tuvu_mod, ~ carcass_age))


#Common raven model
cora_mod <- glmmTMB(common_raven ~ carcass_age + 
                      offset(log(n_photos)) +
                      (1 | ccam_num),
                    family = nbinom2,
                    data = scavenging_assemblage_counts)
summary(cora_mod)


# Check assumptions with DHARMa package
cora_mod_res = simulateResiduals(cora_mod)
plot(cora_mod_res, rank = T)
testDispersion(cora_mod_res)
plotResiduals(cora_mod_res, factor(scavenging_assemblage_counts$ccam_num), xlab = "carcass #", main=NULL)

#emmeans model summary
cora_model_means <- emmeans(cora_mod, ~ carcass_age, type = "response",
                            at = list(n_photos = 1)) |>
  as.data.frame()
cora_model_means
pairs(emmeans(cora_mod, ~ carcass_age))


#Gull model
ungu_mod <- glmmTMB(gull ~ carcass_age + 
                      offset(log(n_photos)) +
                      (1 | ccam_num),
                    family = nbinom2,
                    data = scavenging_assemblage_counts)
summary(ungu_mod)


# Check assumptions with DHARMa package
ungu_mod_res = simulateResiduals(ungu_mod)
plot(ungu_mod_res, rank = T)
testDispersion(ungu_mod_res)
plotResiduals(ungu_mod_res, factor(scavenging_assemblage_counts$ccam_num), xlab = "carcass #", main=NULL)

#emmeans model summary
ungu_model_means <- emmeans(ungu_mod, ~ carcass_age, type = "response",
                            at = list(n_photos = 1)) |>
  as.data.frame()
ungu_model_means
pairs(emmeans(ungu_mod, ~ carcass_age))



#Insectivorous bird model ####

insectivore_mod_df <- scavenging_assemblage_counts |> 
  filter(carcass_age %in% c(3,4))

insectivore_mod <- glmmTMB(insectivorous_bird ~ carcass_age + 
                      offset(log(n_photos)) +
                      (1 | ccam_num),
                    family = nbinom2,
                    data = insectivore_mod_df)
summary(insectivore_mod)

# Check assumptions with DHARMa package
insectivore_mod_res = simulateResiduals(insectivore_mod)
plot(insectivore_mod_res, rank = T)
testDispersion(insectivore_mod_res)
plotResiduals(insectivore_mod_res, factor(insectivore_mod_df$ccam_num), xlab = "carcass #", main=NULL)

#emmeans model summary
insectivore_model_means <- emmeans(insectivore_mod, ~ carcass_age, 
                                   type = "response",
                                   at = list(n_photos = 1)) |>
  as.data.frame() 
insectivore_model_means
pairs(emmeans(insectivore_mod, ~ carcass_age))

insectivore_model_means_plot_df <- insectivore_model_means |> 
  add_row(carcass_age = "1/2", response = 0, asymp.LCL = 0, asymp.UCL = 0) |> 
  mutate(carcass_age = factor(carcass_age, levels = c("1/2", "3", "4")))

############################################
# Single-taxa succession ###################
############################################

single_taxa_succession_plot_df <- scavenging_assemblage_counts |> 
  group_by(ccam_num) |> 
  mutate(carcass_age = factor(carcass_age), 
           carcass_age_jit = as.numeric(carcass_age) + runif(1, -0.2, 0.2)) |> 
  ungroup()



tuvu_plot <- ggplot(single_taxa_succession_plot_df, 
                                     aes(x = carcass_age_jit, 
                                         y = turkey_vulture/n_photos, 
                                         group = ccam_num)) +
  geom_line(color = "grey80", alpha = .4) +
  geom_point(shape = 16, aes(color = carcass_age, size = n_photos), alpha = .5) +
  geom_errorbar(data = tuvu_model_means, 
                aes(x = as.numeric(carcass_age), 
                    y = response, 
                    ymin = asymp.LCL, ymax = asymp.UCL), 
                inherit.aes = FALSE, width =0, 
                linewidth = 1
  ) +
  geom_point(data = tuvu_model_means, aes(x = as.numeric(carcass_age), 
                                     y = response), 
             inherit.aes = FALSE, size = 5) +
  geom_point(data = tuvu_model_means, aes(x = as.numeric(carcass_age), 
                                     y = response, 
                                     color = carcass_age), 
             inherit.aes = FALSE, size = 2) +
  scale_x_continuous(breaks = c(1,2,3), labels = c("Fresh", "Moderate", "Old"))+
  scale_color_manual(labels = c("Fresh", "Moderate", "Old"), 
                     values = c("#648FFF","#FFB000", "#DC267F"))+
  labs(x = "", 
       y = "Number of turkey vultures scavenging per photo",
       size = "Number of\nPhotos") +
  guides(color = "none")+
  theme_few() +
  theme(axis.text.x = element_text(face = "bold"),
        axis.text.y = element_text(face = "bold"),
        panel.border = element_rect(color = "black",linewidth = 2),
        axis.title.y = element_text(face = "bold"),
        legend.position = "none")

  tuvu_plot

ggsave("output/extra_plots/tuvu_plot.png", tuvu_plot,
         width = 6, height = 5, units = "in", dpi = 600)


cora_plot <- ggplot(single_taxa_succession_plot_df, 
                      aes(x = carcass_age_jit, 
                          y = common_raven/n_photos, 
                          group = ccam_num)) +
    geom_line(color = "grey80", alpha = .4) +
    geom_point(shape = 16, aes(color = carcass_age, size = n_photos), alpha = .5) +
    geom_errorbar(data = cora_model_means, 
                  aes(x = as.numeric(carcass_age), 
                      y = response, 
                      ymin = asymp.LCL, ymax = asymp.UCL), 
                  inherit.aes = FALSE, width =0, 
                  linewidth = 1
    ) +
    geom_point(data = cora_model_means, aes(x = as.numeric(carcass_age), 
                                            y = response), 
               inherit.aes = FALSE, size = 5) +
    geom_point(data = cora_model_means, aes(x = as.numeric(carcass_age), 
                                            y = response, 
                                            color = carcass_age), 
               inherit.aes = FALSE, size = 2) +
    scale_x_continuous(breaks = c(1,2,3), labels = c("Fresh", "Moderate", "Old"))+
    scale_color_manual(labels = c("Fresh", "Moderate", "Old"), 
                       values = c("#648FFF","#FFB000", "#DC267F"))+
    labs(x = "", 
         y = "Number of common ravens scavenging per photo", 
         size = "Number of\nPhotos") +
    guides(color = "none")+
    theme_few() +
    theme(axis.text.x = element_text(face = "bold"),
          axis.text.y = element_text(face = "bold"),
          panel.border = element_rect(color = "black",linewidth = 2),
          axis.title = element_text(face = "bold"),
          legend.position = "inside", 
          legend.position.inside = c(.85, .8),
          legend.box.background = element_rect(color = "black", linewidth = 2)
    )
  
cora_plot
  
ggsave("output/extra_plots/cora_plot.png", cora_plot,
       width = 6, height = 5, units = "in", dpi = 600)
  
ungu_plot <- ggplot(single_taxa_succession_plot_df, 
                      aes(x = carcass_age_jit, 
                          y = gull/n_photos, 
                          group = ccam_num)) +
    geom_line(color = "grey80", alpha = .4) +
    geom_point(shape = 16, aes(color = carcass_age, size = n_photos), alpha = .5) +
    geom_errorbar(data = ungu_model_means, 
                  aes(x = as.numeric(carcass_age), 
                      y = response, 
                      ymin = asymp.LCL, ymax = asymp.UCL), 
                  inherit.aes = FALSE, width =0, 
                  linewidth = 1
    ) +
    geom_point(data = ungu_model_means, aes(x = as.numeric(carcass_age), 
                                            y = response), 
               inherit.aes = FALSE, size = 5) +
    geom_point(data = ungu_model_means, aes(x = as.numeric(carcass_age), 
                                            y = response, 
                                            color = carcass_age), 
               inherit.aes = FALSE, size = 2) +
    scale_x_continuous(breaks = c(1,2,3), labels = c("Fresh", "Moderate", "Old"))+
    scale_color_manual(labels = c("Fresh", "Moderate", "Old"), 
                       values = c("#648FFF","#FFB000", "#DC267F"))+
    labs(x = "Carcass age", 
         y = "Number of gulls scavenging per photo", 
         size = "Number of\nPhotos") +
    guides(color = "none")+
    theme_few() +
    theme(axis.text.x = element_text(face = "bold"),
          axis.text.y = element_text(face = "bold"),
          panel.border = element_rect(color = "black",linewidth = 2),
          axis.title = element_text(face = "bold"),
          legend.position = "none")
  
ungu_plot
  
ggsave("output/extra_plots/ungu_plot.png", ungu_plot,
         width = 6, height = 5, units = "in", dpi = 600)
  
  
insectivore_plot <- ggplot(single_taxa_succession_plot_df, 
                             aes(x = carcass_age_jit, 
                                 y = insectivorous_bird/n_photos, 
                                 group = ccam_num)) +
    geom_line(color = "grey80", alpha = .4) +
    geom_point(shape = 16, aes(color = carcass_age, size = n_photos), alpha = .5) +
    geom_errorbar(data = insectivore_model_means_plot_df, 
                  aes(x = as.numeric(carcass_age), 
                      y = response, 
                      ymin = asymp.LCL, ymax = asymp.UCL), 
                  inherit.aes = FALSE, width =0, 
                  linewidth = 1
    ) +
    geom_point(data = insectivore_model_means_plot_df, aes(x = as.numeric(carcass_age), 
                                                           y = response), 
               inherit.aes = FALSE, size = 5) +
    geom_point(data = insectivore_model_means_plot_df, aes(x = as.numeric(carcass_age), 
                                                           y = response, 
                                                           color = carcass_age), 
               inherit.aes = FALSE, size = 2) +
    scale_x_continuous(breaks = c(1,2,3), labels = c("Fresh", "Moderate", "Old"))+
    scale_color_manual(labels = c("Fresh", "Moderate", "Old"), 
                       values = c("#648FFF","#FFB000", "#DC267F"))+
    labs(x = "Carcass age", 
         y = "Number of insectivorous birds foraging per photo", 
         size = "Number of\nPhotos") +
    guides(color = "none")+
    theme_few() +
    theme(axis.text.x = element_text(face = "bold"),
          axis.text.y = element_text(face = "bold"),
          panel.border = element_rect(color = "black",linewidth = 2),
          axis.title = element_text(face = "bold"),
          legend.position = "none")
  
  insectivore_plot
  
ggsave("output/extra_plots/insectivore_plot.png", insectivore_plot,
         width = 6, height = 5, units = "in", dpi = 600)
