library(BBmisc)
library(tidyverse)
library(ggpubr)
library(corrplot)
library(GPArotation)
library(scales)
library(data.table)
library(Rcpp)
library(readxl)
library(sf)
library(shiny)
library(viridisLite)
library(ggpmisc)
library(ggrepel)
library(splitstackshape)
library(GGally)

##### Useful functions #####

### Get the Mode ###
getmode <- function(v) {
  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}


# R's base sd() function performs a sample mean
# This function performs a population mean
sd.p= function(x){
  sd(x) * sqrt((length(x)-1)/length(x))
} 

corr_function <- function(data, variables){
  data <- data %>% subset(select = variables)
  corrplot(cor(data), addCoef.col ='black', type = 'lower')
}


##### Color Palattes #####

### Type Colors ###

typeColorPaletteCharon <- c("Grass" = "#11CC33",
                            "Water" = "#3377FF",
                            "Fire" = "#FF6611",
                            "Electric" = "#F7D711",
                            "Normal" = "#DDDDCC",
                            "Fighting" = "#BB1122",
                            "Flying" = "#CCBBFF",
                            "Rock" = "#664433",
                            "Ground" = "#EEBB77",
                            "Steel" = "#558888",
                            "Poison" = "#CC22CC",
                            "Bug" = "#AAEE33",
                            "Psychic" = "#FF3377",
                            "Ghost" = "#663388",
                            "Dark" = "#334466",
                            "Ice" = "#33DDFF",
                            "Dragon" = "#1144AA",
                            "Fairy" = "#FF88BB")


typeColorPaletteD <- c("Grass" = "#29691B",
                       "Water" = "#1B539B",
                       "Fire" = "#961A1B",
                       "Electric" = "#A37D00",
                       "Normal" = "#676967",
                       "Fighting" = "#A65300",
                       "Flying" = "#54789B",
                       "Rock" = "#726E54",
                       "Ground" = "#5E3515",
                       "Steel" = "#3E6978",
                       "Poison" = "#5E2A84",
                       "Bug" = "#5E6910",
                       "Psychic" = "#9B2A4F",
                       "Ghost" = "#492A49",
                       "Dark" = "#5E3515",
                       "Ice" = "#28869E",
                       "Dragon" = "#343E92",
                       "Fairy" = "#9B499B")



typeColorPaletteL <- c("Grass" = "#82C274",
                       "Water" = "#74ACF5",
                       "Fire" = "#EF7374",
                       "Electric" = "#FCD659",
                       "Normal" = "#C1C2C1",
                       "Fighting" = "#FFAC59",
                       "Flying" = "#ADD2F5",
                       "Rock" = "#CBC7AD",
                       "Ground" = "#B88E6F",
                       "Steel" = "#98C2D1",
                       "Poison" = "#B884DD",
                       "Bug" = "#B8C26A",
                       "Psychic" = "#F584A8",
                       "Ghost" = "#A284A2",
                       "Dark" = "#998B8C",
                       "Ice" = "#3DCEF3",
                       "Dragon" = "#8D98EC",
                       "Fairy" = "#F5A2F5")

# "Stellar" = "#44628D"

### Category Palette ###

categoryColorPalette <- c("Cuteness" = "hotpink",
                          "Coolness" = "orange",
                          "Beauty" = "blue",
                          "Artificiality" = "green",
                          "Realism" = "wheat3",
                          "Humanoid" = "tan3",
                          "Fantasy" = "violet",
                          "Complexity" = "grey71",
                          "Popularity" = "gold1") 


categoryColorPaletteContest <- c("Cuteness" = "#D2458D",
                                 "Coolness" = "#D42C04",
                                 "Beauty" = "#1E93C0",
                                 "Artificiality" = "#0E6929",
                                 "Realism" = "#CCA100",
                                 "Humanoid" = "#CD853F",
                                 "Fantasy" = "#892D5C",
                                 "Complexity" = "#B5B5B5",
                                 "Popularity" = "#DEC240") 


######

#### GGPlot Theme ####
plotTheme<-theme(axis.text.x = element_text(size = 16),
      axis.text.y = element_text(size = 16),
      title  = element_text(size = 18),
      plot.subtitle = element_text(size = 16),
      legend.text = element_text(size = 18),
      panel.background = element_rect(colour = "black", fill_alpha("black", 0.5)),
      strip.text = element_text(size = 16))

#### Import Pokemon ####

average_ratings <- read.csv("average-ratings_enriched.csv")
raw_ratings <-  read.csv("all-ratings_enriched.csv")

globalAverages <- average_ratings %>%
  summarise(Complexity = mean(Complexity),
            Realism = mean(Realism),
            Artificiality = mean(Artificiality),
            Fantasy = mean(Fantasy),
            Humanoid = mean(Humanoid),
            Cuteness = mean(Cuteness),
            Coolness =  mean(Coolness),
            Beauty = mean(Beauty),
            Popularity = mean(Popularity))

typeFactor <- factor(levels = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19),
                     labels = c("Normal", "Fighting", "Flying", "Poison", "Ground", "Rock", "Bug", "Ghost", "Steel",
                                "Fire", "Water", "Grass", "Electric", "Psychic", "Ice", "Dragon", "Dark", "Fairy", "No 2nd Type"),
                     ordered = TRUE)


#### Actual coding ####
humanoidMost <- average_ratings %>% 
  subset(select = c(PokemonName, Humanoid))%>% 
  slice_max(Humanoid, n = 10)

humanoidLeast <- average_ratings %>% 
  subset(select = c(PokemonName, Humanoid))%>% 
  slice_min(Humanoid, n = 10)

humanoidAverageAbove <- average_ratings %>% filter(Humanoid < globalAverages$Humanoid+0.01 & Humanoid >= globalAverages$Humanoid)
humanoidAverageBelow <- average_ratings %>% filter(Humanoid > globalAverages$Humanoid-0.01 & Humanoid <= globalAverages$Humanoid)


ratingsTypesLong <- raw_ratings %>%
  pivot_longer(cols = c(Type1, Type2), names_to = "TypeSlot", values_to = "Type") %>%
  subset(select = -TypeSlot)


catMode <- raw_ratings %>% 
  group_by(PokemonName) %>% 
  summarise(Complexity = getmode(Complexity),
            Realism = getmode(Realism),
            Artificiality = getmode(Artificiality),
            Fantasy = getmode(Fantasy),
            Humanoid = getmode(Humanoid),
            Cuteness = getmode(Cuteness),
            Coolness = getmode(Coolness),
            Beauty  = getmode(Beauty),
            Popularity = getmode(Popularity))



typeMode <- ratingsTypesLong %>% 
  group_by(Type) %>% 
  filter(Type != "No 2nd Type") %>%
  summarise(Complexity = getmode(Complexity),
            Realism = getmode(Realism),
            Artificiality = getmode(Artificiality),
            Fantasy = getmode(Fantasy),
            Humanoid = getmode(Humanoid),
            Cuteness = getmode(Cuteness),
            Coolness = getmode(Coolness),
            Beauty  = getmode(Beauty),
            Popularity = getmode(Popularity))

typeModeLongCat <- typeMode %>%   
  pivot_longer(cols = c(Complexity,
                        Realism,
                        Artificiality,
                        Fantasy,
                        Humanoid,
                        Cuteness,
                        Coolness,
                        Beauty,
                        Popularity), names_to = "Category", values_to = "Mode")


typeModeLongCatHumanoid <- typeModeLongCat %>% filter(Category=="Humanoid")
ggplot(typeModeLongCatHumanoid, aes(x=Type, y=Mode, fill=Type)) +
  geom_col() +
  scale_fill_manual(values = typeColorPaletteCharon)



catModeAveragePopularity <-raw_ratings %>% 
  group_by(PokemonName) %>% 
  summarise(Complexity = getmode(Complexity),
            Realism = getmode(Realism),
            Artificiality = getmode(Artificiality),
            Fantasy = getmode(Fantasy),
            Humanoid = getmode(Humanoid),
            Cuteness = getmode(Cuteness),
            Coolness = getmode(Coolness),
            Beauty  = getmode(Beauty),
            AveragePopularity = mean(Popularity))


typeMean <- ratingsTypesLong %>% 
  group_by(Type) %>% 
  filter(Type != "No 2nd Type") %>%
  summarise(Complexity = mean(Complexity),
            Realism = mean(Realism),
            Artificiality = mean(Artificiality),
            Fantasy = mean(Fantasy),
            Humanoid = mean(Humanoid),
            Cuteness = mean(Cuteness),
            Coolness = mean(Coolness),
            Beauty  = mean(Beauty),
            Popularity = mean(Popularity))


typeMeanLong <- typeMean%>%   
  pivot_longer(cols = c(Complexity,
                        Realism,
                        Artificiality,
                        Fantasy,
                        Humanoid,
                        Cuteness,
                        Coolness,
                        Beauty,
                        Popularity), names_to = "Category", values_to = "Mean")



typeMeanLongCatHumanoid <- typeMeanLong %>% filter(Category=="Humanoid")

ggplot(typeMeanLongCatHumanoid, aes(x=Type, y=Mean, fill=Type)) +
  geom_col()+
  labs(title="Mean Humanoid Rating by Type")+
  geom_hline(aes(yintercept = globalAverages$Humanoid),linewidth=2, color="red", show.legend = TRUE)+
  annotate("text", x=5, globalAverages$Humanoid, label="Global Average: 2.153", size=10, color="red", vjust=-7,hjust=-0.15)+
  scale_fill_manual(values = typeColorPaletteCharon)+
  plotTheme +
  theme(legend.position="none")




humanoidGen <- raw_ratings %>% subset(select = c(Humanoid, Generation))

average_ratings <- average_ratings %>% mutate_at("Generation", as.character)

humanAverageOverTime <- average_ratings %>% group_by(Generation) %>% summarize(AverageHumanity = round(mean(Humanoid),3))
# humanAverageOverTime <- raw_ratings %>% group_by(Generation) %>% summarize(AverageHumanity = mean(Humanoid))

plotHumanOverTime <- ggplot(humanAverageOverTime%>%mutate_at("Generation", as.integer), aes(x=Generation, y = AverageHumanity))+
  geom_col()+
  scale_x_continuous(breaks = breaks_pretty(n=9))+
  ylim(0,5)
plotHumanOverTime <- ggplot(humanAverageOverTime%>%mutate_at("Generation", as.integer), aes(x=Generation, y = AverageHumanity))+
  geom_col()+
  scale_x_continuous(breaks = breaks_pretty(n=9))

plotHumanOverTimeDishonest <- ggplot(humanAverageOverTime%>%mutate_at("Generation", as.integer), aes(x=Generation, y = AverageHumanity, color=AverageHumanity))+
  geom_line(color="black", linewidth = 2)+
  #geom_hline(aes(yintercept = globalAverages$Humanoid),linewidth=5, color="red",show.legend=TRUE)+
  geom_point(size=7) +
  #annotate("text", x=5, globalAverages$Humanoid, label="Global Average: 2.156689", size=15, color="red", vjust=-5)+
  scale_x_continuous(breaks = breaks_pretty(n=9))+
  labs(title = "Average Humanoid Rating of Pokemon Over Time") +
  xlab("Pokemon Generation") +
  ylab("Average Humanoid Rating") +
  geom_label(aes(label=round(AverageHumanity,3)), size=13,fill = "violet", fontface=15) +
  # scale_color_viridis_c() +
  #ylim(1,5)+ 
  theme(legend.position="none")+
  plotTheme

plotHumanOverTime <- ggplot(humanAverageOverTime%>%mutate_at("Generation", as.integer), aes(x=Generation, y = AverageHumanity, color=AverageHumanity))+
  geom_line(color="black", linewidth=2)+
  geom_hline(aes(yintercept = globalAverage$Humanoid),linewidth=2, color="red",show.legend=TRUE)+
  annotate("text", x=5, globalAverage$Humanoid, label="Global Average: 2.153", size=18, color="red", vjust=-7)+
   geom_point(size=7) +
  scale_x_continuous(breaks = breaks_pretty(n=9))+
  labs(title = "Average Humanoid Rating of Pokemon Over Time", color="Average Humanoid Rating") +
  xlab("Pokemon Generation") +
  ylab("Average Humanoid Rating") +
  geom_label(aes(label=round(AverageHumanity,2)), size=16,vjust = -0.1,fill = "violet", fontface=15, position="dodge") +
  scale_color_viridis_c() +
  ylim(1,5)+  
 theme(legend.position="none")+
  plotTheme

png(filename = "AverageHumanoidRatingOverTime.png", width = 1080, height = 960)
plotHumanOverTime
dev.off()
png(filename = "AverageHumanoidRatingOverTimeDishonest.png", width = 1080, height = 960)
plotHumanOverTimeDishonest
dev.off()




humanoidPopularityAverage <- ggplot(average_ratings, aes(x = Humanoid, y=Popularity))+
  geom_point() +
  geom_hline(aes(yintercept = globalAverages$Popularity),linewidth=2, color="red",show.legend=TRUE)+
  annotate("text", x=5, globalAverages$Popularity, label=(paste0("Average Popularity: ", globalAverages$Popularity)), size=10, color="red", vjust=1,hjust=1)
  geom_curve()

average_ratings %>% filter(Popularity < globalAverages$Popularity) %>% nrow()
# 611 are less popular than average
average_ratings %>% filter(Popularity > globalAverages$Popularity) %>% nrow()
# 640 are more popular than average





plotHist <- ggplot(humanoidGen, aes(x=Humanoid)) +
  geom_histogram(bins = 5, color = "black") +
  scale_fill_viridis_d()+
  labs(x = "Rating", y = "Frequency of Rating") +
  stat_bin(binwidth= 1, geom="text", aes(label=..count..) , 
vjust = -1) + 
  facet_wrap(~Generation)

plotHistPercent <- ggplot(humanoidGen, aes(x=Humanoid)) +
  geom_bar(aes(y = (..count..)/sum(..count..)), fill = 'lightblue') +
#  geom_text(stat = "count",aes(label=round(..count../sum(..count..),2)))+
 scale_y_continuous(labels = scales::label_percent(accuracy = 0.01)) +
  labs(x = "Rating", y = "Frequency of Rating") +
  #stat_bin(binwidth= 1, geom="text", aes(label=..count..) , 
   #        vjust = -1) + 
  facet_wrap(~Generation)
