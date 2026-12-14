#setwd("/Desktop/vis")
library(ggplot2)
library(maps)

load("data/worldtemp.rda")
# loads worldtemp into working space

world <- map_data("world")
world_map <- geom_polygon(aes(long, lat, group=group), data=world)

worldtemp$bin <- factor(cut(worldtemp$Elevation, breaks=10))
elev_bin_layer <- geom_point(aes(Longitude, Latitude, colour=bin),
		data=unique(worldtemp[,c("Latitude", "Longitude", "bin")]))
		
ggplot() + world_map + elev_bin_layer		

##################
# Scales

# Default scales
scale_x_continuous()
scale_y_discrete()
scale_colour_discrete()

# Custom scales
scale_colour_hue() 
scale_x_log10()
scale_fill_brewer()

# Scales with parameters
scale_x_continuous("X Label", limits = c(1, 10))
scale_colour_gradient(low = "blue", high = "red")

# First argument (name) controls axis label
scale_y_continuous("Latitude")
scale_x_continuous("")

# Breaks and labels control tick marks
scale_x_continuous(breaks = -c(106,100,94))
scale_fill_discrete(labels = c("< 1000" = "< 1000", 
 "< 1e4" = "< 10,000", "< 1e5" = "< 100,000", 
 "< 1e6" = "< 1,000,000", "< 1e7" = "1,000,000+"))
scale_y_continuous(breaks = NA)

# Limits control range of data
scale_y_continuous(limits = c(26, 32))
# same as:
p + ylim(26, 32)

####################
# Your Turn 
elev_layer <- geom_point(aes(Longitude, Latitude, colour=Elevation),
		size=1,
	data=unique(worldtemp[,c("Latitude", "Longitude", "Elevation")]))
world_map <- geom_polygon(aes(long, lat, group=group), fill="grey50",
     data=world)


ggplot() + world_map + coord_map() + 
	elev_layer + scale_colour_gradient() + 
	scale_x_continuous("") + 
	scale_y_continuous("") +
	opts(title="Weather Stations around the Globe") + theme_bw()

###################
# Themes
# Two built in themes.  The default:
qplot(carat, price, data = diamonds)

# And a theme with a white background:
qplot(carat, price, data = diamonds) + theme_bw()

# Use theme_set if you want it to apply to every
# future plot.
theme_set(theme_bw())

# This is the best way of seeing all the default
# options
theme_bw()
theme_grey()



################
# Plot Options

# To modify a plot
p + opts(plot.title = 
  theme_text(size = 12, face = "bold"))
p + opts(plot.title = theme_text(colour = "red"))
p + opts(plot.title = theme_text(angle = 45))
p + opts(plot.title = theme_text(hjust = 1))



# If we want, we could also remove the axes:
last_plot() + opts(
  axis.text.x = theme_blank(), 
  axis.text.y = theme_blank(),
  axis.title.x = theme_blank(), 
  axis.title.y = theme_blank(), 
  axis.ticks.length = unit(0, "cm"), 
  axis.ticks.margin = unit(0, "cm"))


####################
# Saving Plots
qplot(price, carat, data = diamonds)
ggsave("diamonds.png")

# Selects graphics device based on extension
ggsave("diamonds.png")
ggsave("diamonds.pdf")



# Uses on-screen device size, or override with 
# width & height (to be reproducible)
ggsave("diamonds.png", width = 6, height = 6)

# Outputs last plot by default, override
# with plot:
dplot <- qplot(carat, price, data = diamonds)
ggsave("diamonds.png", plot = dplot)

# Defaults to 300 dpi for png
ggsave("diamonds.png", dpi = 72)
	
############################
# going further	
high_elev <- subset(worldtemp, (Elevation > 3500) & (year > 1957))
length(unique(high_elev$station))
qplot(time, temp, geom=c("line", "point"), group=station, data=high_elev, colour=factor(station)) + geom_smooth(method="lm")

high_mod <- ddply(high_elev, .(station), function(x) {
	x$time <- x$time-1957
	mod <- lm(temp~time, data=x)
	return(coef(mod))
})

qplot(`(Intercept)`, time, data=high_mod)
