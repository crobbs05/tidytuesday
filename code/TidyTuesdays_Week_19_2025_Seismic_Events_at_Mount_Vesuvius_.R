#tidytuesday
#dataset: Seismic Activity
#year: 2025
#week: 19
#by: Chauncey Robbs





#add necessary packages
library(tidyverse)
library(ggthemes)
library(ggrepel)
library(showtext)
library(scales)
library(ggtext)
library(ggforce)
library(gt)
library(sf)
library(showtext)
library(packcircles)
library(patchwork)
library(janitor)
library(glue)
library(skimr)
library(ggtext)
library(tigris)
library(waffle)
library(MetBrewer)
library(voronoiTreemap)
library(treemap)
library(treemapify)
library(zoo)
library(ragg)
library(shadowtext)
library(ggview)









vesuvius = read_csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-05-13/vesuvius.csv")


#ENABLES TEXT YOU SELECT FROM GOOGLE FONTS
showtext_auto()



#ADD FONTS HERE####
font_add_google(name = "Roboto Mono" ,family ="Roboto Mono")
font_add_google(name = "Inconsolata",family = "Inconsolata")
font_add_google(name = "Nunito Sans", family = "Nunito Sans")
font_add_google(name = "Fira Sans",family = "Fira Sans")


#create date column by dropping the time element####
#place new variable as the second variable in the dataset#
#drop the times variable with .keep = "unused"#
vesuvius <- vesuvius |> mutate(date =  as_date(time), 
                               month = month(date,label = TRUE,abbr = TRUE),
                               day_of_week = wday(x = date, label = TRUE, abbr = FALSE, week_start = 1),
                               #avg_maginitude = mean(duration_magnitude_md),
                               .after = "event_id",.keep = "unused") |> 
                        select(event_id,date, year,month,everything(),-latitude,-longitude)



#calculates the year monthly average for each calendar month
seismic_average <- vesuvius |> filter(!is.na(duration_magnitude_md), year > 2012) |> 
    group_by(month,year) |> 
    summarise(monthly_avg = mean(duration_magnitude_md),
              min_value = min(duration_magnitude_md),
              max_value = max(duration_magnitude_md),
              upper_bound = max_value - monthly_avg,
              lower_bound = min_value - monthly_avg,
              q25 = quantile(x = duration_magnitude_md, probs = 0.25),
              q75 = quantile(x = duration_magnitude_md, probs = 0.75),
              .groups = "drop")

max_value_by_year <- seismic_average |> 
    group_by(year) |> 
    slice_max(order_by = monthly_avg,n = 1,with_ties = FALSE) |> 
    ungroup() |> 
    select(month,year,monthly_avg) |> mutate(monthly_avg = round(monthly_avg,digits = 2))


min_value_by_year <- seismic_average |> 
    group_by(year) |> 
    slice_min(order_by = monthly_avg,n = 1,with_ties = FALSE) |> 
    ungroup() |> 
    select(month,year,min_monthly_avg = monthly_avg) |> mutate(min_monthly_avg = round(min_monthly_avg,digits = 2))

min_and_max <- left_join(x = max_value_by_year,y = min_value_by_year,by = "year",keep = TRUE)
    


#calculates the 12 year monthly average for each calendar month
twelve_year_monthly_seismic_average <- vesuvius |> filter(!is.na(duration_magnitude_md), year > 2012) |> 
    group_by(month) |> 
    summarise(monthly_avg = mean(duration_magnitude_md),.groups = "drop") 
    
#####create point labels for small multiples####
jan_lebels <- seismic_average |> filter( month == "Jan") |> mutate(monthly_avg = round(monthly_avg,digits = 2))
dec_labels <- seismic_average |> filter( month == "Dec")|> mutate(monthly_avg = round(monthly_avg,digits = 2))

percentile_labels <- seismic_average |>
    filter(year == 2013, month == "Sep") |> 
    
    summarise(
        year = 2013,
        month = month,
        p75_y = q75,
        p25_y = q25)


#####create small multiples line chart####
   
seismic_average |>   
    ggplot(mapping = aes(x = month,y = monthly_avg))+
    
    
    geom_ribbon(data = seismic_average, aes(ymin = q25, ymax = q75, group = year), fill = "gray85", alpha = 0.8)+
    
    
    geom_line(aes(y = 0,group = year),color = "#423e37",lineend = "round",linewidth = .15)+
    
    #geom_line(data = twelve_year_monthly_seismic_average,aes(x = month,y = monthly_avg, group = 1), 
    #color = "#6a8d73", linewidth = .15,linetype = 3)+
    
    geom_line(aes(group = year), color = "#b80c09",linewidth = .75, lineend = "round")+
    
    #max value layer#
    geom_point(data = max_value_by_year,aes(group = year),color = "#b80c09",size = 1)+
    geom_point(data = max_value_by_year,aes(group = year),color = "#f0e7d8", size = .5)+
    
    # january value layer #
    geom_point(data = jan_lebels, aes(group = year),color = "#b80c09", size = 1)+ # beginning point January data
    geom_point(data = dec_labels, aes(group = year),color = "#b80c09", size = 1)+ # end point for December data
    
    # december value layer #
    geom_point(data = jan_lebels, aes(group = year),color = "#f0e7d8", size = .5)+ # beginning point January data
    geom_point(data = dec_labels, aes(group = year),color = "#f0e7d8", size = .5)+ # end point for December data
    
    
    #geom_line(aes(group = year), color = "#423e37",alpha =.35, linewidth = .25,lineend = "round")+
    
    # add january labels to points #
    geom_shadowtext(data = jan_lebels,aes(label = monthly_avg, group = year,
    vjust = ifelse(monthly_avg >= 0, -1.15, 1.95),hjust = .65), color = "#423e37",bg.colour = "#F0F0F0", fontface = "bold",
    family = "Fira Sans",size = 12)+
    
    # add december labels to points #
    geom_shadowtext(data = dec_labels,aes(label = monthly_avg, group = year,
    vjust = ifelse(monthly_avg >= 0, -1.15, 1.95),,hjust = .65), color = "#423e37",bg.colour = "#F0F0F0", fontface = "bold",
    family ="Fira Sans", size = 12)+
    

    # add max value label to points #
    geom_shadowtext(data = max_value_by_year,aes(label = monthly_avg, group = year,vjust = -1), color = "#b80c09",
    bg.colour = "#F0F0F0", fontface = "bold", family ="Fira Sans", size = 12)+
    
    
    geom_shadowtext(data = seismic_average |> filter(month == "May" & year == 2013),
    aes(x =max_value_by_year$month[1],y = max_value_by_year$monthly_avg[1],label = "Peak Value"), 
    hjust = -.30, vjust =-1.15,
    color = "#b80c09", bg.colour = "#F0F0F0", fontface = "bold", family ="Fira Sans", size = 10)+
    
    
    geom_shadowtext(data = seismic_average |> filter(year == 2015 & month == "May"),
    aes(x = "May",y = -.12), 
    label = str_wrap(string = "Negative events are microquakes that humans cannot feel at the surface.",
    width = 39,indent = 1),lineheight = 0.15,
    color = "#b80c09", bg.colour = "#F0F0F0", fontface = "bold", family ="Fira Sans", 
    size = 8.75, vjust = 1.25,hjust = .15)+
    
    
    geom_shadowtext(
        data = percentile_labels,
        aes(x = month, y = p75_y, label = "75th percentile"),
        vjust = -0.5,          # Nudge slightly above the top edge of the ribbon
        hjust = 0.5,
        size = 8.5,
        color = "#423e37",
        bg.colour = "#F0F0F0",
        fontface = "plain")+
   
    geom_shadowtext(
        data = percentile_labels,
        aes(x = month, y = p25_y, label = "25th percentile"),
        vjust = 3.5,           # Nudge slightly below the bottom edge of the ribbon
        hjust = 0.5,
        size = 8.5,
        color = "#423e37",
        bg.colour = "#F0F0F0",
        fontface = "plain")+
    
    
    scale_y_continuous(breaks = 0)+
    
    
   #annotate(geom = "text",x = max_value_by_year$year[1],y = max_value_by_year$month[1],label = "Peak Value", hjust =.75, size=10)+
   
    facet_wrap(~year,ncol =3, scales = "fixed")+
    theme_fivethirtyeight()+
    theme(panel.grid.major = element_blank())+
    theme(strip.background = element_blank())+
    theme(panel.background = element_blank())+
    theme(strip.text = element_text(family = "Fira Sans",face = "bold",colour = "#423e37",size = 35,
    margin = margin(b = 15)))+
   
    theme(axis.text.y = element_text(family = "Fira Sans",face = "plain",colour = "#423e37",size = 30,
                                     margin = margin(r = 2.5)))+
    theme(axis.text.x = element_text(family = "Fira Sans",face = "plain",colour = "#423e37",size = 30))+
    
    theme(axis.ticks.x = element_line(colour = alpha(alpha = .25,colour = "#423e37")))+
    theme(axis.ticks.length.x = unit(x = 1.5,units = "pt"))+
    theme(axis.ticks.x = element_line(linewidth = .25))+
    
    theme(plot.margin = margin(t = 15,r = 20,b = 5,l = 20))+
    theme(panel.spacing.y = unit(.25,"lines"),panel.spacing.x = unit(1,"lines"))+
    
    
    labs(title = "Duration Magnitude at Mount Vesuvius Stays Small. Average Magnitude Never Tops 0.55 in 12 Years.",
        subtitle = str_wrap("Red lines show average monthly values by year and the shaded gray bands span the 25th to 75th percentiles. Monthly averages between 0.0 and 0.55 reflect microquakes rather than felt earthquakes.",
width =  148),
caption = "Source: #TidyTuesday25 | Week 19 | Source: Italian Istituto Nazionale di Geofisica e Vulcanologia (INGV) | By: @ETTS12.BSKY.SOCIAL")+
    
    theme(
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.title = element_text(face = "bold", size = 70, color = "gray15",  lineheight = .25, margin = margin(b = 3.5)),
        plot.subtitle = element_text(size = 50, color = "gray35", lineheight = .15, margin = margin(b = 3.5)),
        plot.caption = element_text(size = 25, color = "gray35", hjust = 0, margin = margin(t = 15.5)))+

    
    coord_cartesian(expand = TRUE,clip = "on")
   

    
canvas(
    width = 7.5 ,
    height = 10,
    units = "in",
    dpi = 600)    


save_ggplot(file =  "seismic_earthquake_activity.png",plot = last_plot(),
       width =8,height = 5, units = "in",dpi = 600)










aggregated_year_md <- vesuvius |> 
    ggplot(mapping = aes())
    
    group_by(year) |> 
    summarise(avg_duration_md = mean(duration_magnitude_md,na.rm = TRUE),
        total = n()) |> 
    mutate(pct_change = (total - lag(total))/lag(total)*100, 
           pct_change = replace_na(pct_change,0.15),
           weight = total* (pct_change/100),
           label = paste0(round(pct_change), "%"),
           status = if_else(pct_change >= 0,"pos","neg")) |> ungroup() |> filter(year >= 2014)
   

weighted_values_and_percent <- aggregated_year_md |> summarise(total_sum = sum(total),
                                                   weight_sum = sum(weight),
                                                   weight_average_percent = c(weight_sum/total_sum)*100)

                 
#add google fonts####
font_add_google(name = "Space Grotesk", family = "Space Grotesk")
#ENABLES TEXT YOU SELECT FROM GOOGLE FONTS
showtext_auto()


data_labels <- data_frame(labels = aggregated_year_md$pct_change[4:14]) |> drop_na()

aggregated_year_md |> 
    ggplot(mapping = aes(x = year, y = pct_change))+
   
    
    
     stat_smooth(geom = 'area', method = 'loess', span = 1/3, alpha = .65, fill = "#a07178")+
     
     stat_smooth(geom = 'line', method = 'loess', span = 1/3, alpha = 1, color = "#a07178",linewidth = 1.15,
                 lineend="round")+
         
     stat_smooth(geom = 'line', method = 'loess', span = 1/3, alpha = 1, color = "#fcfaf8",linewidth = .55,
                 lineend="round")+
   geom_segment(aes(x = year, xend = year, y = 0, yend = pct_change),color = "#a07178", size = .25, alpha =.45,
                 #arrow = arrow(length = unit(1.25, units = "mm"), type ="open", ends = "last"),
                show.legend = FALSE)+ 
    geom_point(mapping = aes(x = year,y = pct_change), size = 2.0, color = "#a07178", alpha = 1)+
    geom_point(mapping = aes(x = year,y = pct_change), size = 1.5, color = "#fcfaf8", alpha = 1)+
    geom_point(mapping = aes(x = year,y = pct_change), size = .75, color = "#a07178", alpha = 1)+
         
     
    
  
    
    geom_segment(mapping = aes(x = 2013,xend = 2025,y = 0,yend = 0),color = "#282828", size = .15, alpha = .75,
                 show.legend = FALSE)+
    
    
    
    
    #geom_segment(mapping = aes(x = 2019.5,xend = 2022,y = 5,yend = 5),color = "#282828", size = .15, alpha = .75,
                 #show.legend = FALSE)+
    
    
    annotate(geom = "text",x = 2020.75, y = 3.75,
                            label = str_wrap("Four Consective Years Where Seismic Activity Trended Downward.",
                                             width =35),
                                             lineheight =.30,
                                             family = "Space Grotesk",face ="bold", size = 6.25)+
   
    
    
    geom_shadowtext(aes(label = label,x = year, y = pct_change),
               color ="#a07178",label.size = NA, bg.color = "#FFFFFF",
               nudge_y =  if_else(aggregated_year_md$pct_change >= 0 , 1.65,-1.65), 
               fontface = "bold",family = "Space Grotesk", size = 5.75,
               show.legend = FALSE )+
    
    
    
   
    #geom_point(aes(color = status,size  = pct_change+.5), alpha = .75, shape = 19)+
    #geom_col(aes(fill = status, size = pct_change*5),position = "dodge")+
    
    
    #annotate(geom = "text",x = aggregated_year_md$year,y = aggregated_year_md$pct_change,label = data_labels)+

    scale_color_manual(values = c(pos = "#282828",neg ="#282828"))+
    scale_x_continuous(breaks =  seq(2014,2024,1))+
    scale_y_continuous(breaks = c(-20,0,20,40,60), labels = paste0(c(-20,0,20,40,60), "%"))+
    theme_void()+
    #theme(plot.margin = margin(t = 20))+
    theme(axis.title = element_blank())+
    theme(axis.text.x = element_text( size = 14.25,
                                     color = "#282C35",
                                     family = "Space Grotesk",
                                     vjust = .05))+
    
    theme(axis.ticks.x = element_line(size = .25, color =  "#282C35",linewidth = 1))+
    theme(axis.ticks.length  = unit(1.5, "points"),)+
    
    
    theme(axis.text.y = element_text(size = 14.25,
                                     color = "#282C35",
                                     margin = margin(l = 2,unit = "mm"),
                                     family = "Space Grotesk"))+
    
    labs(title = "Year-to-Year Percent Change in Seismic Activity From 2014 to 2024",
         subtitle = "The Average Change in Yearly Activity Over This 10-Year Period is 11.5%.")+
    theme(plot.title = element_text(family = "Space Grotesk",face ="bold",
                                    size = 32.5,hjust = .15,
                                    color = "#282C35",
                                    margin = margin(t = 3.25, unit = "mm")))+
    theme(plot.subtitle = element_text(family = "Space Grotesk",size = 23.5,lineheight = .45,hjust = .10),
                                    margin = margin(t = 3.25,l= 8, unit = "mm"))+
    
    theme(plot.margin = margin(b = 10))+
    theme(plot.background = element_rect(fill = "#fcfaf8", color = "#fcfaf8"))+
    coord_cartesian(clip = "off",expand = TRUE,ylim = c(-20,60))



ggsave(filename = "seismic_earthquake_activity.png",plot = last_plot(),
           width =7,height = 5,units = "in",dpi = 300)


agg_png(filename ="seismic_earthquake_activity.png",width = 7,height = 5,units = "in",res = 300,scaling = 1)
plot(last_plot())
invisible(dev.off())
