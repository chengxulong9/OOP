#install.packages("tidyverse")
library(tidyverse)
library(ggsci)

df <- tribble(
  ~Year, ~Global, ~`Low- and lower-middle-income country`, ~`Upper-middle- and high-income country`,
  2013, 32.65549, 40.83894, 30.25501,
  2014, 32.07021, 39.70786, 29.82983,
  2015, 32.18746, 40.99883, 29.60279,
  2016, 32.12927, 41.61218, 29.34761,
  2017, 31.81635, 41.21240, 29.06018,
  2018, 31.71608, 41.15964, 28.94597,
  2019, 31.32155, 41.17727, 28.43053,
  2020, 29.61044, 39.64264, 26.66766,
  2021, 29.11031, 38.74809, 26.28323,
  2022, 29.73897, 38.58307, 27.14470
)

df_long <- df %>%
  pivot_longer(
    cols = -Year,
    names_to = "Group",
    values_to = "Percent"
  )

rate_df <- tribble(
  ~Group, ~Year, ~Percent, ~label,
  "Low- and lower-middle-income country", 2022, 38.58307, "-0.60%",
  "Global",                               2022, 29.73897, "-1.10%",
  "Upper-middle- and high-income country",2022, 27.14470, "-1.26%"
)

ggplot(df_long, aes(x = Year, y = Percent, color = Group)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.8) +
 
  geom_text(
    data = rate_df,
    aes(label = label),
    hjust = -0.15,
    size = 4,
    show.legend = FALSE
  ) +
  
scale_color_manual(
  values = c(
    "Low- and lower-middle-income country"  = "#4DBBD5FF",  # 红
    "Global"                                = "#00A087FF",  # 绿
    "Upper-middle- and high-income country" = "#3C5488FF"   # 蓝
  )
) + 

  scale_y_continuous(
    limits = c(0, 45),
    breaks = seq(0, 45, 5),
    expand = c(0, 0)
  )+

scale_x_continuous(
  breaks = seq(2013, 2022, 1),
  expand = expansion(mult = c(0.02, 0.12))
) +
  
  labs(
    x = NULL,
    y = "Percent (%)",
    color = NULL
  ) +
  
theme_classic(base_size = 13) +
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 11),
    axis.text = element_text(color = "black"),
    axis.title.y = element_text(margin = margin(r = 8))
  )
ggsave(
  filename = "D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/decline.png",
  width = 8,
  height = 5,
  dpi = 300
)



##############
library(readxl)
forest1<-read_xlsx("D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/forest data.xlsx")
names(forest1)
library(dplyr)
library(stringr)
forest1 <- forest1 %>%
  mutate(
    full_lower=str_extract(`full_95%CI`,"(?<=\\().*(?=,)"),
    full_upper=str_extract(`full_95%CI`,"(?<=,).*(?=\\))"),
    low_lower=str_extract(`low_95%CI`,"(?<=\\().*(?=,)"),
    low_upper=str_extract(`low_95%CI`,"(?<=,).*(?=\\))"),
    high_lower=str_extract(`high_95%CI`,"(?<=\\().*(?=,)"),
    high_upper=str_extract(`high_95%CI`,"(?<=,).*(?=\\))")
  )
str(forest1)
var<-c("full_beta","full_lower","full_upper",
       "low_beta","low_lower","low_upper",
       "high_beta","high_lower","high_upper")
for (i in var) {
  forest1[[i]]<-as.numeric(forest1[[i]])
}
forest1$full<-sprintf("%0.3f (%0.3f, %0.3f)",
                      forest1$full_beta,forest1$full_lower,forest1$full_upper)
forest1$low<-sprintf("%0.3f (%0.3f, %0.3f)",
                     forest1$low_beta,forest1$low_lower,forest1$low_upper)
forest1$high<-sprintf("%0.3f (%0.3f, %0.3f)",
                      forest1$high_beta,forest1$high_lower,forest1$high_upper)
forest1<-forest1[,c("...1","full","low","high",
                    "full_beta","full_lower","full_upper",
                    "low_beta","low_lower","low_upper",
                    "high_beta","high_lower","high_upper")]
var<-c("full","low","high")
for (i in var) {
  forest1[[i]]<-ifelse(forest1[[i]]=="NA (NA, NA)"," ",forest1[[i]])
  forest1[[i]]<-ifelse(forest1$...1=="unfavorable","Ref.",forest1[[i]])
}
var<-c("full_beta","full_lower","full_upper",
       "low_beta","low_lower","low_upper",
       "high_beta","high_lower","high_upper")
for (i in var) {
  forest1[[i]]<-ifelse(forest1$...1=="unfavorable",0,forest1[[i]])
}
forest1$"  "<-paste(rep("",80), collapse = " ")
forest1$"   "<-paste(rep("",80), collapse = " ")
forest1$"    "<-paste(rep("",80), collapse = " ")
names(forest1)
forest1<-forest1[,c("...1","full","  ","low","   ","high","    ",
                    "full_beta","full_lower","full_upper",
                    "low_beta","low_lower","low_upper",
                    "high_beta","high_lower","high_upper")]
colnames(forest1)<-c("Subgroup","Full sample","  ","Low- and lower-middle-\n   income countries","   ",
                     "Upper-middle- and high-\n   income countries","    ",
                     "full_beta","full_lower","full_upper",
                     "low_beta","low_lower","low_upper",
                     "high_beta","high_lower","high_upper")
forest1$Subgroup<-ifelse(forest1$Subgroup=="unfavorable","    unfavorable",ifelse(
  forest1$Subgroup=="intermediate","    intermediate",ifelse(
    forest1$Subgroup=="favorable","    favorable",forest1$Subgroup
  )
))

library(forestploter)
library(grid)
#install.packages("extrafont")
library(extrafont)
library(ggplot2)
tm <- forest_theme(base_size = 15,
                   ci_lwd=3,
                   base_family = "Times New Roman",
                   row_space = 0.8,   
                   col_widths = c(3, 2, 2, 2, 2, 2, 2),
                   axis_lwd = 10) 
p_1<-forest(forest1[,c(1:7)],
           est = list(forest1$full_beta,forest1$low_beta,forest1$high_beta),       
           lower = list(forest1$full_lower,forest1$low_lower,forest1$high_lower),     
           upper = list(forest1$full_upper,forest1$low_upper,forest1$high_upper),  
           ci_column =c(3,5,7),
           sizes = 0.7,
           ref_line = 0,
           xlim = c(-0.45,0.2),
           ticks_at = c(-0.4,-0.2,0,0.2),
           theme=tm,
           lineheight=unit(10,'mm')
)
p_1<-edit_plot(p_1,row = c(1,5,9,13,17,21), gp = gpar(fontface="bold",col="#696969"))
p_1<-edit_plot(p_1, row = 1:24, which="background",
              gp=gpar(fill="white"))
p_1<-edit_plot(p_1, row = 2:4,col = c(3,5,7),  which = "ci",
              gp=gpar(col="#DA7D6E"))
p_1<-edit_plot(p_1, row = 6:8, col =c(3,5,7), which = "ci",
              gp=gpar(col="#00A087FF"))
p_1<-edit_plot(p_1, row = 10:12, col =c(3,5,7), which = "ci",
              gp=gpar(col="#6A3D9A"))
p_1<-edit_plot(p_1, row = 14:16, col =c(3,5,7), which = "ci",
              gp=gpar(col="#B9BB46"))
p_1<-edit_plot(p_1, row = 18:20, col =c(3,5,7), which = "ci",
              gp=gpar(col="#4DBBD5FF"))
p_1<-edit_plot(p_1, row = 22:24, col =c(3,5,7), which = "ci",
               gp=gpar(col="#3C5488FF"))
p_1<-edit_plot(p_1, row = 2:4, col =c(1,2,4,6),gp=gpar(col="#DA7D6E",fontface="bold"))
p_1<-edit_plot(p_1, row = 6:8, col =c(1,2,4,6),gp=gpar(col="#00A087FF",fontface="bold"))
p_1<-edit_plot(p_1, row = 10:12, col =c(1,2,4,6),gp=gpar(col="#6A3D9A",fontface="bold"))
p_1<-edit_plot(p_1, row = 14:16, col =c(1,2,4,6),gp=gpar(col="#B9BB46",fontface="bold"))
p_1<-edit_plot(p_1, row = 18:20, col =c(1,2,4,6),gp=gpar(col="#4DBBD5FF",fontface="bold"))
p_1<-edit_plot(p_1, row = 22:24, col =c(1,2,4,6),gp=gpar(col="#3C5488FF",fontface="bold"))
p_1<-edit_plot(p_1, row = c(1,5,9,13,17,21), which="background",
              gp=gpar(fill="#ebebe9"))
p_1<-edit_plot(p_1, col = c(2,4,6), which = "text",part = "body",
              hjust = unit(0.4, "npc"),
              x = unit(0.5, "npc"))
p_1<-edit_plot(p_1, col = 2, which = "text",part = "header",
              hjust = unit(0.5, "npc"),
              x = unit(0.6, "npc"))
p_1<-add_text(p_1,text = "A",row = 0,col = c(2,3),part = "header",just = "center",
             padding=unit(10,"mm"),
             gp = gpar(fontface="bold",fontfamily = "Times New Roman",
                       fontsize=15))
p_1<-add_text(p_1,text = "B",row = 0,col = c(4,5),part = "header",just = "center",
              padding=unit(10,"mm"),
              gp = gpar(fontface="bold",fontfamily = "Times New Roman",
                        fontsize=15))
p_1<-add_text(p_1,text = "C",row = 0,col = c(6,7),part = "header",just = "center",
              padding=unit(10,"mm"),
              gp = gpar(fontface="bold",fontfamily = "Times New Roman",
                        fontsize=15))
png("D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/forest figure.png", width = 5000, height = 1610, res = 200) 
print(p_1)
dev.off()

####################
library(ggpubr)
library(ggrepel)

data <- read.csv("D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/EWAS_result_bayes_sig3_FQY.csv",
                 stringsAsFactors = FALSE)

data$Domain <- factor(data$Domain,
                      levels = c("Health system","Infectious disease","NCD","Nutrition",
                                 "Health behaviour","Evironment"))
data <- data[order(data$Domain),]

data$label1 <- as.character(data$label1)

data$label1 <- iconv(data$label1, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "-")

unique(data$label1)

library(ggplot2)
library(ggpubr)
library(ggrepel)
p1 <- ggplot(data, aes(x = Domain, y = post_prob)) +
  geom_hline(yintercept = 0.975, linetype = 2, col = "#696969", linewidth = 0.8) +
  geom_label_repel(aes(label = label1), box.padding = 0.6,
                   point.padding = 0.5,
                   min.segment.length = 0.2,
                   segment.color = NA,
                   size = 5.1,
                   force = 8,
                   max.iter = 8000,
                   max.overlaps = Inf,
                   data = data,
                   family = "Times New Roman",
                   fill = scales::alpha("white", 0.7))+ 
  geom_jitter(aes(color = Domain), size = 3.2, width = 0.152) +
  theme_pubclean() +
  theme(
    axis.title.x = element_blank(),
    axis.title.y = element_text(family = "Times New Roman", size = 18, face = "bold"),
    axis.line = element_line(),
    axis.text.x = element_text(angle = 35, vjust = 0.9, hjust = 0.95,
                               size = 16, family = "Times New Roman", face = "bold"),
    axis.text.y = element_text(size = 16, family = "Times New Roman"),
    legend.position = c(0.9, 0.45),
    legend.title = element_blank(),
    legend.text = element_text(family = "Times New Roman", size = 12, face = "bold"),
    plot.title = element_text(family = "Times New Roman", size = 18, face = "bold"),
    plot.title.position = "plot"
  ) +
  guides(color = guide_legend(
    override.aes = list(shape = 15, size = 6)
  )) +
  labs(title = "Panel A") +
  ylab("Posterior probability") +
  scale_y_continuous(limits = c(0.97, 1.002), expand = c(0, 0)) +
  scale_color_manual(values = c("#DA7D6E", "#00A087FF", "#6A3D9A", "#B9BB46", "#4DBBD5FF", "#3C5488FF")) 
  
ggsave("D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/scatter.png", plot = p1, width = 17, height = 12, dpi = 300, type = "cairo-png")

write.csv(data,file = "data.csv")


########
#install.packages("readxl")
library(readxl)
names(data)
data$P1<-ifelse(data$coef_mean>0,"detrimental effect",ifelse(
  data$coef_mean<0,"protective effect",NA
))
data1<-subset(data,Domain %in% c("Infectious disease", "NCD","Health behaviour"))
table(data1$Short_Label)
#data1$Short_Label<-ifelse(data1$Short_Label=="Spirits consumption per capita (litres, 15+)",
#                          "Spirits consumption per capita (litres, aged 15+)",ifelse(
#                            data1$Short_Label=="Beer consumption per capita (litres, 15+)",
#                            "Beer consumption per capita (litres, aged 15+)",data1$Short_Label
#                          ))
data2<-subset(data,Domain %in% c("Health system","Nutrition","Evironment"))
#data2$Short_Label<-ifelse(data2$Short_Label=="Thinness in children and adolescents (BMI<-2 SD) (%)",
#                          "Thinness among children (BMI<-2 SD) (%)",data2$Short_Label)
rank1<-read_xlsx("D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/rank.xlsx",sheet = "Sheet2")
rank2<-read_xlsx("D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/rank.xlsx",sheet = "Sheet3")

#data1$Short_Label <- iconv(data1$Short_Label, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
#rank1$Short_Label <- iconv(rank1$Short_Label, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")

data1<-data1%>%
  mutate(Short_Label=factor(Short_Label,levels=rank1$Short_Label))
data2<-data2%>%
  mutate(Short_Label=factor(Short_Label,levels=rank2$Short_Label))



############legend
library(aplot)
library(ggfun)
library(ggpubr)
table(data$Domain)
data$a<-" "
legend1<-ggplot(data,aes(a,Short_Label,fill=Domain))+
  geom_tile() + 
  scale_y_discrete(position="left") +
  theme_minimal()+xlab(NULL) + ylab(NULL) +
  labs(fill = "Domain")+
  scale_fill_manual(values = c("#DA7D6E","#00A087FF","#6A3D9A", "#B9BB46","#4DBBD5FF","#3C5488FF"))+
  theme(axis.text.y = element_text(size = 10,family="Arial",face = "bold"),
        legend.title = element_blank())
legend <- get_legend(legend1)
legend_domain <- as_ggplot(legend)

ggsave("legend.png", legend_domain, width = 3, height = 3, dpi = 300)

table(data1$Short_Label)

data1$Short_Label <- as.character(data1$Short_Label)
data1 <- data1[data1$Short_Label %in% rank1$Short_Label, ]
data1$Short_Label <- factor(data1$Short_Label, levels = rev(rank1$Short_Label))

library(scales)
max(data1$ci_upper)
center_sqrt_trans <- trans_new(
  name = "center_sqrt",
  transform = function(x) sign(x) * sqrt(abs(x)),
  inverse = function(x) sign(x) * (x^2)
)
p2<-ggplot(data=data1,aes(x=Short_Label, y=coef_mean, color=P1))+
  scale_color_manual(values = c("#AA3849","#396F9C"))+
  geom_point(aes(x=Short_Label, y=coef_mean, color=P1),size=2)+
  scale_alpha_manual(values = c(.25,1))+
  geom_errorbar(aes(x=Short_Label,ymin=ci_lower,ymax=ci_upper),
                width=0.01,
                size=1)+
  coord_flip()+
  ylab("Coefficient")+
  xlab("")+
  theme(panel.background = element_blank(),
        panel.grid = element_blank(),         
        axis.text.x = element_text(size = 12,face="bold", family = "Times New Roman"),
        axis.title.x = element_text(size = 15,face="bold", family = "Times New Roman"),
        axis.text.y = element_blank(),
        axis.title.y = element_blank(),
        axis.line = element_line(),
        legend.position = "none")+
  scale_y_continuous(
    trans = center_sqrt_trans,
    breaks = c(-1, -0.5, 0, 0.5, 1),   
    labels = c("-1", "-0.5", "0", "0.5", "1"),
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  expand_limits(y = c(-1, 1))+ 
  geom_hline(yintercept = 0, linetype="dotdash", col="gray")
data1$a<-" "
table(data1$Domain)

Type_A <-ggplot(data1,aes(a,Short_Label,fill=Domain))+
  geom_tile() + 
  scale_y_discrete(position="left") +
  theme_minimal()+xlab(NULL) + ylab(NULL) +
  labs(fill = "Category",title = "Panel B")+
  scale_fill_manual(values = c("#4DBBD5FF","#00A087FF","#6A3D9A"))+
  theme(axis.text.y = element_text(size = 12,family="Times New Roman",face = "bold"),
        legend.position = "none",
        plot.title = element_text(family="Times New Roman",size = 17,face = "bold"),
        plot.title.position = "plot")

pp2<-insert_left(p2,Type_A,width = 0.04)
ggsave("D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/errorplot1.png", pp2, width = 8, height = 10, dpi = 300)

######error plot2
data2$Short_Label <- as.character(data2$Short_Label)
data2 <- data2[!is.na(data2$Short_Label), ]
data2$Short_Label <- factor(data2$Short_Label, levels = rev(rank2$Short_Label))

p3<-ggplot(data=data2,aes(x=Short_Label, y=coef_mean, color=P1))+
  scale_color_manual(values = c("#AA3849","#396F9C"))+
  geom_point(aes(x=Short_Label, y=coef_mean, color=P1),size=2)+
  scale_alpha_manual(values = c(.25,1))+
  geom_errorbar(aes(x=Short_Label,ymin=ci_lower,ymax=ci_upper),
                width=0.01,
                size=1)+
  coord_flip()+
  ylab("Coefficient")+
  xlab("")+
  theme(panel.background = element_blank(),
        panel.grid = element_blank(),         
        axis.text.x = element_text(size = 12,face="bold", family = "Times New Roman"),
        axis.title.x = element_text(size = 15,face="bold", family = "Times New Roman"),
        axis.text.y = element_blank(),
        axis.title.y = element_blank(),
        axis.line = element_line(),
        legend.position = "none",)+
  scale_y_continuous(trans = center_sqrt_trans)+
  geom_hline(yintercept = 0, linetype="dotdash", col="gray")
data2$a<-" "
table(data2$Domain)

Type_B <-ggplot(data2,aes(a,Short_Label,fill=Domain))+
  geom_tile() + 
  scale_y_discrete(position="left") +
  theme_minimal()+xlab(NULL) + ylab(NULL) +
  labs(fill = "Category",title = " ")+
  scale_fill_manual(values = c("#3C5488FF","#DA7D6E","#B9BB46"))+
  theme(axis.text.y = element_text(size = 12,family="Times New Roman",face = "bold"),
        legend.position = "none",
        plot.title = element_text(family="Times New Roman",size = 17,face = "bold"),
        plot.title.position = "plot")

pp3<-insert_left(p3,Type_B,width = 0.04)
ggsave("D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/errorplot2.png", pp3, width = 8, height = 10, dpi = 300)


#####
#install.packages("magick")
library(magick)
img1 <- image_read("D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/scatter.png")
img2 <- image_read("D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/errorplot1.png")
img3 <- image_read("D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/errorplot2.png")
img1 <- image_scale(img1, "1830x") 
img2 <- image_scale(img2, "915x")
img3 <- image_scale(img3, "915x")
bottom <- image_append(c(img2, img3))  
final <- image_append(c(img1, bottom), stack = TRUE)
image_write(final, "D:/OneDrive - King's College London/Shanquan/EWAS/260112-/figure/Figure 2.jpg", format = "jpg")
image_write(final, "Figure 2.pdf",format = "pdf")
getwd()