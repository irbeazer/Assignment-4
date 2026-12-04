source('load_data.R')

library(tidyverse)

var_label(demo)

ggplot(demo, aes(RIAGENDR, RIDAGEYR)) +
  geom_violin()

var_label(supp)

ggplot(supp, aes(DSDCOUNT, DSQTPOTA)) +
  geom_point()

demo2 <- demo %>%
  select(SEQN, RIAGENDR, RIDAGEYR, RIDRETH1, DMDEDUC2, DMDMARTZ,
         INDFMPIR)

supp2 <- supp %>%
  select(SEQN, DSDCOUNT, DSQTPOTA)

dat <- left_join(supp2, demo2)

xvar <- 'DMDMARTZ'
yvar <- 'DSDCOUNT'

fill <- 'RIAGENDR'

ggplot(dat, aes(x = .data[[xvar]], .data[[yvar]] 
                )) +
  stat_summary(geom = 'point', fun = function(x) mean(x, na.rm = TRUE),
               position = position_dodge2()) +
  # stat_summary(geom = 'text', fun = function(x) mean(x, na.rm = TRUE),
  #              aes(label = round(after_stat(y), 2)),
  #              vjust = -0.8,
  #              position = position_dodge(width = 1)
  #              ) +
  stat_summary(geom = 'errorbar', fun.data = mean_cl_normal,
               color = 'red', width = 0.2,
               position = position_dodge(width = .8))+
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

kggplot(dat, aes(RIAGENDR, DSDCOUNT)) +
  geom_bar(stat = 'sum')

by(dat$DSDCOUNT, dat$RIAGENDR, function(x) sum(x, na.rm = TRUE))

ggplot(dat, aes(DMDMARTZ)) +
  geom_bar()



