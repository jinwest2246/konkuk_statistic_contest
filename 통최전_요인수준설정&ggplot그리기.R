getwd()
setwd("C:/Users/user/OneDrive/Desktop/통계최강자전")
getwd()
data=read.csv("winequality-red.csv")
summary(data$volatile.acidity)
boxplot(data$volatile.acidity)
summary(data$alcohol)
boxplot(data$alcohol)

#요인/수준 범위 설정
a1v1 = data[data$volatile.acidity<0.35 & data$volatile.acidity>=0 & data$alcohol>=8.5 & data$alcohol<10, "quality"]
a2v1 = data[data$volatile.acidity<0.35 & data$volatile.acidity>=0 & data$alcohol>=10 & data$alcohol<11.5, "quality"]
a3v1 = data[data$volatile.acidity<0.35 & data$volatile.acidity>=0 & data$alcohol>=11.5 & data$alcohol<=13, "quality"]
a1v2 = data[data$volatile.acidity<0.65 & data$volatile.acidity>=0.35 & data$alcohol>=8.5 & data$alcohol<10, "quality"]
a2v2 = data[data$volatile.acidity<0.65 & data$volatile.acidity>=0.35 & data$alcohol>=10 & data$alcohol<11.5, "quality"]
a3v2 = data[data$volatile.acidity<0.65 & data$volatile.acidity>=0.35 & data$alcohol>=11.5 & data$alcohol<=13, "quality"]
a1v3 = data[data$volatile.acidity<=1 & data$volatile.acidity>=0.65 & data$alcohol>=8.5 & data$alcohol<10, "quality"]
a2v3 = data[data$volatile.acidity<=1 & data$volatile.acidity>=0.65 & data$alcohol>=10 & data$alcohol<11.5, "quality"]
a3v3 = data[data$volatile.acidity<=1 & data$volatile.acidity>=0.65 & data$alcohol>=11.5 & data$alcohol<=13, "quality"]
color = c("magenta","magenta","magenta","orange","orange","orange","yellow","yellow","yellow")
boxplot(a1v1,a2v1,a3v1,a1v2,a2v2,a3v2,a1v3,a2v3,a3v3,names=c("a1v1","a1v2","a1v3","a2v1","a2v2","a2v3","a3v1","a3v2","a3v3"),main="휘발산도와 알콜도수간 퀄리티의 상자그림",xlab="group",ylab="quality",col=color)

df11 = data.frame(Factor1="a1", Factor2="v1", Value=a1v1)
df12 = data.frame(Factor1="a1", Factor2="v2", Value=a1v2)
df13 = data.frame(Factor1="a1", Factor2="v3", Value=a1v3)
df21 = data.frame(Factor1="a2", Factor2="v1", Value=a2v1)
df22 = data.frame(Factor1="a2", Factor2="v2", Value=a2v2)
df23 = data.frame(Factor1="a2", Factor2="v3", Value=a2v3)
df31 = data.frame(Factor1="a3", Factor2="v1", Value=a3v1)
df32 = data.frame(Factor1="a3", Factor2="v2", Value=a3v2)
df33 = data.frame(Factor1="a3", Factor2="v3", Value=a3v3)
final_data = rbind(df11,df12,df13,df21,df22,df23,df31,df32,df33)
head(final_data)

#로그를 통한 분산 안정화
final_data$Value = log(final_data$Value)

#ggplot으로 평균 및 분산 길이 확인
library(ggplot2)
library(tidyverse)
ggg_data <- final_data %>%
  group_by(Factor1, Factor2) %>%
  summarise(
    mean_value = mean(Value),
    sd_value = sd(Value)
  ) %>%
  ungroup()
head(ggg_data)

#막대기 생성
ggplot(ggg_data, aes(x = interaction(Factor1, Factor2), y = mean_value)) +
  # 표준편차 오차 막대 추가 (평균 ± 표준편차)
  geom_errorbar(
    aes(ymin = mean_value - sd_value, ymax = mean_value + sd_value),
    width = 0.2, linewidth = 0.8, color = "gray50"
  ) +
  # 평균점 추가
  geom_point(size = 4, color = "royalblue"
  ) +
  # 레이블 및 디자인 설정
  labs(title = "그룹별 평균 및 표준편차 비교", x = "그룹 (Factor1.Factor2)", y = "평균 값"
  ) +
  theme_bw()

