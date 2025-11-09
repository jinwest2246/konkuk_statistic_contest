library(ggplot2)
plot_data_va = data.frame(x=data$volatile.acidity , y=data$quality)
plot_data_al = data.frame(x=data$alcohol , y=data$quality)

par(mfrow=c(1,2))
ggplot(plot_data_va , aes(x=x,y=y)) +
  geom_point(color = "magenta", size = 0.6) +
  scale_y_continuous(breaks = seq(0, 8, by = 1)) +
  geom_smooth(color = "green") + 
  labs(title = "휘발산도에 따른 퀄리티 산점도", x="휘발산도", y="퀄리티")

ggplot(plot_data_al , aes(x=x,y=y)) +
  geom_point(color = "blue", size = 0.6) +
  scale_y_continuous(breaks = seq(0, 8, by = 1)) +
  geom_smooth(color = "green") + 
  labs(title = "알코올 도수에 따른 퀄리티 산점도", x="알코올", y="퀄리티")

#피어슨의 상관분석
cor.test(data$volatile.acidity,data$quality)
cor.test(data$alcohol,data$quality)

#-------------------------------------------------
##회귀분석
a_data = subset(data, alcohol>=8.5 & alcohol<=13)
v_data = subset(data, volatile.acidity>=0 & volatile.acidity<=1)

al_model <- lm(quality ~ alcohol, data = a_data)
va_model <- lm(quality ~ volatile.acidity, data=v_data)


summary(al_model)
summary(va_model)

library(ggplot2)

# ggplot으로 알코올 산점도와 회귀직선 그리기
ggplot(a_data, aes(x = alcohol, y = quality)) +
  geom_point(alpha = 0.5) +  # 점이 많으므로 투명도(alpha) 조절
  geom_smooth(method = "lm", se = FALSE, color = "blue") +  # lm 방법으로 회귀선 추가, se=TRUE는 신뢰구간 표시
  labs(
    title = "알코올 도수에 따른 와인 품질의 회귀 분석",
    x = "Alcohol",
    y = "Quality"
  ) +
  theme_minimal() # 깔끔한 테마 적용

# ggplot으로 휘발산도 산점도와 회귀직선 그리기
ggplot(v_data, aes(x = volatile.acidity, y = quality)) +
  geom_point(alpha = 0.5) +  # 점이 많으므로 투명도(alpha) 조절
  geom_smooth(method = "lm", se = TRUE, color = "magenta") +  # lm 방법으로 회귀선 추가, se=TRUE는 신뢰구간 표시
  labs(
    title = "휘발성 산도도에 따른 와인 품질의 회귀 분석",
    x = "Volatile_acidity",
    y = "Quality"
  ) +
  theme_minimal() # 깔끔한 테마 적용

#-------------------
#또다른회귀분석코드
library(dplyr)
dfv = data.frame(data$volatile.acidity,data$quality)
dfa = data.frame(data$alcohol,data$quality)

dfv_filtered <- dfv %>%
  filter(data.volatile.acidity >= 0 & data.volatile.acidity <= 1)
summary(dfv_filtered)
dfa_filtered <- dfa %>%
  filter(data.alcohol >= 8.5 & data.alcohol <= 13)
summary(dfa_filtered)

va_lm = lm(data.quality ~ data.volatile.acidity, data=dfv_filtered)
al_lm = lm(data.quality ~ data.alcohol, data=dfa_filtered)

summary(va_lm)
summary(al_lm)
