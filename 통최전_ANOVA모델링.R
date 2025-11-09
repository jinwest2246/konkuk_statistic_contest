#샘플링 추출에 필요한 라이브러리 설치
install.packages("tidyverse")
library(tidyverse)

##10000회 반복하는 이원배치분산분석 모델

#10,000회 결과를 저장할 비어있는 데이터프레임 생성
# 각 요인과 상호작용의 F값, p-value를 저장할 열을 만듭니다.
results_df <- data.frame(
  iteration = 1:10000,
  F_factor1 = NA,
  F_factor2 = NA,
  p_value_factor1 = NA,
  p_value_factor2 = NA,
  p_value_interaction = NA)

for (i in 1:10000) {
  
  # (1) 데이터 샘플링: 각 그룹에서 42개씩 랜덤 추출
  ffinal_data <- final_data %>%
    group_by(Factor1, Factor2) %>%
    slice_sample(n = 42) %>%
    ungroup()
  
  # (2) 이원배치 분산분석 실행
  model <- aov(Value ~ Factor1 * Factor2, data = ffinal_data)
  
  # (3) p-value 추출
  # summary() 결과에서 F값, p-value 부분만 programmatically 추출합니다.
  p_values <- summary(model)[[1]][["Pr(>F)"]]
  F_values <- summary(model)[[1]][["F value"]]
  
  # (4) 결과 저장: i번째 행에 p-value 값들을 저장
  results_df$F_factor1[i] <- F_values[1]
  results_df$F_factor2[i] <- F_values[2]
  results_df$p_value_factor1[i] <- p_values[1]
  results_df$p_value_factor2[i] <- p_values[2]
  results_df$p_value_interaction[i] <- p_values[3] }

# 5. 최종 결과 확인
print(model)
summary(model)
head(results_df)
summary(results_df)
boxplot(p_value_interaction)
#----------------------------------
#[데이터 시각화]

##1. F값 분포 확인
hist(results_df$F_factor1, main = "F_value_al Distribution (10000 reps)")
hist(results_df$F_factor2, main = "F_value_va Distribution (10000 reps)")

##2. 상호작용 효과의 p-value 분포 시각화(세부적인 히스토그램)
ggplot(results_df, aes(x = p_value_interaction)) +
  geom_histogram(
    binwidth = 0.02,     # 막대기 폭 설정
    fill = "skyblue",
    color = "black",
    alpha = 0.8          # 투명도
  ) +
  # 유의수준 0.05 기준선 추가
  geom_vline(
    xintercept = 0.05,
    color = "red",
    linetype = "dashed", # 점선 형태
    linewidth = 1
  ) +
  labs(
    title = "Interaction의 p-value 분포",
    subtitle = "10,000회 시뮬레이션 결과",
    x = "P-value",
    y = "빈도(Frequency)"
  ) +
  theme_minimal()

##Factor1(alcohol) p-value분포
ggplot(results_df, aes(x = p_value_factor1)) +
  geom_histogram(
    binwidth = 0.02,     # 막대기 폭 설정
    fill = "skyblue",
    color = "black",
    alpha = 0.8          # 투명도
  ) +
  # 유의수준 0.05 기준선 추가
  geom_vline(
    xintercept = 0.05,
    color = "red",
    linetype = "dashed", # 점선 형태
    linewidth = 1
  ) +
  labs(
    title = "alcohol의 p-value 분포",
    subtitle = "10,000회 시뮬레이션 결과",
    x = "P-value",
    y = "빈도(Frequency)"
  ) +
  theme_minimal()

##Factor2(volatile acidity) p-value분포
ggplot(results_df, aes(x = p_value_factor2)) +
  geom_histogram(
    binwidth = 0.02,     # 막대기 폭 설정
    fill = "skyblue",
    color = "black",
    alpha = 0.8          # 투명도
  ) +
  # 유의수준 0.05 기준선 추가
  geom_vline(
    xintercept = 0.05,
    color = "red",
    linetype = "dashed", # 점선 형태
    linewidth = 1
  ) +
  labs(
    title = "volatile acidity의 p-value 분포",
    subtitle = "10,000회 시뮬레이션 결과",
    x = "P-value",
    y = "빈도(Frequency)"
  ) +
  theme_minimal()

##3. 통계적 유의성 비율(검정력) 비교
# (1) 비교를 위해 데이터를 '긴 형식'으로 변환
results_long <- results_df %>%
  select(-iteration) %>% # 반복 횟수 열 제외
  pivot_longer(
    cols = everything(), # 모든 열을 대상으로
    names_to = "effect_type",
    values_to = "p_value"
  )

# (2) 각 효과별로 유의한(p < 0.05) 비율 계산
power_summary <- results_long %>%
  group_by(effect_type) %>%
  summarise(
    significant_rate = mean(p_value < 0.05, na.rm = TRUE)
  )

# (3) 막대 그래프 생성
ggplot(power_summary, aes(x = effect_type, y = significant_rate, fill = effect_type)) +
  geom_col() + # geom_bar(stat="identity")와 동일
  # 막대 위에 비율(%) 텍스트 추가
  geom_text(
    aes(label = scales::percent(significant_rate, accuracy = 0.1)),
    vjust = -0.5 # 막대 위로 살짝 띄우기
  ) +
  scale_y_continuous(labels = scales::percent) + # y축을 %로 표시
  labs(
    title = "각 효과별 검정력 비교 (P < 0.05 비율)",
    x = "효과 종류",
    y = "유의하게 나온 비율"
  ) +
  theme_minimal()


#22.3% , 22.2% ,  21.9% , 20.9% , 21.9%