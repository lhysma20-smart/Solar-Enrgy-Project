###############################################
# 0. 패키지 로드 & 기본 설정
###############################################
#install.packages(c("tidyverse", "lubridate", "corrplot", "stringr"))  # 한 번만 설치
library(tidyverse)
library(lubridate)
library(corrplot)
library(stringr)

setwd("C:/RWorks")   # 필요 시 수정

###############################################
# 1. 데이터 불러오기 & 기본 전처리
###############################################
power <- read_csv("power.csv")

glimpse(power)

# 날짜/시간, 파생 변수 생성
power <- power %>%
  mutate(
    pow_datetime = ymd_hms(paste(pow_date, pow_time)),
    date   = as_date(pow_datetime),
    hour   = hour(pow_datetime),
    month  = month(pow_datetime),
    season = case_when(
      month %in% c(12, 1, 2) ~ "Winter",
      month %in% c(3, 4, 5) ~ "Spring",
      month %in% c(6, 7, 8) ~ "Summer",
      month %in% c(9, 10, 11) ~ "Fall"
    )
  ) %>%
  arrange(pow_datetime)

###############################################
# 2. 기초통계량 / EDA
###############################################

# (2-1) pow_acp 기초통계량
summary(power$pow_acp)
sd(power$pow_acp, na.rm = TRUE)

# (2-2) 주요 수치 변수 기초통계량
numeric_cols_raw <- power %>%
  select(
    pow_dcv, pow_dca, pow_dcp,
    pow_acvr, pow_acvs, pow_acvt,
    pow_acar, pow_acas, pow_acat,
    pow_acp, pow_pf, pow_freq
  )

summary(numeric_cols_raw)

# (2-3) pow_acp 분포 히스토그램
ggplot(power, aes(x = pow_acp)) +
  geom_histogram(bins = 50, fill = "grey70") +
  labs(
    title = "AC 전력(pow_acp) 분포 (정제 전)",
    x = "pow_acp (W 가정)",
    y = "count"
  ) +
  theme_minimal()

# (2-4) 시간에 따른 pow_acp 변화 (정제 전)
ggplot(power, aes(x = pow_datetime, y = pow_acp)) +
  geom_line(alpha = 0.4) +
  labs(
    title = "정제 전 pow_acp 시간별 변화",
    x = "시간",
    y = "pow_acp (W 가정)"
  ) +
  theme_minimal()

###############################################
# 3. 데이터 정제 (오류/이상치 플래깅 후 제거)
###############################################

# 3-1. 기준 통계 계산: '정상적인 주간 데이터' 기준
day_stats <- power %>%
  filter(hour >= 5, hour <= 18, pow_acp > 0) %>%  # 태양광 발전 가능 시간대
  arrange(pow_datetime) %>%
  mutate(diff_acp = abs(pow_acp - lag(pow_acp))) %>%
  summarise(
    q99_power = quantile(pow_acp, 0.99, na.rm = TRUE),   # pow_acp 상위 1%
    q99_diff  = quantile(diff_acp, 0.99, na.rm = TRUE)   # 변화량 상위 1%
  )

upper_physical  <- as.numeric(day_stats$q99_power) * 1.2  # 20% 여유 버퍼
spike_threshold <- as.numeric(day_stats$q99_diff)

upper_physical
spike_threshold

# 3-2. 규칙 기반 오류 플래그 생성
power_flagged <- power %>%
  arrange(pow_datetime) %>%
  mutate(
    # 규칙 1: 음수 또는 NA 전력
    r1_negative_or_na = is.na(pow_acp) | pow_acp < 0,
    
    # 규칙 2: 야간인데 전력이 큰 경우 (5시 이전, 18시 이후에 pow_acp > 50W)
    r2_night_power = (hour < 5 | hour > 18) & pow_acp > 50,
    
    # 규칙 3: 시스템 물리 한계 초과
    r3_too_high = pow_acp > upper_physical,
    
    # 규칙 4: 바로 이전 시점 대비 비정상적으로 큰 스파이크
    r4_spike = abs(pow_acp - lag(pow_acp)) > spike_threshold,
    
    # 규칙 5: 전력이 큰데 상전류가 0 (센서/통신 오류 의심)
    r5_no_current =
      pow_acp > 500 &
      (coalesce(pow_acar, 0) +
         coalesce(pow_acas, 0) +
         coalesce(pow_acat, 0)) == 0
  ) %>%
  mutate(
    # 통합 오류 플래그
    is_error = r1_negative_or_na | r2_night_power |
      r3_too_high | r4_spike | r5_no_current,
    
    # 오류 사유 문자열
    error_reason = paste(
      ifelse(r1_negative_or_na, "neg_or_na", ""),
      ifelse(r2_night_power,    "night_power", ""),
      ifelse(r3_too_high,       "too_high", ""),
      ifelse(r4_spike,          "spike", ""),
      ifelse(r5_no_current,     "no_current", ""),
      sep = ";"
    ),
    error_reason = str_replace_all(error_reason, "^;+|;+$", ""),
    error_reason = str_replace_all(error_reason, ";{2,}", ";")
  )

# 3-3. 정제 결과 요약
table(power_flagged$is_error)
colSums(select(power_flagged, starts_with("r")))

# 오류 데이터만 별도로 확인 (필요시)
power_errors <- power_flagged %>% filter(is_error)
head(power_errors)

# 3-4. 정제된 데이터셋
power_clean <- power_flagged %>% filter(!is_error)

# 3-5. 정제 전/후 비교 그래프
ggplot() +
  geom_line(data = power, aes(x = pow_datetime, y = pow_acp),
            alpha = 0.3) +
  geom_line(data = power_clean, aes(x = pow_datetime, y = pow_acp),
            color = "blue", alpha = 0.7) +
  labs(
    title = "pow_acp 정제 전/후 비교",
    x = "시간",
    y = "pow_acp (W)"
  ) +
  theme_minimal()

###############################################
# 4. 상관분석 (Correlation)
###############################################

numeric_cols_clean <- power_clean %>%
  select(
    pow_dcv, pow_dca, pow_dcp,
    pow_acvr, pow_acvs, pow_acvt,
    pow_acar, pow_acas, pow_acat,
    pow_acp, pow_pf, pow_freq
  )

cor_mat <- cor(numeric_cols_clean, use = "complete.obs")
round(cor_mat, 3)

# 상관행렬 시각화
corrplot(
  cor_mat,
  method      = "color",
  type        = "full",
  addCoef.col = "black",
  number.cex  = .7,
  tl.col      = "black",
  tl.srt      = 45,
  col         = colorRampPalette(c("blue", "white", "red"))(200)
)

# 예시 산점도: DC 전력 vs AC 전력
ggplot(power_clean, aes(x = pow_dcp, y = pow_acp)) +
  geom_point(alpha = 0.3) +
  labs(
    title = "DC 전력(pow_dcp) vs AC 전력(pow_acp) (정제 후)",
    x = "pow_dcp",
    y = "pow_acp"
  ) +
  theme_minimal()

###############################################
# 5. 그래프: 시계열 / 일·월 / 시간대 / 계절 · 월별 패턴
###############################################

## 5-1) 일별 평균 pow_acp (정제 데이터)
daily_mean_power <- power_clean %>%
  group_by(date) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE))

ggplot(daily_mean_power, aes(x = date, y = mean_acp)) +
  geom_line(color = "blue", size = 0.8) +
  labs(
    title = "일별 평균 발전량 (pow_acp 기준, 정제 후)",
    x = "날짜",
    y = "평균 pow_acp (W)"
  ) +
  theme_minimal()

## 5-2) 월별 평균 pow_acp
monthly_mean_power <- power_clean %>%
  mutate(month_floor = floor_date(date, "month")) %>%
  group_by(month_floor) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE))

ggplot(monthly_mean_power, aes(x = month_floor, y = mean_acp)) +
  geom_line(color = "blue", size = 1) +
  geom_point(size = 2) +
  labs(
    title = "월별 평균 발전량 (pow_acp 기준, 정제 후)",
    x = "월",
    y = "평균 pow_acp (W)"
  ) +
  theme_minimal()

## 5-3) 시간대별 평균 pow_acp (0~23시)
hourly_mean_power_clean <- power_clean %>%
  group_by(hour) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE)) %>%
  arrange(hour)

ggplot(hourly_mean_power_clean, aes(x = hour, y = mean_acp)) +
  geom_line(color = "blue", size = 1.1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "시간대별 평균 발전량 (오류 제거 power_clean 기준)",
    x = "시간대(0~23시)",
    y = "평균 pow_acp (W)"
  ) +
  theme_minimal()

## 5-4) 월별 시간대별 평균 pow_acp
hourly_monthly <- power_clean %>%
  group_by(month, hour) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE), .groups = "drop")

ggplot(hourly_monthly,
       aes(x = hour, y = mean_acp, color = factor(month))) +
  geom_line(size = 1) +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "월별 시간대별 평균 발전량 (power_clean 기준)",
    x = "시간대(0~23시)",
    y = "평균 pow_acp (W)",
    color = "월"
  ) +
  theme_minimal()

## 5-5) 계절별 시간대별 평균 pow_acp (line plot)
hourly_season <- power_clean %>%
  group_by(season, hour) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE), .groups = "drop")

ggplot(hourly_season, aes(x = hour, y = mean_acp, color = season)) +
  geom_line(size = 1.2) +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "계절별 시간대별 평균 발전량 (power_clean 기준)",
    x = "시간대(0~23시)",
    y = "평균 pow_acp (W)",
    color = "계절"
  ) +
  theme_minimal()

## 5-6) 계절별 시간대별 평균 pow_acp (bar plot)
ggplot(hourly_season,
       aes(x = factor(hour), y = mean_acp, fill = season)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    title = "계절별 시간대별 평균 발전량 (Bar Plot, power_clean 기준)",
    x = "시간대(0~23시)",
    y = "평균 pow_acp (W)",
    fill = "계절"
  ) +
  theme_minimal() +
  scale_x_discrete(breaks = as.character(0:23))




# 인버터 효율 계산 (정제된 데이터 기반)
power_eff <- power_clean %>%
  mutate(
    inverter_eff = ifelse(pow_dcp > 0, pow_acp / pow_dcp, NA)
  )

summary(power_eff$inverter_eff)



hourly_eff <- power_eff %>%
  group_by(hour) %>%
  summarise(mean_eff = mean(inverter_eff, na.rm = TRUE))

ggplot(hourly_eff, aes(x = hour, y = mean_eff)) +
  geom_line(size = 1.1, color = "darkgreen") +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "시간대별 평균 인버터 효율",
    x = "시간대",
    y = "평균 효율"
  ) +
  theme_minimal()





daily_eff <- power_eff %>%
  group_by(date) %>%
  summarise(mean_eff = mean(inverter_eff, na.rm = TRUE))

ggplot(daily_eff, aes(x = date, y = mean_eff)) +
  geom_line(color = "blue") +
  labs(
    title = "일별 평균 인버터 효율",
    x = "날짜",
    y = "효율"
  ) +
  theme_minimal()






# (1) 인버터 효율 계산
power_eff <- power_clean %>%
  mutate(
    inverter_eff = ifelse(pow_dcp > 0, pow_acp / pow_dcp, NA),
    month_floor = floor_date(date, "month")
  )

# (2) 월별 평균 효율
monthly_eff <- power_eff %>%
  group_by(month_floor) %>%
  summarise(mean_eff = mean(inverter_eff, na.rm = TRUE))

monthly_eff



ggplot(monthly_eff, aes(x = month_floor, y = mean_eff)) +
  geom_line(color = "darkgreen", size = 1.2) +
  geom_point(size = 3, color = "black") +
  scale_x_date(date_breaks = "1 month", date_labels = "%Y-%m") +
  labs(
    title = "월별 인버터 평균 효율",
    x = "월",
    y = "인버터 효율 (AC/DC)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))






power_eff <- power_clean %>%
  mutate(
    inverter_eff = ifelse(pow_dcp > 0, pow_acp / pow_dcp, NA),
    month = month(date),          # 1~12
    hour  = hour(pow_datetime)    # 0~23
  )
eff_month_hour <- power_eff %>%
  group_by(month, hour) %>%
  summarise(
    mean_eff = mean(inverter_eff, na.rm = TRUE),
    .groups = "drop"
  )

# install.packages("viridis")  # 설치되어 있지 않으면 실행
library(viridis)

ggplot(eff_month_hour, aes(x = hour, y = factor(month), fill = mean_eff)) +
  geom_tile() +
  scale_fill_viridis(
    option = "inferno",
    direction = 1,
    name = "효율(AC/DC)"
  ) +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "월 × 시간대 평균 인버터 효율 Heatmap",
    x = "시간대 (0~23시)",
    y = "월(1~12)"
  ) +
  theme_minimal(base_size = 14)



power_eff <- power_clean %>%
  mutate(
    inverter_eff = ifelse(pow_dcp > 0, pow_acp / pow_dcp, NA),
    month_floor = floor_date(date, "month")
  )

monthly_eff <- power_eff %>%
  group_by(month_floor) %>%
  summarise(
    mean_eff = mean(inverter_eff, na.rm = TRUE),
    .groups = "drop"
  )



monthly_eff <- monthly_eff %>%
  mutate(
    t = as.numeric(month_floor - min(month_floor)) / 30.44   # 경과 개월 수
  )

model <- lm(mean_eff ~ t, data = monthly_eff)
summary(model)

ggplot(monthly_eff, aes(x = month_floor, y = mean_eff)) +
  geom_point(size = 2) +
  geom_line(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(
    title = "인버터 효율 노후화 추세",
    x = "월",
    y = "평균 인버터 효율"
  ) +
  theme_minimal()


b <- coef(model)[["t"]]              # monthly slope
degradation_yearly <- b * 12         # yearly degradation
degradation_percent <- degradation_yearly * 100

degradation_percent




loess_fit <- loess(mean_eff ~ t, data = monthly_eff, span = 0.3)
monthly_eff$loess <- predict(loess_fit)



library(forecast)

ts_eff <- ts(monthly_eff$mean_eff, frequency = 12)
stl_eff <- stl(ts_eff, s.window = "periodic")
seasonal_removed <- stl_eff$time.series[, "trend"]

deseason_df <- data.frame(
  t = monthly_eff$t,
  trend = seasonal_removed
)

model_ds <- lm(trend ~ t, data = deseason_df)
coef(model_ds)


