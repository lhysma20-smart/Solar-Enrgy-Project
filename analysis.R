# =========================
# 1. 패키지 로드
# =========================
install.packages(c("tidyverse", "lubridate"))  # 필요 시 한 번만 설치
library(tidyverse)
library(lubridate)


setwd("C:/RWorks")


# =========================
# 2. 데이터 불러오기
# =========================
power <- read_csv("power.csv")
glimpse(power)

# =========================
# 3. 날짜/시간 통합 및 전처리
# =========================
power <- power %>%
  mutate(
    pow_datetime = ymd_hms(paste(pow_date, pow_time)),
    date = as_date(pow_datetime),
    hour = hour(pow_datetime) + minute(pow_datetime) / 60
  ) %>%
  select(-pow_dev_totpower, -pow_inv_id) %>%
  arrange(pow_datetime)

# =========================
# 4. EDA — pow_acp 중심 분석
# =========================

# (1) AC 전력 분포
p1 <- ggplot(power, aes(x = pow_acp)) +
  geom_histogram(bins = 50) +
  labs(title = "AC 전력(pow_acp) 분포", x = "pow_acp", y = "count")
print(p1)

# (2) 특정 기간 시간대별 pow_acp 변화 (예: 2017-06~07)
power_2017 <- power %>%
  filter(date >= ymd("2017-06-01"), date <= ymd("2017-07-31"))

p2 <- ggplot(power_2017, aes(x = pow_datetime, y = pow_acp)) +
  geom_line() +
  labs(title = "2017-06~07 시간별 AC 전력(pow_acp)", x = "시간", y = "pow_acp")
print(p2)

# =========================
# 5. pow_acp 기반 발전량(kWh) 근사
#     (AC 전력 pow_acp를 W 로 가정)
# =========================
power_energy <- power %>%
  arrange(pow_datetime) %>%
  group_by(pow_id) %>%
  mutate(
    dt_h = as.numeric(difftime(lead(pow_datetime), pow_datetime, units = "hours")),
    dt_h = if_else(is.na(dt_h), 0, dt_h),
    energy_kwh = (pow_acp / 1000) * dt_h
  ) %>%
  ungroup()

# (5-1) 일별 AC 발전량(kWh)
daily_energy <- power_energy %>%
  group_by(date) %>%
  summarise(daily_kwh = sum(energy_kwh, na.rm = TRUE))

p3 <- ggplot(daily_energy, aes(x = date, y = daily_kwh)) +
  geom_line() +
  labs(title = "일별 AC 기반 발전량 (pow_acp, kWh 근사)", x = "날짜", y = "kWh")
print(p3)

# =========================
# 6. 시간대별 pow_acp 패턴
# =========================
p4 <- ggplot(power, aes(x = hour, y = pow_acp)) +
  stat_summary_bin(fun = "mean", bins = 24) +
  labs(title = "시간대별 평균 AC 전력(pow_acp)", x = "시간(시)", y = "평균 pow_acp")
print(p4)

# =========================
# 7. pow_acp 와 다른 변수의 상관관계
# =========================
numeric_cols <- power %>%
  select(
    pow_dcv, pow_dca, pow_dcp,
    pow_acvr, pow_acvs, pow_acvt,
    pow_acar, pow_acas, pow_acat,
    pow_acp, pow_pf, pow_freq
  )

cor_mat <- cor(numeric_cols, use = "complete.obs")
print(round(cor_mat, 3))

# 산점도 예시: DC 전력 vs AC 전력
p5 <- ggplot(power, aes(x = pow_dcp, y = pow_acp)) +
  geom_point(alpha = 0.3) +
  labs(title = "DC 전력(pow_dcp) vs AC 전력(pow_acp)", x = "pow_dcp", y = "pow_acp")
print(p5)

# =========================
# 8. AC 전력 회귀 모델(예시)
# =========================
model <- lm(pow_acp ~ pow_dcv + pow_dca + pow_acvr + pow_acar + pow_pf,
            data = power)
summary(model)




# install.packages("corrplot")
library(corrplot)

numeric_cols <- power %>%
  select(
    pow_dcv, pow_dca, pow_dcp,
    pow_acvr, pow_acvs, pow_acvt,
    pow_acar, pow_acas, pow_acat,
    pow_acp, pow_pf, pow_freq
  )

cor_mat <- cor(numeric_cols, use = "complete.obs")

corrplot(cor_mat, 
         method = "color",
         type = "full",
         addCoef.col = "black",
         number.cex = .7,
         tl.col = "black",
         tl.srt = 45,
         col = colorRampPalette(c("blue","white","red"))(200))



# 2017년 데이터만 필터링
power_2017_all <- power %>%
  filter(year(pow_datetime) == 2017)

# 그래프
ggplot(power_2017_all, aes(x = pow_datetime, y = pow_acp)) +
  geom_line(alpha = 0.6) +
  labs(title = "2017년 AC 전력(pow_acp) 시간별 변화",
       x = "시간", y = "pow_acp (W 가정)") +
  theme_minimal()


power_2017_all %>%
  mutate(month = floor_date(pow_datetime, "month")) %>%
  group_by(month) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE)) %>%
  ggplot(aes(x = month, y = mean_acp)) +
  geom_line(size = 1.2) +
  labs(title = "2017년 월별 평균 pow_acp",
       x = "월", y = "평균 pow_acp") +
  theme_minimal()




power_2017_all %>%
  mutate(hour = hour(pow_datetime) + minute(pow_datetime)/60) %>%
  group_by(hour) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE)) %>%
  ggplot(aes(x = hour, y = mean_acp)) +
  geom_line(size = 1) +
  labs(title = "2017년 시간대별 평균 pow_acp",
       x = "시간", y = "평균 pow_acp") +
  theme_minimal()




# -------------------------
# 1) 음수 제거 (기본)
# -------------------------
power_clean <- power %>%
  filter(pow_acp >= 0)

# -------------------------
# 2) IQR 기반 이상치 제거
# -------------------------
Q1 <- quantile(power_clean$pow_acp, 0.25, na.rm = TRUE)
Q3 <- quantile(power_clean$pow_acp, 0.75, na.rm = TRUE)
IQR_val <- Q3 - Q1

lower_bound <- Q1 - 1.5 * IQR_val
upper_bound <- Q3 + 1.5 * IQR_val

power_clean <- power_clean %>%
  filter(pow_acp >= lower_bound & pow_acp <= upper_bound)

# -------------------------
# 3) 급격한 스파이크 제거
#    (이전 대비 변화량 기준)
# -------------------------
power_clean <- power_clean %>%
  arrange(pow_datetime) %>%
  mutate(
    diff_acp = abs(pow_acp - lag(pow_acp)),
    # 기준: 변화량이 95% 백분위수 이상이면 이상치로 판단
    spike_threshold = quantile(diff_acp, 0.95, na.rm = TRUE)
  ) %>%
  filter(is.na(diff_acp) | diff_acp < spike_threshold) %>%
  select(-diff_acp, -spike_threshold)


ggplot(power, aes(x = pow_datetime, y = pow_acp)) +
  geom_line(alpha = 0.4) +
  labs(title = "정제 전 pow_acp", x = "시간", y = "pow_acp")


ggplot(power_clean, aes(x = pow_datetime, y = pow_acp)) +
  geom_line(alpha = 0.6, color = "blue") +
  labs(title = "정제 후 pow_acp", x = "시간", y = "pow_acp")

















# 날짜 컬럼이 없다면 생성
power <- power %>%
  mutate(
    pow_datetime = ymd_hms(paste(pow_date, pow_time)),
    date = as_date(pow_datetime)
  )

# --------------------------
# 1) 일별 평균 pow_acp 계산
# --------------------------
daily_mean_power <- power %>%
  group_by(date) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE))

# --------------------------
# 2) 일별 평균 pow_acp 그래프
# --------------------------
ggplot(daily_mean_power, aes(x = date, y = mean_acp)) +
  geom_line(color = "blue", size = 0.8) +
  labs(
    title = "일별 평균 발전량 (pow_acp 기준)",
    x = "날짜",
    y = "평균 pow_acp (W)"
  ) +
  theme_minimal()








library(tidyverse)
library(lubridate)

# 날짜/시간 생성 (이미 있다면 생략 가능)
power <- power %>%
  mutate(
    pow_datetime = ymd_hms(paste(pow_date, pow_time)),
    date = as_date(pow_datetime),
    month = floor_date(date, "month")   # 월 단위로 묶기
  )

# --------------------------
# 1) 월별 평균 pow_acp 계산
# --------------------------
monthly_mean_power <- power %>%
  group_by(month) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE))

# --------------------------
# 2) 월별 평균 pow_acp 그래프
# --------------------------
ggplot(monthly_mean_power, aes(x = month, y = mean_acp)) +
  geom_line(color = "blue", size = 1) +
  geom_point(size = 2) +
  labs(
    title = "월별 평균 발전량 (pow_acp 기준)",
    x = "월",
    y = "평균 pow_acp (W)"
  ) +
  theme_minimal()


s



library(tidyverse)
library(lubridate)

# 날짜/시간 컬럼 생성 (이미 있다면 스킵 가능)
power <- power %>%
  mutate(
    pow_datetime = ymd_hms(paste(pow_date, pow_time)),
    hour = hour(pow_datetime) + minute(pow_datetime)/60
  )

# --------------------------
# 1) 시간대별 평균 pow_acp
# --------------------------
hourly_mean_power <- power %>%
  mutate(hour_floor = floor(hour)) %>%     # 정각 기준으로 묶기
  group_by(hour_floor) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE))

# --------------------------
# 2) 시간대별 평균 pow_acp 그래프
# --------------------------
ggplot(hourly_mean_power, aes(x = hour_floor, y = mean_acp)) +
  geom_line(size = 1, color = "blue") +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "시간대별 평균 발전량 (pow_acp 기준)",
    x = "시간대 (0~23시)",
    y = "평균 pow_acp (W)"
  ) +
  theme_minimal()





power_filtered <- power %>%
  mutate(hour = hour(pow_datetime)) %>%
  filter(hour >= 5, hour <= 18)   # 태양광 발전 가능한 시간대만 사용

hourly_mean_power <- power_filtered %>%
  group_by(hour) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE))

ggplot(hourly_mean_power, aes(x = hour, y = mean_acp)) +
  geom_line(color = "blue", size = 1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 5:18) +
  labs(
    title = "시간대별 평균 발전량 (오류 시간대 제거)",
    x = "시간(시)", y = "평균 pow_acp (W)"
  ) +
  theme_minimal()








# 패키지
library(tidyverse)
library(lubridate)
library(stringr)

# 0. 날짜/시간 생성 & 정렬 ------------------------------------
power_flagged <- power %>%
  mutate(
    pow_datetime = ymd_hms(paste(pow_date, pow_time)),
    hour = hour(pow_datetime)
  ) %>%
  arrange(pow_datetime)

# 1. '정상적인 주간 데이터' 기준 통계 (임계값 자동 추정) --------
day_stats <- power_flagged %>%
  filter(hour >= 5, hour <= 18, pow_acp > 0) %>%  # 태양광 발전 가능 시간대
  mutate(diff_acp = abs(pow_acp - lag(pow_acp))) %>%
  summarise(
    q99_power  = quantile(pow_acp, 0.99, na.rm = TRUE),   # 거의 최댓값 수준
    q99_diff   = quantile(diff_acp, 0.99, na.rm = TRUE)   # 변화량 상위 1%
  )

upper_physical <- as.numeric(day_stats$q99_power) * 1.2   # 여유를 조금 줌(20% buffer)
spike_threshold <- as.numeric(day_stats$q99_diff)         # 스파이크 기준

upper_physical
spike_threshold

# 2. 규칙별 오류 플래그 생성 -----------------------------------
power_flagged <- power_flagged %>%
  mutate(
    # 규칙 1: 음수 또는 NA 전력 (물리적으로 불가능)
    r1_negative_or_na = is.na(pow_acp) | pow_acp < 0,
    
    # 규칙 2: 야간인데 전력이 큰 경우 (시간 <5시 or >18시 에 pow_acp > 50W)
    r2_night_power = (hour < 5 | hour > 18) & pow_acp > 50,
    
    # 규칙 3: 시스템 물리 한계 초과 (주간 q99 * 1.2 보다 큰 값)
    r3_too_high = pow_acp > upper_physical,
    
    # 규칙 4: 바로 이전 시점 대비 변화량이 비정상적으로 큰 스파이크
    r4_spike = abs(pow_acp - lag(pow_acp)) > spike_threshold,
    
    # 규칙 5: 전력이 큰데도 상전류가 0인 경우 (센서/통신 오류 의심)
    r5_no_current =
      pow_acp > 500 &
      (coalesce(pow_acar, 0) +
         coalesce(pow_acas, 0) +
         coalesce(pow_acat, 0)) == 0
  ) %>%
  # 3. 통합 오류 플래그 & 사유 문자열 만들기 --------------------
mutate(
  is_error = r1_negative_or_na | r2_night_power |
    r3_too_high      | r4_spike        |
    r5_no_current,
  
  error_reason = paste(
    ifelse(r1_negative_or_na, "neg_or_na", ""),
    ifelse(r2_night_power,    "night_power", ""),
    ifelse(r3_too_high,       "too_high", ""),
    ifelse(r4_spike,          "spike", ""),
    ifelse(r5_no_current,     "no_current", ""),
    sep = ";"
  ),
  # 빈 세미콜론 정리
  error_reason = str_replace_all(error_reason, "^;+|;+$", ""),
  error_reason = str_replace_all(error_reason, ";{2,}", ";")
)

# 4. 요약 확인 --------------------------------------------------
# 전체 중 오류 비율
table(power_flagged$is_error)

# 어떤 규칙이 많이 걸리는지
colSums(select(power_flagged, starts_with("r")))

# 오류 데이터만 따로 보기
power_errors <- power_flagged %>% filter(is_error)
head(power_errors)

# 5. 정제된 데이터 (오류 제거) ----------------------------------
power_clean <- power_flagged %>% filter(!is_error)




hourly_mean_clean <- power_clean %>%
  group_by(hour) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE))










library(tidyverse)
library(lubridate)

# 시간대 추출
power_clean <- power_clean %>%
  mutate(hour = hour(pow_datetime))

# --------------------------
# 1) 시간대별 평균 pow_acp 계산
# --------------------------
hourly_mean_power_clean <- power_clean %>%
  group_by(hour) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE)) %>%
  arrange(hour)

# --------------------------
# 2) 그래프
# --------------------------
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












library(tidyverse)
library(lubridate)

power_clean <- power_clean %>%
  mutate(
    hour = hour(pow_datetime),
    month = month(pow_datetime),
    season = case_when(
      month %in% c(12, 1, 2) ~ "Winter",
      month %in% c(3, 4, 5) ~ "Spring",
      month %in% c(6, 7, 8) ~ "Summer",
      month %in% c(9, 10, 11) ~ "Fall"
    )
  )




# 월별 시간대 평균 계산
hourly_monthly <- power_clean %>%
  group_by(month, hour) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE), .groups = "drop")

# 그래프
ggplot(hourly_monthly, aes(x = hour, y = mean_acp, color = factor(month))) +
  geom_line(size = 1) +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "월별 시간대별 평균 발전량 (power_clean 기준)",
    x = "시간대(0~23시)",
    y = "평균 pow_acp (W)",
    color = "월"
  ) +
  theme_minimal()







# 계절별 시간대 평균 계산
hourly_season <- power_clean %>%
  group_by(season, hour) %>%
  summarise(mean_acp = mean(pow_acp, na.rm = TRUE), .groups = "drop")

# 그래프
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









ggplot(hourly_season, aes(x = factor(hour), y = mean_acp, fill = season)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    title = "계절별 시간대별 평균 발전량 (Bar Plot, power_clean 기준)",
    x = "시간대(0~23시)",
    y = "평균 pow_acp (W)",
    fill = "계절"
  ) +
  theme_minimal() +
  scale_x_discrete(breaks = as.character(0:23))



















