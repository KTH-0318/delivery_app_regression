# 필요한 패키지
#install.packages("lmtest")
library(dplyr)
library(stringr)
library(lmtest)

# 1. 기본 CSV 불러오기 (UTF-8 또는 EUC-KR 인코딩 시도)
df <- read.csv("C:/Users/THKIM/Desktop/3-1 프로젝트/선형모형 프로젝트/1인 가구의 소비 패턴 상관관계 분석 - 배달 앱 사용 빈도와 관련하여 (응답) - 설문지 응답 시트1.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)

# 1. 변수명 간결화
names(df) <- c("timestamp", "gender", "age", "status", "residence_type", 
               "living_type", "monthly_spending", "delivery_freq", 
               "delivery_reason", "dineout_freq", "mart_freq")

# 2. 혼합 숫자 응답 정제 함수 정의
convert_mixed_numeric <- function(x) {
  if (is.na(x)) return(NA)
  x <- tolower(x)
  x <- gsub("만원|마넌|원|\\?|회|없음|없다|없어요|\\(.*\\)|,", "", x)
  x <- gsub("\\s+", "", x)
  
  # 없음 → 0 처리
  if (x %in% c("없음", "없다", "no", "none", "x", "")) return(0)
  
  # 범위 처리 (~ 또는 -)
  if (grepl("~|-", x)) {
    parts <- unlist(strsplit(x, "[~-]"))
    nums <- as.numeric(parts)
    nums <- nums[!is.na(nums)]
    if (length(nums) == 2) {
      avg <- mean(nums)
      return(ifelse(avg > 5000, avg / 10000, avg))  # 600000 → 60
    } else {
      return(NA)
    }
  }
  
  # 단일 숫자 추출
  x_num <- as.numeric(gsub("[^0-9]", "", x))
  if (is.na(x_num)) return(NA)
  return(ifelse(x_num > 5000, x_num / 10000, x_num))  # 원단위면 환산
}

# 3. 응답 정제 적용 (지출액/배달 빈도)
df$monthly_spending_num <- sapply(df$monthly_spending, convert_mixed_numeric)
df$delivery_freq_num    <- sapply(df$delivery_freq, convert_mixed_numeric)

# 4. 성별 → 여성 = 1, 남성 = 0
df$gender_female <- ifelse(df$gender == "여성", 1, 0)

# 5. 현재 상태 → 학생, 직장인 더미
df$status_student <- ifelse(df$status == "학생", 1, 0)
df$status_worker  <- ifelse(df$status == "직장인", 1, 0)

# 6. 거주 형태 더미 변수
df$living_alone   <- ifelse(str_detect(df$living_type, "1인 가구"), 1, 0)
df$living_dorm    <- ifelse(df$living_type == "기숙사", 1, 0)
df$living_parents <- ifelse(df$living_type == "부모님과 함께 거주", 1, 0)

# 7. 외식/마트 빈도 수치화
df$dineout_freq_num <- sapply(df$dineout_freq, convert_mixed_numeric)
df$mart_freq_num    <- sapply(df$mart_freq, convert_mixed_numeric)

# 8. 배달 앱 사용 이유 키워드 더미
df$reason_discount     <- ifelse(str_detect(df$delivery_reason, "할인"), 1, 0)
df$reason_convenience  <- ifelse(str_detect(df$delivery_reason, "시간|귀찮"), 1, 0)

# 9. 확인용: 전처리된 변수 일부 출력
df %>% 
  select(monthly_spending, monthly_spending_num,
         delivery_freq, delivery_freq_num,
         gender, gender_female, status, status_student, status_worker,
         living_type, living_alone, living_dorm, living_parents,
         dineout_freq, dineout_freq_num,
         mart_freq, mart_freq_num,
         delivery_reason, reason_discount, reason_convenience)

# 단순 선형회귀
# H1: 1인 가구가 배달을 더 시키는가?
# model_h1_freq
model_h1_freq <- lm(delivery_freq_num ~ dineout_freq_num, data = df)
summary(model_h1_freq)
AIC(model_h1_freq)
shapiro.test(residuals(model_h1_freq))
bptest(model_h1_freq)
par(mfrow = c(2, 2))
plot(model_h1_freq)
plot(cooks.distance(model_h1_freq), type = "h", main = "Cook's Distance - model_h1_freq"); abline(h = 4/nrow(df), col="red", lty=2)

# model_h1_cost
model_h1_cost <- lm(monthly_spending_num ~ dineout_freq_num, data = df)
summary(model_h1_cost)
AIC(model_h1_cost)
shapiro.test(residuals(model_h1_cost))
bptest(model_h1_cost)
par(mfrow = c(2, 2))
plot(model_h1_cost)
plot(cooks.distance(model_h1_cost), type = "h", main = "Cook's Distance - model_h1_cost"); abline(h = 4/nrow(df), col="red", lty=2)

# H2: 1인 가구가 배달 지출이 더 많은가?

# model_h2_freq
model_h2_freq <- lm(delivery_freq_num ~ mart_freq_num, data = df)
summary(model_h2_freq)
AIC(model_h2_freq)
shapiro.test(residuals(model_h2_freq))
bptest(model_h2_freq)
par(mfrow = c(2, 2))
plot(model_h2_freq)
plot(cooks.distance(model_h2_freq), type = "h", main = "Cook's Distance - model_h2_freq"); abline(h = 4/nrow(df), col="red", lty=2)

# model_h2_cost
model_h2_cost <- lm(monthly_spending_num ~ mart_freq_num, data = df)
summary(model_h2_cost)
AIC(model_h2_cost)
shapiro.test(residuals(model_h2_cost))
bptest(model_h2_cost)
par(mfrow = c(2, 2))
plot(model_h2_cost)
plot(cooks.distance(model_h2_cost), type = "h", main = "Cook's Distance - model_h2_cost"); abline(h = 4/nrow(df), col="red", lty=2)

# H3: 성별이 배달 빈도에 영향을 미치는가?
# model_h3_freq
model_h3_freq <- lm(delivery_freq_num ~ living_alone, data = df)
summary(model_h3_freq)
AIC(model_h3_freq)
shapiro.test(residuals(model_h3_freq))
bptest(model_h3_freq)
par(mfrow = c(2, 2))
plot(model_h3_freq)
plot(cooks.distance(model_h3_freq), type = "h", main = "Cook's Distance - model_h3_freq"); abline(h = 4/nrow(df), col="red", lty=2)

# model_h3_cost
model_h3_cost <- lm(monthly_spending_num ~ living_alone, data = df)
summary(model_h3_cost)
AIC(model_h3_cost)
shapiro.test(residuals(model_h3_cost))
bptest(model_h3_cost)
par(mfrow = c(2, 2))
plot(model_h3_cost)
plot(cooks.distance(model_h3_cost), type = "h", main = "Cook's Distance - model_h3_cost"); abline(h = 4/nrow(df), col="red", lty=2)

library(car)

# 다중 선형회귀
# Model 1: 개인 특성 중심
# model1_freq
model1_freq <- lm(delivery_freq_num ~ gender_female + status_worker + living_alone +
                    dineout_freq_num + mart_freq_num, data = df)
summary(model1_freq)
AIC(model1_freq)
vif(model1_freq)
shapiro.test(residuals(model1_freq))
bptest(model1_freq)
par(mfrow = c(2, 2))
plot(model1_freq)
plot(cooks.distance(model1_freq), type = "h", main = "Cook's Distance - model1_freq"); abline(h = 4/nrow(df), col="red", lty=2)

# model1_cost
model1_cost <- lm(monthly_spending_num ~ gender_female + status_worker + living_alone +
                    dineout_freq_num + mart_freq_num, data = df)
summary(model1_cost)
AIC(model1_cost)
vif(model1_cost)
shapiro.test(residuals(model1_cost))
bptest(model1_cost)
par(mfrow = c(2, 2))
plot(model1_cost)
plot(cooks.distance(model1_cost), type = "h", main = "Cook's Distance - model1_cost"); abline(h = 4/nrow(df), col="red", lty=2)

# Model 2: Model 1 + 생활습관 요인 추가
# model2_freq
model2_freq <- lm(delivery_freq_num ~ gender_female + status_worker + living_alone +
                    dineout_freq_num + mart_freq_num + monthly_spending_num, data = df)
summary(model2_freq)
AIC(model2_freq)
vif(model2_freq)
shapiro.test(residuals(model2_freq))
bptest(model2_freq)
par(mfrow = c(2, 2))
plot(model2_freq)
plot(cooks.distance(model2_freq), type = "h", main = "Cook's Distance - model2_freq"); abline(h = 4/nrow(df), col="red", lty=2)

# model2_cost
model2_cost <- lm(monthly_spending_num ~ gender_female + status_worker + living_alone +
                    dineout_freq_num + mart_freq_num + delivery_freq_num, data = df)
summary(model2_cost)
AIC(model2_cost)
vif(model2_cost)
shapiro.test(residuals(model2_cost))
bptest(model2_cost)
par(mfrow = c(2, 2))
plot(model2_cost)
plot(cooks.distance(model2_cost), type = "h", main = "Cook's Distance - model2_cost"); abline(h = 4/nrow(df), col="red", lty=2)

# 더미 회귀분석
# 더미 회귀: 기준 그룹 vs 상대 그룹 비교
# model_dummy_freq
model_dummy_freq <- lm(delivery_freq_num ~ gender_female + status_worker + living_alone +
                         dineout_freq_num + mart_freq_num, data = df)
summary(model_dummy_freq)
AIC(model_dummy_freq)
vif(model_dummy_freq)
shapiro.test(residuals(model_dummy_freq))
bptest(model_dummy_freq)
par(mfrow = c(2, 2))
plot(model_dummy_freq)
plot(cooks.distance(model_dummy_freq), type = "h", main = "Cook's Distance - model_dummy_freq"); abline(h = 4/nrow(df), col="red", lty=2)

# model_dummy_cost
model_dummy_cost <- lm(monthly_spending_num ~ gender_female + status_worker + living_alone +
                         dineout_freq_num + mart_freq_num, data = df)

summary(model_dummy_cost)
AIC(model_dummy_cost)
vif(model_dummy_cost)
shapiro.test(residuals(model_dummy_cost))
bptest(model_dummy_cost)
par(mfrow = c(2, 2))
plot(model_dummy_cost)
plot(cooks.distance(model_dummy_cost), type = "h", main = "Cook's Distance - model_dummy_cost"); abline(h = 4/nrow(df), col="red", lty=2)

# 로지스틱 회귀

# 1. 고빈도 배달 사용자 정의 (중앙값 이상)
df$high_user <- ifelse(df$delivery_freq_num >= median(df$delivery_freq_num, na.rm = TRUE), 1, 0)
df$high_spender <- ifelse(df$monthly_spending_num >= median(df$monthly_spending_num, na.rm = TRUE), 1, 0)


# 2. 로지스틱 회귀 분석
# model_logit_freq
model_logit_freq <- glm(high_user ~ gender_female + status_worker + living_alone +
                          dineout_freq_num + mart_freq_num, data = df, family = "binomial")

summary(model_logit_freq)
AIC(model_logit_freq)
par(mfrow = c(2, 2))
plot(model_logit_freq)

# model_logit_cost
model_logit_cost <- glm(high_spender ~ gender_female + status_worker + living_alone +
                          dineout_freq_num + mart_freq_num, data = df, family = "binomial")
summary(model_logit_cost)
AIC(model_logit_cost)
par(mfrow = c(2, 2))
plot(model_logit_cost)

# H1: 1인 가구는 그렇지 않은 사람보다 배달 앱을 더 자주 이용할 것이다.
model_h1_freq <- lm(delivery_freq_num ~ living_alone + dineout_freq_num + mart_freq_num, data = df)
summary(model_h1_freq)
AIC(model_h1_freq)
par(mfrow = c(2, 2))
plot(model_h1_freq)
plot(cooks.distance(model_dummy_cost), type = "h", main = "Cook's Distance - model_h1_freq"); abline(h = 4/nrow(df), col="red", lty=2)

model_h1_cost <- lm(delivery_freq_num ~ living_alone + dineout_freq_num + mart_freq_num, data = df)
summary(model_h1_cost)
AIC(model_h1_cost)
par(mfrow = c(2, 2))
plot(model_h1_cost)
plot(cooks.distance(model_dummy_cost), type = "h", main = "Cook's Distance - model_h1_cost"); abline(h = 4/nrow(df), col="red", lty=2)


# H2: 1인 가구는 그렇지 않은 사람보다 한달 배달 지출이 더 많을 것이다.
model_h2_freq <- lm(delivery_freq_num ~ living_alone + dineout_freq_num + mart_freq_num, data = df)
summary(model_h2_freq)
AIC(model_h2_freq)
par(mfrow = c(2, 2))
plot(model_h2_freq)
plot(cooks.distance(model_dummy_cost), type = "h", main = "Cook's Distance - model_h2_freq"); abline(h = 4/nrow(df), col="red", lty=2)

model_h2_cost <- lm(monthly_spending_num ~ living_alone + dineout_freq_num + mart_freq_num, data = df)
summary(model_h2_cost)
AIC(model_h2_cost)
par(mfrow = c(2, 2))
plot(model_h2_cost)
plot(cooks.distance(model_dummy_cost), type = "h", main = "Cook's Distance - model_h2_cost"); abline(h = 4/nrow(df), col="red", lty=2)


# H3: 개인 특성과 생활 습관이 배달 빈도에 유의한 영향을 미칠 것이다.
model_h3_freq <- lm(delivery_freq_num ~ gender_female + status_worker + living_alone + dineout_freq_num + mart_freq_num, data = df)
summary(model_h3_freq)
AIC(model_h3_freq)
par(mfrow = c(2, 2))
plot(model_h3_freq)
plot(cooks.distance(model_dummy_cost), type = "h", main = "Cook's Distance - model_h3_freq"); abline(h = 4/nrow(df), col="red", lty=2)

model_h3_cost <- lm(monthly_spending_num ~ gender_female + status_worker + living_alone + dineout_freq_num + mart_freq_num, data = df)
summary(model_h3_cost)
AIC(model_h3_cost)
par(mfrow = c(2, 2))
plot(model_h3_cost)
plot(cooks.distance(model_dummy_cost), type = "h", main = "Cook's Distance - model_h3_cost"); abline(h = 4/nrow(df), col="red", lty=2)


