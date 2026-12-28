# atrisk

Risk Simulation Toolkit for R — an R port of the Python package `pyrisk`.

1. **분포 생성기** – 분포·평균·표준편차(+추가 파라미터)로 난수 생성, 선택적 a~b 범위 제한
2. **다변수 상관관계 생성기** – NORTA(Gaussian copula)로 목표 상관행렬을 근사하는 다변량 표본 생성
3. **데이터 분포 적합** – 엑셀 데이터에 후보 분포를 적합하고 SSE로 순위화 (정수형이면 이산분포 후보도 비교)

## 설치

```r
# install.packages("remotes")
remotes::install_github("ssbaj/atrisk")
```

## 사용

```r
library(atrisk)
app <- run_atrisk()   # Shiny 앱 (콘솔은 계속 사용 가능, 종료: app$stop())

# 함수로 직접 사용
g <- generate_distribution("로그정규분포 (Lognormal)", mean = 10, std = 3, n = 1000, seed = 1)
g$summary

vars <- list(
  list(name = "A", dist = "정규분포 (Normal)", mean = 0, std = 1),
  list(name = "B", dist = "t분포 (Student t)", mean = 0, std = 1, extra = list(df = 5))
)
r <- generate_correlated(vars, matrix(c(1, .6, .6, 1), 2), n = 1000, seed = 1)
r$achieved

fit_distribution(r$data$A)$table
```

분포 이름 목록은 `names(DIST_CONFIG)`.

## Python 원본과의 차이

- 분포 적합: Python 버전은 `distfit`(MLE)를 썼으나 R에는 대응 패키지가 없어, 평균/표준편차 적률법으로
  후보 14개를 적합하고 히스토그램 밀도와의 SSE로 순위를 매긴다. `popular`/`full` 모드는 없다.
- 난수는 역변환법(`q(runif)`)으로 생성하므로 같은 시드라도 Python과 값이 다르다.
- GUI는 Shiny 앱으로 대체했다.
