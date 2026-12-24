# 분포별 전형적인 예시(3개)와 생성 시 주의사항 (앱의 "전형적인 예" 박스에 표시)
.case <- function(example, mean = NULL, std = NULL, extra = list()) {
  list(example = example, mean = mean, std = std, extra = extra)
}
.ex <- function(note, ...) list(note = note, cases = list(...))

DIST_EXAMPLES <- list(
  "정규분포 (Normal)" = .ex(
    "좌우 대칭이며 음수도 생성됨. 음수가 불가능한 변수(금액, 시간)에서 표준편차가 크면 다른 분포 검토 필요.",
    .case("성인 남성의 키 (cm)", mean = 173, std = 6),
    .case("표준화 시험 점수", mean = 100, std = 15),
    .case("자동 충전 음료의 용량 (ml)", mean = 500, std = 3)),
  "로그정규분포 (Lognormal)" = .ex(
    "평균은 0보다 커야 함. 로그값이 아닌 원래 값의 평균/표준편차를 입력함. 오른쪽 꼬리가 긺.",
    .case("가구 연소득 (만원)", mean = 5000, std = 3000),
    .case("설비 수리 소요시간 (시간)", mean = 4, std = 3),
    .case("1년 후 주가 (현재가 100)", mean = 108, std = 22)),
  "지수분포 (Exponential)" = .ex(
    "평균만 입력하며 표준편차는 평균과 같음. 발생률이 일정하다는 가정이므로 노후 고장에는 부적합함.",
    .case("콜센터 전화 수신 간격 (분)", mean = 5),
    .case("전자부품의 우발 고장까지 시간 (시간)", mean = 2000),
    .case("서버 요청 도착 간격 (초)", mean = 0.2)),
  "균등분포 (Uniform)" = .ex(
    "범위는 평균 ± 1.732×표준편차로 결정됨. 최소·최대를 직접 입력하지 않으므로 범위를 계산해 확인해야 함.",
    .case("10분 간격 버스의 대기시간 (분)", mean = 5, std = 2.887),
    .case("반올림 오차 (-0.5~0.5)", mean = 0, std = 0.2887),
    .case("견적 단가 (80~120만원)", mean = 100, std = 11.547)),
  "삼각분포 (Triangular)" = .ex(
    "좌우 대칭(최빈값 = 평균)만 생성 가능함. 범위는 평균 ± 2.449×표준편차임.",
    .case("공사 작업 기간 (일)", mean = 30, std = 4),
    .case("신제품 월 판매량 전망 (개)", mean = 1000, std = 150),
    .case("원자재 단가 전망 (원/kg)", mean = 2500, std = 200)),
  "감마분포 (Gamma)" = .ex(
    "평균은 0보다 커야 함. 표준편차가 평균보다 크면 0 근처에 값이 집중됨.",
    .case("보험 청구 1건당 금액 (만원)", mean = 200, std = 120),
    .case("연속 3단계 공정의 총 소요시간 (분)", mean = 30, std = 17.3),
    .case("월 강수량 (mm)", mean = 80, std = 60)),
  "베타분포 (Beta)" = .ex(
    "평균은 low와 high 사이여야 하고, 분산은 (평균-low)×(high-평균)보다 작아야 함. % 단위는 low=0, high=100으로 설정함.",
    .case("광고 캠페인별 전환율 (0~1)", mean = 0.2, std = 0.1, extra = list(low = 0, high = 1)),
    .case("생산 라인의 불량률 (%)", mean = 3, std = 1.5, extra = list(low = 0, high = 100)),
    .case("프로젝트 기간 (20~60일)", mean = 32, std = 7, extra = list(low = 20, high = 60))),
  "와이블분포 (Weibull)" = .ex(
    "평균은 0보다 커야 함. 표준편차가 평균 대비 지나치게 작거나(약 1.3% 미만) 크면 계산에 실패함.",
    .case("기계 부품의 수명 (시간)", mean = 1000, std = 500),
    .case("마모되는 베어링의 수명 (시간)", mean = 5000, std = 1400),
    .case("풍력단지의 풍속 (m/s)", mean = 7, std = 3.7)),
  "로지스틱분포 (Logistic)" = .ex(
    "정규분포와 유사하나 꼬리가 더 두꺼우며 음수도 생성됨.",
    .case("신기술 도입까지 걸리는 기간 (년)", mean = 8, std = 1.5),
    .case("고객이 구매를 포기하는 가격 (만원)", mean = 50, std = 8),
    .case("약물 반응이 나타나는 투여량 (mg)", mean = 20, std = 4)),
  "라플라스분포 (Laplace)" = .ex(
    "중앙이 뾰족하고 꼬리가 두꺼움. 대칭이므로 급락이 더 잦은 비대칭은 표현 불가함.",
    .case("주식의 일간 수익률 (%)", mean = 0, std = 1.5),
    .case("수요 예측 오차 (개)", mean = 0, std = 20),
    .case("위치 측정 오차 (m)", mean = 0, std = 3)),
  "검벨분포 (Gumbel)" = .ex(
    "최댓값용(오른쪽 꼬리) 분포임. 최솟값 분석에 그대로 적용 불가하며 음수가 생성될 수 있음.",
    .case("연간 최대 일강우량 (mm)", mean = 150, std = 40),
    .case("연간 최대 순간풍속 (m/s)", mean = 30, std = 5),
    .case("일 최대 전력수요 (GW)", mean = 80, std = 6)),
  "레일리분포 (Rayleigh)" = .ex(
    "최솟값이 0이 되려면 표준편차 ≈ 0.523×평균이어야 함. 다른 값이면 최솟값이 이동하며 음수가 될 수 있음.",
    .case("해안의 풍속 (m/s)", mean = 6, std = 3.136),
    .case("해상 파고 (m)", mean = 2, std = 1.045),
    .case("표적 중심에서 탄착점까지 거리 (cm)", mean = 10, std = 5.227)),
  "파레토분포 (Pareto)" = .ex(
    "최솟값이 평균/표준편차에서 자동 결정됨(파라미터 scale). 꼬리가 두꺼워 표본 표준편차의 변동이 큼.",
    .case("대형 사고의 손해액 (억원)", mean = 100, std = 80),
    .case("상위 고객의 연간 구매액 (만원)", mean = 500, std = 600),
    .case("대용량 파일의 크기 (MB)", mean = 50, std = 70)),
  "t분포 (Student t)" = .ex(
    "df(자유도)는 2보다 커야 함. df가 작을수록 극단값이 잦고, 클수록 정규분포에 근접함.",
    .case("주식의 주간 수익률 (%)", mean = 0.2, std = 2.5, extra = list(df = 5)),
    .case("환율의 일간 변동률 (%)", mean = 0, std = 0.6, extra = list(df = 4)),
    .case("소표본 시험의 측정 오차", mean = 0, std = 1, extra = list(df = 10))),
  "카이제곱분포 (Chi-square)" = .ex(
    "평균이 곧 자유도이며 표준편차는 sqrt(2×평균)으로 고정됨.",
    .case("표준정규 오차 4개의 제곱합", mean = 4),
    .case("표본 10개의 분산 검정통계량 (자유도 9)", mean = 9),
    .case("2×3 분할표의 독립성 검정통계량 (자유도 2)", mean = 2)),
  "코시분포 (Cauchy)" = .ex(
    "입력한 평균/표준편차는 위치(중앙값)/척도임. 평균·분산이 없어 표본 평균이 수렴하지 않으므로 a~b 제한 검토 필요.",
    .case("평균 0인 두 정규 측정값의 비율", mean = 0, std = 1),
    .case("공진 주파수 응답의 분포 (Hz)", mean = 50, std = 2),
    .case("극단 충격을 가정한 스트레스 시나리오 (%)", mean = 0, std = 5)),
  "기하분포 (Geometric)" = .ex(
    "평균은 1 이상이며 성공확률 p = 1/평균임. 값은 1부터 시작하는 정수임.",
    .case("첫 계약 성사까지의 방문 횟수", mean = 5),
    .case("첫 불량이 나올 때까지의 검사 수 (불량률 2%)", mean = 50),
    .case("동전 앞면이 처음 나올 때까지의 던진 횟수", mean = 2)),
  "음이항분포 (Negative Binomial)" = .ex(
    "분산(표준편차^2)이 평균보다 커야 함. 값은 0부터 시작하는 정수임.",
    .case("매장의 하루 고객 불만 건수", mean = 4, std = 3),
    .case("계약자 1인당 연간 사고 건수", mean = 0.3, std = 0.7),
    .case("고객 1인당 월 구매 횟수", mean = 2.5, std = 2.5)),
  "이산균등분포 (Discrete Uniform)" = .ex(
    "표준편차는 이론값 sqrt((개수^2-1)/12)을 내림해 입력해야 함. 올림하면 범위가 넓어질 수 있음. 결과의 low, high(high는 제외) 확인 필요.",
    .case("주사위 눈 (1~6)", mean = 3.5, std = 1.707),
    .case("해외 주문의 배송 소요일 (10~20일)", mean = 15, std = 3.16),
    .case("룰렛 번호 (0~36)", mean = 18, std = 10.67)),
  "초기하분포 (Hypergeometric)" = .ex(
    "비복원추출임. M(전체), K(성공 수), N(추출 수)은 정수이며 K, N은 M 이하여야 함. 평균/표준편차는 사용하지 않음.",
    .case("불량 5개가 섞인 100개 중 10개 검사 시 불량 수", extra = list(M = 100, K = 5, N = 10)),
    .case("카드 52장 중 5장을 뽑을 때 하트 수", extra = list(M = 52, K = 13, N = 5)),
    .case("여성 40명을 포함한 100명 중 20명 선발 시 여성 수", extra = list(M = 100, K = 40, N = 20)))
)

.example_inputs <- function(e) {
  v <- c(list("평균" = e$mean, "표준편차" = e$std), e$extra)
  v <- v[!vapply(v, is.null, TRUE)]
  paste(names(v), unlist(v), sep = " = ", collapse = ", ")
}

plot_example <- function(label) {
  cases <- DIST_EXAMPLES[[label]]$cases
  op <- par(mfrow = c(1, length(cases)), mar = c(4, 4, 2, 1)); on.exit(par(op))
  # 코시분포는 꼬리가 너무 길어 표시 범위를 좁힌다.
  p <- if (label == "코시분포 (Cauchy)") 0.03 else 0.005
  for (i in seq_along(cases)) {
    e <- cases[[i]]
    dist <- .build_dist(label, e$mean, e$std, e$extra)$dist
    r <- dist$q(c(p, 1 - p))
    x <- if (dist$discrete) seq(r[1], r[2]) else seq(r[1], r[2], length.out = 300)
    plot(x, dist$d(x), type = if (dist$discrete) "h" else "l", lwd = if (dist$discrete) 4 else 2,
         lend = 1, col = "#4682B4", main = paste("예", i), xlab = "값",
         ylab = if (dist$discrete) "확률" else "밀도")
  }
}
