# 분포 생성기/상관관계 생성기에서 사용하는 분포 목록과,
# '평균/표준편차(+추가 파라미터)' -> 분포 객체 변환 함수 모음 (적률법).
#
# 각 변환 함수는 list(dist = <d/p/q 클로저 묶음>, params = <표시용 파라미터>)를 돌려준다.
# 난수는 역변환법(q(U))으로 만들기 때문에 절단/코퓰러에도 그대로 쓸 수 있다.

EULER_GAMMA <- 0.5772156649015329

# 표준형 d/p/q에 위치(loc)/척도(scale)를 입힌 분포 객체를 만든다. (이산분포는 loc만 이동)
.mk <- function(d, p, q, loc = 0, scale = 1, discrete = FALSE) {
  list(
    discrete = discrete,
    d = if (discrete) function(x) d(x - loc) else function(x) d((x - loc) / scale) / scale,
    p = if (discrete) function(x) p(x - loc) else function(x) p((x - loc) / scale),
    q = function(u) loc + scale * q(u)
  )
}
.res <- function(dist, ...) list(dist = dist, params = list(...))

.norm_params <- function(mean, std, ...) {
  .res(.mk(dnorm, pnorm, qnorm, mean, std), loc = mean, scale = std)
}

.lognorm_params <- function(mean, std, ...) {
  if (mean <= 0) stop("로그정규분포는 평균이 0보다 커야 합니다.")
  sigma2 <- log(1 + (std / mean)^2)
  sigma <- sqrt(sigma2)
  mu <- log(mean) - sigma2 / 2
  .res(.mk(function(x) dlnorm(x, mu, sigma), function(x) plnorm(x, mu, sigma),
           function(u) qlnorm(u, mu, sigma)),
       s = sigma, loc = 0, scale = exp(mu))
}

.expon_params <- function(mean, std = NULL, ...) {
  if (mean <= 0) stop("지수분포는 평균이 0보다 커야 합니다.")
  .res(.mk(dexp, pexp, qexp, 0, mean), loc = 0, scale = mean)
}

.uniform_params <- function(mean, std, ...) {
  hw <- std * sqrt(3)
  .res(.mk(dunif, punif, qunif, mean - hw, 2 * hw), loc = mean - hw, scale = 2 * hw)
}

# 대칭 삼각분포(최빈값 = 평균), 표준형 [0, 1]
.dtri <- function(x) ifelse(x < 0 | x > 1, 0, ifelse(x < .5, 4 * x, 4 * (1 - x)))
.ptri <- function(x) { x <- pmin(pmax(x, 0), 1); ifelse(x < .5, 2 * x^2, 1 - 2 * (1 - x)^2) }
.qtri <- function(u) ifelse(u < .5, sqrt(u / 2), 1 - sqrt((1 - u) / 2))
.triang_params <- function(mean, std, ...) {
  hw <- std * sqrt(6)
  .res(.mk(.dtri, .ptri, .qtri, mean - hw, 2 * hw), c = 0.5, loc = mean - hw, scale = 2 * hw)
}

.gamma_params <- function(mean, std, ...) {
  if (mean <= 0) stop("감마분포는 평균이 0보다 커야 합니다.")
  theta <- std^2 / mean
  k <- mean / theta
  .res(.mk(function(x) dgamma(x, k), function(x) pgamma(x, k), function(u) qgamma(u, k), 0, theta),
       a = k, loc = 0, scale = theta)
}

.beta_params <- function(mean, std, low = 0, high = 1, ...) {
  scale <- high - low
  if (scale <= 0) stop("최대값은 최소값보다 커야 합니다.")
  mu <- (mean - low) / scale
  if (!(mu > 0 && mu < 1)) stop("평균은 최소값과 최대값 사이에 있어야 합니다.")
  tt <- mu * (1 - mu) / (std / scale)^2 - 1
  if (tt <= 0) stop("표준편차가 너무 커서 해당 범위의 Beta 분포를 만들 수 없습니다.")
  a <- mu * tt
  b <- (1 - mu) * tt
  .res(.mk(function(x) dbeta(x, a, b), function(x) pbeta(x, a, b), function(u) qbeta(u, a, b),
           low, scale),
       a = a, b = b, loc = low, scale = scale)
}

.weibull_params <- function(mean, std, ...) {
  if (mean <= 0) stop("Weibull 분포는 평균이 0보다 커야 합니다.")
  cv2 <- (std / mean)^2
  # lgamma로 계산해 k가 작을 때 오버플로우를 피한다.
  f <- function(k) exp(lgamma(1 + 2 / k) - 2 * lgamma(1 + 1 / k)) - 1 - cv2
  k <- uniroot(f, c(0.05, 100))$root
  scale <- mean / gamma(1 + 1 / k)
  .res(.mk(function(x) dweibull(x, k), function(x) pweibull(x, k), function(u) qweibull(u, k),
           0, scale),
       c = k, loc = 0, scale = scale)
}

.logistic_params <- function(mean, std, ...) {
  scale <- std * sqrt(3) / pi
  .res(.mk(dlogis, plogis, qlogis, mean, scale), loc = mean, scale = scale)
}

.laplace_params <- function(mean, std, ...) {
  scale <- std / sqrt(2)
  d <- function(x) 0.5 * exp(-abs(x))
  p <- function(x) ifelse(x < 0, 0.5 * exp(x), 1 - 0.5 * exp(-x))
  q <- function(u) ifelse(u < .5, log(2 * u), -log(2 * (1 - u)))
  .res(.mk(d, p, q, mean, scale), loc = mean, scale = scale)
}

.gumbel_params <- function(mean, std, ...) {
  scale <- std * sqrt(6) / pi
  loc <- mean - scale * EULER_GAMMA
  .res(.mk(function(x) exp(-(x + exp(-x))), function(x) exp(-exp(-x)),
           function(u) -log(-log(u)), loc, scale),
       loc = loc, scale = scale)
}

.rayleigh_params <- function(mean, std, ...) {
  scale <- std / sqrt((4 - pi) / 2)
  loc <- mean - scale * sqrt(pi / 2)
  .res(.mk(function(x) ifelse(x < 0, 0, x * exp(-x^2 / 2)),
           function(x) ifelse(x < 0, 0, 1 - exp(-x^2 / 2)),
           function(u) sqrt(-2 * log(1 - u)), loc, scale),
       loc = loc, scale = scale)
}

.pareto_params <- function(mean, std, ...) {
  if (mean <= 0) stop("Pareto 분포는 평균이 0보다 커야 합니다.")
  cv2 <- (std / mean)^2
  # Var/Mean^2 = 1 / (b*(b-2))  ->  b^2 - 2b - 1/cv2 = 0
  b <- 1 + sqrt(1 + 1 / cv2)
  scale <- mean * (b - 1) / b
  .res(.mk(function(x) ifelse(x < 1, 0, b / x^(b + 1)), function(x) ifelse(x < 1, 0, 1 - x^-b),
           function(u) (1 - u)^(-1 / b), 0, scale),
       b = b, loc = 0, scale = scale)
}

.t_params <- function(mean, std, df = 5, ...) {
  if (df <= 2) stop("t분포는 df(자유도)가 2보다 커야 표준편차를 정의할 수 있습니다.")
  scale <- std / sqrt(df / (df - 2))
  .res(.mk(function(x) dt(x, df), function(x) pt(x, df), function(u) qt(u, df), mean, scale),
       df = df, loc = mean, scale = scale)
}

# 카이제곱분포는 df = 평균으로 정의되며 표준편차는 sqrt(2*df)로 자동 결정됨
.chi2_params <- function(mean, std = NULL, ...) {
  if (mean <= 0) stop("카이제곱분포는 평균(=자유도)이 0보다 커야 합니다.")
  .res(.mk(function(x) dchisq(x, mean), function(x) pchisq(x, mean), function(u) qchisq(u, mean)),
       df = mean, loc = 0, scale = 1)
}

# 이항분포는 시행 횟수 n, 성공확률 p를 직접 입력 (평균/표준편차 미사용)
.binom_params <- function(mean = NULL, std = NULL, n = NULL, p = NULL, ...) {
  if (!isTRUE(n >= 1 && n == round(n) && p >= 0 && p <= 1)) {
    stop("이항분포는 추가 파라미터 n(1 이상의 정수)과 p(0~1)가 필요합니다.")
  }
  .res(.mk(function(x) dbinom(x, n, p), function(x) pbinom(x, n, p), function(u) qbinom(u, n, p),
           discrete = TRUE),
       n = n, p = p)
}

# F분포는 분자/분모 자유도를 직접 입력 (평균/표준편차 미사용)
.f_params <- function(mean = NULL, std = NULL, df1 = NULL, df2 = NULL, ...) {
  if (!isTRUE(df1 > 0 && df2 > 0)) stop("F분포는 추가 파라미터 df1(분자 자유도), df2(분모 자유도)가 0보다 커야 합니다.")
  .res(.mk(function(x) df(x, df1, df2), function(x) pf(x, df1, df2), function(u) qf(u, df1, df2)),
       df1 = df1, df2 = df2)
}

# 코시분포는 평균/표준편차가 정의되지 않음: 입력값을 각각 위치(중앙값)/척도로 사용
.cauchy_params <- function(mean, std, ...) {
  .res(.mk(dcauchy, pcauchy, qcauchy, mean, std), loc = mean, scale = std)
}

# 기하분포(첫 성공까지의 시행 횟수 k = 1, 2, ...): mean = 1/p
.geom_params <- function(mean, std = NULL, ...) {
  if (is.null(mean) || mean < 1) stop("기하분포는 평균이 1 이상이어야 합니다(최소 시행 횟수 1).")
  p <- 1 / mean
  .res(.mk(function(x) dgeom(x, p), function(x) pgeom(x, p), function(u) qgeom(u, p),
           loc = 1, discrete = TRUE),
       p = p)
}

# 음이항분포(성공 r번까지의 실패 횟수): mean = r(1-p)/p, var = r(1-p)/p^2
.nbinom_params <- function(mean, std, ...) {
  if (is.null(mean) || mean <= 0) stop("음이항분포는 평균이 0보다 커야 합니다.")
  v <- std^2
  if (v <= mean) {
    stop("음이항분포는 분산(표준편차^2)이 평균보다 커야 합니다. 분산이 평균 이하이면 이항분포/포아송분포를 고려하세요.")
  }
  p <- mean / v
  r <- mean^2 / (v - mean)
  .res(.mk(function(x) dnbinom(x, r, p), function(x) pnbinom(x, r, p), function(u) qnbinom(u, r, p),
           discrete = TRUE),
       n = r, p = p)
}

# 이산균등분포: low ~ high-1 (high는 배타적, scipy.stats.randint와 동일)
.randint_params <- function(mean, std, ...) {
  if (is.null(mean) || is.null(std)) stop("이산균등분포는 평균과 표준편차가 필요합니다.")
  half <- sqrt(12 * std^2 + 1) / 2
  low <- round(mean - half)
  high <- round(mean + half) + 1
  if (high <= low) high <- low + 1
  N <- high - low
  .res(.mk(function(x) ifelse(x >= low & x < high & x == floor(x), 1 / N, 0),
           function(x) pmin(pmax((floor(x) - low + 1) / N, 0), 1),
           function(u) pmin(pmax(low + ceiling(u * N) - 1, low), high - 1),
           discrete = TRUE),
       low = low, high = high)
}

# 초기하분포: M(모집단), K(모집단 내 성공 요소 수), N(표본 크기)을 직접 입력
.hypergeom_params <- function(mean = NULL, std = NULL, M = NULL, K = NULL, N = NULL, ...) {
  if (is.null(M) || is.null(K) || is.null(N)) {
    stop("초기하분포는 추가 파라미터 M(모집단 크기), K(성공 요소 수), N(표본 크기)이 모두 필요합니다.")
  }
  M <- as.integer(M); K <- as.integer(K); N <- as.integer(N)
  if (!(K > 0 && K <= M && N > 0 && N <= M)) stop("초기하분포는 0 < K <= M 이고 0 < N <= M 을 만족해야 합니다.")
  .res(.mk(function(x) dhyper(x, K, M - K, N), function(x) phyper(x, K, M - K, N),
           function(u) qhyper(u, K, M - K, N), discrete = TRUE),
       M = M, n = K, N = N)
}

.cfg <- function(r_name, needs, extra, fn, discrete = FALSE) {
  list(r_name = r_name, needs = needs, extra = extra, fn = fn, discrete = discrete)
}
ms <- c("mean", "std")

#' 표시이름 -> 분포 설정 (R 분포명, 필요 입력값, 추가 입력값, 변환함수, 이산 여부)
#' @export
DIST_CONFIG <- list(
  "정규분포 (Normal)"         = .cfg("norm",    ms,        character(), .norm_params),
  "t분포 (Student t)"         = .cfg("t",       ms,        "df", .t_params),
  "카이제곱분포 (Chi-square)" = .cfg("chisq",   "mean",    character(), .chi2_params),
  "F분포 (F)"                 = .cfg("f",       character(), c("df1", "df2"), .f_params),
  "이항분포 (Binomial)"       = .cfg("binom",   character(), c("n", "p"), .binom_params, TRUE),
  "이산균등분포 (Discrete Uniform)" = .cfg("randint", ms,  character(), .randint_params, TRUE),
  "균등분포 (Uniform)"        = .cfg("unif",    ms,        character(), .uniform_params),
  "기하분포 (Geometric)"       = .cfg("geom",    "mean",    character(), .geom_params, TRUE),
  "초기하분포 (Hypergeometric)" = .cfg("hypergeom", character(), c("M", "K", "N"), .hypergeom_params, TRUE),
  "지수분포 (Exponential)"    = .cfg("exp",     "mean",    character(), .expon_params),
  "로그정규분포 (Lognormal)"  = .cfg("lnorm",   ms,        character(), .lognorm_params),
  "삼각분포 (Triangular)"     = .cfg("triang",  ms,        character(), .triang_params),
  "베타분포 (Beta)"           = .cfg("beta",    ms,        c("low", "high"), .beta_params),
  "감마분포 (Gamma)"          = .cfg("gamma",   ms,        character(), .gamma_params),
  "와이블분포 (Weibull)"      = .cfg("weibull", ms,        character(), .weibull_params),
  "음이항분포 (Negative Binomial)" = .cfg("nbinom", ms,    character(), .nbinom_params, TRUE),
  "로지스틱분포 (Logistic)"   = .cfg("logis",   ms,        character(), .logistic_params),
  "파레토분포 (Pareto)"       = .cfg("pareto",  ms,        character(), .pareto_params),
  "검벨분포 (Gumbel)"         = .cfg("gumbel",  ms,        character(), .gumbel_params),
  "라플라스분포 (Laplace)"    = .cfg("laplace", ms,        character(), .laplace_params),
  "레일리분포 (Rayleigh)"     = .cfg("rayleigh", ms,       character(), .rayleigh_params),
  "코시분포 (Cauchy)"         = .cfg("cauchy",  ms,        character(), .cauchy_params)
)

#' 정수형 데이터일 때 함께 비교할 이산분포 후보 (초기하분포는 M을 추정할 수 없어 제외)
#' @export
DISCRETE_FIT_CANDIDATES <- c("기하분포 (Geometric)", "음이항분포 (Negative Binomial)",
                             "이산균등분포 (Discrete Uniform)")

# 설정 + 입력값 -> 분포 객체. mean/std가 필요 없는 분포에는 NULL이 전달된다.
.build_dist <- function(label, mean = NULL, std = NULL, extra = list()) {
  cfg <- DIST_CONFIG[[label]]
  if (is.null(cfg)) stop("알 수 없는 분포입니다: ", label)
  if (!"mean" %in% cfg$needs) mean <- NULL
  if (!"std" %in% cfg$needs) std <- NULL
  do.call(cfg$fn, c(list(mean = mean, std = std), extra))
}
