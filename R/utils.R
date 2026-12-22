#' 기술통계량과 주요 백분위수
#' @param data numeric vector (NA는 제거)
#' @return named list: n, mean, std, skewness, kurtosis(excess), p1..p99
#' @export
summarize <- function(data) {
  x <- as.numeric(data)
  x <- x[!is.na(x)]
  m <- mean(x)
  m2 <- mean((x - m)^2)
  pct <- unname(quantile(x, c(.01, .05, .10, .90, .95, .99)))
  list(
    n = length(x), mean = m, std = sd(x),
    skewness = mean((x - m)^3) / m2^1.5,   # scipy.stats.skew와 동일(편향 추정)
    kurtosis = mean((x - m)^4) / m2^2 - 3, # Fisher 정의 (정규분포 = 0)
    p1 = pct[1], p5 = pct[2], p10 = pct[3], p90 = pct[4], p95 = pct[5], p99 = pct[6]
  )
}

#' 양의 준정부호가 아닌 상관행렬을 가장 가까운 상관행렬로 보정 (고유값 clip)
#' @param M 대칭 상관행렬
#' @param eps 고유값 하한
#' @export
nearest_psd_corr <- function(M, eps = 1e-6) {
  M <- (M + t(M)) / 2
  e <- eigen(M, symmetric = TRUE)
  P <- e$vectors %*% diag(pmax(e$values, eps), nrow = length(e$values)) %*% t(e$vectors)
  d <- sqrt(diag(P))
  out <- P / outer(d, d)
  diag(out) <- 1
  out
}

.trunc_bounds <- function(dist, a, b) {
  lo <- if (is.null(a)) 0 else dist$p(if (dist$discrete) a - 1 else a)
  hi <- if (is.null(b)) 1 else dist$p(b)
  if (hi <= lo) stop("지정한 a~b 범위에서 유효한 확률 구간을 만들 수 없습니다. 분포의 값 범위를 확인하세요.")
  c(lo, hi)
}

#' 이미 만들어진 균등난수 U(0~1, 예: 코퓰러)를 a~b 절단분포의 분위수로 변환
#' @param dist DIST_CONFIG의 fn()이 돌려준 `dist` 객체
#' @param U 0~1 사이 numeric
#' @param a,b 절단 하한/상한 (NULL이면 제한 없음)
#' @export
truncated_ppf_from_u <- function(dist, U, a = NULL, b = NULL) {
  if (is.null(a) && is.null(b)) return(dist$q(U))
  lh <- .trunc_bounds(dist, a, b)
  dist$q(lh[1] + U * (lh[2] - lh[1]))
}

# 0/1 경계에서 +-Inf가 나오지 않도록 U를 안쪽으로 당긴다.
.safe_u <- function(n) pmin(pmax(runif(n), 1e-12), 1 - 1e-12)

#' a~b 절단분포에서 정확히 n개의 난수를 추출 (단순 클리핑이 아님)
#' @inheritParams truncated_ppf_from_u
#' @param n 개수
#' @export
truncated_rvs <- function(dist, n, a = NULL, b = NULL) {
  truncated_ppf_from_u(dist, .safe_u(n), a, b)
}
