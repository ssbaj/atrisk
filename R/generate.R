#' 분포 생성기: 분포/평균/표준편차/자료수로 난수를 생성한다
#'
#' a~b 범위를 벗어나는 값은 제거한다(남는 개수는 n보다 작을 수 있음).
#' 제거 전 전체 표본은 `full`에 남는다.
#'
#' @param label DIST_CONFIG의 이름 (예: "정규분포 (Normal)")
#' @param mean,std 평균/표준편차 (분포에 따라 불필요)
#' @param n 자료수
#' @param seed 난수 시드 (NULL이면 설정 안 함)
#' @param a,b 최소/최대값 (NULL이면 제한 없음)
#' @param extra 추가 파라미터 list, 예: `list(df = 5)`, `list(low = 0, high = 1)`
#' @return list(label, params, dist, data, full, a, b, summary)
#' @export
generate_distribution <- function(label, mean = NULL, std = NULL, n = 1000, seed = NULL,
                                  a = NULL, b = NULL, extra = list()) {
  if (n < 2) stop("자료수(n)는 2 이상이어야 합니다.")
  if (!is.null(a) && !is.null(b) && a >= b) stop("최소값 a는 최대값 b보다 작아야 합니다.")
  if (!is.null(seed)) set.seed(seed)
  r <- .build_dist(label, mean, std, extra)
  full <- r$dist$q(pmin(pmax(runif(n), 1e-12), 1 - 1e-12))
  keep <- rep(TRUE, n)
  if (!is.null(a)) keep <- keep & full >= a
  if (!is.null(b)) keep <- keep & full <= b
  data <- full[keep]
  if (length(data) < 2) stop("지정한 a~b 범위 내에 남는 데이터가 거의 없습니다. 범위를 조정하세요.")
  structure(list(label = label, params = r$params, dist = r$dist, data = data, full = full,
                 a = a, b = b, summary = summarize(data)), class = "atrisk_gen")
}

#' 다변수 상관관계 생성기 (NORTA / Gaussian copula)
#'
#' 목표 상관행렬의 Cholesky 분해로 상관된 표준정규 난수를 만들고, 정규 CDF -> 목표 분포의
#' 역함수로 변환한다. 비선형 변환이므로 결과 상관계수는 입력값과 근사적으로만 일치한다.
#'
#' @param vars 변수 설정 list의 list. 각 원소: `list(name, dist, mean, std, extra)`
#' @param corr k x k 목표 상관행렬 (대칭, 대각선 1)
#' @param n 자료수 (10 이상)
#' @param seed 난수 시드
#' @return list(data = data.frame, achieved = 실제 상관행렬, target, summary = list)
#' @export
generate_correlated <- function(vars, corr, n = 1000, seed = NULL) {
  k <- length(vars)
  if (k < 2) stop("변수는 2개 이상이어야 합니다.")
  if (n < 10) stop("자료수(n)는 10 이상으로 입력하세요.")
  corr <- as.matrix(corr)
  if (!all(dim(corr) == k)) stop("상관행렬의 크기가 변수 개수와 다릅니다.")
  off <- corr[upper.tri(corr)]
  if (any(abs(off) > 0.999)) stop("상관계수는 -1~1 사이여야 합니다.")

  dists <- lapply(vars, function(v) .build_dist(v$dist, v$mean, v$std, if (is.null(v$extra)) list() else v$extra))
  names <- vapply(seq_len(k), function(i) {
    nm <- trimws(if (is.null(vars[[i]]$name)) "" else vars[[i]]$name)
    if (nzchar(nm)) nm else "Var"
  }, "")

  if (!is.null(seed)) set.seed(seed)
  # chol()은 R'R = C 인 상삼각 R을 돌려주므로 Z = W %*% R (Python의 W %*% t(L))과 같다.
  Z <- matrix(rnorm(n * k), n, k) %*% chol(nearest_psd_corr(corr))
  U <- pmin(pmax(pnorm(Z), 1e-12), 1 - 1e-12)
  X <- vapply(seq_len(k), function(i) dists[[i]]$dist$q(U[, i]), numeric(n))
  colnames(X) <- make.unique(names)
  data <- as.data.frame(X)
  list(data = data, achieved = cor(X), target = corr,
       summary = lapply(data, summarize),
       dist_names = vapply(vars, function(v) DIST_CONFIG[[v$dist]]$r_name, ""))
}
