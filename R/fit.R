# 데이터 분포 적합.
# Python 원본은 'distfit' 패키지(MLE)를 사용했지만 R에는 동일한 패키지가 없어,
# DIST_CONFIG의 적률법(mean/std -> 파라미터) 변환을 재사용해 후보를 적합하고
# 경험적 히스토그램 밀도(이산형은 pmf)와의 SSE로 순위를 매긴다.

#' 데이터가 전부 정수에 가까우면 이산분포로 취급
#' @param data numeric vector
#' @export
is_discrete_like <- function(data) all(abs(data - round(data)) <= 1e-8 + 1e-5 * abs(round(data)))

# 연속형 후보와, 데이터로부터 정할 수 있는 추가 파라미터
.CONT_CANDIDATES <- c("정규분포 (Normal)", "로그정규분포 (Lognormal)", "지수분포 (Exponential)",
                      "균등분포 (Uniform)", "삼각분포 (Triangular)", "감마분포 (Gamma)",
                      "베타분포 (Beta)", "와이블분포 (Weibull)", "로지스틱분포 (Logistic)",
                      "라플라스분포 (Laplace)", "검벨분포 (Gumbel)", "레일리분포 (Rayleigh)",
                      "파레토분포 (Pareto)", "t분포 (Student t)")

.score_candidates <- function(labels, mean, std, extras, x, y) {
  rows <- lapply(labels, function(lb) {
    tryCatch({
      r <- .build_dist(lb, mean, std, extras[[lb]])
      m <- r$dist$d(x)
      if (!all(is.finite(m))) return(NULL)
      list(label = lb, r_name = DIST_CONFIG[[lb]]$r_name, params = r$params,
           score = sum((y - m)^2), dist = r$dist)
    }, error = function(e) NULL)
  })
  rows <- Filter(Negate(is.null), rows)
  rows[order(vapply(rows, `[[`, 0, "score"))]
}

#' 정수형 데이터에 대해 이산분포 후보(기하/음이항/이산균등)를 적률법으로 적합
#'
#' @param data 정수형 numeric vector
#' @return 경험적 pmf와의 SSE 오름차순 list. 각 원소: label, r_name, params, score
#' @export
fit_discrete_candidates <- function(data) {
  data <- round(as.numeric(data))
  tab <- table(data)
  vals <- as.numeric(names(tab))
  .score_candidates(DISCRETE_FIT_CANDIDATES, mean(data), sd(data), list(), vals,
                    as.numeric(tab) / sum(tab))
}

#' 데이터에 이론 분포 후보를 적합하고 SSE 순으로 비교
#'
#' @param data numeric vector (NA 제거됨, 5개 이상)
#' @return list(summary, table = data.frame(rank, dist, sse, params), best, discrete)
#' @export
fit_distribution <- function(data) {
  x <- as.numeric(data)
  x <- x[!is.na(x)]
  if (length(x) < 5) stop("최소 5개 이상의 데이터가 필요합니다.")
  m <- mean(x); s <- sd(x)
  kurt <- summarize(x)$kurtosis
  rng <- diff(range(x))
  extras <- list(
    "베타분포 (Beta)" = list(low = min(x) - 0.05 * rng, high = max(x) + 0.05 * rng),
    "t분포 (Student t)" = list(df = if (kurt > 0) max(4 + 6 / kurt, 2.1) else 30)
  )
  h <- hist(x, breaks = "FD", plot = FALSE)
  res <- .score_candidates(.CONT_CANDIDATES, m, s, extras, h$mids, h$density)
  if (!length(res)) stop("적합 가능한 분포가 없습니다.")
  tbl <- data.frame(
    rank = seq_along(res),
    dist = vapply(res, `[[`, "", "label"),
    sse = vapply(res, `[[`, 0, "score"),
    params = vapply(res, function(r) paste(names(r$params), signif(unlist(r$params), 4), sep = "=", collapse = ", "), ""),
    stringsAsFactors = FALSE
  )
  list(summary = summarize(x), table = tbl, best = res[[1]],
       discrete = if (is_discrete_like(x)) fit_discrete_candidates(x) else NULL)
}
