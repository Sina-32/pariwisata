# ============================================================
# FUNGSI STATISTIK GLOBAL
# ============================================================


# 1. Penjumlahan nilai valid

safe_sum <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  sum(x)
}


# 2. Statistik deskriptif

calc_descriptive <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) {
    return(
      tibble::tibble(
        n = 0L,
        mean = NA_real_,
        median = NA_real_,
        minimum = NA_real_,
        maximum = NA_real_,
        rentang = NA_real_,
        sd = NA_real_
      )
    )
  }
  
  tibble::tibble(
    n = length(x),
    mean = mean(x),
    median = stats::median(x),
    minimum = min(x),
    maximum = max(x),
    rentang = max(x) - min(x),
    sd = if (length(x) > 1) stats::sd(x) else NA_real_
  )
}


# 3. Persentase dan kontribusi

hitung_persentase <- function(x, na.rm = TRUE) {
  total <- sum(x, na.rm = na.rm)
  if (!is.finite(total) || total <= 0) {
    return(rep(NA_real_, length(x)))
  }
  100 * x / total
}


# 4. Persentase perubahan

hitung_persen_perubahan <- function(baru, lama) {
  dplyr::if_else(
    is.finite(baru) &
      is.finite(lama) &
      lama > 0,
    100 * (baru - lama) / lama,
    NA_real_
  )
}


# 5. Pemeringkatan dari nilai tertinggi

hitung_peringkat <- function(x) {
  x[!is.finite(x)] <- NA_real_
  rank(
    -x,
    ties.method = "min",
    na.last = "keep"
  )
}


# 6. Kuartil pertama dan ketiga

hitung_kuartil <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) {
    return(rep(NA_real_, 2))
  }
  stats::quantile(
    x,
    probs = c(0.25, 0.75),
    names = FALSE
  )
}