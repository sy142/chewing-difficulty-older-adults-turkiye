SL.glm.ns <- function(Y, X, newX, family, obsWeights, ...) {
  digerleri <- setdiff(names(X), "yas")
  f <- if ("yas" %in% names(X)) stats::as.formula(paste("Y ~ splines::ns(yas, df = 3)", if (length(digerleri)) paste("+", paste(digerleri, collapse = " + ")) else "")) else Y ~ .
  fit <- suppressWarnings(stats::glm(f, data = cbind(Y = Y, X), family = family, weights = obsWeights))
  pred <- suppressWarnings(stats::predict(fit, newdata = newX, type = "response"))
  list(pred = pred, fit = list(object = fit))
}

kor_tara <- function(Y, X, obsWeights, en_cok = 10L) {
  M <- as.matrix(X)
  wn <- obsWeights / sum(obsWeights)
  my <- sum(wn * Y)
  r <- apply(M, 2, function(x) {
    mx <- sum(wn * x)
    vx <- sum(wn * (x - mx)^2)
    if (vx <= 0) return(0)
    abs(sum(wn * (x - mx) * (Y - my))) / sqrt(vx * sum(wn * (Y - my)^2))
  })
  head(names(sort(r, decreasing = TRUE)), en_cok)
}

SL.glm.int.scr <- function(Y, X, newX, family, obsWeights, ...) {
  sec <- kor_tara(Y, X, obsWeights)
  if ("A" %in% names(X)) sec <- unique(c("A", sec))
  if (length(sec) < 2) sec <- unique(c(sec, setdiff(names(X), sec)))[1:2]
  Xs <- X[, sec, drop = FALSE]
  fit <- suppressWarnings(stats::glm(Y ~ .^2, data = cbind(Y = Y, Xs), family = family, weights = obsWeights))
  pred <- suppressWarnings(stats::predict(fit, newdata = newX[, sec, drop = FALSE], type = "response"))
  list(pred = pred, fit = list(object = fit, secilen = sec))
}

SL.earth.u <- function(Y, X, newX, family, obsWeights, ...) {
  fit <- earth::earth(x = X, y = Y, degree = 2, penalty = 3, nk = max(21, 2 * ncol(X) + 1), pmethod = "backward", glm = list(family = stats::binomial))
  pred <- as.numeric(stats::predict(fit, newdata = newX, type = "response"))
  list(pred = pred, fit = list(object = fit))
}

SL.glmnet.5 <- function(Y, X, newX, family, obsWeights, ...) {
  SuperLearner::SL.glmnet(Y, X, newX, family, obsWeights, alpha = 1, nfolds = 5)
}

SL.ranger.t <- function(Y, X, newX, family, obsWeights, ...) {
  SuperLearner::SL.ranger(Y, X, newX, family, obsWeights, num.trees = 300, min.node.size = 10, num.threads = 1, verbose = FALSE)
}

SL.xgb <- function(Y, X, newX, family, obsWeights, ...) {
  dtr <- xgboost::xgb.DMatrix(as.matrix(X), label = Y, weight = obsWeights, nthread = 1)
  par <- list(objective = "binary:logistic", eta = 0.05, max_depth = 3, min_child_weight = 5, subsample = 0.8, colsample_bytree = 0.8, nthread = 1, seed = sample.int(1e6, 1))
  fit <- xgboost::xgb.train(params = par, data = dtr, nrounds = 150, verbose = 0)
  pred <- stats::predict(fit, xgboost::xgb.DMatrix(as.matrix(newX), nthread = 1))
  list(pred = pred, fit = list(object = fit))
}

sl_kutuphane <- c("SL.mean", "SL.glm.ns", "SL.glm.int.scr", "SL.glmnet.5", "SL.gam", "SL.earth.u", "SL.ranger.t", "SL.xgb")

ogrenici_uydur <- function(ad, Y, X, newX, w) {
  f <- get(ad)
  sonuc <- tryCatch(suppressWarnings(f(Y = Y, X = X, newX = newX, family = stats::binomial(), obsWeights = w, id = seq_along(Y))$pred), error = function(e) NULL)
  if (is.null(sonuc) || length(sonuc) != nrow(newX) || any(!is.finite(sonuc))) return(list(pred = rep(sum(w * Y) / sum(w), nrow(newX)), hata = TRUE))
  list(pred = pmin(pmax(as.numeric(sonuc), 0), 1), hata = FALSE)
}

sl_capraz <- function(Y, X, w, katlar, kutuphane = sl_kutuphane, alternatif = list(), tohum = 1L) {
  V <- max(katlar)
  n <- length(Y)
  L <- length(kutuphane)
  Z <- matrix(NA_real_, n, L, dimnames = list(NULL, kutuphane))
  Za <- lapply(alternatif, function(a) Z)
  hata <- matrix(FALSE, V, L, dimnames = list(NULL, kutuphane))
  for (v in seq_len(V)) {
    te <- which(katlar == v)
    tr <- which(katlar != v)
    yeniX <- do.call(rbind, c(list(X[te, , drop = FALSE]), lapply(alternatif, function(a) a[te, , drop = FALSE])))
    wtr <- w[tr] / mean(w[tr])
    for (l in seq_len(L)) {
      set.seed(tohum + 1000L * v + l)
      o <- ogrenici_uydur(kutuphane[l], Y[tr], X[tr, , drop = FALSE], yeniX, wtr)
      hata[v, l] <- o$hata
      Z[te, l] <- o$pred[seq_along(te)]
      for (k in seq_along(alternatif)) Za[[k]][te, l] <- o$pred[k * length(te) + seq_along(te)]
    }
  }
  yontem <- SuperLearner::method.NNLS()
  ag <- yontem$computeCoef(Z = Z, Y = Y, libraryNames = kutuphane, verbose = FALSE, obsWeights = w / mean(w))
  ag$coef <- stats::setNames(as.numeric(ag$coef), kutuphane)
  tahmin <- function(M) as.numeric(M %*% ag$coef)
  list(pred = tahmin(Z), alternatif = lapply(Za, tahmin), coef = ag$coef, cvRisk = ag$cvRisk, hata = colSums(hata), Z = Z)
}

tmle_kur <- function(Y, A, W, w, hh, katlar, gbound, tohum, g_hazir = NULL, kutuphane = sl_kutuphane) {
  if (is.null(g_hazir)) g_hazir <- sl_capraz(A, W, w, katlar, kutuphane, tohum = tohum)
  XA <- cbind(A = A, W)
  sl_q <- sl_capraz(Y, XA, w, katlar, kutuphane, alternatif = list(A0 = cbind(A = 0, W), A1 = cbind(A = 1, W)), tohum = tohum + 7L)
  Qm <- cbind(Q0W = sl_q$alternatif$A0, Q1W = sl_q$alternatif$A1)
  fit <- suppressWarnings(tmle::tmle(Y = Y, A = A, W = W, Q = Qm, g1W = g_hazir$pred, family = "binomial", id = hh, obsWeights = w, gbound = gbound,
                                      g.SL.library = "SL.glm", Q.SL.library = "SL.glm", prescreenW.g = FALSE, evalATT = TRUE))
  es <- fit$estimates
  list(ATE = es$ATE$psi, ATE_se = sqrt(es$ATE$var.psi), ATE_ci = es$ATE$CI,
       ATT = es$ATT$psi, ATT_se = sqrt(es$ATT$var.psi), ATT_ci = es$ATT$CI,
       EY1 = es$EY1$psi, EY0 = es$EY0$psi, RR = es$RR$psi, RR_ci = es$RR$CI,
       g = g_hazir, q = sl_q[c("coef", "cvRisk", "hata")], Q0 = Qm[, "Q0W"], Q1 = Qm[, "Q1W"],
       Qstar = fit$Qstar, gbound = fit$gbound, gbound_ATT = fit$gbound.ATT)
}
