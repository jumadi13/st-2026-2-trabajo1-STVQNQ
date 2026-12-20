# Métodos univariados.
# Cada yhat[t] se calcula usando únicamente y[1:(t-1)].

.validar_serie <- function(y, nombre = "y", minimo = 1L) {
  if (!is.numeric(y) || !is.null(dim(y)) || length(y) < minimo) {
    stop(sprintf("'%s' debe ser un vector numérico de longitud al menos %d.",
                 nombre, minimo), call. = FALSE)
  }
  if (any(!is.finite(y))) {
    stop(sprintf("'%s' debe contener únicamente valores finitos.", nombre),
         call. = FALSE)
  }
  invisible(as.numeric(y))
}

.validar_entero <- function(x, nombre, minimo = 1L, maximo = Inf) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x != floor(x) || x < minimo || x > maximo) {
    stop(sprintf("'%s' debe ser un entero entre %s y %s.",
                 nombre, minimo, maximo), call. = FALSE)
  }
  invisible(as.integer(x))
}

.validar_suavizamiento <- function(x, nombre) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x < 0 || x > 1) {
    stop(sprintf("'%s' debe ser un escalar numérico entre 0 y 1.",
                 nombre), call. = FALSE)
  }
  invisible(as.numeric(x))
}

.validar_horizonte <- function(h) {
  .validar_entero(h, "h", minimo = 0L)
  invisible(as.integer(h))
}

.pronostico_constante <- function(valor) {
  function(h) {
    .validar_horizonte(h)
    rep(as.numeric(valor), as.integer(h))
  }
}

.ajustar_coeficientes <- function(X, y, nombre = "modelo") {
  X <- as.matrix(X)
  ajuste <- qr(X)
  if (ajuste$rank < ncol(X)) {
    stop(sprintf("La matriz del %s no tiene rango completo.", nombre),
         call. = FALSE)
  }
  qr.coef(ajuste, y)
}

ajustar_media <- function(y) {
  .validar_serie(y)
  n <- length(y)
  yh <- rep(NA_real_, n)
  if (n >= 2L) {
    for (t in 2:n) yh[t] <- mean(y[seq_len(t - 1L)])
  }
  list(yhat = yh, pronosticar = .pronostico_constante(mean(y)),
       parametros = list())
}

ajustar_ingenuo <- function(y) {
  .validar_serie(y)
  n <- length(y)
  yh <- rep(NA_real_, n)
  if (n >= 2L) yh[2:n] <- y[seq_len(n - 1L)]
  list(yhat = yh, pronosticar = .pronostico_constante(tail(y, 1L)),
       parametros = list())
}

ajustar_ingenuo_estacional <- function(y, s) {
  .validar_serie(y, minimo = 2L)
  .validar_entero(s, "s", minimo = 1L, maximo = length(y) - 1L)
  n <- length(y)
  yh <- rep(NA_real_, n)
  yh[(s + 1L):n] <- y[seq_len(n - s)]
  pron <- function(h) {
    .validar_horizonte(h)
    if (h == 0L) return(numeric(0))
    vapply(seq_len(h), function(j) {
      y[n - s + (j - 1L) %% s + 1L]
    }, numeric(1))
  }
  list(yhat = yh, pronosticar = pron, parametros = list(s = as.integer(s)))
}

ajustar_mm <- function(y, k) {
  .validar_serie(y)
  .validar_entero(k, "k", minimo = 1L, maximo = length(y))
  n <- length(y)
  yh <- rep(NA_real_, n)
  if (n > k) {
    for (t in (k + 1L):n) yh[t] <- mean(y[(t - k):(t - 1L)])
  }
  list(yhat = yh, pronosticar = .pronostico_constante(mean(tail(y, k))),
       parametros = list(k = as.integer(k)))
}

ajustar_ses <- function(y, alpha) {
  .validar_serie(y, minimo = 2L)
  .validar_suavizamiento(alpha, "alpha")
  n <- length(y)
  yh <- rep(NA_real_, n)
  nivel <- y[1L]
  for (t in 2:n) {
    yh[t] <- nivel
    nivel <- alpha * y[t] + (1 - alpha) * nivel
  }
  list(yhat = yh, pronosticar = .pronostico_constante(nivel),
       parametros = list(alpha = as.numeric(alpha)))
}

ajustar_dmm <- function(y, k) {
  .validar_serie(y, minimo = 2L)
  .validar_entero(k, "k", minimo = 2L,
                  maximo = floor(length(y) / 2L))
  n <- length(y)
  yh <- rep(NA_real_, n)
  for (t in (2L * k):n) {
    m1 <- mean(y[(t - k):(t - 1L)])
    medias <- vapply((t - 2L * k + 1L):(t - k), function(j) {
      mean(y[j:(j + k - 1L)])
    }, numeric(1))
    m2 <- mean(medias)
    a <- 2 * m1 - m2
    b <- 2 * (m1 - m2) / (k - 1)
    yh[t] <- a + b
  }
  pron <- function(h) {
    .validar_horizonte(h)
    if (h == 0L) return(numeric(0))
    m1 <- mean(tail(y, k))
    medias <- vapply((n - 2L * k + 1L):(n - k), function(j) {
      mean(y[j:(j + k - 1L)])
    }, numeric(1))
    m2 <- mean(medias)
    a <- 2 * m1 - m2
    b <- 2 * (m1 - m2) / (k - 1)
    a + b * seq_len(h)
  }
  list(yhat = yh, pronosticar = pron, parametros = list(k = as.integer(k)))
}

ajustar_tendencia <- function(y,
                              tipo = c("lineal", "cuadratica", "exponencial")) {
  tipo <- match.arg(tipo)
  .validar_serie(y, minimo = if (tipo == "cuadratica") 4L else 3L)
  if (tipo == "exponencial" && any(y <= 0)) {
    stop("La tendencia exponencial requiere valores estrictamente positivos.",
         call. = FALSE)
  }

  n <- length(y)
  grado <- if (tipo == "cuadratica") 2L else 1L
  Xfun <- function(t) {
    if (grado == 2L) cbind(1, t, t^2) else cbind(1, t)
  }
  respuesta <- if (tipo == "exponencial") log(y) else y
  yh <- rep(NA_real_, n)
  minimo <- grado + 2L

  if (n >= minimo) {
    for (t in minimo:n) {
      tt <- seq_len(t - 1L)
      b <- .ajustar_coeficientes(Xfun(tt), respuesta[seq_len(t - 1L)],
                                 "modelo de tendencia")
      pred <- sum(Xfun(t) * b)
      yh[t] <- if (tipo == "exponencial") exp(pred) else pred
    }
  }

  b <- .ajustar_coeficientes(Xfun(seq_len(n)), respuesta,
                             "modelo de tendencia")
  pron <- function(h) {
    .validar_horizonte(h)
    if (h == 0L) return(numeric(0))
    z <- Xfun(n + seq_len(h)) %*% b
    if (tipo == "exponencial") as.vector(exp(z)) else as.vector(z)
  }
  list(yhat = yh, pronosticar = pron,
       parametros = list(tipo = tipo, coef = as.vector(b)))
}

ajustar_tendencia_estacional <- function(y, s) {
  .validar_serie(y, minimo = 4L)
  .validar_entero(s, "s", minimo = 2L, maximo = length(y) - 2L)
  n <- length(y)
  Xfun <- function(t) {
    temporada <- (t - 1L) %% s + 1L
    cbind(1, t, 1.0 * outer(temporada, 2:s, "=="))
  }
  yh <- rep(NA_real_, n)
  minimo <- s + 2L

  if (n >= minimo) {
    for (t in minimo:n) {
      tt <- seq_len(t - 1L)
      b <- .ajustar_coeficientes(Xfun(tt), y[seq_len(t - 1L)],
                                 "modelo de tendencia estacional")
      yh[t] <- as.numeric(Xfun(t) %*% b)
    }
  }

  b <- .ajustar_coeficientes(Xfun(seq_len(n)), y,
                             "modelo de tendencia estacional")
  pron <- function(h) {
    .validar_horizonte(h)
    if (h == 0L) return(numeric(0))
    as.vector(Xfun(n + seq_len(h)) %*% b)
  }
  list(yhat = yh, pronosticar = pron,
       parametros = list(s = as.integer(s), coef = as.vector(b)))
}

ajustar_holt <- function(y, alpha, beta) {
  .validar_serie(y, minimo = 2L)
  .validar_suavizamiento(alpha, "alpha")
  .validar_suavizamiento(beta, "beta")
  n <- length(y)
  yh <- rep(NA_real_, n)
  nivel <- y[1L]
  tendencia <- y[2L] - y[1L]

  for (t in 2:n) {
    yh[t] <- nivel + tendencia
    anterior <- nivel
    nivel <- alpha * y[t] + (1 - alpha) * (nivel + tendencia)
    tendencia <- beta * (nivel - anterior) + (1 - beta) * tendencia
  }

  pron <- function(h) {
    .validar_horizonte(h)
    if (h == 0L) return(numeric(0))
    nivel + tendencia * seq_len(h)
  }
  list(yhat = yh, pronosticar = pron,
       parametros = list(alpha = as.numeric(alpha), beta = as.numeric(beta)))
}

ajustar_hw <- function(y, s, alpha, beta, gamma) {
  .validar_serie(y, minimo = 4L)
  .validar_entero(s, "s", minimo = 2L, maximo = floor(length(y) / 2L))
  .validar_suavizamiento(alpha, "alpha")
  .validar_suavizamiento(beta, "beta")
  .validar_suavizamiento(gamma, "gamma")

  n <- length(y)
  nivel <- mean(y[seq_len(s)])
  tendencia <- (mean(y[(s + 1L):(2L * s)]) - nivel) / s
  est <- y[seq_len(s)] - nivel
  yh <- rep(NA_real_, n)

  for (t in (s + 1L):n) {
    j <- (t - s - 1L) %% s + 1L
    yh[t] <- nivel + tendencia + est[j]
    anterior <- nivel
    nivel <- alpha * (y[t] - est[j]) + (1 - alpha) * (nivel + tendencia)
    tendencia <- beta * (nivel - anterior) + (1 - beta) * tendencia
    est[j] <- gamma * (y[t] - nivel) + (1 - gamma) * est[j]
  }

  pron <- function(h) {
    .validar_horizonte(h)
    if (h == 0L) return(numeric(0))
    vapply(seq_len(h), function(j) {
      nivel + j * tendencia + est[(n - s + j - 1L) %% s + 1L]
    }, numeric(1))
  }
  list(yhat = yh, pronosticar = pron,
       parametros = list(s = as.integer(s), alpha = as.numeric(alpha),
                         beta = as.numeric(beta), gamma = as.numeric(gamma)))
}

ajustar_hw_mult <- function(y, s, alpha, beta, gamma) {
  .validar_serie(y, minimo = 4L)
  if (any(y <= 0)) {
    stop("HW multiplicativo requiere valores estrictamente positivos.",
         call. = FALSE)
  }
  .validar_entero(s, "s", minimo = 2L, maximo = floor(length(y) / 2L))
  .validar_suavizamiento(alpha, "alpha")
  .validar_suavizamiento(beta, "beta")
  .validar_suavizamiento(gamma, "gamma")

  n <- length(y)
  nivel <- mean(y[seq_len(s)])
  tendencia <- (mean(y[(s + 1L):(2L * s)]) - nivel) / s
  est <- y[seq_len(s)] / nivel
  yh <- rep(NA_real_, n)

  for (t in (s + 1L):n) {
    j <- (t - s - 1L) %% s + 1L
    yh[t] <- (nivel + tendencia) * est[j]
    anterior <- nivel
    nivel <- alpha * (y[t] / est[j]) + (1 - alpha) * (nivel + tendencia)
    tendencia <- beta * (nivel - anterior) + (1 - beta) * tendencia
    est[j] <- gamma * (y[t] / nivel) + (1 - gamma) * est[j]
  }

  pron <- function(h) {
    .validar_horizonte(h)
    if (h == 0L) return(numeric(0))
    vapply(seq_len(h), function(j) {
      (nivel + j * tendencia) * est[(n - s + j - 1L) %% s + 1L]
    }, numeric(1))
  }
  list(yhat = yh, pronosticar = pron,
       parametros = list(s = as.integer(s), alpha = as.numeric(alpha),
                         beta = as.numeric(beta), gamma = as.numeric(gamma)))
}
