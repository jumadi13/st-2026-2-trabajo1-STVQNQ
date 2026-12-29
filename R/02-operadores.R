# Operadores de diferenciacion y polinomios de rezago.
# Los coeficientes de los polinomios se expresan en orden ascendente:
# c(a0, a1, ..., ap) representa a0 + a1*z + ... + ap*z^p.

.validar_entero_escalar <- function(x, nombre, minimo) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x) ||
      x != as.integer(x) || x < minimo) {
    stop(sprintf("%s debe ser un entero finito mayor o igual que %s.", nombre, minimo),
         call. = FALSE)
  }
  invisible(as.integer(x))
}

diferenciar <- function(y, d = 0, D = 0, s = 1) {
  if (!is.numeric(y) || !is.null(dim(y)) || length(y) < 1L || any(!is.finite(y))) {
    stop("y debe ser un vector numerico, no vacio y con valores finitos.", call. = FALSE)
  }
  .validar_entero_escalar(d, "d", 0)
  .validar_entero_escalar(D, "D", 0)
  .validar_entero_escalar(s, "s", 1)

  z <- as.numeric(y)
  if (d > 0L) {
    for (i in seq_len(d)) {
      if (length(z) < 2L) {
        stop("La serie no tiene observaciones suficientes para la diferencia regular solicitada.",
             call. = FALSE)
      }
      z <- diff(z)
    }
  }
  if (D > 0L) {
    for (i in seq_len(D)) {
      if (length(z) <= s) {
        stop("La serie no tiene observaciones suficientes para la diferencia estacional solicitada.",
             call. = FALSE)
      }
      z <- z[(s + 1L):length(z)] - z[seq_len(length(z) - s)]
    }
  }
  z
}

polinomio_rezago <- function(coef) {
  if (!is.numeric(coef) || length(coef) < 2L || any(!is.finite(coef)) ||
      coef[1L] == 0 || tail(coef, 1L) == 0) {
    stop("Los coeficientes deben ser numericos, finitos y definir un polinomio de grado positivo.",
         call. = FALSE)
  }
  raices <- polyroot(coef)
  data.frame(
    raiz = raices,
    modulo = Mod(raices),
    real = Re(raices),
    imaginaria = Im(raices)
  )
}
