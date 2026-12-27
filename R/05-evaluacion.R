medidas <- function(real, pred) {
  ok <- is.finite(real) & is.finite(pred); if (!any(ok)) return(c(RMSE=NA_real_,MAD=NA_real_,MAPE=NA_real_))
  e <- real[ok]-pred[ok]
  c(RMSE=sqrt(mean(e^2)), MAD=mean(abs(e)), MAPE=mean(abs(e/real[ok]))*100)
}
optimizar <- function(y, metodo, rejilla) {
  n0 <- floor(.8*length(y)); yy <- y[1:n0]
  if (is.data.frame(rejilla) && ncol(rejilla)==0) rejilla <- list(list())
  if (is.data.frame(rejilla)) rejilla <- lapply(seq_len(nrow(rejilla)), function(i) as.list(rejilla[i,,drop=FALSE]))
  curva <- rep(NA_real_,length(rejilla)); mejor <- Inf; parmejor <- NULL
  for (i in seq_along(rejilla)) {
    fit <- try(do.call(metodo,c(list(y=yy),rejilla[[i]])),silent=TRUE)
    if (!inherits(fit,"try-error")) {
      ok <- is.finite(fit$yhat) & seq_along(yy) <= length(fit$yhat)
      if (sum(ok)>=5) { curva[i] <- mean((yy[ok]-fit$yhat[ok])^2); if (is.finite(curva[i]) && curva[i]<mejor) { mejor<-curva[i]; parmejor<-rejilla[[i]] } }
    }
  }
  if (is.null(parmejor)) stop(sprintf("No se encontró ajuste válido en la rejilla (n=%d; candidatos=%d). Revise los argumentos del método y las predicciones finitas.", length(y), length(rejilla)))
  list(parametros=parmejor,mse=mejor,curva=curva,rejilla=rejilla)
}
origen_movil <- function(y, metodo, parametros=list(), H=1, n0=floor(.8*length(y))) {
  if (H<1 || H!=as.integer(H) || n0>length(y)-H) stop("Horizonte u origen inválido")
  origenes <- n0:(length(y)-H); salida <- vector("list",length(origenes))
  for (i in seq_along(origenes)) {
    o <- origenes[i]; fit <- do.call(metodo,c(list(y=y[1:o]),parametros)); pr <- fit$pronosticar(H)
    salida[[i]] <- data.frame(origen=o,fecha_objetivo=o+H,real=y[o+H],pronostico=pr[H],error=y[o+H]-pr[H])
  }
  do.call(rbind,salida)
}
varianza_largo_plazo <- function(y, L=floor(4*(length(y)/100)^(2/9))) {
  n <- length(y); z <- y-mean(y); g0 <- sum(z^2)/n; v <- g0
  if (L>0) for (k in seq_len(min(L,n-1))) { g <- sum(z[1:(n-k)]*z[(k+1):n])/n; v <- v+2*(1-k/(L+1))*g }
  max(v,0)
}
mco_manual <- function(X,y,L=floor(4*(length(y)/100)^(2/9))) {
  X <- as.matrix(X); y <- as.numeric(y); n <- length(y)
  b <- solve(crossprod(X),crossprod(X,y)); e <- as.vector(y-X%*%b); bread <- solve(crossprod(X))
  sigma2 <- sum(e^2)/(n-ncol(X)); vcov_ordinaria <- sigma2*bread
  S <- crossprod(X*e)
  if (L>0) for (k in seq_len(min(L,n-1))) {
    w <- 1-k/(L+1); G <- crossprod(X[(k+1):n,,drop=FALSE]*e[(k+1):n],X[1:(n-k),,drop=FALSE]*e[1:(n-k)])
    S <- S+w*(G+t(G))
  }
  vcov_hac <- bread%*%S%*%bread
  list(coef=as.vector(b),se_ordinaria=sqrt(pmax(diag(vcov_ordinaria),0)),se_robusta=sqrt(pmax(diag(vcov_hac),0)),
       vcov_ordinaria=vcov_ordinaria,vcov_hac=vcov_hac,residuos=e,L=L)
}
jarque_bera_manual <- function(y) {
  n <- length(y); z <- (y-mean(y))/sqrt(mean((y-mean(y))^2)); S <- mean(z^3); K <- mean(z^4)
  JB <- n*(S^2/6+(K-3)^2/24); c(JB=JB,p=1-pchisq(JB,2),asimetria=S,curtosis=K)
}
durbin_watson_manual <- function(e) sum((e[-1]-e[-length(e)])^2)/sum(e^2)
prueba_media_manual <- function(e) {
  n <- length(e); se <- sd(e)/sqrt(n); t0 <- mean(e)/se
  c(media=mean(e),se=se,t=t0,gl=n-1,p=2*pt(-abs(t0),n-1),critico=qt(.975,n-1))
}
validar_errores <- function(e,m=min(floor(length(e)/4),24)) {
  list(media=mean(e),sd=sd(e),t=prueba_media_manual(e),lb=ljung_box(e,m),jb=jarque_bera_manual(e),dw=durbin_watson_manual(e))
}

# Contraste F parcial para comparar dos modelos lineales anidados.
# El modelo restringido debe estar contenido en el modelo completo.
prueba_f_parcial_manual <- function(X_restringido, X_completo, y, tol = 1e-10) {
  if (!is.numeric(y) || is.matrix(y) || length(y) < 1L || any(!is.finite(y))) {
    stop("'y' debe ser un vector numérico finito.", call. = FALSE)
  }
  if (!is.numeric(tol) || length(tol) != 1L || !is.finite(tol) || tol <= 0) {
    stop("'tol' debe ser un escalar positivo y finito.", call. = FALSE)
  }

  X_restringido <- as.matrix(X_restringido)
  X_completo <- as.matrix(X_completo)
  n <- length(y)

  if (!is.numeric(X_restringido) || !is.numeric(X_completo) ||
      nrow(X_restringido) != n || nrow(X_completo) != n ||
      ncol(X_restringido) < 1L || ncol(X_completo) < 1L ||
      any(!is.finite(X_restringido)) || any(!is.finite(X_completo))) {
    stop("Las matrices de diseño deben ser numéricas, finitas y tener n filas.",
         call. = FALSE)
  }

  p_restringido <- ncol(X_restringido)
  p_completo <- ncol(X_completo)
  q <- p_completo - p_restringido
  gl_denominador <- n - p_completo

  if (q <= 0L) {
    stop("El modelo completo debe incluir al menos un parámetro adicional.",
         call. = FALSE)
  }
  if (gl_denominador <= 0L) {
    stop("No hay grados de libertad residuales suficientes para el modelo completo.",
         call. = FALSE)
  }

  qr_restringido <- qr(X_restringido, tol = tol)
  qr_completo <- qr(X_completo, tol = tol)
  if (qr_restringido$rank < p_restringido) {
    stop("La matriz restringida no tiene rango completo.", call. = FALSE)
  }
  if (qr_completo$rank < p_completo) {
    stop("La matriz completa no tiene rango completo.", call. = FALSE)
  }

  X_restringido_proyectada <- qr.fitted(qr_completo, X_restringido)
  error_anidamiento <- max(abs(X_restringido - X_restringido_proyectada))
  escala_X <- max(1, max(abs(X_restringido)))
  if (error_anidamiento > tol * escala_X) {
    stop("El modelo restringido no está anidado en el modelo completo.",
         call. = FALSE)
  }

  beta_restringido <- qr.coef(qr_restringido, y)
  beta_completo <- qr.coef(qr_completo, y)
  residuos_restringido <- as.vector(y - X_restringido %*% beta_restringido)
  residuos_completo <- as.vector(y - X_completo %*% beta_completo)
  SCR_restringido <- sum(residuos_restringido^2)
  SCR_completo <- sum(residuos_completo^2)

  diferencia_SCR <- SCR_restringido - SCR_completo
  tolerancia_SCR <- tol * max(1, SCR_restringido, SCR_completo)
  if (diferencia_SCR < -tolerancia_SCR) {
    stop("La SCR del modelo completo supera la del restringido; revise el anidamiento.",
         call. = FALSE)
  }
  diferencia_SCR <- max(diferencia_SCR, 0)
  cuadrado_medio_residual <- SCR_completo / gl_denominador
  if (!is.finite(cuadrado_medio_residual) || cuadrado_medio_residual <= 0) {
    stop("La varianza residual del modelo completo no permite calcular un F finito.",
         call. = FALSE)
  }

  F <- (diferencia_SCR / q) / cuadrado_medio_residual
  p_valor <- pf(F, df1 = q, df2 = gl_denominador, lower.tail = FALSE)

  list(
    F = as.numeric(F),
    gl_numerador = as.integer(q),
    gl_denominador = as.integer(gl_denominador),
    p_valor = as.numeric(p_valor),
    SCR_restringido = as.numeric(SCR_restringido),
    SCR_completo = as.numeric(SCR_completo),
    diferencia_SCR = as.numeric(diferencia_SCR),
    decision_5pct = if (p_valor < 0.05) "rechazar H0" else "no rechazar H0"
  )
}

