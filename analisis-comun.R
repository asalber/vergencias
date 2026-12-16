# Configuración, datos y funciones comunes a datos-metodos.qmd,
# analisis-sin-medidas-repetidas.qmd, analisis-medidas-repetidas.qmd y resumen.qmd

suppressMessages({
  library(dplyr); library(tidyr); library(ggplot2)
  library(lme4); library(lmerTest); library(glmmTMB); library(geepack)
  library(car); library(splines); library(knitr); library(psych)
  library(GGally); library(rmcorr)
})
options(knitr.kable.NA = "", digits = 3)
set.seed(2026)
theme_set(theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank()))
COL_AZUL <- "#257de0"; COL_ROJO <- "#ec4647"; COL_GRIS <- "#efefef"; COL_NAR <- "#f47230"

verg   <- c("VHL.BT1","VHL.BT2","VHL.BN1","VHL.BN2",
            "VHC.BT1","VHC.BT2","VHC.BT3","VHC.BN1","VHC.BN2","VHC.BN3")
forias <- c("FVL","FVC","FLC")
otras  <- c("ACA","CCF","AAOD")
preds  <- c(verg, forias, otras)
grupo  <- setNames(c(rep("Vergencia",10), rep("Foria",3), rep("Otra",3)), preds)
defectos <- c("AMETROPIA.D","AST.D","PRE.D")
nombre_def <- c(AMETROPIA.D = "Ametropía", AST.D = "Astigmatismo", PRE.D = "Presbicia")

# ---- Datos ---------------------------------------------------------------
d0 <- read.csv("data/datos.preprocesados.csv", check.names = FALSE)
d0$PAC <- paste(d0$PACIENTE, d0$FECHA.NACIMIENTO)          # paciente = iniciales + nacimiento
dup <- duplicated(d0[, c("PAC", "FECHA.REVISION")])          # misma persona y misma fecha

dR <- d0[!dup, ] |>
  filter(if_all(all_of(c(preds, defectos, "EDAD", "SEXO")), ~ !is.na(.))) |>
  mutate(PAC  = factor(PAC),
         SEXO = factor(SEXO, levels = c("M", "H"), labels = c("Mujer", "Hombre")),
         AMET.ABS = abs(AMETROPIA.D), AST.ABS = -AST.D,
         AMET.SI = as.integer(AMETROPIA.D != 0),
         AST.SI  = as.integer(AST.D != 0),
         PRE.SI  = as.integer(PRE.D > 0)) |>
  arrange(PAC, FECHA.REVISION)

# Sin medidas repetidas: última revisión de cada paciente
dU <- dR |> group_by(PAC) |> slice_max(FECHA.REVISION, n = 1, with_ties = FALSE) |> ungroup()

presencia <- c(AMETROPIA.D = "AMET.SI", AST.D = "AST.SI", PRE.D = "PRE.SI")

# ---- Funciones comunes ---------------------------------------------------
estadisticos <- function(x) c(n = sum(!is.na(x)), Media = mean(x), DT = sd(x),
  Mín = min(x), P25 = unname(quantile(x, .25)), Mediana = median(x),
  P75 = unname(quantile(x, .75)), Máx = max(x), `% ceros` = 100 * mean(x == 0),
  Asimetría = psych::skew(x))

tabla_desc <- function(dd, vars, cap) {
  t(sapply(dd[, vars], estadisticos)) |> as.data.frame() |>
    tibble::rownames_to_column("Variable") |>
    kable(digits = 2, caption = cap)
}

histos <- function(dd, vars, ncol = 4, bins = 25) {
  dd |> select(all_of(vars)) |> pivot_longer(everything()) |>
    mutate(name = factor(name, vars)) |>
    ggplot(aes(value)) +
    geom_histogram(bins = bins, fill = COL_AZUL, colour = "white", linewidth = .3) +
    facet_wrap(~ name, scales = "free", ncol = ncol) +
    labs(x = NULL, y = "Frecuencia")
}

# Diagramas de caja y datos atípicos (criterio de Tukey: fuera de Q1 − 1,5·RIC y Q3 + 1,5·RIC)
cajas <- function(dd, vars, ncol = 5) {
  dd |> select(all_of(vars)) |> pivot_longer(everything()) |>
    mutate(name = factor(name, vars)) |>
    ggplot(aes(x = 0, y = value)) +
    geom_boxplot(fill = COL_AZUL, alpha = .35, width = .6,
                 outlier.colour = COL_ROJO, outlier.size = 1.4) +
    facet_wrap(~ name, scales = "free_y", ncol = ncol) +
    labs(x = NULL, y = NULL) +
    theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(),
          panel.grid.major.x = element_blank())
}

atipicos_largo <- function(dd, vars) {
  bind_rows(lapply(vars, function(v) {
    x <- dd[[v]]; q <- quantile(x, c(.25, .75)); r <- diff(q)
    lim <- c(q[1] - 1.5 * r, q[2] + 1.5 * r)
    dd[x < lim[1] | x > lim[2], ] |>
      transmute(ID, REVISION, Variable = v, Valor = .data[[v]],
                Lím.inf = unname(lim[1]), Lím.sup = unname(lim[2]))
  }))
}

tabla_atipicos <- function(dd, vars, cap) {
  a <- atipicos_largo(dd, vars)
  lims <- t(sapply(vars, function(v) {
    q <- quantile(dd[[v]], c(.25, .75)); r <- diff(q)
    c(Lím.inf = unname(q[1] - 1.5 * r), Lím.sup = unname(q[2] + 1.5 * r))
  }))
  tibble(Variable = vars, Lím.inf = lims[, 1], Lím.sup = lims[, 2]) |>
    left_join(a |> group_by(Variable) |>
                summarise(n = n(),
                          `Valores atípicos (frecuencia)` = {
                            t <- table(Valor); paste0(names(t), " (", t, ")", collapse = ", ")
                          }), by = "Variable") |>
    mutate(n = coalesce(n, 0L), `%` = 100 * n / nrow(dd),
           `Valores atípicos (frecuencia)` = coalesce(`Valores atípicos (frecuencia)`, "")) |>
    relocate(`%`, .after = n) |>
    kable(digits = 2, caption = cap)
}

# Casos que conviene revisar por un experto: valores imposibles o incoherentes entre sí,
# adiciones antes de la edad de la presbicia y valores extremos (fuera de Q1 − 3·RIC, Q3 + 3·RIC)
casos_revisar <- function(dd) {
  num <- function(x) vapply(x, function(v) format(v, decimal.mark = ",", digits = 7,
                                                  drop0trailing = TRUE), character(1))
  caso <- function(fila, criterio, detalle)
    tibble(ID = dd$ID[fila], REVISION = dd$REVISION[fila], EDAD = dd$EDAD[fila],
           Criterio = rep(criterio, length(fila)), Detalle = detalle)
  out <- list()
  # Rotura o borrosidad negativa en escalas que empiezan en 0 (ver data/variables.csv)
  for (v in c("VHL.BT1", "VHL.BN1", "VHC.BT1", "VHC.BN1")) {
    f <- which(dd[[v]] < 0)
    out[[length(out) + 1]] <- caso(f, "Valor negativo fuera de la escala",
                                   paste0(v, " = ", num(dd[[v]][f])))
  }
  # Rotura de 0 en lejos
  for (v in c("VHL.BT1", "VHL.BN1")) {
    f <- which(dd[[v]] == 0)
    out[[length(out) + 1]] <- caso(f, "Rotura igual a 0", paste0(v, " = 0"))
  }
  # Recobro mayor que la rotura
  for (p in list(c("VHL.BT1", "VHL.BT2"), c("VHL.BN1", "VHL.BN2"),
                 c("VHC.BT2", "VHC.BT3"), c("VHC.BN2", "VHC.BN3"))) {
    f <- which(dd[[p[2]]] > dd[[p[1]]])
    out[[length(out) + 1]] <- caso(f, "Recobro mayor que la rotura",
      paste0(p[2], " = ", num(dd[[p[2]]][f]), " > ", p[1], " = ", num(dd[[p[1]]][f])))
  }
  # Borrosidad (cuando existe) mayor que la rotura
  for (p in list(c("VHC.BT1", "VHC.BT2"), c("VHC.BN1", "VHC.BN2"))) {
    f <- which(dd[[p[1]]] > 0 & dd[[p[1]]] > dd[[p[2]]])
    out[[length(out) + 1]] <- caso(f, "Borrosidad mayor que la rotura",
      paste0(p[1], " = ", num(dd[[p[1]]][f]), " > ", p[2], " = ", num(dd[[p[2]]][f])))
  }
  # Adición antes de la edad de la presbicia
  f <- which(dd$PRE.D > 0 & dd$EDAD < 35)
  out[[length(out) + 1]] <- caso(f, "Adición antes de los 35 años",
                                 paste0("PRE.D = ", num(dd$PRE.D[f])))
  # Valores extremos (no se aplica a variables con RIC = 0)
  for (v in c(defectos, preds)) {
    q <- quantile(dd[[v]], c(.25, .75)); r <- diff(q)
    if (r == 0) next
    lim <- c(q[1] - 3 * r, q[2] + 3 * r)
    f <- which(dd[[v]] < lim[1] | dd[[v]] > lim[2])
    out[[length(out) + 1]] <- caso(f, "Valor extremo (> 3 RIC)",
      paste0(v, " = ", num(dd[[v]][f]), " (límites ", num(lim[1]), " y ", num(lim[2]), ")"))
  }
  bind_rows(out) |> arrange(ID, Criterio)
}

sexo_edad <- function(dd, unidad) {
  ts <- dd |> count(SEXO) |> mutate(`%` = 100 * n / sum(n))
  te <- dd |> group_by(SEXO) |>
    summarise(n = n(), Media = mean(EDAD), DT = sd(EDAD), Mediana = median(EDAD),
              Mín = min(EDAD), Máx = max(EDAD)) |>
    bind_rows(dd |> summarise(SEXO = "Total", n = n(), Media = mean(EDAD), DT = sd(EDAD),
                              Mediana = median(EDAD), Mín = min(EDAD), Máx = max(EDAD)) |>
                mutate(SEXO = factor(SEXO)))
  list(ts = ts, te = te,
       g = ggplot(dd, aes(EDAD, fill = SEXO)) +
         geom_histogram(binwidth = 5, boundary = 0, colour = "white", linewidth = .3) +
         facet_wrap(~ SEXO, ncol = 1) +
         scale_fill_manual(values = c(Mujer = COL_AZUL, Hombre = COL_NAR), guide = "none") +
         labs(x = "Edad (años)", y = unidad))
}

# Matriz de correlaciones con ggcorr. Se le pasa un data frame (y el método) o una
# matriz de correlaciones ya calculada (cor_matrix).
matriz_cor <- function(dd = NULL, metodo = "pearson", cor_matrix = NULL, titulo = NULL) {
  ggcorr(dd, method = c("pairwise", metodo), cor_matrix = cor_matrix,
         low = COL_AZUL, mid = COL_GRIS, high = COL_ROJO, limits = c(-1, 1), name = "r",
         label = TRUE, label_size = 2.6, label_round = 2,
         hjust = 0.9, size = 3, layout.exp = 2) +
    labs(title = titulo)
}

# Matriz de correlaciones entre los defectos (columnas) y las variables independientes (filas).
# df tiene una fila por pareja; fill es la correlación y lab la etiqueta de cada celda.
heat <- function(df, fill, lab, x, y, lim = c(-.6, .6), titulo = NULL) {
  ggplot(df, aes(.data[[x]], factor(.data[[y]], rev(preds)), fill = .data[[fill]])) +
    geom_tile(colour = "white", linewidth = 1) +
    geom_text(aes(label = .data[[lab]]), size = 3.2) +
    scale_fill_gradient2(low = COL_AZUL, mid = COL_GRIS, high = COL_ROJO, midpoint = 0,
                         limits = lim, oob = scales::squish, name = "r") +
    labs(x = NULL, y = NULL, title = titulo)
}

# Forest plot que compara cada efecto sin y con ajuste por edad (columna Ajuste);
# facet es la columna que separa los paneles.
forest_ajuste <- function(r, facet, xlab = "β (D) por 1 DT del predictor") {
  r |> mutate(Predictor = factor(Predictor, rev(preds)),
              Ajuste = factor(Ajuste, c("Sin edad", "Con edad")),
              Sig = factor(ifelse(p_FDR < .05, "FDR < 0,05", "No significativo"),
                           c("FDR < 0,05", "No significativo"))) |>
    ggplot(aes(Efecto, Predictor, colour = Ajuste, shape = Sig,
               group = factor(Ajuste, rev(levels(Ajuste))))) +
    geom_vline(xintercept = 0, colour = "grey60") +
    geom_pointrange(aes(xmin = IC_inf, xmax = IC_sup), orientation = "y",
                    position = position_dodge(width = .6), size = .35, linewidth = .6) +
    facet_wrap(vars(.data[[facet]]), nrow = 1, scales = "free_x") +
    scale_colour_manual(values = c("Sin edad" = COL_AZUL, "Con edad" = COL_NAR), name = NULL) +
    scale_shape_manual(values = c("FDR < 0,05" = 16, "No significativo" = 1), name = NULL,
                       drop = FALSE) +
    labs(x = xlab, y = NULL) + theme(legend.position = "top")
}

# PCA de las 10 vergencias (se recalcula en cada conjunto de datos)
hacer_pca <- function(dd) {
  p <- prcomp(dd[, verg], scale. = TRUE)
  k <- sum(p$sdev^2 > 1)
  sc <- scale(p$x[, 1:k, drop = FALSE]); colnames(sc) <- paste0("PC", 1:k)
  list(pca = p, k = k, scores = as.data.frame(sc))
}
tabla_pca <- function(pp) {
  ev <- pp$pca$sdev^2
  list(var = data.frame(Componente = paste0("PC", seq_along(ev)), Autovalor = ev,
                        `% varianza` = 100 * ev / sum(ev),
                        `% acumulado` = 100 * cumsum(ev) / sum(ev), check.names = FALSE)[1:6, ],
       cargas = as.data.frame(pp$pca$rotation[, 1:pp$k]) |> tibble::rownames_to_column("Vergencia"))
}

prep_z <- function(dd) {
  for (v in preds) dd[[paste0("z_", v)]] <- as.numeric(scale(dd[[v]]))
  dd
}
x_orig <- paste0("z_", preds)
x_pca  <- function(k) c(paste0("PC", 1:k), paste0("z_", c(forias, otras)))

# Extracción de coeficientes de cualquier modelo
coefs <- function(m, terms) {
  if (inherits(m, "geeglm")) {
    s <- summary(m)$coefficients; cse <- "Std.err"; cp <- "Pr(>|W|)"
  } else if (inherits(m, "glmmTMB")) {
    s <- summary(m)$coefficients$cond; cse <- "Std. Error"; cp <- "Pr(>|z|)"
  } else {
    s <- summary(m)$coefficients; cse <- "Std. Error"; cp <- colnames(s)[ncol(s)]
  }
  data.frame(term = terms, est = s[terms, "Estimate"], se = s[terms, cse], p = s[terms, cp],
             row.names = NULL)
}
formatea <- function(r, escala) {
  tr <- if (escala == "lineal") identity else exp
  r |> mutate(p_Holm = p.adjust(p, "holm"), p_FDR = p.adjust(p, "BH"),
              Efecto = tr(est), IC_inf = tr(est - 1.96 * se), IC_sup = tr(est + 1.96 * se),
              Medida = c(lineal = "β", logit = "OR", gamma = "Razón de medias")[escala],
              Predictor = sub("^z_", "", term))
}
tabla_coef <- function(r, cap) {
  r |> transmute(Predictor, Medida,
                 `Efecto (IC 95 %)` = sprintf("%.3f (%.3f; %.3f)", Efecto, IC_inf, IC_sup),
                 p = signif(p, 3), `p Holm` = signif(p_Holm, 3), `p FDR` = signif(p_FDR, 3),
                 ` ` = ifelse(p_FDR < .05, "*", "")) |>
    kable(row.names = FALSE, caption = cap)
}
forest <- function(r, xlab = "Efecto por 1 DT del predictor", log = FALSE) {
  g <- r |> mutate(Predictor = factor(Predictor, rev(unique(Predictor))),
              Modelo = factor(Modelo, unique(Modelo)),
              Sig = ifelse(p_FDR < .05, "Significativo (FDR < 0,05)", "No significativo"),
              ref = ifelse(Medida == "β", 0, 1)) |>
    ggplot(aes(Efecto, Predictor, colour = Sig)) +
    geom_vline(aes(xintercept = ref), colour = "grey60") +
    geom_errorbarh(aes(xmin = IC_inf, xmax = IC_sup), height = 0, linewidth = .6) +
    geom_point(size = 2.2) +
    facet_wrap(~ Modelo, scales = "free_x", nrow = 1) +
    scale_colour_manual(values = c("Significativo (FDR < 0,05)" = COL_ROJO,
                                   "No significativo" = "grey55"), name = NULL, drop = FALSE) +
    labs(x = xlab, y = NULL) + theme(legend.position = "top")
  if (log) g + scale_x_log10() else g
}

# Especificaciones de los modelos en dos partes (presencia y magnitud)
dp_specs <- function(dd) list(
  "Ametropía: presencia"    = list(y = "AMET.SI",  esc = "logit", dd = dd),
  "Ametropía: magnitud"     = list(y = "AMET.ABS", esc = "gamma", dd = filter(dd, AMET.ABS > 0)),
  "Astigmatismo: presencia" = list(y = "AST.SI",   esc = "logit", dd = dd),
  "Astigmatismo: magnitud"  = list(y = "AST.ABS",  esc = "gamma", dd = filter(dd, AST.ABS > 0)),
  "Presbicia: presencia"    = list(y = "PRE.SI",   esc = "logit", dd = filter(dd, EDAD >= 35)),
  "Presbicia: magnitud"     = list(y = "PRE.D",    esc = "gamma", dd = filter(dd, EDAD >= 35, PRE.D > 0)))

# Covariables de ajuste comunes
cov_aj <- c("ns(EDAD, 3)", "SEXO")

# ---- Preparación ---------------------------------------------------------
dU <- prep_z(dU); dR <- prep_z(dR)
pcaU <- hacer_pca(dU); dU <- bind_cols(dU, pcaU$scores)
pcaR <- hacer_pca(dR); dR <- bind_cols(dR, pcaR$scores)

# Resultados que se guardan para la página de resumen
dir_resultados <- "resultados"
