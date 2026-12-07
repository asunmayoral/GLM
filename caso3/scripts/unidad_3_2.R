# =============================================================================
# Caso 3 · Unidad 3.2 — 2 · Elegir familia y escala
# -----------------------------------------------------------------------------
# Todos los chunks de código de la unidad, extraídos de _unidad_3_2.qmd.
# Cada bloque va precedido de su LABEL y de la ruta de encabezados
# (sección > subsección > apartado) en la que aparece dentro del documento.
#
# GENERADO AUTOMÁTICAMENTE por _scripts/generar_scripts_unidades.R:
# no editar a mano; los cambios se pierden al regenerar. Edita el .qmd.
#
# EJECUCIÓN: autónomo. Guárdalo donde quieras y ejecútalo; los datos y los
# ficheros del proceso generador se descargan del repositorio del curso.
# =============================================================================

# --- Datos y funciones del curso, servidos desde GitHub ----------------------
# El script es autónomo: no hace falta clonar el repositorio ni abrir GLM.Rproj,
# y no depende de en qué carpeta del ordenador esté guardado. Solo necesita
# conexión a internet. GLM_REF es la rama o etiqueta del repositorio que se lee.
GLM_REPO <- "https://raw.githubusercontent.com/asunmayoral/GLM"
GLM_REF  <- "master"

#' URL de un fichero del repositorio, a partir de su ruta dentro del proyecto.
url_glm <- function(ruta) paste(GLM_REPO, GLM_REF, ruta, sep = "/")

#' Lee un .rds del repositorio. gzcon() descomprime al vuelo lo que saveRDS()
#' comprimió: sin él, readRDS() no reconoce el flujo que llega por http.
leer_datos_glm <- function(ruta) {
  con <- gzcon(url(url_glm(ruta), open = "rb"))
  on.exit(close(con))
  readRDS(con)
}

# --- Reproducibilidad (ver index.qmd §10) -----------------------------------
# Paquetes que usa esta unidad, con la versión con la que se preparó el
# material. Si te falta alguno el script lo dice ahora, en vez de fallar a
# mitad de un ajuste; si tu versión difiere, avisa y sigue.
PROBADO_R <- "R 4.6.0 (2026-04-24) · x86_64-apple-darwin20 · medido el 2026-09-07"
PAQUETES  <- c(
  DHARMa = "0.5.0", MASS = "7.3.65", broom = "1.0.13",
  broom.mixed = "0.2.9.7", car = "3.1.5", dplyr = "1.2.1", emmeans = "2.0.3",
  glmmTMB = "1.1.14", glmnet = "5.0", lme4 = "2.0.1", lmtest = "0.9.40",
  marginaleffects = "0.32.0", patchwork = "1.3.2", performance = "0.17.0",
  purrr = "1.2.2", rsample = "1.3.2", sessioninfo = "1.2.4",
  statmod = "1.5.2", tibble = "3.3.1", tidyr = "1.3.2", tidyverse = "2.0.0")
message("Material preparado con ", PROBADO_R)

.falta <- names(PAQUETES)[!vapply(names(PAQUETES), requireNamespace, logical(1), quietly = TRUE)]
if (length(.falta))
  stop("Faltan paquetes: ", paste(.falta, collapse = ", "),
       ". Instálalos con install.packages() y vuelve a ejecutar.")

.instalada <- vapply(names(PAQUETES), function(p) as.character(packageVersion(p)), character(1))
.otra <- names(PAQUETES)[.instalada != PAQUETES]
if (length(.otra))
  message("Versiones distintas a las probadas:\n  ",
          paste(sprintf("%s: tienes %s, probado %s", .otra, .instalada[.otra], PAQUETES[.otra]),
                collapse = "\n  "))
rm(.falta, .instalada, .otra)

# --- Preámbulo del caso (librerías y datos, como en el documento) ------------
# Núcleo del Caso 3 (respuestas continuas positivas + mixtos).
library(MASS)            # se carga ANTES que tidyverse para que dplyr::select() no quede enmascarada
library(tidyverse)       # manipulación, visualización y descriptivos
library(broom)           # resultados ordenados de glm
library(broom.mixed)     # tidy() para modelos mixtos (glmmTMB, lme4)
library(patchwork)       # combinación de gráficos

library(car)             # contrastes, VIF y diagnóstico
library(DHARMa)          # residuos simulados para GLM/GLMM
library(performance)     # diagnóstico y comparación de modelos
library(marginaleffects) # efectos, contrastes y predicciones ajustadas
library(emmeans)         # medias marginales y comparaciones

library(lme4)            # lmer y glmer (mixtos)
library(glmmTMB)         # GLMM Gamma, y familia Tweedie (3.4)
library(glmnet)          # regularización (en 3.7, como límite conceptual en Tweedie)
library(rsample)         # validación cruzada AGRUPADA (group_vfold_cv por máquina)

SEMILLA_CURSO <- 20252026L
set.seed(SEMILLA_CURSO)
theme_set(theme_minimal(base_size = 12))

source(url_glm("caso3/R/dgp_averias.R"))   # funciones del proceso generador
banco <- leer_datos_glm("caso3/datos/banco_averias_20252026.rds")   # banco de averías del curso

glimpse(banco$averias)

# -----------------------------------------------------------------------------
# [u32-modelo-referencia]
#   2 · Elegir familia y escala
# -----------------------------------------------------------------------------
base <- banco$averias |>                       # la tabla de la 3.1, con la fase del proceso
  dplyr::mutate(fase_proceso = factor(
    ifelse(proceso %in% c("Ensamblaje", "Acabado"), "fase2", "fase1"),
    levels = c("fase1", "fase2")))
pct <- function(b) round(100 * (exp(b) - 1))   # incremento exacto de la media, en %

f_coste <- coste_euros ~ tipo_averia + criticidad * fase_proceso + antiguedad_anios + carga + fabricante

m_gam <- glm(f_coste, family = Gamma(link = "log"), data = base)   # el m_fab de la Unidad 3.1

# -----------------------------------------------------------------------------
# [fig-u32-potencia]
#   2 · Elegir familia y escala > 2.1 Qué distingue a una familia de otra
# -----------------------------------------------------------------------------
mv <- base |>
  dplyr::mutate(grupo = dplyr::ntile(fitted(m_gam), 14)) |>
  dplyr::group_by(grupo) |>
  dplyr::summarise(media = mean(coste_euros), varianza = var(coste_euros), .groups = "drop")

p_hat <- coef(lm(log(varianza) ~ log(media), data = mv))[2]

# Rectas teóricas de referencia, ancladas al centroide de la nube en escala log10.
# Con scale_*_log10(), geom_abline() dibuja log10(y) = intercept + slope * log10(x).
refs <- tibble::tibble(p = 1:3,
                       familia = c("p = 1", "p = 2 (Gamma)", "p = 3 (inv. gaussiana)"),
                       intercepto = mean(log10(mv$varianza)) - p * mean(log10(mv$media)))

ggplot(mv, aes(media, varianza)) +
  geom_abline(data = refs, aes(slope = p, intercept = intercepto, colour = familia),
              linetype = 2, linewidth = 0.6) +
  geom_point(size = 2) +
  geom_smooth(method = "lm", se = FALSE, colour = "black", linewidth = 0.7) +
  scale_x_log10() + scale_y_log10() +
  scale_colour_manual(values = c("grey55", "firebrick", "steelblue")) +
  labs(x = "media del grupo (€, log)", y = "varianza del grupo (log)", colour = NULL,
       subtitle = paste0("pendiente estimada (línea negra): p = ", round(p_hat, 2)))

# -----------------------------------------------------------------------------
# [fig-u32-ig-densidades]
#   2 · Elegir familia y escala
#     > 2.2 Inversa gaussiana
#       > La inversa gaussiana en la familia exponencial
# -----------------------------------------------------------------------------
media_c <- mean(base$coste_euros)                         # la media y el CV observados
cv_c    <- sd(base$coste_euros) / media_c
rejilla <- seq(1, max(base$coste_euros), length.out = 400)
obs     <- tibble::tibble(y = sort(base$coste_euros),      # cola observada: P(Y > y)
                          cola = 1 - (seq_along(y) - 0.5) / length(y))
p99     <- quantile(base$coste_euros, 0.99)

cv_ig     <- c(cv_c, 0.5, 0.35, 1.2)                     # CV implicado en la media
lambda_ig <- media_c / cv_ig^2                           # forma: CV = sqrt(mu / lambda)
etiq_ig   <- paste0("CV = ", round(cv_ig, 2), c(" (momentos)", "", "", ""))

curvas_ig <- purrr::map2_dfr(lambda_ig, etiq_ig, \(l, e) tibble::tibble(
  y = rejilla, forma = e,
  densidad = statmod::dinvgauss(rejilla, mean = media_c, shape = l),
  cola     = statmod::pinvgauss(rejilla, mean = media_c, shape = l, lower.tail = FALSE)))
curvas_ig$forma <- factor(curvas_ig$forma, levels = etiq_ig)

gamma_mom <- tibble::tibble(
  y = rejilla,
  densidad = dgamma(rejilla, shape = 1 / cv_c^2, scale = media_c * cv_c^2),
  cola     = pgamma(rejilla, shape = 1 / cv_c^2, scale = media_c * cv_c^2, lower.tail = FALSE))

p_dens_ig <- ggplot() +
  geom_histogram(data = subset(base, coste_euros <= p99),
                 aes(coste_euros, after_stat(density)), bins = 50, fill = "grey85") +
  geom_line(data = subset(curvas_ig, y <= p99), aes(y, densidad, colour = forma), linewidth = 0.8) +
  geom_line(data = subset(gamma_mom, y <= p99), aes(y, densidad), linetype = 2) +
  labs(x = "coste de la avería (€)", y = "densidad", colour = NULL)

p_cola_ig <- ggplot() +
  geom_point(data = obs, aes(y, cola), size = 0.6, colour = "grey40") +
  geom_line(data = curvas_ig, aes(y, cola, colour = forma), linewidth = 0.8) +
  geom_line(data = gamma_mom, aes(y, cola), linetype = 2) +
  scale_y_log10(limits = c(1e-4, 1)) +
  labs(x = "coste de la avería (€)", y = "P(Y > y), escala log", colour = NULL)

(p_dens_ig + p_cola_ig) + patchwork::plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

# -----------------------------------------------------------------------------
# [tbl-u32-ig]
#   2 · Elegir familia y escala
#     > 2.2 Inversa gaussiana
#       > Modelización y estimación
# -----------------------------------------------------------------------------
m_ig <- glm(f_coste, family = inverse.gaussian(link = "log"), data = base)

t_ig <- qt(0.975, df.residual(m_ig))
wald_ig <- broom::tidy(m_ig) |>
  dplyr::mutate(factor = exp(estimate),
                inf = exp(estimate - t_ig * std.error), sup = exp(estimate + t_ig * std.error),
                factor_gamma = exp(coef(m_gam)[term]))
wald_ig |>
  dplyr::transmute(term, beta = round(estimate, 3), ee = round(std.error, 3),
                   t = round(statistic, 2), p = signif(p.value, 2),
                   `exp(beta)` = round(factor, 3),
                   ic95 = paste0("[", round(inf, 2), ", ", round(sup, 2), "]"),
                   `exp(beta) Gamma` = round(factor_gamma, 3))

# -----------------------------------------------------------------------------
# [u32-ig-bondad]
#   2 · Elegir familia y escala
#     > 2.2 Inversa gaussiana
#       > Inferencia y predicción
#         > Bondad de ajuste y dispersión
# -----------------------------------------------------------------------------
y_ig  <- base$coste_euros
mu_ig <- fitted(m_ig)
bondad_ig <- c(deviance = sum((y_ig - mu_ig)^2 / (mu_ig^2 * y_ig)),
               gl = df.residual(m_ig),
               phi_pearson = sum((y_ig - mu_ig)^2 / mu_ig^3) / df.residual(m_ig))
signif(bondad_ig, 3)

# -----------------------------------------------------------------------------
# [tbl-u32-ig-anova]
#   2 · Elegir familia y escala
#     > 2.2 Inversa gaussiana
#       > Inferencia y predicción
#         > Selección
# -----------------------------------------------------------------------------
f_tipo2 <- function(m) {
  a <- car::Anova(m, type = 2, test.statistic = "F")
  tibble::tibble(termino = rownames(a), F = a$`F value`, gl = a$Df, p = a$`Pr(>F)`) |>
    dplyr::filter(termino != "Residuals")
}
anova_ig <- f_tipo2(m_ig) |>
  dplyr::left_join(dplyr::select(f_tipo2(m_gam), termino, p_gamma = p), by = "termino")
anova_ig |> dplyr::mutate(F = round(F, 1), p = signif(p, 2), p_gamma = signif(p_gamma, 2))

# -----------------------------------------------------------------------------
# [tbl-u32-ig-dharma]
#   2 · Elegir familia y escala
#     > 2.2 Inversa gaussiana
#       > Inferencia y predicción
#         > Diagnóstico
# -----------------------------------------------------------------------------
set.seed(20252026)
phi_ig <- summary(m_ig)$dispersion
sim_y  <- replicate(1000, statmod::rinvgauss(length(mu_ig), mean = mu_ig, dispersion = phi_ig))
sim_ig <- DHARMa::createDHARMa(simulatedResponse = sim_y, observedResponse = base$coste_euros,
                               fittedPredictedResponse = mu_ig, integerResponse = FALSE)
sim_gm <- DHARMa::simulateResiduals(m_gam, n = 1000)

alfa_gm <- 1 / summary(m_gam)$dispersion
cubre <- function(inf, sup) mean(base$coste_euros > inf & base$coste_euros < sup)

contrastes <- function(s) {
  ks  <- DHARMa::testUniformity(s, plot = FALSE)
  dsp <- DHARMa::testDispersion(s, plot = FALSE)
  out <- DHARMa::testOutliers(s, type = "binomial", plot = FALSE)
  cua <- DHARMa::testQuantiles(s, plot = FALSE)
  r   <- residuals(s)   # por fabricante: KS dentro de cada uno y Levene entre ellos
  p_g <- tapply(r, base$fabricante, \(x) suppressWarnings(ks.test(x, "punif")$p.value))
  tibble::tibble(
    p_unif = ks$p.value, D_unif = unname(ks$statistic),
    p_disp = dsp$p.value, razon_disp = unname(dsp$statistic),
    p_atip = out$p.value, n_atip = unname(out$statistic[1]),
    p_cuant = cua$p.value,
    p_fab_unif = min(p_g), fab_peor = names(which.min(p_g)),
    p_fab_levene = car::leveneTest(r, base$fabricante)$`Pr(>F)`[1])
}
dharma_ig <- dplyr::bind_rows(`Gamma` = contrastes(sim_gm), `Inversa gaussiana` = contrastes(sim_ig),
                              .id = "familia") |>
  dplyr::mutate(cobertura = c(
    cubre(qgamma(0.025, alfa_gm, scale = fitted(m_gam) / alfa_gm),
          qgamma(0.975, alfa_gm, scale = fitted(m_gam) / alfa_gm)),
    cubre(statmod::qinvgauss(0.025, mu_ig, dispersion = phi_ig),
          statmod::qinvgauss(0.975, mu_ig, dispersion = phi_ig))))
n_atip_esp <- 2 * nrow(base) / (1000 + 1)

fp <- \(x) format.pval(x, digits = 2, eps = 0.001)
dharma_ig |>
  dplyr::transmute(familia,
    `uniformidad (KS)`   = sprintf("D = %.3f; p = %s", D_unif, fp(p_unif)),
    `dispersión`         = sprintf("razón = %.2f; p = %s", razon_disp, fp(p_disp)),
    `atípicos`           = sprintf("%d (esperados %.1f); p = %s", as.integer(n_atip), n_atip_esp, fp(p_atip)),
    `cuantiles`          = sprintf("p = %s", fp(p_cuant)),
    `por fabricante`     = sprintf("unif. p = %s; Levene p = %s", fp(p_fab_unif), fp(p_fab_levene)),
    `cobertura IP 95 %`  = sprintf("%.1f %%", 100 * cobertura)) |>
  tidyr::pivot_longer(-familia, names_to = "contraste") |>
  tidyr::pivot_wider(names_from = familia, values_from = value)

# -----------------------------------------------------------------------------
# [fig-u32-ig-cuantiles]
#   2 · Elegir familia y escala
#     > 2.2 Inversa gaussiana
#       > Inferencia y predicción
#         > Diagnóstico
# -----------------------------------------------------------------------------
par(mfrow = c(1, 2))
DHARMa::plotResiduals(sim_gm, main = "Gamma")
DHARMa::plotResiduals(sim_ig, main = "Inversa gaussiana")

# -----------------------------------------------------------------------------
# [tbl-u32-ig-pred]
#   2 · Elegir familia y escala
#     > 2.2 Inversa gaussiana
#       > Inferencia y predicción
#         > Predicción
# -----------------------------------------------------------------------------
perfiles <- tidyr::expand_grid(                # los ocho perfiles de la 3.1
  tipo_averia  = c("Mecanica", "Electronica"),
  criticidad   = c("Auxiliar", "Critica"),
  fase_proceso = c("fase1", "fase2"),
  antiguedad_anios = mean(base$antiguedad_anios),
  carga        = mean(base$carga),
  fabricante   = "A")
ic    <- function(inf, sup) paste0("[", round(inf), ", ", round(sup), "]")
pr_ig <- predict(m_ig, newdata = perfiles, type = "link", se.fit = TRUE)
mu0   <- exp(pr_ig$fit)
mu0_g <- exp(predict(m_gam, newdata = perfiles, type = "link"))

pred_ig <- perfiles |>
  dplyr::transmute(tipo=tipo_averia, 
                   criticidad, 
                   fase=fase_proceso,
                   pred = round(mu0),
                   ic95_media  = ic(exp(pr_ig$fit - t_ig * pr_ig$se.fit),
                                    exp(pr_ig$fit + t_ig * pr_ig$se.fit)),
                   ip95_averia = ic(statmod::qinvgauss(0.025, mu0, dispersion = phi_ig),
                                    statmod::qinvgauss(0.975, mu0, dispersion = phi_ig)),
                   ip95_gamma  = ic(qgamma(0.025, alfa_gm, scale = mu0_g / alfa_gm),
                                    qgamma(0.975, alfa_gm, scale = mu0_g / alfa_gm)))
pred_ig

# -----------------------------------------------------------------------------
# [tbl-u32-ln-coef]
#   2 · Elegir familia y escala
#     > 2.3 Lognormal y log-OLS
#       > Modelización y estimación
# -----------------------------------------------------------------------------
m_ln <- lm(update(f_coste, log(coste_euros) ~ .), data = base)   # mismos predictores que m_gam

t_ln <- qt(0.975, df.residual(m_ln))
broom::tidy(m_ln) |>
  dplyr::transmute(term, beta = round(estimate, 3), ee = round(std.error, 3),
                   t = round(statistic, 2), p = signif(p.value, 2),
                   `exp(beta)` = round(exp(estimate), 3),
                   ic95 = paste0("[", round(exp(estimate - t_ln * std.error), 2), ", ",
                                 round(exp(estimate + t_ln * std.error), 2), "]"),
                   `exp(beta) Gamma` = round(exp(coef(m_gam)[term]), 3))

# -----------------------------------------------------------------------------
# [tbl-u32-lognormal]
#   2 · Elegir familia y escala
#     > 2.3 Lognormal y log-OLS
#       > Inferencia y predicción
#         > Bondad de ajuste
# -----------------------------------------------------------------------------
broom::glance(m_ln) |>
  dplyr::transmute(R2 = round(r.squared, 3), R2_aj = round(adj.r.squared, 3),
                   `F` = round(statistic, 1), p_valor = signif(p.value, 3),
                   sigma = round(sigma, 3), n = nobs)

# -----------------------------------------------------------------------------
# [tbl-u32-ln-anova]
#   2 · Elegir familia y escala
#     > 2.3 Lognormal y log-OLS
#       > Inferencia y predicción
#         > Selección
# -----------------------------------------------------------------------------
anova_ln <- f_tipo2(m_ln) |>
  dplyr::left_join(dplyr::select(f_tipo2(m_gam), termino, p_gamma = p), by = "termino")
anova_ln |> dplyr::mutate(F = round(F, 1), p = signif(p, 2), p_gamma = signif(p_gamma, 2))

# -----------------------------------------------------------------------------
# [fig-u32-ln-diagnostico]
#   2 · Elegir familia y escala
#     > 2.3 Lognormal y log-OLS
#       > Inferencia y predicción
#         > Diagnóstico
# -----------------------------------------------------------------------------
diag_ln <- tibble::tibble(ajustado = fitted(m_ln), residuo = resid(m_ln),
                          estandarizado = rstandard(m_ln))
patchwork::wrap_plots(
  ggplot(diag_ln, aes(ajustado, residuo)) +
    geom_point(alpha = 0.3, size = 0.8) + geom_hline(yintercept = 0, linetype = 2) +
    geom_smooth(se = FALSE, colour = "firebrick") +
    labs(x = "valor ajustado (log €)", y = "residuo"),
  ggplot(diag_ln, aes(sample = estandarizado)) +
    stat_qq(alpha = 0.3, size = 0.8) + stat_qq_line(colour = "firebrick") +
    labs(x = "cuantil normal teórico", y = "residuo estandarizado"))

# -----------------------------------------------------------------------------
# [tbl-u32-ln-diagnostico]
#   2 · Elegir familia y escala
#     > 2.3 Lognormal y log-OLS
#       > Inferencia y predicción
#         > Diagnóstico
# -----------------------------------------------------------------------------
ip_ln <- exp(predict(m_ln, interval = "prediction"))     # el intervalo, ya en euros
diag_tests_ln <- tibble::tibble(
  shapiro_p       = signif(shapiro.test(resid(m_ln))$p.value, 2),
  breusch_pagan_p = signif(lmtest::bptest(m_ln)$p.value, 2),
  cook_max        = round(max(cooks.distance(m_ln)), 3),
  cobertura_ip95  = round(cubre(ip_ln[, "lwr"], ip_ln[, "upr"]), 3))
diag_tests_ln

# -----------------------------------------------------------------------------
# [tbl-u32-retransformacion]
#   2 · Elegir familia y escala
#     > 2.3 Lognormal y log-OLS
#       > Inferencia y predicción
#         > Predicción
# -----------------------------------------------------------------------------
y_obs    <- base$coste_euros
naive    <- exp(fitted(m_ln))                 # retransformación ingenua
smearing <- mean(exp(resid(m_ln)))            # factor de Duan (1983)
duan     <- naive * smearing

tibble::tibble(
  via = c("observado", "log-OLS sin corregir", "log-OLS + Duan", "GLM Gamma"),
  coste_medio = round(c(mean(y_obs), mean(naive), mean(duan), mean(fitted(m_gam))), 1)) |>
  dplyr::mutate(sesgo_pct = round(100 * (coste_medio / mean(y_obs) - 1), 1))

# -----------------------------------------------------------------------------
# [tbl-u32-duan-ic]
#   2 · Elegir familia y escala
#     > 2.3 Lognormal y log-OLS
#       > Inferencia y predicción
#         > Predicción
# -----------------------------------------------------------------------------
X_perf <- model.matrix(delete.response(terms(m_ln)), perfiles, xlev = m_ln$xlevels)
eta_ln <- drop(X_perf %*% coef(m_ln))                     # x0' beta del log-OLS
ip_perf <- exp(predict(m_ln, newdata = perfiles, interval = "prediction"))

# Método delta: varianza de x0' beta más la de log(s)
var_log_duan <- rowSums((X_perf %*% vcov(m_ln)) * X_perf) +
                var(exp(resid(m_ln))) / (nobs(m_ln) * smearing^2)
ee_log_duan  <- sqrt(var_log_duan)

# Bootstrap: remuestrear filas, reajustar, recalcular s y la predicción
set.seed(20252026)
boot_duan <- replicate(1000, {
  i <- sample(nrow(base), replace = TRUE)
  m <- lm(formula(m_ln), data = base[i, ])
  exp(drop(X_perf %*% coef(m))) * mean(exp(resid(m)))
})

pg <- predict(m_gam, newdata = perfiles, type = "link", se.fit = TRUE)
tg <- qt(0.975, df.residual(m_gam))

duan_ic <- perfiles |>
  dplyr::transmute(tipo_averia, criticidad, fase_proceso,
                   mediana    = round(exp(eta_ln)),
                   ip95       = ic(ip_perf[, "lwr"], ip_perf[, "upr"]),
                   media_duan = exp(eta_ln) * smearing,
                   ic_delta   = ic(media_duan * exp(-1.96 * ee_log_duan),
                                   media_duan * exp(1.96 * ee_log_duan)),
                   ic_boot    = ic(apply(boot_duan, 1, quantile, 0.025),
                                   apply(boot_duan, 1, quantile, 0.975)),
                   media_gamma = exp(pg$fit),
                   ic_gamma   = ic(exp(pg$fit - tg * pg$se.fit), exp(pg$fit + tg * pg$se.fit)))
duan_ic |> dplyr::mutate(media_duan = round(media_duan), media_gamma = round(media_gamma))

# -----------------------------------------------------------------------------
# [tbl-u32-aic]
#   2 · Elegir familia y escala > 2.4 Elegir, comparar y conectar
# -----------------------------------------------------------------------------
ll_ln <- as.numeric(logLik(m_ln)) - sum(log(base$coste_euros))   # + jacobiano
gl_ln <- attr(logLik(m_ln), "df")

tibble::tibble(
  familia = c("Gamma (log)", "Inversa gaussiana (log)", "Lognormal + jacobiano",
              "Lognormal SIN jacobiano [no comparable]"),
  AIC = round(c(AIC(m_gam), AIC(m_ig), -2 * ll_ln + 2 * gl_ln, AIC(m_ln)), 1)) |>
  dplyr::mutate(delta = ifelse(dplyr::row_number() <= 3, round(AIC - min(AIC[1:3]), 1), NA))


# --- Entorno de ejecución (index.qmd §10.3) ---------------------------------
# Todo trabajo del curso cierra dejando constancia de con qué se ejecutó.
# session_info() añade a sessionInfo() la fecha y la procedencia de cada
# paquete, que es lo que hace falta para reinstalar exactamente estas versiones.
sessioninfo::session_info()
