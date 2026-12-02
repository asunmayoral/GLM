# =============================================================================
# Caso 3 · Unidad 3.3 — 3 · El coste agregado: la familia Tweedie
# -----------------------------------------------------------------------------
# Todos los chunks de código de la unidad, extraídos de _unidad_3_3.qmd.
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
  glmmTMB = "1.1.14", glmnet = "5.0", lme4 = "2.0.1",
  marginaleffects = "0.32.0", patchwork = "1.3.2", performance = "0.17.0",
  purrr = "1.2.2", rsample = "1.3.2", sessioninfo = "1.2.4", tibble = "3.3.1",
  tidyr = "1.3.2", tidyverse = "2.0.0")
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
# [u33-panel]
#   3 · El coste agregado: la familia Tweedie
#     > 3.1 El hueco en la recta de las varianzas
#       > Un dato que no encaja en ninguna familia
# -----------------------------------------------------------------------------
pn <- banco$panel
c(maquinas_anio = nrow(pn), maquinas = length(unique(pn$id_maquina)),
  pct_cero = round(mean(pn$coste_total == 0) * 100, 1),
  media = round(mean(pn$coste_total)),
  media_positivos = round(mean(pn$coste_total[pn$coste_total > 0])),
  maximo = round(max(pn$coste_total)))

# -----------------------------------------------------------------------------
# [u33-panel-head]
#   3 · El coste agregado: la familia Tweedie
#     > 3.1 El hueco en la recta de las varianzas
#       > Un dato que no encaja en ninguna familia
# -----------------------------------------------------------------------------
m002 <- subset(pn, id_maquina == "M002",
               select = c(id_maquina, anio, coste_total, n_averias, exposicion))
m002

# -----------------------------------------------------------------------------
# [fig-u33-panel]
#   3 · El coste agregado: la familia Tweedie
#     > 3.1 El hueco en la recta de las varianzas
#       > Un dato que no encaja en ninguna familia
# -----------------------------------------------------------------------------
p_cero <- ggplot(pn, aes(factor(coste_total > 0, levels = c(FALSE, TRUE),
                                labels = c("cero", "positivo")))) +
  geom_bar(fill = "steelblue") +
  labs(x = "coste anual", y = "nº de máquina-años")

p_pos <- ggplot(dplyr::filter(pn, coste_total > 0), aes(coste_total)) +
  geom_histogram(bins = 40, fill = "steelblue") +
  scale_x_log10() +
  labs(x = "coste anual positivo (€, escala log)", y = NULL)

p_cero + p_pos + patchwork::plot_layout(widths = c(1, 2))

# -----------------------------------------------------------------------------
# [u33-ceros]
#   3 · El coste agregado: la familia Tweedie
#     > 3.1 El hueco en la recta de las varianzas
#       > Un dato que no encaja en ninguna familia
# -----------------------------------------------------------------------------
lambda_anual <- sum(pn$n_averias) / sum(pn$exposicion)
round(c(lambda_anual = lambda_anual, p0_poisson = exp(-lambda_anual) * 100,
        p0_observado = mean(pn$coste_total == 0) * 100), 1)

# -----------------------------------------------------------------------------
# [u33-taylor]
#   3 · El coste agregado: la familia Tweedie
#     > 3.1 El hueco en la recta de las varianzas
#       > La pendiente del panel
# -----------------------------------------------------------------------------
# un punto por maquina: media y varianza de sus (hasta 4) costes anuales
mv_panel <- pn |>
  dplyr::group_by(id_maquina) |>
  dplyr::summarise(media = mean(coste_total), varianza = var(coste_total), .groups = "drop") |>
  dplyr::filter(media > 0, varianza > 0)   # sin averia en todo el seguimiento no hay
                                           # punto: media y varianza 0 no tienen logaritmo

# con logaritmo en los dos ejes, la pendiente de la recta estima la potencia p de Var = phi * mu^p
ajuste_p <- lm(log(varianza) ~ log(media), data = mv_panel)
round(c(maquinas = nrow(mv_panel), pendiente = coef(ajuste_p)[["log(media)"]],
        IC_inf = confint(ajuste_p)["log(media)", 1],
        IC_sup = confint(ajuste_p)["log(media)", 2]), 2)

# -----------------------------------------------------------------------------
# [fig-u33-taylor]
#   3 · El coste agregado: la familia Tweedie
#     > 3.1 El hueco en la recta de las varianzas
#       > La pendiente del panel
# -----------------------------------------------------------------------------
# rectas de referencia: misma pendiente p que la familia, intercepto anclado al
# centroide de la nube (asi la comparacion visual es solo de inclinacion)
refs <- tibble::tibble(p = c(1, 2),
                       familia = c("p = 1 (Poisson)", "p = 2 (Gamma)"),
                       intercepto = mean(log10(mv_panel$varianza)) - p * mean(log10(mv_panel$media)))

ggplot(mv_panel, aes(media, varianza)) +
  geom_abline(data = refs, aes(slope = p, intercept = intercepto, colour = familia),
              linetype = 2, linewidth = 0.6) +
  geom_point(alpha = 0.45, size = 1.3) +
  geom_smooth(method = "lm", se = FALSE, colour = "black", linewidth = 0.7) +
  scale_x_log10() + scale_y_log10() +
  scale_colour_manual(values = c("grey55", "firebrick")) +
  labs(x = "media del coste anual por máquina (€, log)",
       y = "varianza por máquina (log)", colour = NULL)

# -----------------------------------------------------------------------------
# [u33-edad]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Los datos: cambiamos de tabla
# -----------------------------------------------------------------------------
# de granularidad mensual (sg) a anual (pn): edad media del año observado.
# El año de calendario del estudio es el mismo en las dos tablas.
sg <- banco$seguimiento          # panel mensual; aquí solo lo usamos para la edad
sg$anio <- sg$tstart %/% 365 + 1
edad_my <- aggregate(antiguedad ~ id_maquina + anio, data = sg, FUN = mean)
names(edad_my)[3] <- "edad"

pn <- merge(pn, edad_my, by = c("id_maquina", "anio"), all.x = TRUE)
c(filas = nrow(pn), edad_NA = sum(is.na(pn$edad)))

# -----------------------------------------------------------------------------
# [tbl-u33-eda]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Qué predictores, y por qué
# -----------------------------------------------------------------------------
resumen <- function(v) {
  pn |>
    dplyr::mutate(nivel = if (is.numeric(pn[[v]]))
                    dplyr::ntile(pn[[v]], 4) |> factor(labels = paste("Q", 1:4)) else
                    factor(pn[[v]])) |>
    dplyr::group_by(nivel) |>
    dplyr::summarise(eur_por_anio = round(sum(coste_total) / sum(exposicion)),
                     pct_cero = round(mean(coste_total == 0) * 100, 1), .groups = "drop") |>
    dplyr::mutate(covariable = v, .before = 1)
}

eda <- purrr::map_dfr(c("edad", "carga", "proceso", "criticidad",
                        "plan_mantenimiento", "fabricante"), resumen)
eda

# lectura de una celda de la tabla, para las cifras en línea del texto
celda <- function(v, n, col = "eur_por_anio") eda[[col]][eda$covariable == v & eda$nivel == n]

# -----------------------------------------------------------------------------
# [fig-u33-eda]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Qué predictores, y por qué
# -----------------------------------------------------------------------------
# la tabla en formato largo: una fila por covariable, nivel y medida
medidas <- c(eur_por_anio = "€ por año de exposición", pct_cero = "% de años sin avería")
eda_largo <- eda |>
  dplyr::mutate(covariable = factor(covariable, levels = unique(covariable))) |>
  tidyr::pivot_longer(c(eur_por_anio, pct_cero), names_to = "medida", values_to = "valor") |>
  dplyr::mutate(medida = factor(medidas[medida], levels = medidas))

# referencia: las mismas dos medidas en el panel completo
eda_global <- tibble::tibble(medida = factor(medidas, levels = medidas),
                             valor  = c(sum(pn$coste_total) / sum(pn$exposicion),
                                        mean(pn$coste_total == 0) * 100))

ggplot(eda_largo, aes(nivel, valor)) +
  geom_col(fill = "steelblue") +
  geom_hline(data = eda_global, aes(yintercept = valor), linetype = 2, colour = "grey40") +
  facet_grid(medida ~ covariable, scales = "free", space = "free_x", switch = "y",
             labeller = labeller(covariable = c(edad = "edad (cuartiles)", carga = "carga (cuartiles)",
                                                proceso = "proceso", criticidad = "criticidad",
                                                plan_mantenimiento = "plan", fabricante = "fabricante"))) +
  labs(x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), strip.placement = "outside")

# -----------------------------------------------------------------------------
# [u33-tweedie-fit]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Modelización y estimación
#         > Verosimilitud y estimación
# -----------------------------------------------------------------------------
m_tw <- glmmTMB(coste_total ~ edad + carga + proceso + criticidad + plan_mantenimiento +
                  fabricante + offset(log(exposicion)),
                family = tweedie, data = pn)
summary(m_tw)

# -----------------------------------------------------------------------------
# [u33-tweedie-p]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Modelización y estimación
#         > Verosimilitud y estimación
# -----------------------------------------------------------------------------
c(phi = sigma(m_tw),                  # dispersión: Var = phi * mu^p
  p   = family_params(m_tw)[[1]])     # índice de la familia (family_params no lo llama "p")

# -----------------------------------------------------------------------------
# [u33-kstar]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Modelización y estimación
#         > Verosimilitud y estimación
# -----------------------------------------------------------------------------
y <- c(1500, 5000, 20000)   # tres años de coste creciente (€)
round(setNames(y^(2 - family_params(m_tw)[[1]]) /
                 (sigma(m_tw) * (2 - family_params(m_tw)[[1]])), y), 1)

# -----------------------------------------------------------------------------
# [u33-ic-varianza]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Interpretación
#         > Los parámetros de la varianza: $\phi$ y $p$
# -----------------------------------------------------------------------------
ic <- confint(m_tw, full = TRUE)          # más allá de los coeficientes: dispersión y familia
ic[!grepl("^cond\\.", rownames(ic)), , drop = FALSE]

# -----------------------------------------------------------------------------
# [u33-perfil-p]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Interpretación
#         > Los parámetros de la varianza: $\phi$ y $p$
# -----------------------------------------------------------------------------
# glmmTMB guarda el índice como psi, con p = 1 + plogis(psi): fijar p es fijar psi (map = NA)
ajusta_p <- function(p0) update(m_tw, start = list(psi = qlogis(p0 - 1)),
                                map = list(psi = factor(NA)))
lambda_p <- function(p0) 2 * (as.numeric(logLik(m_tw)) - as.numeric(logLik(ajusta_p(p0))))

perfil_p <- data.frame(p = seq(1.25, 1.45, by = 0.01))
perfil_p$Lambda <- sapply(perfil_p$p, lambda_p)

# extremos del IC: la rejilla localiza dónde Lambda cruza el umbral; uniroot lo afina
umbral <- qchisq(0.95, df = 1)
p_est  <- family_params(m_tw)[[1]]
izq <- max(perfil_p$p[perfil_p$p < p_est & perfil_p$Lambda > umbral])   # último rechazado a la izquierda
der <- min(perfil_p$p[perfil_p$p > p_est & perfil_p$Lambda > umbral])   # primero rechazado a la derecha
ic_perfil <- c(uniroot(\(p0) lambda_p(p0) - umbral, c(izq, p_est))$root,
               uniroot(\(p0) lambda_p(p0) - umbral, c(p_est, der))$root)

# Wald, para comparar: el error estándar que da glmmTMB es el de psi
se_psi  <- sqrt(vcov(m_tw, full = TRUE)["Tweedie power", "Tweedie power"])
ic_wald <- 1 + plogis(m_tw$fit$par[["psi"]] + c(-1, 1) * 1.96 * se_psi)

round(rbind(perfil = c(p = p_est, IC_inf = ic_perfil[1], IC_sup = ic_perfil[2]),
            Wald   = c(p = p_est, IC_inf = ic_wald[1],   IC_sup = ic_wald[2])), 3)

# -----------------------------------------------------------------------------
# [tbl-u33-tweedie]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Interpretación
#         > Los efectos de las variables
# -----------------------------------------------------------------------------
b_tw <- fixef(m_tw)$cond   # coeficientes en escala log, para las cifras en línea del texto
broom.mixed::tidy(m_tw, effects = "fixed", conf.int = TRUE, exponentiate = TRUE) |>
  dplyr::filter(term != "(Intercept)") |>
  dplyr::transmute(term, factor = round(estimate, 3),
                   IC95 = sprintf("(%.2f, %.2f)", conf.low, conf.high),
                   p_valor = round(p.value, 4))

# -----------------------------------------------------------------------------
# [u33-canales]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Interpretación
#         > El precio del predictor único
# -----------------------------------------------------------------------------
mu     <- fitted(m_tw)
p_hat  <- family_params(m_tw)[[1]]   # el índice p (family_params no lo llama "p")
phi_hat <- sigma(m_tw)               # en tweedie, sigma() ES phi: Var = phi * mu^p
lambda <- mu^(2 - p_hat) / (phi_hat * (2 - p_hat))   # averías esperadas al año
mu_Y   <- (2 - p_hat) * phi_hat * mu^(p_hat - 1)     # coste esperado por avería

# frecuencia: averías esperadas al año, frente a la tasa observada
c(lambda_modelo = round(mean(lambda), 2),
  observada     = round(sum(pn$n_averias) / sum(pn$exposicion), 2))

# severidad: coste esperado por avería, frente al observado en la tabla de averías
c(coste_averia_modelo = round(mean(mu_Y)),
  observado           = round(mean(banco$averias$coste_euros)))

# -----------------------------------------------------------------------------
# [u33-reparto]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Interpretación
#         > El precio del predictor único
# -----------------------------------------------------------------------------
b <- fixef(m_tw)$cond[c("edad", "criticidadCritica", "plan_mantenimientoPreventivo")]
round(cbind(total = b, a_frecuencia = (2 - p_hat) * b, a_severidad = (p_hat - 1) * b), 3)

# -----------------------------------------------------------------------------
# [tbl-u33-bondad]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Selección y bondad de ajuste
#         > Selección: qué términos se quedan
# -----------------------------------------------------------------------------
m_nulo <- glmmTMB(coste_total ~ 1 + offset(log(exposicion)), family = tweedie, data = pn)

k0 <- length(fixef(m_nulo)$cond); k1 <- length(fixef(m_tw)$cond)
lrt <- as.numeric(2 * (logLik(m_tw) - logLik(m_nulo)))

data.frame(modelo  = c("nulo", "con covariables"),
           n_coef  = c(k0, k1),
           logLik  = round(c(logLik(m_nulo), logLik(m_tw)), 1),
           AIC     = round(c(AIC(m_nulo), AIC(m_tw)), 1),
           LRT     = c(NA, round(lrt, 1)),
           gl      = c(NA, k1 - k0),
           p_valor = c(NA, signif(pchisq(lrt, k1 - k0, lower.tail = FALSE), 3)))

# -----------------------------------------------------------------------------
# [tbl-u33-lrt]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Selección y bondad de ajuste
#         > Selección: qué términos se quedan
# -----------------------------------------------------------------------------
d1 <- drop1(m_tw, test = "Chisq")
d1

# -----------------------------------------------------------------------------
# [tbl-u33-calibracion]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Selección y bondad de ajuste
#         > Calibración y ceros
# -----------------------------------------------------------------------------
calib <- pn |>
  dplyr::mutate(ajustado = as.numeric(fitted(m_tw)),
                decil = dplyr::ntile(ajustado, 10)) |>
  dplyr::group_by(decil) |>
  dplyr::summarise(predicho = mean(ajustado), observado = mean(coste_total), .groups = "drop")
calib |> dplyr::mutate(dplyr::across(c(predicho, observado), round))

# -----------------------------------------------------------------------------
# [fig-u33-calibracion]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Selección y bondad de ajuste
#         > Calibración y ceros
# -----------------------------------------------------------------------------
ggplot(calib, aes(predicho, observado)) +
  geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey55") +
  geom_point(size = 2.6, colour = "steelblue") +
  scale_x_log10() + scale_y_log10() +
  labs(x = "coste anual medio predicho (€, escala log)",
       y = "coste anual medio observado (€)")

# -----------------------------------------------------------------------------
# [u33-ceros-ajuste]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Selección y bondad de ajuste
#         > Calibración y ceros
# -----------------------------------------------------------------------------
round(c(ceros_observados = mean(pn$coste_total == 0) * 100,
        ceros_esperados  = mean(exp(-lambda)) * 100), 1)

# -----------------------------------------------------------------------------
# [fig-u33-dharma]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Selección y bondad de ajuste
#         > Diagnóstico
# -----------------------------------------------------------------------------
res_tw <- DHARMa::simulateResiduals(m_tw, n = 250, seed = SEMILLA_CURSO)
plot(res_tw)

# -----------------------------------------------------------------------------
# [u33-dharma-tests]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Selección y bondad de ajuste
#         > Diagnóstico
# -----------------------------------------------------------------------------
td <- DHARMa::testDispersion(res_tw, plot = FALSE)
td

# -----------------------------------------------------------------------------
# [u33-agrupamiento]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Selección y bondad de ajuste
#         > Diagnóstico
# -----------------------------------------------------------------------------
u <- residuals(res_tw)                       # residuos cuantil, uniformes si el modelo es correcto
obs <- var(tapply(u, pn$id_maquina, mean))   # ¿cuánto varían las medias por máquina?

set.seed(SEMILLA_CURSO)                      # referencia: lo mismo, rompiendo el agrupamiento
nulo <- replicate(200, var(tapply(runif(nrow(pn)), pn$id_maquina, mean)))

round(c(varianza_observada = obs, esperada_si_independientes = mean(nulo),
        p_valor = mean(nulo >= obs)), 4)

# -----------------------------------------------------------------------------
# [tbl-u33-perfiles]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Modelo validado y predicción
#         > El coste anual esperado de un perfil
# -----------------------------------------------------------------------------
# solo varían criticidad y plan; el resto, en valores típicos del panel
perfiles <- expand.grid(criticidad = c("Auxiliar", "Importante", "Critica"),
                        plan_mantenimiento = c("Correctivo", "Preventivo")) |>
  dplyr::mutate(edad = median(pn$edad), carga = median(pn$carga),
                proceso = "Ensamblaje", fabricante = "A", exposicion = 1)

eta <- predict(m_tw, newdata = perfiles, type = "link", se.fit = TRUE)
pred_perfiles <- perfiles |>
  dplyr::mutate(media  = exp(eta$fit),
                IC_inf = exp(eta$fit - 1.96 * eta$se.fit),   # el IC se construye en escala log
                IC_sup = exp(eta$fit + 1.96 * eta$se.fit),
                lambda = media^(2 - p_hat) / (phi_hat * (2 - p_hat)),
                pct_cero = 100 * exp(-lambda),
                coste_averia = (2 - p_hat) * phi_hat * media^(p_hat - 1))

pred_perfiles |>
  dplyr::transmute(criticidad, plan_mantenimiento, media = round(media),
                   IC95 = sprintf("(%.0f, %.0f)", IC_inf, IC_sup),
                   averias = round(lambda, 2), pct_cero = round(pct_cero, 1),
                   coste_averia = round(coste_averia))

# lectura de una celda de la tabla, para las cifras en línea del texto
perfil <- function(cr, pl, col) pred_perfiles[[col]][pred_perfiles$criticidad == cr &
                                                      pred_perfiles$plan_mantenimiento == pl]

# -----------------------------------------------------------------------------
# [tbl-u33-pred-sim]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Modelo validado y predicción
#         > El coste de una máquina concreta: la predictiva simulada
# -----------------------------------------------------------------------------
set.seed(SEMILLA_CURSO)
alfa_hat <- (2 - p_hat) / (p_hat - 1)

# un año simulado por cada media: N ~ Poisson(lambda) y, dado N, S ~ Gamma(N alfa, theta_Y)
sim_tweedie <- function(mu) {
  n <- rpois(length(mu), mu^(2 - p_hat) / (phi_hat * (2 - p_hat)))
  rgamma(length(mu), shape = n * alfa_hat, scale = phi_hat * (p_hat - 1) * mu^(p_hat - 1))
}                                                    # con n = 0, rgamma devuelve 0

etiquetas <- paste(pred_perfiles$criticidad, pred_perfiles$plan_mantenimiento, sep = " · ")
sim_perfiles <- tibble::tibble(
  perfil = factor(rep(etiquetas, each = 20000), levels = etiquetas),
  coste  = sim_tweedie(rep(pred_perfiles$media, each = 20000)))

pred_sim <- sim_perfiles |>
  dplyr::group_by(perfil) |>
  dplyr::summarise(media_sim = mean(coste), pct_cero_sim = 100 * mean(coste == 0),
                   mediana = median(coste), p90 = quantile(coste, 0.90),
                   ip_inf = quantile(coste, 0.025), ip_sup = quantile(coste, 0.975),
                   si_hay_sim = mean(coste[coste > 0]), .groups = "drop") |>
  dplyr::mutate(media = pred_perfiles$media, pct_cero = pred_perfiles$pct_cero,
                si_hay = pred_perfiles$media / (1 - exp(-pred_perfiles$lambda)),
                IC_inf = pred_perfiles$IC_inf, IC_sup = pred_perfiles$IC_sup)

pred_sim |>
  dplyr::transmute(perfil, media = round(media), media_sim = round(media_sim),
                   pct_cero = round(pct_cero, 1), pct_cero_sim = round(pct_cero_sim, 1),
                   mediana = round(mediana), p90 = round(p90),
                   IP95 = sprintf("(%.0f, %.0f)", ip_inf, ip_sup),
                   si_hay = round(si_hay), si_hay_sim = round(si_hay_sim))

# -----------------------------------------------------------------------------
# [fig-u33-pred-sim]
#   3 · El coste agregado: la familia Tweedie
#     > 3.2 La Tweedie en acción
#       > Modelo validado y predicción
#         > El coste de una máquina concreta: la predictiva simulada
# -----------------------------------------------------------------------------
tipos <- c("media del perfil: IC 95 %", "un año de una máquina: intervalo de predicción 95 %")
intervalos <- dplyr::bind_rows(
  dplyr::transmute(pred_sim, perfil, tipo = tipos[1], centro = media, inf = IC_inf, sup = IC_sup),
  dplyr::transmute(pred_sim, perfil, tipo = tipos[2], centro = media, inf = ip_inf, sup = ip_sup)) |>
  dplyr::mutate(tipo = factor(tipo, levels = tipos),
                # cada perfil en su fila, de arriba abajo en el orden de la tabla; sus dos barras, desplazadas
                y = nlevels(perfil) + 1 - as.numeric(perfil) + ifelse(tipo == tipos[1], 0.15, -0.15))

ggplot(intervalos, aes(x = centro, y = y, colour = tipo)) +
  geom_errorbarh(aes(xmin = inf, xmax = sup), height = 0.12, linewidth = 0.9) +
  geom_point(size = 2.6) +
  scale_y_continuous(breaks = rev(seq_len(nlevels(intervalos$perfil))),
                     labels = levels(intervalos$perfil)) +
  scale_x_continuous(breaks = seq(0, 10000, by = 1000)) +
  scale_colour_manual(values = c("steelblue", "firebrick")) +
  labs(x = "coste anual (€)", y = NULL, colour = NULL) +
  theme(legend.position = "top", legend.direction = "vertical")

# -----------------------------------------------------------------------------
# [u33-reconstruir]
#   3 · El coste agregado: la familia Tweedie
#     > 3.3 Los tres caminos
#       > Los datos de cada camino
# -----------------------------------------------------------------------------
coste_rec <- banco$averias |>
  dplyr::mutate(anio = dia %/% 365 + 1) |>                       # año del estudio de cada avería
  dplyr::summarise(coste_rec = sum(coste_euros), .by = c(id_maquina, anio))

chk <- pn |>
  dplyr::left_join(coste_rec, by = c("id_maquina", "anio")) |>
  dplyr::mutate(coste_rec = tidyr::replace_na(coste_rec, 0))   # años sin avería: cero, no NA

c(filas = nrow(chk), coinciden = all(abs(chk$coste_total - chk$coste_rec) < 1e-6))

# -----------------------------------------------------------------------------
# [u33-camino1]
#   3 · El coste agregado: la familia Tweedie
#     > 3.3 Los tres caminos
#       > Camino 1 · Frecuencia × severidad
# -----------------------------------------------------------------------------
f_x <- ~ edad + carga + proceso + criticidad + plan_mantenimiento + fabricante   # las mismas en los tres caminos

# frecuencia: averías de cada máquina-año, con la exposición como offset
m_frec <- MASS::glm.nb(update(f_x, n_averias ~ . + offset(log(exposicion))), data = pn)
# severidad: una fila por avería, con la edad de la máquina en el momento del fallo
m_sev  <- glm(update(f_x, coste_euros ~ .), family = Gamma(link = "log"),
              data = dplyr::mutate(banco$averias, edad = antiguedad_anios))

# la Poisson, solo para comprobar cuánto importa la sobredispersión
m_frec_pois <- glm(update(f_x, n_averias ~ . + offset(log(exposicion))), family = poisson, data = pn)
c(theta = m_frec$theta, dif_max_coef_poisson = max(abs(coef(m_frec) - coef(m_frec_pois))))

# -----------------------------------------------------------------------------
# [u33-camino2]
#   3 · El coste agregado: la familia Tweedie
#     > 3.3 Los tres caminos
#       > Camino 2 · Dos partes
# -----------------------------------------------------------------------------
# ¿hubo avería en el año? enlace cloglog con la exposición como offset
m_hay <- glm(update(f_x, I(coste_total > 0) ~ . + offset(log(exposicion))),
             family = binomial(link = "cloglog"), data = pn)
# coste del año cuando lo hubo: la exposición, como covariable
m_pos <- glm(update(f_x, coste_total ~ . + log(exposicion)), family = Gamma(link = "log"),
             data = subset(pn, coste_total > 0))
c(anios_con_coste = sum(pn$coste_total > 0),
  delta_tau = coef(m_pos)[["log(exposicion)"]],
  ee = sqrt(vcov(m_pos)["log(exposicion)", "log(exposicion)"]))

# -----------------------------------------------------------------------------
# [tbl-u33-caminos-pred]
#   3 · El coste agregado: la familia Tweedie
#     > 3.3 Los tres caminos
#       > La predicción de cada camino
# -----------------------------------------------------------------------------
ic_log <- function(eta, se) cbind(media = exp(eta), IC_inf = exp(eta - 1.96 * se),
                                  IC_sup = exp(eta + 1.96 * se))

# camino 1: log mu = eta_frec + eta_sev; ajustes separados, varianzas que se suman
fr <- predict(m_frec, perfiles, type = "link", se.fit = TRUE)
sv <- predict(m_sev,  perfiles, type = "link", se.fit = TRUE)
c1 <- ic_log(fr$fit + sv$fit, sqrt(fr$se.fit^2 + sv$se.fit^2))

# camino 2: log mu = log(pi) + eta_pos; método delta para log(pi), con pi = 1 - exp(-exp(eta))
hy <- predict(m_hay, perfiles, type = "link", se.fit = TRUE)
ps <- predict(m_pos, perfiles, type = "link", se.fit = TRUE)
pi_hay <- 1 - exp(-exp(hy$fit))
dlogpi <- exp(hy$fit - exp(hy$fit)) / pi_hay
c2 <- ic_log(log(pi_hay) + ps$fit, sqrt((dlogpi * hy$se.fit)^2 + ps$se.fit^2))

# camino 3: la Tweedie, ya calculada en la tabla de perfiles
c3 <- as.matrix(pred_perfiles[c("media", "IC_inf", "IC_sup")])

caminos_nombres <- c("1 · frecuencia × severidad", "2 · dos partes", "3 · Tweedie")
pred_caminos <- purrr::map2_dfr(list(c1, c2, c3), caminos_nombres, \(m, nombre)
  tibble::tibble(perfil = factor(etiquetas, levels = etiquetas), camino = nombre,
                 tibble::as_tibble(m)))

pred_caminos |>
  dplyr::mutate(valor = sprintf("%.0f (%.0f, %.0f)", media, IC_inf, IC_sup)) |>
  tidyr::pivot_wider(id_cols = perfil, names_from = camino, values_from = valor)

# -----------------------------------------------------------------------------
# [fig-u33-caminos-pred]
#   3 · El coste agregado: la familia Tweedie
#     > 3.3 Los tres caminos
#       > La predicción de cada camino
# -----------------------------------------------------------------------------
pred_caminos |>
  dplyr::mutate(y = nlevels(perfil) + 1 - as.numeric(perfil) +
                  c(0.2, 0, -0.2)[match(camino, caminos_nombres)]) |>   # cada camino, a su altura
  ggplot(aes(x = media, y = y, colour = camino)) +
  geom_errorbarh(aes(xmin = IC_inf, xmax = IC_sup), height = 0.1, linewidth = 0.9) +
  geom_point(size = 2.4) +
  scale_y_continuous(breaks = rev(seq_along(etiquetas)), labels = etiquetas) +
  scale_colour_manual(values = c("darkorange3", "seagreen4", "steelblue")) +
  labs(x = "coste anual esperado (€)", y = NULL, colour = NULL) +
  theme(legend.position = "top")

# -----------------------------------------------------------------------------
# [tbl-u33-caminos-total]
#   3 · El coste agregado: la familia Tweedie
#     > 3.3 Los tres caminos
#       > ¿Aciertan con lo observado?
# -----------------------------------------------------------------------------
caminos <- pn |>
  dplyr::mutate(frec_x_sev = predict(m_frec, pn, type = "response") *
                             predict(m_sev,  pn, type = "response"),
                dos_partes = predict(m_hay,  pn, type = "response") *
                             predict(m_pos,  pn, type = "response"),
                tweedie    = predict(m_tw,   pn, type = "response"))

seg <- caminos |>
  dplyr::group_by(criticidad, plan_mantenimiento) |>
  dplyr::summarise(observado  = sum(coste_total), frec_x_sev = sum(frec_x_sev),
                   dos_partes = sum(dos_partes),  tweedie = sum(tweedie), .groups = "drop") |>
  dplyr::mutate(dplyr::across(c(criticidad, plan_mantenimiento), as.character)) |>
  dplyr::bind_rows(dplyr::summarise(caminos, criticidad = "Total", plan_mantenimiento = "",
                                    observado = sum(coste_total), frec_x_sev = sum(frec_x_sev),
                                    dos_partes = sum(dos_partes), tweedie = sum(tweedie)))
seg |> dplyr::mutate(dplyr::across(observado:tweedie, round))

# -----------------------------------------------------------------------------
# [fig-u33-caminos-total]
#   3 · El coste agregado: la familia Tweedie
#     > 3.3 Los tres caminos
#       > ¿Aciertan con lo observado?
# -----------------------------------------------------------------------------
cal_seg <- seg |>
  dplyr::filter(criticidad != "Total") |>
  dplyr::mutate(segmento = factor(paste(criticidad, plan_mantenimiento, sep = " · "),
                                  levels = etiquetas)) |>
  tidyr::pivot_longer(c(frec_x_sev, dos_partes, tweedie), names_to = "camino",
                      values_to = "esperado") |>
  dplyr::mutate(camino = factor(camino, levels = c("frec_x_sev", "dos_partes", "tweedie"),
                                labels = caminos_nombres),
                desvio = 100 * (esperado / observado - 1))
colores <- c("darkorange3", "seagreen4", "steelblue")

# cada segmento, rotulado a la izquierda de su punto más bajo
etiq_seg <- cal_seg |>
  dplyr::group_by(segmento, observado) |>
  dplyr::summarise(x = min(esperado), .groups = "drop")

p_diag <- ggplot(cal_seg, aes(esperado / 1000, observado / 1000)) +
  geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey50") +
  geom_point(aes(colour = camino, shape = camino), size = 2.6) +
  geom_text(data = etiq_seg, aes(x = x / 1000, y = observado / 1000, label = segmento),
            hjust = 1, nudge_x = -8, size = 2.9, colour = "grey30") +
  scale_colour_manual(values = colores) +
  coord_equal(xlim = c(40, 410), ylim = c(130, 400)) +
  labs(x = "coste total esperado (miles de €)", y = "coste total observado (miles de €)",
       colour = NULL, shape = NULL)

p_desv <- ggplot(cal_seg, aes(desvio, segmento, colour = camino, shape = camino)) +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey50") +
  geom_point(size = 2.6, position = position_dodge(width = 0.5)) +
  scale_y_discrete(limits = rev) +
  scale_colour_manual(values = colores) +
  labs(x = "esperado frente a observado (%)", y = NULL, colour = NULL, shape = NULL)

p_diag + p_desv + patchwork::plot_layout(widths = c(1.1, 1), guides = "collect") &
  theme(legend.position = "top")

# -----------------------------------------------------------------------------
# [fig-u33-plan]
#   3 · El coste agregado: la familia Tweedie
#     > 3.3 Los tres caminos
#       > Lo que solo un camino permite leer
#         > El efecto del plan de mantenimiento, en los tres caminos
# -----------------------------------------------------------------------------
termino <- "plan_mantenimientoPreventivo"
factor_ic <- function(b, v) exp(b + c(factor = 0, IC_inf = -1.96, IC_sup = 1.96) * sqrt(v))

plan_tab <- rbind(
  tweedie    = factor_ic(fixef(m_tw)$cond[[termino]], vcov(m_tw)$cond[termino, termino]),
  frecuencia = factor_ic(coef(m_frec)[[termino]], vcov(m_frec)[termino, termino]),
  severidad  = factor_ic(coef(m_sev)[[termino]],  vcov(m_sev)[termino, termino]),
  total_1    = factor_ic(coef(m_frec)[[termino]] + coef(m_sev)[[termino]],
                         vcov(m_frec)[termino, termino] + vcov(m_sev)[termino, termino]),
  hay        = factor_ic(coef(m_hay)[[termino]], vcov(m_hay)[termino, termino]),
  si_hay     = factor_ic(coef(m_pos)[[termino]], vcov(m_pos)[termino, termino]))

plan_df <- tibble::tibble(
  pieza = c("Tweedie: coste anual", "Frecuencia: nº de averías", "Severidad: coste de cada avería",
            "Frecuencia × severidad: coste anual", "¿Hubo avería?: tasa de averías (cloglog)",
            "Coste del año, si lo hubo"),
  camino = caminos_nombres[c(3, 1, 1, 1, 2, 2)],
  tibble::as_tibble(plan_tab)) |>
  dplyr::mutate(pieza = factor(pieza, levels = rev(pieza)),
                texto = sprintf("%.2f (%.2f, %.2f)", factor, IC_inf, IC_sup))

ggplot(plan_df, aes(factor, pieza, colour = camino)) +
  geom_vline(xintercept = 1, linetype = 2, colour = "grey50") +
  geom_errorbarh(aes(xmin = IC_inf, xmax = IC_sup), height = 0.2, linewidth = 0.9) +
  geom_point(size = 2.6) +
  geom_text(aes(x = 1.35, label = texto), hjust = 0, size = 3.2, colour = "grey20") +
  scale_x_log10(breaks = c(0.4, 0.5, 0.6, 0.8, 1, 1.2), limits = c(0.4, 2.1)) +
  scale_colour_manual(values = c("darkorange3", "seagreen4", "steelblue")) +
  labs(x = "factor multiplicativo del plan preventivo (escala log)", y = NULL, colour = NULL) +
  theme(legend.position = "top")

# -----------------------------------------------------------------------------
# [tbl-u33-caminos-reparto]
#   3 · El coste agregado: la familia Tweedie
#     > 3.3 Los tres caminos
#       > Lo que solo un camino permite leer
#         > Todas las covariables
# -----------------------------------------------------------------------------
reparto <- tibble::tibble(
  termino    = names(fixef(m_tw)$cond),
  tweedie    = fixef(m_tw)$cond,
  frecuencia = coef(m_frec)[termino],
  severidad  = coef(m_sev)[termino]) |>
  dplyr::mutate(suma = frecuencia + severidad) |>
  dplyr::filter(termino != "(Intercept)")
reparto |> dplyr::mutate(dplyr::across(tweedie:suma, \(x) round(x, 3)))


# --- Entorno de ejecución (index.qmd §10.3) ---------------------------------
# Todo trabajo del curso cierra dejando constancia de con qué se ejecutó.
# session_info() añade a sessionInfo() la fecha y la procedencia de cada
# paquete, que es lo que hace falta para reinstalar exactamente estas versiones.
sessioninfo::session_info()
