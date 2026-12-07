# =============================================================================
# Caso 3 · Unidad 3.4 — 4 · La máquina dentro: dos caminos y el presupuesto
# -----------------------------------------------------------------------------
# Todos los chunks de código de la unidad, extraídos de _unidad_3_4.qmd.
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
# [u34-datos]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.1 Qué se ajusta, sobre qué datos y dónde entra la máquina
# -----------------------------------------------------------------------------
pn <- banco$panel                                    # una fila por máquina y año
sg <- banco$seguimiento                              # mensual: solo para la edad
sg$anio <- sg$tstart %/% 365 + 1
edad_my <- aggregate(antiguedad ~ id_maquina + anio, data = sg, FUN = mean)   # edad media del año
names(edad_my)[3] <- "edad"
pn <- merge(pn, edad_my, by = c("id_maquina", "anio"))
f_x <- ~ edad + carga + proceso + criticidad + plan_mantenimiento + fabricante
c(filas = nrow(pn), maquinas = dplyr::n_distinct(pn$id_maquina))

# -----------------------------------------------------------------------------
# [tbl-u34-piezas]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.1 Qué se ajusta, sobre qué datos y dónde entra la máquina
# -----------------------------------------------------------------------------
av <- dplyr::mutate(banco$averias, edad = antiguedad_anios,   # la severidad, como en la 3.3
                    anio = dia %/% 365 + 1)                    # año del estudio, para la validación

tamano <- function(d) tibble::tibble(filas = nrow(d), maquinas = dplyr::n_distinct(d$id_maquina),
                                     filas_por_maquina = round(filas / maquinas, 2))
tibble::tibble(
  camino   = c("1 · frecuencia × severidad", "1 · frecuencia × severidad", "3 · Tweedie"),
  pieza    = c("número de averías", "coste de una avería", "coste del año"),
  tabla    = c("pn", "av", "pn"),
  una_fila = c("máquina-año", "avería", "máquina-año")) |>
  dplyr::bind_cols(purrr::map_dfr(list(pn, av, pn), tamano))

# -----------------------------------------------------------------------------
# [u34-funciones]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.2 Los dos caminos con la máquina
# -----------------------------------------------------------------------------
sd_maq <- function(m) sqrt(VarCorr(m)$cond$id_maquina[1, 1])   # sigma de la máquina

# una pieza, sin y con la máquina: factores, razón de EE y contraste de frontera
con_maquina <- function(m) {
  m0 <- update(m, . ~ . - (1 | id_maquina))
  lr <- 2 * as.numeric(logLik(m) - logLik(m0))
  list(fijo = m0, mixto = m,
       efectos = tibble::tibble(
         termino  = names(fixef(m)$cond)[-1],
         fijos    = exp(fixef(m0)$cond[-1]),
         mixto    = exp(fixef(m)$cond[-1]),
         razon_ee = sqrt(diag(vcov(m)$cond))[-1] / sqrt(diag(vcov(m0)$cond))[-1]),
       sigma = sd_maq(m), lr = lr,
       p_frontera = pchisq(lr, df = 1, lower.tail = FALSE) / 2,
       dAIC = AIC(m0) - AIC(m))
}

# la tabla de un camino: los efectos de cada pieza y, al pie, el contraste
tabla_camino <- function(...) {
  piezas <- list(...)
  purrr::imap(piezas, \(pz, nombre) {
    cuerpo <- pz$efectos |>
      dplyr::transmute(termino, fijos = sprintf("%.3f", fijos), mixto = sprintf("%.3f", mixto),
                       razon_ee = sprintf("%.2f", razon_ee))
    pie <- tibble::tibble(termino = c("sigma máquina", "LRT: p (frontera)", "AIC: fijos − mixto"),
                          fijos = "", mixto = c(sprintf("%.3f", pz$sigma),
                                                format(signif(pz$p_frontera, 2)),
                                                sprintf("%.1f", pz$dAIC)),
                          razon_ee = "")
    dplyr::bind_rows(cuerpo, pie) |>
      dplyr::rename_with(\(v) paste(nombre, v), -termino)
  }) |>
    purrr::reduce(dplyr::left_join, by = "termino")
}

# -----------------------------------------------------------------------------
# [u34-frec-bn]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.2 Los dos caminos con la máquina
#       > Camino 1 · Frecuencia × severidad: la sobredispersión era la máquina
# -----------------------------------------------------------------------------
m_frec_bn     <- glmmTMB(update(f_x, n_averias ~ . + offset(log(exposicion))),
                         family = nbinom2, data = pn)            # la de la 3.3
m_frec_bn_maq <- update(m_frec_bn, . ~ . + (1 | id_maquina))
c(theta_sin_maquina = sigma(m_frec_bn), theta_con_maquina = sigma(m_frec_bn_maq))  # nbinom2: sigma = theta

# -----------------------------------------------------------------------------
# [u34-camino1]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.2 Los dos caminos con la máquina
#       > Camino 1 · Frecuencia × severidad: la sobredispersión era la máquina
# -----------------------------------------------------------------------------
m_frec_maq <- glmmTMB(update(f_x, n_averias ~ . + offset(log(exposicion)) + (1 | id_maquina)),
                      family = poisson, data = pn)
m_sev_maq  <- glmmTMB(update(f_x, coste_euros ~ . + (1 | id_maquina)),
                      family = Gamma(link = "log"), data = av)
c1_frec <- con_maquina(m_frec_maq)
c1_sev  <- con_maquina(m_sev_maq)
c(AIC_bn_sin_maquina = AIC(m_frec_bn), AIC_poisson_mixta = AIC(m_frec_maq),
  phi_sev_fijos = sigma(c1_sev$fijo)^2, phi_sev_mixto = sigma(m_sev_maq)^2)  # en la Gamma, phi = sigma^2

# -----------------------------------------------------------------------------
# [tbl-u34-camino1]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.2 Los dos caminos con la máquina
#       > Camino 1 · Frecuencia × severidad: la sobredispersión era la máquina
# -----------------------------------------------------------------------------
tabla_camino(frecuencia = c1_frec, severidad = c1_sev)

# -----------------------------------------------------------------------------
# [u34-camino3]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.2 Los dos caminos con la máquina
#       > Camino 3 · Tweedie: un solo efecto para todo el año
# -----------------------------------------------------------------------------
t_mix <- glmmTMB(update(f_x, coste_total ~ . + offset(log(exposicion)) + (1 | id_maquina)),
                 family = tweedie, data = pn)
c3_tw <- con_maquina(t_mix)
rbind(fijos = c(p = family_params(c3_tw$fijo)[[1]], phi = sigma(c3_tw$fijo)),
      mixto = c(p = family_params(t_mix)[[1]], phi = sigma(t_mix)))

# -----------------------------------------------------------------------------
# [tbl-u34-camino3]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.2 Los dos caminos con la máquina
#       > Camino 3 · Tweedie: un solo efecto para todo el año
# -----------------------------------------------------------------------------
tabla_camino(Tweedie = c3_tw)

# -----------------------------------------------------------------------------
# [tbl-u34-fabricante]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.2 Los dos caminos con la máquina
#       > El fabricante, otra vez
# -----------------------------------------------------------------------------
p_fab <- function(m) anova(update(m, . ~ . - fabricante), m)$"Pr(>Chisq)"[2]
fabricante <- purrr::map_dfr(
  list(frecuencia = c1_frec, severidad = c1_sev, Tweedie = c3_tw),
  \(pz) tibble::tibble(p_fijos = p_fab(pz$fijo), p_mixto = p_fab(pz$mixto)), .id = "pieza")
fabricante |> dplyr::mutate(dplyr::across(-pieza, \(p) round(p, 3)))

# -----------------------------------------------------------------------------
# [u34-sin-fabricante]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.2 Los dos caminos con la máquina
#       > El fabricante, otra vez
# -----------------------------------------------------------------------------
f_x2 <- update(f_x, ~ . - fabricante)       # las covariables finales, iguales en las tres piezas
m_frec_maq2 <- update(m_frec_maq, . ~ . - fabricante)
m_sev_maq2  <- update(m_sev_maq,  . ~ . - fabricante)
t_mix2      <- update(t_mix,      . ~ . - fabricante)

# -----------------------------------------------------------------------------
# [tbl-u34-mixtos]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.2 Los dos caminos con la máquina
#       > Los dos caminos con la máquina, frente a frente
# -----------------------------------------------------------------------------
terminos <- c(edad = "edad", Critica = "criticidadCritica",
              Preventivo = "plan_mantenimientoPreventivo")
coef_ee <- function(m) list(b  = fixef(m)$cond[terminos],
                            ee = sqrt(diag(vcov(m)$cond))[terminos])

# el factor y su error salen de los coeficientes
fr <- coef_ee(m_frec_maq2); sv <- coef_ee(m_sev_maq2); tw <- coef_ee(t_mix2)
c1 <- tibble::tibble(log_f = fr$b + sv$b, ee = sqrt(fr$ee^2 + sv$ee^2))
c3 <- tibble::tibble(log_f = tw$b, ee = tw$ee)

mixtos <- dplyr::bind_rows(
  `1 · frec × sev` = dplyr::mutate(c1, inf = log_f - 1.96 * ee, sup = log_f + 1.96 * ee),
  `3 · Tweedie`    = dplyr::mutate(c3, inf = log_f - 1.96 * ee, sup = log_f + 1.96 * ee),
  .id = "camino") |>
  dplyr::mutate(efecto = rep(names(terminos), 2), .before = camino)
# los factores, efecto por fila y camino por columna, para las cifras del texto
frente <- matrix(exp(mixtos$log_f), nrow = 3,
                 dimnames = list(names(terminos), unique(mixtos$camino)))

mixtos |>
  dplyr::arrange(factor(efecto, levels = names(terminos))) |>
  dplyr::transmute(efecto, camino, factor = round(exp(log_f), 3), ee_log = round(ee, 3),
                   ic95 = sprintf("(%.3f, %.3f)", exp(inf), exp(sup)))

# -----------------------------------------------------------------------------
# [u34-misma-maquina]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.2 Los dos caminos con la máquina
#       > Los dos caminos con la máquina, frente a frente
# -----------------------------------------------------------------------------
blup <- function(m) { r <- ranef(m)$cond$id_maquina; setNames(r[, 1], rownames(r)) }
b_frec <- blup(m_frec_maq2)
b_sev  <- blup(m_sev_maq2)[names(b_frec)]
b_sev[is.na(b_sev)] <- 0                      # máquinas sin averías: el nivel de la típica
c(sigma_tweedie        = sd_maq(t_mix2),
  si_es_la_misma       = sd_maq(m_frec_maq2) + sd_maq(m_sev_maq2),
  si_son_independientes = sqrt(sd_maq(m_frec_maq2)^2 + sd_maq(m_sev_maq2)^2),
  cor_blup_frec_sev    = cor(b_frec, b_sev),
  cor_blup_tweedie_suma = cor(blup(t_mix2)[names(b_frec)], b_frec + b_sev))

# -----------------------------------------------------------------------------
# [u34-dharma]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.3 Diagnóstico: ¿resuelve la máquina lo que detectó la 3.3?
# -----------------------------------------------------------------------------
# residuos DHARMa con simulación incondicional: cada réplica sortea máquinas nuevas
res_inc <- function(m, y) {
  sim <- sapply(simulate(m, nsim = 250), \(s) as.matrix(s)[, 1])   # en la binomial, los éxitos
  DHARMa::createDHARMa(sim, y, fittedPredictedResponse = rowMeans(sim))
}
contrastes <- function(m, y, id) {
  r  <- res_inc(m, y)
  ra <- DHARMa::recalculateResiduals(r, group = id)                # una fila por máquina
  d  <- DHARMa::testDispersion(r, plot = FALSE)
  da <- DHARMa::testDispersion(ra, plot = FALSE)
  c(dispersion = unname(d$statistic), p_disp = d$p.value,
    agrupamiento = unname(da$statistic), p_agrup = da$p.value,
    p_uniformidad = DHARMa::testUniformity(r, plot = FALSE)$p.value)
}
piezas_fin <- list(
  frecuencia = list(m = m_frec_maq2, d = pn, y = pn$n_averias),
  severidad  = list(m = m_sev_maq2,  d = av, y = av$coste_euros),
  Tweedie    = list(m = t_mix2,      d = pn, y = pn$coste_total))

set.seed(SEMILLA_CURSO)
diagnostico <- purrr::map_dfr(piezas_fin, \(pz) dplyr::bind_rows(
  fijos = contrastes(update(pz$m, . ~ . - (1 | id_maquina)), pz$y, pz$d$id_maquina),
  mixto = contrastes(pz$m, pz$y, pz$d$id_maquina), .id = "modelo"), .id = "pieza")

# -----------------------------------------------------------------------------
# [tbl-u34-diagnostico]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.3 Diagnóstico: ¿resuelve la máquina lo que detectó la 3.3?
# -----------------------------------------------------------------------------
diagnostico |>
  dplyr::transmute(pieza, modelo,
                   dispersion   = sprintf("%.2f (p = %.3f)", dispersion, p_disp),
                   agrupamiento = sprintf("%.2f (p = %.3f)", agrupamiento, p_agrup),
                   uniformidad  = sprintf("p = %.3f", p_uniformidad))

# -----------------------------------------------------------------------------
# [fig-u34-dharma]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.3 Diagnóstico: ¿resuelve la máquina lo que detectó la 3.3?
# -----------------------------------------------------------------------------
set.seed(SEMILLA_CURSO)
plot(res_inc(t_mix2, pn$coste_total))

# -----------------------------------------------------------------------------
# [tbl-u34-tamano]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.3 Diagnóstico: ¿resuelve la máquina lo que detectó la 3.3?
#       > Lo que queda: la misma máquina en las dos piezas
# -----------------------------------------------------------------------------
n_maq <- as.numeric(table(av$id_maquina)[av$id_maquina])       # averías de la máquina de cada fila
set.seed(SEMILLA_CURSO)
tibble::tibble(averias_de_la_maquina = cut(n_maq, c(0, 1, 2, 4, 8, Inf),
                                           labels = c("1", "2", "3-4", "5-8", "9 o más")),
               fijos = residuals(res_inc(update(m_sev_maq2, . ~ . - (1 | id_maquina)), av$coste_euros)),
               mixto = residuals(res_inc(m_sev_maq2, av$coste_euros))) |>
  dplyr::summarise(averias = dplyr::n(), fijos = round(mean(fijos), 3), mixto = round(mean(mixto), 3),
                   .by = averias_de_la_maquina) |>
  dplyr::arrange(averias_de_la_maquina)

# -----------------------------------------------------------------------------
# [fig-u34-caterpillar]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.4 Qué máquinas son caras
# -----------------------------------------------------------------------------
factor_ic <- function(id, b, se) tibble::tibble(
  id_maquina = id, factor = exp(b), inf = exp(b - 1.96 * se), sup = exp(b + 1.96 * se),
  cara = inf > 1)
re_f <- as.data.frame(ranef(m_frec_maq2, condVar = TRUE))
re_s <- as.data.frame(ranef(m_sev_maq2,  condVar = TRUE))
re_t <- as.data.frame(ranef(t_mix2,      condVar = TRUE))
k    <- match(re_f$grp, re_s$grp)          # NA: máquina sin averías, sin BLUP de severidad

factores <- dplyr::bind_rows(
  c1 = factor_ic(as.character(re_f$grp),
                 re_f$condval + ifelse(is.na(k), 0, re_s$condval[k]),
                 sqrt(re_f$condsd^2 + ifelse(is.na(k), sd_maq(m_sev_maq2), re_s$condsd[k])^2)),
  tw = factor_ic(as.character(re_t$grp), re_t$condval, re_t$condsd),
  .id = "camino") |>
  dplyr::mutate(orden = rank(factor, ties.method = "first"), .by = camino)

factores |>
  dplyr::mutate(camino = factor(camino, levels = c("c1", "tw"),
                                labels = c("1 · frecuencia × severidad", "3 · Tweedie"))) |>
  ggplot(aes(orden, factor, colour = cara)) +
  geom_hline(yintercept = 1, linetype = 2) +
  geom_errorbar(aes(ymin = inf, ymax = sup), width = 0, alpha = 0.4) +
  geom_point(size = 0.8) +
  scale_y_log10() +
  scale_colour_manual(values = c("grey50", "firebrick"), guide = "none") +
  facet_wrap(~ camino) +
  labs(x = "máquinas, ordenadas por su efecto", y = "factor de gasto propio")

# -----------------------------------------------------------------------------
# [tbl-u34-caras]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.4 Qué máquinas son caras
# -----------------------------------------------------------------------------
ficha <- dplyr::summarise(pn, plan = dplyr::first(plan_mantenimiento),
                          intervalo = dplyr::first(intervalo_mant),
                          anios = round(sum(exposicion), 1), .by = id_maquina)
caras <- factores |>
  dplyr::select(-orden) |>
  tidyr::pivot_wider(names_from = camino, values_from = c(factor, inf, sup, cara)) |>
  dplyr::filter(cara_c1 | cara_tw) |>
  dplyr::left_join(ficha, by = "id_maquina") |>
  dplyr::arrange(dplyr::desc(factor_c1))
caras |>
  dplyr::transmute(id_maquina,
                   camino_1 = sprintf("%.2f (%.2f, %.2f)", factor_c1, inf_c1, sup_c1),
                   tweedie  = sprintf("%.2f (%.2f, %.2f)", factor_tw, inf_tw, sup_tw),
                   cara_en  = dplyr::case_when(cara_c1 & cara_tw ~ "los dos",
                                               cara_c1 ~ "solo camino 1", .default = "solo Tweedie"),
                   plan, intervalo, anios)

# -----------------------------------------------------------------------------
# [u34-escenario]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.5 El presupuesto del año próximo
#       > El escenario del año 5
# -----------------------------------------------------------------------------
nd5 <- subset(pn, anio == max(anio))   # el último año observado: una fila por máquina
nd5$edad       <- nd5$edad + 1         # un año más vieja
nd5$exposicion <- 1                    # el año completo: offset log(1) = 0
c(maquinas = nrow(nd5), gasto_anio_4 = sum(nd5$coste_total))

# -----------------------------------------------------------------------------
# [u34-simulacion]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.5 El presupuesto del año próximo
#       > Qué predecimos, y con qué incertidumbre
# -----------------------------------------------------------------------------
R <- 2000

# R sorteos de los coeficientes y del efecto de cada máquina en una pieza
sortea <- function(m, ids) {
  re   <- as.data.frame(ranef(m, condVar = TRUE))
  k    <- match(ids, re$grp)                       # NA: máquina sin filas en esta pieza
  b_m  <- ifelse(is.na(k), 0, re$condval[k])
  b_sd <- ifelse(is.na(k), sd_maq(m), re$condsd[k])
  list(m = m, beta = MASS::mvrnorm(R, fixef(m)$cond, vcov(m)$cond),
       b = matrix(rnorm(R * length(ids), rep(b_m, each = R), rep(b_sd, each = R)), R))
}
# los R predictores lineales de cada máquina (R x máquinas); sin offset: exposición 1
eta_sim <- function(s, X) s$beta %*% t(X[, names(fixef(s$m)$cond)]) + s$b

rtweedie <- function(mu, p, phi) {                 # la receta de la 3.3, con p y phi como argumentos
  n <- rpois(length(mu), mu^(2 - p) / (phi * (2 - p)))
  rgamma(length(mu), shape = n * (2 - p) / (p - 1), scale = phi * (p - 1) * mu^(p - 1))
}

# medias y gastos simulados de cada máquina por los dos caminos (matrices R x máquinas)
simula_partida <- function(pz, nd) {
  X <- model.matrix(f_x2, nd)
  n <- nrow(nd); ids <- nd$id_maquina
  lam <- exp(eta_sim(sortea(pz$frec, ids), X)); sev <- exp(eta_sim(sortea(pz$sev, ids), X))
  mu3 <- exp(eta_sim(sortea(pz$tw, ids), X))
  k_sev <- 1 / sigma(pz$sev)^2                     # forma de la Gamma de la severidad
  N <- matrix(rpois(R * n, lam), R)
  list(media = list(`1 · frec × sev` = lam * sev, `3 · Tweedie` = mu3),
       gasto = list(
         `1 · frec × sev` = matrix(rgamma(R * n, shape = N * k_sev, scale = sev / k_sev), R),
         `3 · Tweedie`    = matrix(rtweedie(mu3, family_params(pz$tw)[[1]], sigma(pz$tw)), R)))
}

# la predicción con el BLUP sustituido, para comparar
blup_sustituido <- function(pz, nd) c(
  `1 · frec × sev` = sum(predict(pz$frec, nd, type = "response") *
                         predict(pz$sev, nd, type = "response", allow.new.levels = TRUE)),
  `3 · Tweedie`    = sum(predict(pz$tw, nd, type = "response")))

piezas_maq <- list(frec = m_frec_maq2, sev = m_sev_maq2, tw = t_mix2)
set.seed(SEMILLA_CURSO)
sim5 <- simula_partida(piezas_maq, nd5)

# -----------------------------------------------------------------------------
# [tbl-u34-partida]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.5 El presupuesto del año próximo
#       > La partida por los dos caminos
# -----------------------------------------------------------------------------
resume_partida <- function(sim) purrr::map_dfr(names(sim$media), \(k) {
  media <- rowSums(sim$media[[k]]); gasto <- rowSums(sim$gasto[[k]])
  tibble::tibble(camino = k, partida = mean(media),
                 ic_inf = quantile(media, 0.025), ic_sup = quantile(media, 0.975),
                 sd_estimacion = sd(media), sd_azar = sd(gasto - media),
                 p90 = quantile(gasto, 0.90),
                 ip_inf = quantile(gasto, 0.05), ip_sup = quantile(gasto, 0.95))
})
partida5 <- resume_partida(sim5) |>
  dplyr::mutate(blup_sustituido = blup_sustituido(piezas_maq, nd5), .after = camino)
partida5 |>
  dplyr::transmute(camino, blup_sustituido = round(blup_sustituido), media_posteriori = round(partida),
                   ic95_media_posteriori = sprintf("(%.0f, %.0f)", ic_inf, ic_sup),
                   sd_estimacion = round(sd_estimacion), sd_azar = round(sd_azar),
                   p90 = round(p90), ip90_gasto = sprintf("(%.0f, %.0f)", ip_inf, ip_sup))

# -----------------------------------------------------------------------------
# [fig-u34-predictiva]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.5 El presupuesto del año próximo
#       > La partida por los dos caminos
# -----------------------------------------------------------------------------
purrr::imap_dfr(sim5$gasto, \(g, k) tibble::tibble(camino = k, gasto = rowSums(g))) |>
  ggplot(aes(gasto / 1000, fill = camino, colour = camino)) +
  geom_density(alpha = 0.25) +
  geom_vline(data = partida5, aes(xintercept = partida / 1000, colour = camino)) +
  geom_vline(xintercept = sum(nd5$coste_total) / 1000, linetype = 2, colour = "grey40") +
  labs(x = "gasto total del año 5 (miles de €)", y = "densidad", fill = NULL, colour = NULL) +
  theme(legend.position = "top")

# -----------------------------------------------------------------------------
# [u34-condsd]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.5 El presupuesto del año próximo
#       > La partida por los dos caminos
# -----------------------------------------------------------------------------
condsd_mediano <- function(m) median(as.data.frame(ranef(m, condVar = TRUE))$condsd)
round(c(frecuencia = condsd_mediano(m_frec_maq2), severidad = condsd_mediano(m_sev_maq2),
        tweedie = condsd_mediano(t_mix2)), 3)

# -----------------------------------------------------------------------------
# [u34-validacion]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.6 ¿Nos fiamos? Validación hacia atrás
# -----------------------------------------------------------------------------
valida <- function(ultimo) {
  dp <- subset(pn, anio <= ultimo)
  pz <- list(frec = update(m_frec_maq2, data = dp),
             sev  = update(m_sev_maq2,  data = subset(av, anio <= ultimo)),
             tw   = update(t_mix2,      data = dp))
  nd  <- subset(pn, anio == ultimo)                    # el escenario, como en el año 5
  nd$edad <- nd$edad + 1; nd$exposicion <- 1
  sig <- subset(pn, anio == ultimo + 1)
  obs <- sig$coste_total[match(nd$id_maquina, sig$id_maquina)]
  sim <- simula_partida(pz, nd)
  purrr::map_dfr(names(sim$media), \(k) {
    gasto <- rowSums(sim$gasto[[k]])
    p90_maq <- apply(sim$gasto[[k]], 2, quantile, 0.90)     # el percentil 90 de cada máquina
    tibble::tibble(
      presupuesta = paste0("año ", ultimo + 1), camino = k, observado = sum(obs),
      prevista_blup = blup_sustituido(pz, nd)[[k]],          # en euros, para el gráfico
      prevista_post = mean(rowSums(sim$media[[k]])),
      ip_inf = quantile(gasto, 0.05), ip_sup = quantile(gasto, 0.95),
      blup_sustituido  = prevista_blup / sum(obs),           # cocientes, para el texto
      media_posteriori = prevista_post / sum(obs),
      pct_sobre_p90 = 100 * mean(obs > p90_maq),
      spearman = cor(colMeans(sim$media[[k]]), obs, method = "spearman"))
  })
}
set.seed(SEMILLA_CURSO)
validacion <- purrr::map_dfr(2:3, valida)

# -----------------------------------------------------------------------------
# [fig-u34-validacion]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.6 ¿Nos fiamos? Validación hacia atrás
# -----------------------------------------------------------------------------
validacion |>
  tidyr::pivot_longer(c(prevista_post, prevista_blup), names_to = "prediccion",
                      values_to = "euros") |>
  dplyr::mutate(prediccion = factor(prediccion, levels = c("prevista_post", "prevista_blup"),
                                    labels = c("partida (media a posteriori)", "BLUP sustituido"))) |>
  ggplot(aes(euros / 1000, camino)) +
  geom_errorbarh(aes(xmin = ip_inf / 1000, xmax = ip_sup / 1000), height = 0.15, colour = "grey60") +
  geom_vline(data = dplyr::distinct(validacion, presupuesta, observado),   # una línea por año
             aes(xintercept = observado / 1000), colour = "firebrick", linewidth = 0.8) +
  geom_point(aes(shape = prediccion), size = 2.6) +
  scale_shape_manual(values = c(16, 1)) +
  facet_wrap(~ presupuesta, scales = "free_x") +
  labs(x = "gasto del año (miles de €); en rojo, lo realmente gastado", y = NULL, shape = NULL) +
  theme(legend.position = "top")

# -----------------------------------------------------------------------------
# [tbl-u34-validacion]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.6 ¿Nos fiamos? Validación hacia atrás
# -----------------------------------------------------------------------------
validacion |>
  dplyr::transmute(presupuesta, camino, pct_sobre_p90 = round(pct_sobre_p90, 1),
                   spearman = round(spearman, 2))

# -----------------------------------------------------------------------------
# [tbl-u34-asignacion]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.7 Escenarios de mantenimiento
#       > Qué se puede cambiar, y qué se puede creer
# -----------------------------------------------------------------------------
maq  <- banco$maquinas
prev <- subset(maq, plan_mantenimiento == "Preventivo")
p_asociacion <- function(d, grupo) c(
  proceso    = chisq.test(table(d$proceso, d[[grupo]]))$p.value,
  criticidad = chisq.test(table(d$criticidad, d[[grupo]]))$p.value,
  carga      = summary(aov(d$carga ~ factor(d[[grupo]])))[[1]][1, 5],
  edad_alta  = summary(aov(d$edad_alta ~ factor(d[[grupo]])))[[1]][1, 5])
asignacion <- tibble::tibble(rasgo = c("proceso", "criticidad", "carga", "edad_alta"),
                             plan = p_asociacion(maq, "plan_mantenimiento"),
                             intervalo = p_asociacion(prev, "intervalo_mant"))
asignacion |> dplyr::mutate(dplyr::across(-rasgo, \(p) round(p, 4)))

# -----------------------------------------------------------------------------
# [u34-regimen]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.7 Escenarios de mantenimiento
#       > El modelo con el intervalo
# -----------------------------------------------------------------------------
regimen <- function(intervalo) factor(
  ifelse(is.na(intervalo), "Correctivo", paste("cada", intervalo, "días")),
  levels = c("Correctivo", "cada 120 días", "cada 90 días", "cada 60 días"))
pn$mantenimiento  <- regimen(pn$intervalo_mant)
av$mantenimiento  <- regimen(av$intervalo_mant)
nd5$mantenimiento <- regimen(nd5$intervalo_mant)

m_frec_mant <- update(m_frec_maq2, . ~ . - plan_mantenimiento + mantenimiento, data = pn)
m_sev_mant  <- update(m_sev_maq2,  . ~ . - plan_mantenimiento + mantenimiento, data = av)
# ¿distinguir intervalos mejora a «preventivo sí o no»? Los modelos están anidados
p_regimen <- c(frecuencia = anova(m_frec_maq2, m_frec_mant)$"Pr(>Chisq)"[2],
               severidad  = anova(m_sev_maq2,  m_sev_mant)$"Pr(>Chisq)"[2])
p_regimen

# -----------------------------------------------------------------------------
# [tbl-u34-mant]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.7 Escenarios de mantenimiento
#       > El modelo con el intervalo
# -----------------------------------------------------------------------------
efecto_mant <- function(m) broom.mixed::tidy(m, effects = "fixed", conf.int = TRUE,
                                             exponentiate = TRUE) |>
  dplyr::filter(grepl("^mantenimiento", term)) |>
  dplyr::transmute(regimen = sub("mantenimiento", "", term),
                   factor = sprintf("%.2f (%.2f, %.2f)", estimate, conf.low, conf.high))
dplyr::left_join(efecto_mant(m_frec_mant), efecto_mant(m_sev_mant), by = "regimen",
                 suffix = c("_averias", "_coste_por_averia"))

# -----------------------------------------------------------------------------
# [u34-escenarios]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.7 Escenarios de mantenimiento
#       > Cuánto cambia la partida
# -----------------------------------------------------------------------------
f_mant <- update(f_x2, ~ . - plan_mantenimiento + mantenimiento)
set.seed(SEMILLA_CURSO)
s_frec <- sortea(m_frec_mant, nd5$id_maquina)      # los mismos sorteos en todos los escenarios
s_sev  <- sortea(m_sev_mant,  nd5$id_maquina)
partida_c1 <- function(nd) {                       # R partidas posibles del camino 1
  X <- model.matrix(f_mant, nd)
  rowSums(exp(eta_sim(s_frec, X) + eta_sim(s_sev, X)))
}
revisiones <- function(nd) sum(365 / nd$intervalo_mant, na.rm = TRUE)   # correctivas: ninguna
con_intervalo <- function(nd, quien, dias) {
  nd$intervalo_mant[quien] <- dias
  nd$mantenimiento <- regimen(nd$intervalo_mant)
  nd
}

es_prev <- !is.na(nd5$intervalo_mant)
es_cara <- nd5$id_maquina %in% caras$id_maquina[caras$cara_c1]   # las caras del camino 1
partida_base <- partida_c1(nd5)
escenarios <- purrr::pmap_dfr(
  list(nombre = c("preventivas a 60 días", "preventivas a 120 días", "preventivas caras a 60 días"),
       quien  = list(es_prev, es_prev, es_prev & es_cara),
       dias   = c(60, 120, 60)),
  \(nombre, quien, dias) {
    nd <- con_intervalo(nd5, quien, dias)
    dif <- partida_base - partida_c1(nd)          # R ahorros posibles, emparejados
    tibble::tibble(escenario = nombre,
                   maquinas_que_cambian = sum(quien & nd5$intervalo_mant != dias),
                   ahorro = mean(dif),
                   ic_inf = quantile(dif, 0.025), ic_sup = quantile(dif, 0.975),
                   revisiones_de_mas = revisiones(nd) - revisiones(nd5))
  }) |>
  dplyr::mutate(euros_por_revision = ahorro / revisiones_de_mas)

# -----------------------------------------------------------------------------
# [tbl-u34-escenarios]
#   4 · La máquina dentro: dos caminos y el presupuesto
#     > 4.7 Escenarios de mantenimiento
#       > Cuánto cambia la partida
# -----------------------------------------------------------------------------
escenarios |>
  dplyr::transmute(escenario, maquinas_que_cambian, ahorro = round(ahorro),
                   ic95 = sprintf("(%.0f, %.0f)", ic_inf, ic_sup),
                   revisiones_de_mas = round(revisiones_de_mas),
                   euros_por_revision = round(euros_por_revision))


# --- Entorno de ejecución (index.qmd §10.3) ---------------------------------
# Todo trabajo del curso cierra dejando constancia de con qué se ejecutó.
# session_info() añade a sessionInfo() la fecha y la procedencia de cada
# paquete, que es lo que hace falta para reinstalar exactamente estas versiones.
sessioninfo::session_info()
