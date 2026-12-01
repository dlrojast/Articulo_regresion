#  PAQUETES ------------------------------------------------------
packages <- c("tidyverse", "readxl", "janitor", "plm", "lmtest",
              "sandwich", "car", "broom", "ggrepel", "scales")
new <- packages[!packages %in% installed.packages()[, "Package"]]
if(length(new)) install.packages(new)
invisible(lapply(packages, library, character.only = TRUE))

# Carpeta de trabajo (ajustar)
# setwd("C:/ruta/a/las/bases")

# Se espera que prepare archivos con columnas equivalentes a:
# crecimiento.csv: departamento, anio, crecimiento, nacional (opcional)
# laboral.csv: departamento, anio, TGP, PEA, PET, TD
# educacion.csv: departamento, anio, AEB, AES, PCES, EP, analfabetismo (ajuste)
# desigualdad.csv: departamento, anio, Gini, Theil, IPCFD
# panel_modelos.csv: departamento, anio, Gini, Theil, IPCFD y controles
#
# Si archivos Excel: read_excel("archivo.xlsx", sheet=...)

# 1. IMPORTAR Y LIMPIAR BASES --------------------------------------
crec <- read_csv("crecimiento.csv", show_col_types = FALSE) |> clean_names()
labor <- read_csv("laboral.csv", show_col_types = FALSE) |> clean_names()
edu <- read_csv("educacion.csv", show_col_types = FALSE) |> clean_names()
ineq <- read_csv("desigualdad.csv", show_col_types = FALSE) |> clean_names()
panel <- read_csv("panel_modelos.csv", show_col_types = FALSE) |> clean_names()

# Asegurar nombres estándar (modifique si sus columnas se llaman distinto)
# crecimiento: departamento, anio, crecimiento
# laboral: departamento, anio, tgp, pea, pet, td
# educación: departamento, anio, aeb, aes, pces, ep
# desigualdad: departamento, anio, gini, theil, ipcf
# panel: departamento, anio, gini, theil, ipcf y controles

crec <- crec |> mutate(departamento = as.factor(departamento),
                       anio = as.integer(anio))
labor <- labor |> mutate(departamento = as.factor(departamento),
                         anio = as.integer(anio))
edu <- edu |> mutate(departamento = as.factor(departamento),
                     anio = as.integer(anio))
ineq <- ineq |> mutate(departamento = as.factor(departamento),
                       anio = as.integer(anio))
panel <- panel |> mutate(departamento = as.factor(departamento),
                         anio = as.integer(anio),
                         ln_ipcf = log(ipcf),
                         ln_ipcf2 = ln_ipcf^2)

# 2. FIGURA 1: CRECIMIENTO DEPARTAMENTAL Y NACIONAL -----------------
# Serie de líneas por departamento, con línea nacional de referencia.
# Se espera crecimiento en porcentaje y años 2002-2016.
p1 <- ggplot(crec, aes(anio, crecimiento, group = departamento)) +
  geom_line(aes(color = departamento), linewidth = .45, alpha = .85) +
  geom_hline(yintercept = 0, color = "grey50", linewidth = .3) +
  facet_wrap(~ departamento, scales = "free_y", ncol = 5) +
  labs(title = "Figura 1. Crecimiento económico departamental, 2002-2016",
       x = "Año", y = "Tasa de crecimiento (%)") +
  theme_bw(base_size = 9) +
  theme(legend.position = "none",
        strip.text = element_text(size = 7),
        axis.text = element_text(size = 6))
print(p1)
ggsave("Figura1_crecimiento_departamental.png", p1, width = 12, height = 8, dpi = 300)

# Si el archivo crecimiento.csv contiene una columna nacional:
# Dibujar la serie nacional junto con cada departamento requiere
# reorganizar la base y agregarla como línea de referencia en cada panel.
# Ejemplo de una sola gráfica de series:
# ggplot(crec, aes(anio, crecimiento, color=departamento)) +
#   geom_line() + theme_bw()

# 3. FIGURA 2: TGP Y PEA, POR DEPARTAMENTO --------------------------
labor_02_16 <- labor |> filter(anio >= 2002, anio <= 2016)
p2_tgp <- ggplot(labor_02_16, aes(anio, tgp)) +
  geom_line(linewidth = .4) +
  facet_wrap(~ departamento, scales = "free_y", ncol = 5) +
  labs(title = "Figura 2A. Tasa Global de Participación (TGP)",
       x = "Año", y = "TGP (%)") +
  theme_bw(base_size = 9) +
  theme(strip.text = element_text(size = 7), axis.text = element_text(size = 6))
p2_pea <- ggplot(labor_02_16, aes(anio, pea)) +
  geom_line(linewidth = .4) +
  facet_wrap(~ departamento, scales = "free_y", ncol = 5) +
  labs(title = "Figura 2B. Población Económicamente Activa (PEA)",
       x = "Año", y = "PEA (miles, verificar unidad)") +
  theme_bw(base_size = 9) +
  theme(strip.text = element_text(size = 7), axis.text = element_text(size = 6))
print(p2_tgp); print(p2_pea)
ggsave("Figura2A_TGP.png", p2_tgp, width = 12, height = 8, dpi = 300)
ggsave("Figura2B_PEA.png", p2_pea, width = 12, height = 8, dpi = 300)

# 4. FIGURA 3: PET, AÑO 2016 ---------------------------------------
pet16 <- labor |> filter(anio == 2016) |> arrange(desc(pet))
p3 <- ggplot(pet16, aes(x = reorder(departamento, pet), y = pet)) +
  geom_col(fill = "grey75") +
  geom_text(aes(label = round(pet, 1)), vjust = -0.25, size = 2.6) +
  coord_flip() +
  labs(title = "Figura 3. Porcentaje de PET por departamento, 2016",
       x = NULL, y = "PET (%)") +
  theme_bw(base_size = 10)
print(p3)
ggsave("Figura3_PET_2016.png", p3, width = 8, height = 10, dpi = 300)

# 5. FIGURA 4: TASA DE DESEMPLEO, 2016 ------------------------------
td16 <- labor |> filter(anio == 2016) |> arrange(desc(td))
p4 <- ggplot(td16, aes(x = reorder(departamento, td), y = td)) +
  geom_col(fill = "grey75") +
  geom_text(aes(label = round(td, 1)), vjust = -0.25, size = 2.6) +
  coord_flip() +
  labs(title = "Figura 4. Tasa de desempleo por departamento, 2016",
       x = NULL, y = "Tasa de desempleo (%)") +
  theme_bw(base_size = 10)
print(p4)
ggsave("Figura4_desempleo_2016.png", p4, width = 8, height = 10, dpi = 300)

# 6. FIGURA 5: INDICADORES EDUCATIVOS, 2008-2016 --------------------
# Ajuste indicadores/nombres según los datos reales y Tabla 1 del artículo.
edu_long <- edu |> filter(anio >= 2008, anio <= 2016) |>
  pivot_longer(cols = c(aeb, aes, pces, ep),
               names_to = "indicador", values_to = "valor")
p5 <- ggplot(edu_long, aes(anio, valor)) +
  geom_line(linewidth = .4) +
  facet_grid(indicador ~ departamento, scales = "free_y") +
  labs(title = "Figura 5. Indicadores educativos por departamento, 2008-2016",
       x = "Año", y = "Indicador (revisar unidades)") +
  theme_bw(base_size = 7) +
  theme(strip.text = element_text(size = 5), axis.text = element_text(size = 5))
print(p5)
ggsave("Figura5_educacion.png", p5, width = 15, height = 9, dpi = 300)

# 7. FIGURA 6: GINI/ THEIL 2008 VS 2016 -----------------------------
ineq_2 <- ineq |> filter(anio %in% c(2008, 2016))
# Gráfica Gini
p6_gini <- ggplot(ineq_2, aes(departamento, gini, fill = factor(anio))) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(title = "Figura 6A. Gini por departamento: 2008 y 2016",
       x = NULL, y = "Gini", fill = "Año") +
  theme_bw()
# Gráfica Theil
p6_theil <- ggplot(ineq_2, aes(departamento, theil, fill = factor(anio))) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(title = "Figura 6B. Theil por departamento: 2008 y 2016",
       x = NULL, y = "Theil", fill = "Año") +
  theme_bw()
print(p6_gini); print(p6_theil)
ggsave("Figura6A_Gini_2008_2016.png", p6_gini, width = 9, height = 10, dpi = 300)
ggsave("Figura6B_Theil_2008_2016.png", p6_theil, width = 9, height = 10, dpi = 300)

# 8. FUNCIONES PARA CALCULAR GINI Y THEIL DESDE MICRODATOS ----------
# Vector de ingresos individuales positivos/no negativos.
gini_calc <- function(y) {
  y <- y[is.finite(y) & !is.na(y)]
  if (length(y) == 0 || mean(y) == 0) return(NA_real_)
  y <- sort(y)
  n <- length(y)
  sum((2 * seq_len(n) - n - 1) * y) / (n * sum(y))
}
theil_calc <- function(y) {
  y <- y[is.finite(y) & !is.na(y) & y > 0]
  if (length(y) == 0 || mean(y) <= 0) return(NA_real_)
  mean((y / mean(y)) * log(y / mean(y)))
}
# Ejemplo si microdatos tienen departamento, anio, ingreso:
# micro <- read_csv("microdatos_ingreso.csv")
# desigualdad_micro <- micro |> group_by(departamento, anio) |>
#   summarise(ipcf = mean(ingreso, na.rm=TRUE),
#             gini = gini_calc(ingreso),
#             theil = theil_calc(ingreso), .groups="drop")

# 9. MODELOS DE CORTE TRANSVERSAL (RLS) ------------------------------
# Estimar por periodo y por indicador de desigualdad.
# Modelos básicos:
# (3) Y = b0 + b1 ln(IPCFD)
# (4) Y = b0 + b1 ln(IPCFD) + b2 [ln(IPCFD)]^2
# Controles sintéticos que el artículo describe: PIM, CA, PCES, PU, TD.
# Ajuste nombres a la base.

# Función de ajuste por modelo de corte transversal
ajustar_rls <- function(data, y) {
  f1 <- as.formula(paste(y, "~ ln_ipcf"))
  f2 <- as.formula(paste(y, "~ ln_ipcf + ln_ipcf2"))
  list(lineal = lm(f1, data = data),
       cuadratico = lm(f2, data = data))
}
# Ejemplo:
# rls_gini_2002_05 <- ajustar_rls(filter(panel, anio %in% 2002:2005), "gini")
# summary(rls_gini_2002_05$lineal)
# summary(rls_gini_2002_05$cuadratico)

# Modelos con controles (ver Tabla 1 y las ecuaciones 5-8).
# Sintaxis ejemplo: use nombres reales de controles.
# mod5 <- lm(gini ~ ln_ipcf + PIM + CA + PCES + PU + TD, data = datos_periodo)
# mod6 <- lm(gini ~ ln_ipcf + ln_ipcf2 + PIM + CA + PCES + PU + TD, data = datos_periodo)
# mod7 <- lm(gini ~ ln_ipcf + PIM + CA + PCES + PU + TD + factor(anio), data = datos_periodo)
# mod8 <- lm(gini ~ ln_ipcf + ln_ipcf2 + PIM + CA + PCES + PU + TD + factor(anio), data = datos_periodo)

# Errores estándar robustos a heterocedasticidad (HC1)
# coeftest(mod5, vcov. = vcovHC(mod5, type = "HC1"))
# coeftest(mod6, vcov. = vcovHC(mod6, type = "HC1"))

# 10. PRIMERAS DIFERENCIAS (ECUACION 9) -------------------------------
# Diferenciar entre periodos de cada departamento; los intervalos deben
# definirse según el artículo/datos (p.ej., 2002-2005, y 2008-2016).
# Crear diferencias con lag() ordenando primero.
panel_diff <- panel |> arrange(departamento, anio) |>
  group_by(departamento) |>
  mutate(d_gini = gini - lag(gini),
         d_theil = theil - lag(theil),
         d_ln_ipcf = ln_ipcf - lag(ln_ipcf),
         d_ln_ipcf2 = ln_ipcf2 - lag(ln_ipcf2)) |>
  ungroup()
# Estimar solo filas con diferencia observada. Ajustar según ventanas:
# fd_gini <- lm(d_gini ~ d_ln_ipcf + d_ln_ipcf2, data = panel_diff)
# fd_theil <- lm(d_theil ~ d_ln_ipcf + d_ln_ipcf2, data = panel_diff)
# summary(fd_gini); summary(fd_theil)

# 11. PANEL: EFECTOS FIJOS Y ALEATORIOS -------------------------------
# Se requiere estructura panel (departamento x año).
pdata <- pdata.frame(panel, index = c("departamento", "anio"))
# Modelo base lineal y cuadrático, con indicador Gini
fe_gini <- plm(gini ~ ln_ipcf + ln_ipcf2, data = pdata, model = "within")
re_gini <- plm(gini ~ ln_ipcf + ln_ipcf2, data = pdata, model = "random")
fe_theil <- plm(theil ~ ln_ipcf + ln_ipcf2, data = pdata, model = "within")
re_theil <- plm(theil ~ ln_ipcf + ln_ipcf2, data = pdata, model = "random")
summary(fe_gini); summary(re_gini)
summary(fe_theil); summary(re_theil)

# Panel con controles (ejemplo; cambiar nombres de controles)
# fe_gini_ctrl <- plm(gini ~ ln_ipcf + ln_ipcf2 + PIM + CA + PCES + PU + TD,
#                     data=pdata, model="within")
# re_gini_ctrl <- plm(gini ~ ln_ipcf + ln_ipcf2 + PIM + CA + PCES + PU + TD,
#                     data=pdata, model="random")
# Efectos fijos con interacción ingreso-tiempo (idea del artículo):
# fe_inter <- plm(gini ~ ln_ipcf * anio + ln_ipcf2,
#                 data=pdata, model="within")

# 12. PRUEBA DE HAUSMAN ----------------------------------------------
# H0: efectos aleatorios son consistentes (no correlación entre efecto individual
#     y regresores). H1: preferir efectos fijos.
pht_gini <- phtest(fe_gini, re_gini)
pht_theil <- phtest(fe_theil, re_theil)
print(pht_gini); print(pht_theil)

# 13. ERRORES ROBUSTOS PARA PANEL -----------------------------------
# Errores robustos agrupados por individuo/departamento
coeftest(fe_gini, vcov. = vcovHC(fe_gini, type = "HC1", cluster = "group"))
coeftest(re_gini, vcov. = vcovHC(re_gini, type = "HC1", cluster = "group"))
coeftest(fe_theil, vcov. = vcovHC(fe_theil, type = "HC1", cluster = "group"))
coeftest(re_theil, vcov. = vcovHC(re_theil, type = "HC1", cluster = "group"))

# 14. EFECTOS MARGINALES / PUNTO DE GIRO EN MODELO CUADRATICO -------
# y = b0 + b1 ln(x) + b2 ln(x)^2
# Derivada respecto ln(x): b1 + 2*b2*ln(x)
# Punto de giro en ln(x) = -b1/(2*b2), x = exp(...)
punto_giro <- function(modelo) {
  b <- coef(modelo)
  if(!all(c("ln_ipcf", "ln_ipcf2") %in% names(b))) return(NA_real_)
  exp(-b["ln_ipcf"] / (2 * b["ln_ipcf2"]))
}
# punto_giro(rls_gini_2002_05$cuadratico)

# 15. EXPORTAR RESULTADOS ---------------------------------------------
# Para guardar tablas de resultados:
# broom::tidy(mod5) |> write_csv("tabla_mod5.csv")
# summary(modelo) y coeftest(modelo) para reporte.
# Guardar las gráficas en PNG mediante ggsave (arriba).
