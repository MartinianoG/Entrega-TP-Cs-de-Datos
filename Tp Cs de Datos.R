# ==============================================================================
# scripts/ANALISIS_COMPLETO_SALUD_LAC.R
# TRABAJO PRACTICO COMPLETO: ANALISIS SALUD AMERICA LATINA Y CARIBE
# PASOS 3-8 UNIFICADOS | Ejecutar UNA VEZ | Estructura automatica
# ==============================================================================

cat("INICIANDO ANALISIS COMPLETO SALUD LAC\n")
cat("=====================================\n\n")

# ============================================================================
# PASO 0: CONFIGURACION AUTOMATICA (PORTABLE)
# ============================================================================

# Directorio base del proyecto
if (exists("rstudioapi")) {
  dir_base <- dirname(rstudioapi::getActiveDocumentContext()$path)
} else {
  dir_base <- getwd()
}

cat(sprintf("Directorio base: %s\n", dir_base))

# Crear estructura completa
directorios <- c("data/raw", "data/clean", "data/processed",
                 "output/tables", "output/figures")
for (dir in directorios) {
  dir_full <- file.path(dir_base, dir)
  if (!dir.exists(dir_full)) {
    dir.create(dir_full, recursive = TRUE)
    cat(sprintf("Creado: %s\n", dir))
  }
}

# Instalacion de paquetes
instalar_paquetes <- function(paquetes) {
  nuevos <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]
  if (length(nuevos) > 0) {
    install.packages(nuevos, quiet = TRUE, repos = "https://cran.rstudio.com/")
  }
  invisible(sapply(paquetes, require, character.only = TRUE))
}

paquetes_completos <- c(
  "WDI", "dplyr", "tidyr", "ggplot2", "scales",
  "gridExtra", "ggrepel", "car", "lmtest"
)
instalar_paquetes(paquetes_completos)

cat("Estructura y paquetes listos\n\n")

# ============================================================================
# PASOS 3-4: DESCARGA + EDA + ESTADISTICAS DESCRIPTIVAS
# ============================================================================

cat("=== PASOS 3-4: DESCARGA Y ANALISIS EXPLORATORIO ===\n\n")

# Descarga Banco Mundial
indicadores <- c(
  "SH.XPD.CHEX.PC.CD",  # Gasto salud per capita
  "SP.POP.65UP.TO.ZS",  # Poblacion 65+
  "SP.DYN.LE00.IN",     # Esperanza de vida
  "SP.DYN.TFRT.IN"      # Fertilidad
)
anios <- c(2000, 2010, 2020)

datos_raw <- WDI(
  country   = "all",
  indicator = indicadores,
  start     = 2000,
  end       = 2020,
  extra     = TRUE
) %>%
  dplyr::filter(year %in% anios,
                region == "Latin America & Caribbean") %>%
  dplyr::select(country, year, all_of(indicadores)) %>%
  dplyr::rename(
    pais            = country,
    gasto_salud_pc  = SH.XPD.CHEX.PC.CD,
    pob_65_plus     = SP.POP.65UP.TO.ZS,
    esperanza_vida  = SP.DYN.LE00.IN,
    fertilidad      = SP.DYN.TFRT.IN
  )

saveRDS(datos_raw, file.path(dir_base, "data/raw/datos_raw.rds"))
cat(sprintf("Datos RAW guardados: %d observaciones x %d variables\n\n",
            nrow(datos_raw), ncol(datos_raw)))

# Identificacion de columnas y tipos
cat("ESTRUCTURA DEL DATASET:\n")
estructura <- data.frame(
  Variable  = names(datos_raw),
  Clase     = sapply(datos_raw, class),
  NAs       = colSums(is.na(datos_raw)),
  NA_pct    = round(colSums(is.na(datos_raw)) / nrow(datos_raw) * 100, 1)
)
print(estructura)
cat("\n")

# Estadisticas descriptivas basicas (variables numericas relevantes)
cat("ESTADISTICAS DESCRIPTIVAS (media y sd):\n")
resumen <- datos_raw %>%
  summarise(
    across(
      c(gasto_salud_pc, pob_65_plus, esperanza_vida, fertilidad),
      list(
        media = ~round(mean(.x, na.rm = TRUE), 2),
        sd    = ~round(sd(.x,   na.rm = TRUE), 2)
      ),
      .names = "{.col}_{.fn}"
    )
  )
print(resumen)
cat("\n")

# Datos faltantes por año
cat("DATOS FALTANTES POR AÑO:\n")
faltantes_anio <- datos_raw %>%
  group_by(year) %>%
  summarise(
    total_obs     = n(),
    obs_completas = sum(complete.cases(gasto_salud_pc, pob_65_plus,
                                       esperanza_vida, fertilidad)),
    pct_completas = round(obs_completas / total_obs * 100, 1),
    .groups       = "drop"
  )
print(faltantes_anio)
cat("\n")

# Guardar tablas del paso 3-4
write.csv(estructura,
          file.path(dir_base, "output/tables/01_estructura_dataset.csv"),
          row.names = FALSE)
write.csv(faltantes_anio,
          file.path(dir_base, "output/tables/03_faltantes_por_anio.csv"),
          row.names = FALSE)

cat("Pasos 3-4 completados\n\n")

# ============================================================================
# PASO 5: OUTLIERS Y DATOS FALTANTES
# ============================================================================

cat("=== PASO 5: OUTLIERS Y DATOS FALTANTES ===\n\n")

detectar_outliers <- function(x, nombre) {
  q1  <- quantile(x, 0.25, na.rm = TRUE)
  q3  <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  n_out <- sum(!is.na(x) & (x < q1 - 1.5 * iqr | x > q3 + 1.5 * iqr))
  data.frame(
    variable     = nombre,
    n_outliers   = n_out,
    pct_outliers = round(n_out / sum(!is.na(x)) * 100, 2)
  )
}

outliers_resumen <- dplyr::bind_rows(
  detectar_outliers(datos_raw$gasto_salud_pc, "gasto_salud_pc"),
  detectar_outliers(datos_raw$pob_65_plus,    "pob_65_plus"),
  detectar_outliers(datos_raw$esperanza_vida, "esperanza_vida"),
  detectar_outliers(datos_raw$fertilidad,     "fertilidad")
)
cat("RESUMEN OUTLIERS (IQR):\n")
print(outliers_resumen)
cat("\n")

# Decisiones: mantener outliers, eliminar filas con faltantes en variables clave
datos_limpios <- datos_raw %>%
  filter(complete.cases(gasto_salud_pc, pob_65_plus,
                        esperanza_vida, fertilidad))

saveRDS(datos_limpios, file.path(dir_base, "data/clean/datos_limpios.rds"))

decision_log <- data.frame(
  Problema = c("Outliers", "Datos faltantes"),
  Decision = c("Se mantienen", "Eliminacion de filas incompletas (listwise)"),
  Justificacion = c(
    "Corresponden a paises reales con alto gasto; se considera que no son errores de medicion",
    "Proporcion relativamente baja de faltantes y sin patron evidente por año"
  )
)
write.csv(decision_log,
          file.path(dir_base, "output/tables/04_decisiones_outliers_faltantes.csv"),
          row.names = FALSE)

cat(sprintf("Limpieza: %d -> %d observaciones (%.1f%% retenidas)\n\n",
            nrow(datos_raw), nrow(datos_limpios),
            nrow(datos_limpios) / nrow(datos_raw) * 100))

# ============================================================================
# PASO 6: IMPACTO DE LA LIMPIEZA
# ============================================================================

cat("=== PASO 6: IMPACTO DE LA LIMPIEZA ===\n\n")

stats_raw <- datos_raw %>%
  summarise(
    across(
      c(gasto_salud_pc, pob_65_plus, esperanza_vida, fertilidad),
      list(media = ~mean(.x, na.rm = TRUE)),
      .names = "{.col}_{.fn}"
    )
  )

stats_clean <- datos_limpios %>%
  summarise(
    across(
      c(gasto_salud_pc, pob_65_plus, esperanza_vida, fertilidad),
      list(media = ~mean(.x, na.rm = TRUE)),
      .names = "{.col}_{.fn}"
    )
  )

cambio_media <- round((stats_clean - stats_raw) / stats_raw * 100, 2)
cambio_df <- data.frame(
  Variable    = names(cambio_media),
  Cambio_pct  = as.numeric(cambio_media[1, ])
)
print(cambio_df)
cat("\n")

alteracion_max <- max(abs(cambio_df$Cambio_pct), na.rm = TRUE)
cat(sprintf("Alteracion maxima en medias: %.2f%%\n\n", alteracion_max))

write.csv(cambio_df,
          file.path(dir_base, "output/tables/05_impacto_limpieza_medias.csv"),
          row.names = FALSE)

# ============================================================================
# PASO 7: ESTADISTICA INFERENCIAL
# ============================================================================

cat("=== PASO 7: ESTADISTICA INFERENCIAL ===\n\n")

# Test de hipotesis: ANOVA gasto por año
anova_result <- aov(gasto_salud_pc ~ factor(year), data = datos_limpios)
anova_tabla  <- summary(anova_result)[[1]]
p_anova      <- anova_tabla["factor(year)", "Pr(>F)"]

cat("ANOVA gasto_salud_pc ~ year:\n")
print(anova_tabla)
cat(sprintf("\nValor p ANOVA = %.4f\n\n", p_anova))

write.csv(as.data.frame(anova_tabla),
          file.path(dir_base, "output/tables/06_anova_gasto_anio.csv"))

# Modelo de regresion multiple
modelo_lm <- lm(gasto_salud_pc ~ pob_65_plus + fertilidad + factor(year),
                data = datos_limpios)
summary_lm <- summary(modelo_lm)
r2 <- round(summary_lm$r.squared, 3)

cat("RESUMEN REGRESION MULTIPLE:\n")
print(coef(summary_lm))
cat(sprintf("\nR2 = %.3f (%.0f%% de la varianza explicada)\n\n", r2, r2 * 100))

tabla_regresion <- data.frame(
  Variable    = rownames(coef(summary_lm)),
  Coeficiente = round(coef(summary_lm)[, "Estimate"], 3),
  Std_Error   = round(coef(summary_lm)[, "Std. Error"], 3),
  t_value     = round(coef(summary_lm)[, "t value"], 3),
  p_value     = round(coef(summary_lm)[, "Pr(>|t|)"], 4)
)
write.csv(tabla_regresion,
          file.path(dir_base, "output/tables/07_regresion_gasto_salud.csv"),
          row.names = FALSE)

# Diagnosticos simples (guardados a archivo)
png(file.path(dir_base, "output/figures/06_residuales_vs_ajustados.png"),
    width = 900, height = 400)
par(mfrow = c(1, 2))
plot(fitted(modelo_lm), residuals(modelo_lm),
     xlab = "Valores ajustados", ylab = "Residuales",
     main = "Residuales vs ajustados")
abline(h = 0, lty = 2)
qqnorm(residuals(modelo_lm), main = "Q-Q plot residuales")
qqline(residuals(modelo_lm))
dev.off()

# ============================================================================
# PASO 8: VISUALIZACIONES EDITORIALIZADAS
# ============================================================================

cat("=== PASO 8: VISUALIZACIONES EDITORIALIZADAS ===\n\n")

# GRAFICO 1: Evolucion temporal (se muestra y se guarda)
g1 <- ggplot(datos_limpios, aes(x = factor(year), y = gasto_salud_pc)) +
  geom_boxplot(fill = "#E8F4FD", color = "#1E40AF", alpha = 0.7) +
  stat_summary(fun = "mean", geom = "line", aes(group = 1),
               color = "#DC2626", linewidth = 1.2) +
  stat_summary(fun = "mean", geom = "point",
               color = "#DC2626", size = 3) +
  scale_y_continuous(labels = scales::dollar_format(prefix = "$")) +
  labs(
    title    = "Evolucion del gasto en salud per capita en America Latina y Caribe",
    subtitle = "Años 2000, 2010 y 2020. Fuente: Banco Mundial (WDI).",
    x        = "Año",
    y        = "Gasto en salud per capita (US$ corrientes)"
  ) +
  theme_minimal(base_size = 12)

print(g1)

ggsave(file.path(dir_base, "output/figures/07_evolucion_gasto_salud.png"),
       g1, width = 10, height = 6, dpi = 300)

# GRAFICO 2: Relacion gasto vs poblacion 65+ (se muestra y se guarda)
g2 <- ggplot(datos_limpios,
             aes(x = pob_65_plus, y = gasto_salud_pc, color = factor(year))) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = TRUE) +
  scale_y_continuous(labels = scales::dollar_format(prefix = "$")) +
  labs(
    title    = "Relacion entre gasto en salud per capita y poblacion de 65+",
    subtitle = paste0("Modelo lineal multiple: coeficiente pob_65_plus = ",
                      round(coef(modelo_lm)["pob_65_plus"], 2),
                      ", R2 = ", r2),
    x        = "Poblacion de 65 años y mas (% del total)",
    y        = "Gasto en salud per capita (US$ corrientes)",
    color    = "Año"
  ) +
  theme_minimal(base_size = 12)

print(g2)

ggsave(file.path(dir_base, "output/figures/08_gasto_vs_pob65.png"),
       g2, width = 10, height = 6, dpi = 300)

cat("Graficos editorializados mostrados en el panel Plots y guardados en output/figures\n\n")

# ============================================================================
# RESUMEN EJECUTIVO FINAL
# ============================================================================

cat("=== ANALISIS COMPLETO FINALIZADO ===\n")
cat(sprintf("Dataset final: %d observaciones, %d paises, años: %s\n",
            nrow(datos_limpios),
            dplyr::n_distinct(datos_limpios$pais),
            paste(sort(unique(datos_limpios$year)), collapse = ", ")))
cat(sprintf("ANOVA gasto ~ año: p = %.4f\n", p_anova))
cat(sprintf("Regresion multiple: R2 = %.3f\n", r2))
cat(sprintf("Alteracion maxima en medias por limpieza: %.2f%%\n",
            alteracion_max))
cat("\nArchivos principales generados:\n")
cat("  data/raw/datos_raw.rds\n")
cat("  data/clean/datos_limpios.rds\n")
cat("  output/tables/*.csv\n")
cat("  output/figures/07_evolucion_gasto_salud.png\n")
cat("  output/figures/08_gasto_vs_pob65.png\n")
cat("\nProyecto completo listo para entrega.\n")
cat("=====================================\n")

