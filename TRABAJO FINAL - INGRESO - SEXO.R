# ============================================================
# TRABAJO FINAL DE R
# Brecha de ingresos laborales por educación y sexo
# Fuente: INEI - ENAHO 2024, módulo 500 (Empleo e Ingresos)
# ============================================================
#INTEGRANTES:
#NORIEGA RODRIGUEZ, FERNANDA
#QUISPE VALERO, ANTHONELLA
#UCHARIMA AMARO, HAROLD

# install.packages(c("haven", "dplyr", "ggplot2", "stringr", "scales"))

library(haven); library(dplyr); library(ggplot2)
library(stringr); library(scales)

setwd("C:/Users/ANTHONELLA/Documents/OFIMÁTICA/MÓDULO 4 - R")

# ------------------------------------------------------------
# 1. DATOS: ocupados con ingreso laboral positivo
# ------------------------------------------------------------
df <- read_dta("enaho01a-2024-500.dta") |>
  filter(ocu500 == 1, i524a1 > 0) |>
  transmute(
    ingreso = i524a1 / 12,                       # ingreso mensual (S/)
    sexo    = factor(as.numeric(p207), levels = c(1, 2),
                     labels = c("Hombre", "Mujer")),
    edad    = as.numeric(p208a),
    cod     = as.numeric(p301a),                 # código de nivel educativo
    peso    = as.numeric(fac500a)                # factor de expansión
  ) |>
  filter(!is.na(cod), cod %in% 1:11, !is.na(peso), !is.na(edad)) |>
  mutate(
    nivel = case_when(
      cod <= 4  ~ "Hasta primaria",
      cod == 5  ~ "Secundaria incompleta",
      cod == 6  ~ "Secundaria completa",
      cod <= 8  ~ "Superior no univ.",
      cod <= 10 ~ "Superior univ.",
      cod == 11 ~ "Posgrado"
    ),
    nivel = factor(nivel, levels = c("Hasta primaria", "Secundaria incompleta",
                                     "Secundaria completa", "Superior no univ.",
                                     "Superior univ.", "Posgrado")),
    grupo_edad = cut(edad, breaks = c(13, 24, 34, 44, 54, 64, Inf),
                     labels = c("14-24", "25-34", "35-44",
                                "45-54", "55-64", "65+"))
  )

glimpse(df)   # revisar que las variables salieron bien

# ------------------------------------------------------------
# 2. FUNCIONES Y ESTILO
# ------------------------------------------------------------
med_pond <- function(x, w) {                     # mediana ponderada
  o <- order(x); x <- x[o]; w <- w[o]
  x[which(cumsum(w) >= sum(w) / 2)[1]]
}

pal <- c("Hombre" = "#2C7FB8", "Mujer" = "#E4572E")
cap <- "Fuente: INEI - ENAHO 2024, módulo 500. Elaboración propia."

theme_set(
  theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 15),
          plot.subtitle = element_text(color = "grey35"),
          plot.caption = element_text(color = "grey45", size = 9),
          panel.grid.minor = element_blank(),
          legend.position = "top")
)

# ------------------------------------------------------------
# 3. TABLAS BASE
# ------------------------------------------------------------
med_global <- med_pond(df$ingreso, df$peso)

seg <- df |>
  group_by(nivel, sexo) |>
  summarise(mediana  = med_pond(ingreso, peso),
            ocupados = sum(peso),
            n        = n(), .groups = "drop") |>
  mutate(pct = ocupados / sum(ocupados))

brecha <- seg |>
  group_by(nivel) |>
  summarise(brecha_mujer = 1 - mediana[sexo == "Mujer"] / mediana[sexo == "Hombre"])

# ------------------------------------------------------------
# 4. GRÁFICO 1 (univariado): distribución del ingreso
# ------------------------------------------------------------
g1 <- ggplot(df, aes(ingreso, weight = peso)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50,
                 fill = "#4C78A8", color = "white", alpha = 0.85) +
  geom_density(color = "#1B3A57", linewidth = 1) +
  geom_vline(xintercept = med_global, linetype = "dashed",
             color = "#E4572E", linewidth = 1) +
  annotate("text", x = med_global, y = Inf, hjust = -0.1, vjust = 2,
           color = "#E4572E", fontface = "bold",
           label = paste0("Mediana: S/ ", comma(round(med_global)))) +
  scale_x_log10(labels = label_comma(prefix = "S/ ")) +
  labs(title = "El ingreso laboral es muy desigual y asimétrico",
       subtitle = "Distribución del ingreso mensual de los ocupados (escala logarítmica, ponderada)",
       x = "Ingreso laboral mensual", y = "Densidad", caption = cap)

# ------------------------------------------------------------
# 5. GRÁFICO 2 (univariado): ocupados por nivel educativo
# ------------------------------------------------------------
g2 <- df |>
  group_by(nivel) |>
  summarise(ocupados = sum(peso), .groups = "drop") |>
  mutate(pct = ocupados / sum(ocupados)) |>
  ggplot(aes(nivel, pct)) +
  geom_col(fill = "#4C78A8", width = 0.7) +
  geom_text(aes(label = percent(pct, accuracy = 0.1)),
            hjust = -0.15, fontface = "bold") +
  scale_x_discrete(limits = rev) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.15))) +
  coord_flip() +
  labs(title = "¿Dónde se concentran los ocupados?",
       subtitle = "Porcentaje de ocupados por nivel educativo (ponderado)",
       x = NULL, y = "% de ocupados", caption = cap)

# ------------------------------------------------------------
# 6. GRÁFICO 3 (bivariado): ingreso por educación y sexo
# ------------------------------------------------------------
g3 <- ggplot(df, aes(nivel, ingreso, fill = sexo)) +
  geom_boxplot(position = position_dodge(0.8), width = 0.7,
               outlier.alpha = 0.08, outlier.size = 0.6) +
  scale_fill_manual(values = pal, name = NULL) +
  scale_x_discrete(limits = rev) +
  scale_y_log10(labels = label_comma(prefix = "S/ ")) +
  coord_flip() +
  labs(title = "El ingreso sube con la educación, pero no igual para todos",
       subtitle = "Ingreso laboral mensual por nivel educativo y sexo (escala logarítmica)",
       x = NULL, y = "Ingreso laboral mensual", caption = cap)

# ------------------------------------------------------------
# 7. GRÁFICO 4 (bivariado): brecha de género (medianas ponderadas)
#    Etiquetas separadas por sexo para que no se pisen
# ------------------------------------------------------------
g4 <- ggplot(seg, aes(mediana, nivel)) +
  geom_line(aes(group = nivel), color = "grey70", linewidth = 1.6) +
  geom_point(aes(color = sexo), size = 5) +
  geom_text(aes(label = paste0("S/ ", comma(round(mediana))), color = sexo,
                hjust = ifelse(sexo == "Mujer", 1.2, -0.2)),
            vjust = -1.3, size = 3.4, fontface = "bold", show.legend = FALSE) +
  scale_color_manual(values = pal, name = NULL) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(labels = label_comma(prefix = "S/ "),
                     expand = expansion(mult = c(0.12, 0.14))) +
  labs(title = "La brecha de género persiste en todos los niveles",
       subtitle = "Ingreso mediano mensual por nivel educativo y sexo (ponderado)",
       x = "Ingreso mediano mensual", y = NULL, caption = cap)

# ------------------------------------------------------------
# 8. GRÁFICO 5 (bivariado): ingreso por edad y sexo
#    Etiquetas de hombres arriba y de mujeres abajo
# ------------------------------------------------------------
edad_sexo <- df |>
  group_by(grupo_edad, sexo) |>
  summarise(mediana = med_pond(ingreso, peso), .groups = "drop")

g5 <- ggplot(edad_sexo, aes(grupo_edad, mediana, color = sexo, group = sexo)) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3) +
  geom_text(aes(label = comma(round(mediana)),
                vjust = ifelse(sexo == "Hombre", -1, 2)),
            size = 3.2, show.legend = FALSE) +
  scale_color_manual(values = pal, name = NULL) +
  scale_y_continuous(labels = label_comma(prefix = "S/ "),
                     expand = expansion(mult = c(0.1, 0.15))) +
  labs(title = "El ingreso crece con la edad, y los hombres ganan más en todas las edades",
       subtitle = "Ingreso mediano mensual por grupo de edad y sexo (ponderado)",
       x = "Grupo de edad", y = "Ingreso mediano mensual", caption = cap)

# ------------------------------------------------------------
# 9. GRÁFICO 6: PRIORIZACIÓN del segmento
#    Criterio: ingreso mediano bajo la mediana global y mayor número de ocupados
# ------------------------------------------------------------
prior <- seg |>
  filter(mediana < med_global) |>
  arrange(desc(ocupados)) |>
  slice(1)

g6 <- ggplot(seg, aes(mediana, nivel, size = ocupados, color = sexo)) +
  geom_vline(xintercept = med_global, linetype = "dashed", color = "grey40") +
  geom_point(alpha = 0.75) +
  geom_label(data = prior, inherit.aes = FALSE,
             aes(x = 2800, y = nivel,
                 label = paste0("Segmento prioritario:\n", sexo, " - ", nivel)),
             fontface = "bold", size = 3.6) +
  scale_color_manual(values = pal, name = NULL) +
  scale_size_area(max_size = 18, name = "Ocupados",
                  labels = label_number(scale = 1e-6, suffix = " M")) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(labels = label_comma(prefix = "S/ "),
                     expand = expansion(mult = c(0.05, 0.15))) +
  labs(title = "Priorización: bajo ingreso y gran peso poblacional",
       subtitle = paste0("Tamaño = número de ocupados. Línea punteada = mediana global (S/ ",
                         comma(round(med_global)), ")"),
       x = "Ingreso mediano mensual", y = NULL, caption = cap)

# ------------------------------------------------------------
# 10. ANÁLISIS FINAL: regresión y retornos (%)
# ------------------------------------------------------------
modelo <- lm(log(ingreso) ~ nivel + sexo + edad, data = df, weights = peso)
summary(modelo)

ci <- confint(modelo)
coefs <- data.frame(term = names(coef(modelo)), est = coef(modelo),
                    lwr = ci[, 1], upr = ci[, 2]) |>
  filter(str_detect(term, "^nivel|^sexo")) |>
  mutate(etiqueta = str_replace(term, "^nivel", ""),
         etiqueta = ifelse(term == "sexoMujer", "Mujer (vs. hombre)", etiqueta),
         across(c(est, lwr, upr), ~ exp(.x) - 1))

g7 <- ggplot(coefs, aes(est, reorder(etiqueta, est))) +
  geom_vline(xintercept = 0, color = "grey50") +
  geom_pointrange(aes(xmin = lwr, xmax = upr), color = "#1B3A57", linewidth = 0.9) +
  geom_text(aes(label = percent(est, accuracy = 1)), vjust = -1,
            size = 3.5, fontface = "bold") +
  scale_x_continuous(labels = percent) +
  labs(title = "¿Cuánto más (o menos) se gana? Efectos sobre el ingreso",
       subtitle = "Diferencia % del ingreso respecto a 'Hasta primaria' y a hombres, controlando por edad (IC 95%)",
       x = "Diferencia porcentual en el ingreso", y = NULL, caption = cap)

# ------------------------------------------------------------
# 11. MOSTRAR Y GUARDAR
# ------------------------------------------------------------
g1; g2; g3; g4; g5; g6; g7

ggsave("g1_dist_ingreso.png",   g1, width = 9,  height = 5.5, dpi = 300)
ggsave("g2_ocupados_nivel.png", g2, width = 9,  height = 5.5, dpi = 300)
ggsave("g3_boxplot_educ_sexo.png", g3, width = 10, height = 7, dpi = 300)
ggsave("g4_brecha_genero.png",  g4, width = 10, height = 6.5, dpi = 300)
ggsave("g5_ingreso_edad.png",   g5, width = 10, height = 6, dpi = 300)
ggsave("g6_priorizacion.png",   g6, width = 10, height = 6.5, dpi = 300)
ggsave("g7_efectos_modelo.png", g7, width = 10, height = 6, dpi = 300)

# Tablas para la exposición
print(seg, n = 30)
print(brecha)
print(prior)
exp(coef(modelo)["sexoMujer"]) - 1   # brecha ajustada de las mujeres