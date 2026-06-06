# Carga de librerías

library(dplyr)
library(ggplot2)
library(forcats)
library(stringr)
library(broom)
library(modelsummary)
library(modelsummary)
library(pscl)
library(gt)
library(marginaleffects)
library(tidyr)

glance_custom <- function(model) {
  
  data.frame(
    "Observaciones" = nobs(model),
    "Null deviance" = round(model$null.deviance, 0),
    "Residual deviance" = round(model$deviance, 0),
    "AIC" = round(AIC(model), 0),
    "Pseudo R² (McFadden)" = round(pscl::pR2(model)["McFadden"], 3)
  )
  
}

tabla_gt <- function(tabla, titulo, nombre_variable) {
  
  tabla %>%
    gt() %>%
    tab_header(
      title = md(paste0("**", titulo, "**"))
    ) %>%
    cols_label(
      !!nombre_variable := nombre_variable,
      Frecuencia = "Frecuencia",
      Porcentaje = "%"
    ) %>%
    fmt_number(
      columns = Frecuencia,
      decimals = 0
    ) %>%
    fmt_number(
      columns = Porcentaje,
      decimals = 2
    )
  
}

tabla_frecuencias <- function(data, variable, n = 20) {
  
  data %>%
    count({{ variable }}, name = "Frecuencia") %>%
    mutate(
      Porcentaje = round(100 * Frecuencia / sum(Frecuencia), 2)
    ) %>%
    arrange(desc(Frecuencia)) %>%
    slice_head(n = n)
  
}

# Carga de ficheros originales
datos_originales_1 <- read.csv("winemag-data_first150k.csv", header = TRUE)
datos_originales_2 <- read.csv("winemag-data-130k-v2.csv", header = TRUE)

# Identificación del origen
datos_originales_1$source <- "datos_1"
datos_originales_2$source <- "datos_2"

# Unificación
datos <- bind_rows(datos_originales_1, datos_originales_2)

# Limpieza de cadenas vacías y conversión de tipos
datos <- datos %>%
  mutate(across(where(is.character), ~ na_if(trimws(.), ""))) %>%
  mutate(
    country = as.factor(country),
    province = as.factor(province),
    region_1 = as.factor(region_1),
    region_2 = as.factor(region_2),
    variety = as.factor(variety),
    winery = as.factor(winery),
    taster_name = as.factor(taster_name),
    points = as.numeric(points),
    price = as.numeric(price)
  )

# Eliminación de duplicados. En caso de duplicados, nos quedamos con los datos del dataset que incluyen la información del catador
datos <- datos %>%
  arrange(desc(source == "datos_2")) %>%
  distinct(country, description, designation, points, price, province,
           region_1, region_2, variety, winery, .keep_all = TRUE) %>%
  droplevels()

# Variable dependiente binaria
datos <- datos %>%
  mutate(high_score = ifelse(points >= 90, 1, 0))

# Muestra utilizada en los modelos - eliminamos los que tienen el precio o los puntos vacíos, y nos quedamos con los que tengan el valor del precio en positivo
datos_modelo <- datos %>%
  filter(!is.na(price), price > 0, !is.na(points), !is.na(taster_name), !is.na(country), !is.na(variety))

ggplot(datos_modelo, aes(x = log(price), y = points)) +
  geom_bin2d() +
  geom_smooth(method = "lm", color = "black") +
  labs(
    title = "Figura 1.- Relación entre precio y puntuación del vino",
    x = "Logaritmo del precio",
    y = "Puntuación"
  ) +
  theme_minimal()

# Cálculo de los modelos

# Modelo 1

modelo_1 <- glm(
  high_score ~ log(price),
  data = datos_modelo,
  family = binomial
)

# Modelo 2

datos_modelo2 <- datos_modelo %>%
  mutate(
    country_group = fct_lump_min(country, min = 500, other_level = "Other"),
    country_group = relevel(country_group, ref = "France")
  )

modelo_2 <- glm(
  high_score ~ log(price) + country_group + taster_name,
  data = datos_modelo2,
  family = binomial
)

# Modelo 3

datos_modelo3 <- datos_modelo2 %>%
  mutate(
    variety_group = fct_lump_min(variety, min = 1000, other_level = "Other")
  )

modelo_3 <- glm(
  high_score ~ log(price) + country_group + taster_name + variety_group,
  data = datos_modelo3,
  family = binomial
)

# Modelo 4

keywords <- list(
  fruity  = "fruit|fruity",
  citrus  = "citrus|lemon|lime",
  oak     = "oak|oaky",
  tannin  = "tannin",
  spice   = "spice|pepper|clove",
  sweet   = "sweet",
  acid    = "acid|acidity|fresh",
  mineral = "mineral",
  floral  = "floral",
  berry   = "berry"
)

for (var in names(keywords)) {
  datos_modelo3[[var]] <- ifelse(
    str_detect(datos_modelo3$description,
               regex(keywords[[var]], ignore_case = TRUE)),
    1, 0
  )
}

freq_keywords <- colMeans(datos_modelo3[, names(keywords)], na.rm = TRUE)

modelo_4 <- glm(
  high_score ~ log(price) + country_group + taster_name + variety_group +
    fruity + citrus + oak + tannin + spice + sweet + acid + berry,
  data = datos_modelo3,
  family = binomial
)

# Analisis de robustez (MCO)

modelo_mco <- lm(
  points ~ log(price) + country_group + taster_name + variety_group +
    fruity + citrus + oak + tannin + spice + sweet + acid + berry,
  data = datos_modelo3
)

# Análisis de robustez (umbral)

datos_modelo3$high_score_88 <- ifelse(datos_modelo3$points >= 88, 1, 0)

datos_modelo3$high_score_92 <- ifelse(datos_modelo3$points >= 92, 1, 0)

modelo_4_88 <- glm(
  high_score_88 ~ log(price) + country_group + taster_name +
    variety_group + fruity + citrus + oak + tannin +
    spice + sweet + acid + berry,
  data = datos_modelo3,
  family = binomial
)

modelo_4_92 <- glm(
  high_score_92 ~ log(price) + country_group + taster_name +
    variety_group + fruity + citrus + oak + tannin +
    spice + sweet + acid + berry,
  data = datos_modelo3,
  family = binomial
)

modelos <- list(
  "Modelo 1" = modelo_1,
  "Modelo 2" = modelo_2,
  "Modelo 3" = modelo_3,
  "Modelo 4" = modelo_4
)

# Indicadores adicionales de ajuste
gof_extra <- data.frame(
  term = c(
    "Observaciones",
    "Null deviance",
    "Residual deviance",
    "AIC",
    "Pseudo R² (McFadden)"
  ),
  "Modelo 1" = c(
    nobs(modelo_1),
    round(modelo_1$null.deviance, 0),
    round(modelo_1$deviance, 0),
    round(AIC(modelo_1), 0),
    round(pscl::pR2(modelo_1)["McFadden"], 3)
  ),
  "Modelo 2" = c(
    nobs(modelo_2),
    round(modelo_2$null.deviance, 0),
    round(modelo_2$deviance, 0),
    round(AIC(modelo_2), 0),
    round(pscl::pR2(modelo_2)["McFadden"], 3)
  ),
  "Modelo 3" = c(
    nobs(modelo_3),
    round(modelo_3$null.deviance, 0),
    round(modelo_3$deviance, 0),
    round(AIC(modelo_3), 0),
    round(pscl::pR2(modelo_3)["McFadden"], 3)
  ),
  "Modelo 4" = c(
    nobs(modelo_4),
    round(modelo_4$null.deviance, 0),
    round(modelo_4$deviance, 0),
    round(AIC(modelo_4), 0),
    round(pscl::pR2(modelo_4)["McFadden"], 3)
  )
)

modelsummary(
  modelos,
  exponentiate = FALSE,
  stars = TRUE,
  statistic = "std.error",
  coef_map = c(
    "log(price)" = "Log(precio)",
    
    "country_groupAustralia" = "Australia",
    "country_groupPortugal" = "Portugal",
    "country_groupSouth Africa" = "Sudáfrica",
    "country_groupUS" = "Estados Unidos",
    "country_groupOther" = "Otros países",
    
    "taster_nameJim Gordon" = "Catador: Jim Gordon",
    "taster_nameMatt Kettmann" = "Catador: Matt Kettmann",
    "taster_namePaul Gregutt" = "Catador: Paul Gregutt",
    "taster_nameVirginie Boone" = "Catador: Virginie Boone",
    
    "variety_groupRiesling" = "Riesling",
    "variety_groupPortuguese Red" = "Portuguese Red",
    "variety_groupCabernet Sauvignon" = "Cabernet Sauvignon",
    "variety_groupSangiovese" = "Sangiovese",
    
    "fruity" = "Notas frutales",
    "citrus" = "Cítricos",
    "oak" = "Madera",
    "tannin" = "Taninos",
    "spice" = "Especias",
    "sweet" = "Dulzor",
    "acid" = "Acidez/frescura",
    "berry" = "Frutos rojos"
  ),
  gof_omit = ".*",
  add_rows = gof_extra,
  title = "Tabla 1. Resultados de los modelos logit"
)


## Modelo 1: relación básica entre precio y puntuación


```{r}
ggplot(datos_modelo, aes(x = log(price), y = high_score)) +
  geom_smooth(method = "glm", method.args = list(family = "binomial")) +
  labs(
    title = "Figura 2.- Probabilidad estimada de alta puntuación según logaritmo del precio",
    x = "Logaritmo del precio",
    y = "Probabilidad estimada de high_score"
  ) +
  theme_minimal()



avg <- avg_slopes(modelo_1)


# función de probabilidad
prob <- function(price) {
  1 / (1 + exp(-(-7.852 + 2.216 * log(price))))
}

# ejemplos
# prob(10)
# 
# prob(20)
# 
# prob(50)
# 
# prob(100)

precios <- seq(5, 200, by = 1)

df_plot <- data.frame(
  price = precios,
  prob = prob(precios)
)

ggplot(df_plot, aes(x = price, y = prob)) +
  geom_line() +
  labs(
    title = "Figura 3.- Probabilidad de alta puntuación según precio (niveles)",
    x = "Precio",
    y = "Probabilidad"
  ) +
  theme_minimal()

```

                                                                     ```{r}
                                                                     
                                                                     tabla_country <- datos_modelo2 %>%
                                                                       count(country_group, name = "Frecuencia") %>%
                                                                       mutate(
                                                                         Porcentaje = round(100 * Frecuencia / sum(Frecuencia), 2)
                                                                       ) %>%
                                                                       arrange(desc(Frecuencia))
                                                                     
                                                                     tabla_country %>%
                                                                       gt() %>%
                                                                       tab_header(
                                                                         title = md("Tabla 2.- Distribución de países")
                                                                       ) %>%
                                                                       cols_label(
                                                                         country_group = "País",
                                                                         Frecuencia = "Frecuencia",
                                                                         Porcentaje = "%"
                                                                       ) %>%
                                                                       fmt_number(
                                                                         columns = Frecuencia,
                                                                         decimals = 0
                                                                       ) %>%
                                                                       fmt_number(
                                                                         columns = Porcentaje,
                                                                         decimals = 2
                                                                       )

                                                                     
                                                                     ggplot(datos_modelo, aes(x = taster_name, y = points)) +
                                                                       geom_boxplot() +
                                                                       theme_minimal() +
                                                                       labs(
                                                                         title = "Figura 3.- Distribución de points por taster",
                                                                         x = "Taster",
                                                                         y = "Points"
                                                                       ) +
                                                                       theme(axis.text.x = element_text(angle = 45, hjust = 1))
                                                                     
                                                                     
                                                                     Con el fin de interpretar correctamente los coeficientes asociados a los catadores, resulta útil analizar la distribución de los vinos evaluados por cada uno de ellos. La Tabla 3 presenta la distribución porcentual de los países de origen de los vinos revisados por cada catador. Este análisis permite distinguir entre un posible efecto de “generosidad” o “severidad” en las puntuaciones y un efecto derivado de la especialización temática o geográfica de cada evaluador.
                                                                     
                                                                     
                                                                     tabla_catador_pais <- datos_modelo2 %>%
                                                                       count(taster_name, country_group) %>%
                                                                       group_by(taster_name) %>%
                                                                       mutate(
                                                                         porcentaje = round(100 * n / sum(n), 1)
                                                                       ) %>%
                                                                       ungroup() %>%
                                                                       select(-n) %>%
                                                                       pivot_wider(
                                                                         names_from = country_group,
                                                                         values_from = porcentaje,
                                                                         values_fill = 0
                                                                       )
                                                                     
                                                                     tabla_catador_pais %>%
                                                                       gt() %>%
                                                                       tab_header(
                                                                         title = md("Tabla 3. Distribución porcentual de países por catador")
                                                                       ) %>%
                                                                       fmt_number(
                                                                         columns = -taster_name,
                                                                         decimals = 1
                                                                       ) %>%
                                                                       cols_label(
                                                                         taster_name = "Catador"
                                                                       )
                                                                     
                                                                     
tabla_variety_group <- datos_modelo3 %>%
  count(variety_group, name = "Frecuencia") %>%
  mutate(
    Porcentaje = round(100 * Frecuencia / sum(Frecuencia), 2)
  ) %>%
  arrange(desc(Frecuencia))

tabla_variety_group %>%
  gt() %>%
  tab_header(
    title = md("Tabla 4.- Distribución de grupos de variedades")
  ) %>%
  cols_label(
    variety_group = "Grupo de variedad",
    Frecuencia = "Frecuencia",
    Porcentaje = "%"
  ) %>%
  fmt_number(
    columns = Frecuencia,
    decimals = 0
  ) %>%
  fmt_number(
    columns = Porcentaje,
    decimals = 2
  )


tabla_keywords <- data.frame(
  Termino = names(freq_keywords),
  Porcentaje = round(100 * as.numeric(freq_keywords), 2)
)

tabla_keywords <- data.frame(
  Termino = names(freq_keywords),
  Frecuencia = round(as.numeric(freq_keywords) * nrow(datos_modelo)),
  Porcentaje = round(100 * as.numeric(freq_keywords), 2)
)

tabla_keywords %>%
  arrange(desc(Frecuencia)) %>%
  gt() %>%
  tab_header(
    title = md("Tabla 5.- Frecuencia de términos organolépticos")
  ) %>%
  cols_label(
    Termino = "Término",
    Frecuencia = "Frecuencia",
    Porcentaje = "%"
  ) %>%
  fmt_number(
    columns = Frecuencia,
    decimals = 0
  ) %>%
  fmt_number(
    columns = Porcentaje,
    decimals = 2
  )



modelsummary(
  modelo_mco,
  stars = TRUE,
  statistic = "std.error",
  coef_map = c(
    "log(price)" = "Log(precio)",
    "fruity" = "Notas frutales",
    "citrus" = "Cítricos",
    "oak" = "Madera",
    "tannin" = "Taninos",
    "spice" = "Especias",
    "sweet" = "Dulzor",
    "acid" = "Acidez/frescura",
    "berry" = "Frutos rojos"
  ),
  gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
  title = "Tabla 6.- Modelo lineal con puntuación continua"
)


modelos_robustez <- list(
  "Umbral 88" = modelo_4_88,
  "Umbral 90" = modelo_4,
  "Umbral 92" = modelo_4_92
)

modelsummary(
  modelos_robustez,
  exponentiate = FALSE,
  stars = TRUE,
  statistic = "std.error",
  coef_map = c(
    "log(price)" = "Log(precio)",

    "fruity" = "Notas frutales",
    "citrus" = "Cítricos",
    "oak" = "Madera",
    "tannin" = "Taninos",
    "spice" = "Especias",
    "sweet" = "Dulzor",
    "acid" = "Acidez/frescura",
    "berry" = "Frutos rojos"
  ),
  gof_map = c("nobs", "aic"),
  title = "Tabla 7.- Robustez de los resultados ante umbrales alternativos"
)

```{r}

vars_numeric <- names(datos_modelo)[
  sapply(datos_modelo, is.numeric) &
  names(datos_modelo) != "X"
]

resumen_numericas <- lapply(vars_numeric, function(v) {

  x <- datos_modelo[[v]]

  data.frame(
    Variable = v,
    N = sum(!is.na(x)),
    N_missing = sum(is.na(x)),
    Minimo = min(x, na.rm = TRUE),
    Q1 = quantile(x, 0.25, na.rm = TRUE),
    Mediana = median(x, na.rm = TRUE),
    Media = mean(x, na.rm = TRUE),
    Q3 = quantile(x, 0.75, na.rm = TRUE),
    Maximo = max(x, na.rm = TRUE),
    SD = sd(x, na.rm = TRUE),
    check.names = FALSE
  )

}) %>%
  bind_rows()

resumen_numericas %>%
  gt() %>%
  tab_header(
    title = md("Tabla 8.- Estadísticos descriptivos de variables numéricas")
  ) %>%
  cols_label(
    Variable = "Variable",
    N = "N",
    N_missing = "Missing",
    Minimo = "Mínimo",
    Q1 = "Q1",
    Mediana = "Mediana",
    Media = "Media",
    Q3 = "Q3",
    Maximo = "Máximo",
    SD = "Desv. estándar"
  ) %>%
  fmt_number(
    columns = c(Minimo, Q1, Mediana, Media, Q3, Maximo, SD),
    decimals = 2
  ) %>%
  fmt_number(
    columns = c(N, N_missing),
    decimals = 0
  )

tabla_gt(
  tabla_frecuencias(datos_modelo, country, 20),
  "Tabla 9.- Distribución de países",
  "country"
)

tabla_gt(
  tabla_frecuencias(datos_modelo, variety, 20),
  "Tabla 10.- Distribución de variedades",
  "variety"
)

tabla_gt(
  tabla_frecuencias(datos_modelo, taster_name, 20),
  "Tabla 11.- Distribución de catadores",
  "taster_name"
)



#| echo: false
#| results: asis

modelsummary(
  modelo_1,
  exponentiate = FALSE,
  stars = TRUE,
  statistic = "std.error",
  title = "Tabla 12.- Modelo 1: precio y probabilidad de alta puntuación",
  gof_omit = ".*",
  add_rows = data.frame(
    term = c(
      "Observaciones",
      "Null deviance",
      "Residual deviance",
      "AIC",
      "Pseudo R² (McFadden)"
    ),
    value = c(
      nobs(modelo_1),
      round(modelo_1$null.deviance,0),
      round(modelo_1$deviance,0),
      round(AIC(modelo_1),0),
      round(pscl::pR2(modelo_1)["McFadden"],3)
    )
  )
)


#| echo: false
#| results: asis

modelsummary(
  modelo_2,
  exponentiate = FALSE,
  stars = TRUE,
  statistic = "std.error",
  title = "Tabla 13.- Modelo 2: controles por país y catador",
  gof_omit = ".*",
  add_rows = data.frame(
    term = c(
      "Observaciones",
      "Null deviance",
      "Residual deviance",
      "AIC",
      "Pseudo R² (McFadden)"
    ),
    value = c(
      nobs(modelo_2),
      round(modelo_2$null.deviance,0),
      round(modelo_2$deviance,0),
      round(AIC(modelo_2),0),
      round(pscl::pR2(modelo_2)["McFadden"],3)
    )
  )
)


#| echo: false
#| results: asis

modelsummary(
  modelo_3,
  exponentiate = FALSE,
  stars = TRUE,
  statistic = "std.error",
  title = "Tabla 14.- Modelo 3: controles por país, catador y variedad",
  gof_omit = ".*",
  add_rows = data.frame(
    term = c(
      "Observaciones",
      "Null deviance",
      "Residual deviance",
      "AIC",
      "Pseudo R² (McFadden)"
    ),
    value = c(
      nobs(modelo_3),
      round(modelo_3$null.deviance,0),
      round(modelo_3$deviance,0),
      round(AIC(modelo_3),0),
      round(pscl::pR2(modelo_3)["McFadden"],3)
    )
  )
)


#| echo: false
#| results: asis

modelsummary(
  modelo_4,
  exponentiate = FALSE,
  stars = TRUE,
  statistic = "std.error",
  title = "Tabla 15.- Modelo 4: controles completos y variables organolépticas",
  gof_omit = ".*",
  add_rows = data.frame(
    term = c(
      "Observaciones",
      "Null deviance",
      "Residual deviance",
      "AIC",
      "Pseudo R² (McFadden)"
    ),
    value = c(
      nobs(modelo_4),
      round(modelo_4$null.deviance,0),
      round(modelo_4$deviance,0),
      round(AIC(modelo_4),0),
      round(pscl::pR2(modelo_4)["McFadden"],3)
    )
  )
)

