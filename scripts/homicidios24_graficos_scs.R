
# 1. Cargar librerías ----
library(foreign)
library(dplyr)
library(ggplot2)
library(scales)
library(readxl)
library(stringi)


# 2. Importar datos ----

#Abro la base que trabajamos previamente
df_analisis <- readRDS(
  "data/processed/df_analisis.rds"
)

# 3. Gráfico 1 ----
#Hacemos un gráfico considerando el porcentaje de mujeres/hombres por sitio de ocurrencia

#Primero sacamos el porcentaje y conteo de homicidios para hombre y mujeres 
df_sexo <- df_analisis %>%
  count(sexo_desc) %>%
  mutate(
    porcentaje = n / sum(n) * 100
  )

#Hacemos un conteo de homicidios por lugar y sexo. Agregamos también el porcentaje que representan
df_plot1 <- df_analisis %>%
  count(lugar_ocur_desc, sexo_desc) %>%
  group_by(lugar_ocur_desc) %>%
  mutate(
    porcentaje = n / sum(n)
  ) %>%
  ungroup()

#Ordenamos los datos por proporción de mujeres
df_plot1 <- df_plot1 %>%
  group_by(lugar_ocur_desc) %>%
  mutate(prop_mujeres = porcentaje[sexo_desc == "Mujer"]) %>%
  ungroup() %>%
  arrange(desc(prop_mujeres)) %>%
  mutate(
    lugar_ocur_desc = factor(lugar_ocur_desc, levels = unique(lugar_ocur_desc))
  )

#Hacemos un gráfico de barras apiladas de los porcentajes ya ordenados
grafico1_scs <- ggplot(df_plot1, aes(
  x = lugar_ocur_desc,
  y = porcentaje,
  fill = sexo_desc
)) +
  geom_col(width = 0.8) +
  coord_flip() +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(
    values = c(
      "Hombre" = "#701705",
      "Mujer"  = "#27D3F5",
      "No especificado" = "#BDBDBD"
    )
  ) +
  labs(
    x = NULL,
    y = "% del total de homicidios",
    fill = "Sexo"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    axis.text.y = element_text(size = 10)
  )

#Guardamos el gráfico
ggsave(
  filename = "outputs/grafico1_scs.png",
  plot = grafico1_scs,
  width = 10,
  height = 6,
  dpi = 300
)

# 4. Gráfico 2 ----
#Mujeres indígenas asesinadas por entidad

#Primero obtenemos el número y porcentaje de homicidios a población indígena
df_indigena <- df_analisis %>%
  count(condig_desc) %>%
  mutate(
    porcentaje = n / sum(n) * 100
  )

#Hacemos un conteo de homicidios para mujeres indígenas por  estado. Agregamos también el porcentaje que representan
df_ind_mujeres <- df_analisis %>%
  filter(condig_desc == "Si") %>%             
  count(estado_desc, sexo_desc) %>%            
  group_by(estado_desc) %>%
  mutate(
    total_estado = sum(n),
    porcentaje = n / total_estado
  ) %>%
  ungroup() %>%
  filter(sexo_desc == "Mujer") 

#Ordenamos los estados por porcentaje de homicidios
df_ind_mujeres <- df_ind_mujeres %>%
  arrange(desc(porcentaje)) %>%
  mutate(
    estado_desc = factor(estado_desc, levels = unique(estado_desc))
  )

#Creamos el gráfico
grafico2_scs <- ggplot(df_ind_mujeres, aes(
  x = reorder(estado_desc, porcentaje),
  y = porcentaje,
  fill = porcentaje
)) +
  geom_col(width = 0.7) +
  coord_flip() +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 1)
  ) +
  scale_fill_gradient(
    low = "#E3F2FD",
    high = "#1565C0",
    labels = percent_format(accuracy = 1)
  ) +
  labs(
    x = NULL,
    y = "% de homicidios a mujeres indígenas",
    fill = "% Mujeres"
  ) +
  theme_minimal() +
  theme(
    legend.position = "right",
    axis.text.y = element_text(size = 9),
    plot.title = element_text(face = "bold")
  )

#Guardamos el gráfico
ggsave(
  filename = "outputs/grafico2_scs.png",
  plot = grafico2_scs,
  width = 10,
  height = 6,
  dpi = 300
)

# 5. Gráfico 3 ----
#Tasa de homicidios por cada 100,000 habitantes por entidad

#Para estimar las tasas
#Primero tenemos que obtener de otra fuente la población por entidad, el censo más cercano es el de 2020, utilizaremos esta información dispónible en https://www.inegi.org.mx/app/tabulados/interactivos/?pxq=Poblacion_Poblacion_01_e60cd8cf-927f-4b94-823e-972457a12d4b.

#Importamos la base de datos
poblacion_inegi <- read_excel(
  "data/raw/Poblacion_2020_inegi.xlsx"
)

#Hacemos una pequeña limpieza para que pegue bien
#Eliminamos info que ni al caso
poblacion_inegi <- poblacion_inegi[-c(33:49), ]

#Quitamos los acentos
poblacion_inegi$`Entidad federativa` <-
  stri_trans_general(
    poblacion_inegi$`Entidad federativa`,
    "Latin-ASCII"
  )

#Cambiamos nombres que no vienen iguales
poblacion_inegi$`Entidad federativa` <-
  ifelse(
    poblacion_inegi$`Entidad federativa` == "Michoacan de Ocampo",
    "Michoacan",
    poblacion_inegi$`Entidad federativa`
  )

poblacion_inegi$`Entidad federativa` <-
  ifelse(
    poblacion_inegi$`Entidad federativa` == "Veracruz de Ignacio de la Llave",
    "Veracruz",
    poblacion_inegi$`Entidad federativa`
  )
poblacion_inegi$`Entidad federativa` <-
  ifelse(
    poblacion_inegi$`Entidad federativa` == "Coahuila de Zaragoza",
    "Coahuila",
    poblacion_inegi$`Entidad federativa`
  )

poblacion_inegi$`Entidad federativa` <-
  ifelse(
    poblacion_inegi$`Entidad federativa` == "Ciudad de Mexico",
    "Ciudad De Mexico",
    poblacion_inegi$`Entidad federativa`
  )
poblacion_inegi$`Entidad federativa` <-
  ifelse(
    poblacion_inegi$`Entidad federativa` == "Mexico",
    "Estado De Mexico",
    poblacion_inegi$`Entidad federativa`
  )



#Cambiamos el nombre de la variable para el join
poblacion_inegi <- poblacion_inegi %>%
  rename(entidad = `Entidad federativa`)

# Segundo, generamos un conteo de homicidios por entidad y sexo de la base original
homicidios_entidad <- df_analisis %>%
  filter(sexo_desc %in% c("Hombre", "Mujer")) %>%   # solo sexos comparables
  count(estado_desc, sexo_desc) %>%
  tidyr::pivot_wider(
    names_from = sexo_desc,
    values_from = n,
    values_fill = 0
  )
homicidios_entidad <- homicidios_entidad %>%
  rename(entidad = estado_desc)

#Hacemos el Join de los df
tabla_tasas <- poblacion_inegi %>%
  left_join(homicidios_entidad, by = "entidad")

#Para no confundirse renombro las variables
tabla_tasas <- tabla_tasas %>%
  rename(
    pob_hombres = Hombres,
    pob_mujeres = Mujeres,
    hom_hombres = Hombre,
    hom_mujeres = Mujer
  )

#Calculo de las tasas de homicidio por cada 100,000 habitantes
tabla_tasas <- tabla_tasas %>%
  mutate(
    tasa_hom_hombres = (hom_hombres / pob_hombres) * 100000,
    tasa_hom_mujeres = (hom_mujeres / pob_mujeres) * 100000
  )

#Hacemos un redondeo
tabla_tasas <- tabla_tasas %>%
  mutate(
    tasa_hom_hombres = round(tasa_hom_hombres, 2),
    tasa_hom_mujeres = round(tasa_hom_mujeres, 2)
  )
#Creamos la tabla de tasas
tabla_tasas_long <- tabla_tasas %>%
  select(entidad, tasa_hom_hombres, tasa_hom_mujeres) %>%
  tidyr::pivot_longer(
    cols = starts_with("tasa_hom_"),
    names_to = "sexo",
    values_to = "tasa"
  ) %>%
  mutate(
    sexo = recode(
      sexo,
      "tasa_hom_hombres" = "Hombres",
      "tasa_hom_mujeres" = "Mujeres"
    )
  )

#Por fin hacemos el gráfico de las tasas por entidad y sexo
#Ordenamos la info
orden_entidades <- tabla_tasas_long %>%
  filter(sexo == "Mujeres") %>%
  arrange(desc(tasa)) %>%
  pull(entidad)

tabla_tasas_long <- tabla_tasas_long %>%
  mutate(
    entidad = factor(entidad, levels = orden_entidades)
  )

#Hacemos el gráfico
grafico3_scs <- ggplot(tabla_tasas_long, aes(
  x = entidad,
  y = tasa,
  fill = sexo
)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  coord_flip() +
  labs(
    x = NULL,
    y = "Tasa de homicidios por cada 100,000 habitantes",
    fill = "Sexo"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    axis.text.y = element_text(size = 9),
    plot.title = element_text(face = "bold")
  )

#Guardamos el gráfico
ggsave(
  filename = "outputs/grafico3_scs.png",
  plot = grafico3_scs,
  width = 10,
  height = 6,
  dpi = 300
)
