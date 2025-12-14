
# 1. Cargar librerías ----
library(foreign)
library(dplyr)
library(janitor)
library(haven)

# 2. Importar datos ----

#Abro la base para 2024 en un df
df <- read.dbf("data/raw/DEFUN24.dbf", as.is = TRUE)
#Nos quedamos solamente con presuntos homicidios considerando la variable tipo_defun
DEF <- df %>%
  filter(TIPO_DEFUN == 2)


# Usamos los diccionarios para cambiar los contenidos de las variables
# Nota: solamente lo hacemos para las variables que encontré interesantes para el análisis

#Abrimos y guardamos todos los diccionarios (aunque no se si usaré todos)
CATEMLDE24 <- read.dbf("data/raw/CATEMLDE24.dbf", as.is = TRUE)
LENGUAS <- read.dbf("data/raw/LENGUAS.dbf", as.is = TRUE)
LISTAMEX <- read.dbf("data/raw/LISTAMEX.dbf", as.is = TRUE)
OCUPACIONES <- read.dbf("data/raw/OCUPACIONES.dbf", as.is = TRUE)
PARENTESCO <- read.dbf("data/raw/PARENTESCO.dbf", as.is = TRUE)

# 3. Limpiar la base ----
#Corregimos los caracteres especiales con una función

corregir_caracteres <- function(df, from = "CP1252", to = "UTF-8") {
  
  df[] <- lapply(df, function(x) {
    if (is.character(x)) {
      iconv(x, from = from, to = to)
    } else {
      x
    }
  })
  
  return(df)
}

#Aplicamos la función que generamos para corregir
CATEMLDE24 <- corregir_caracteres(CATEMLDE24)
LENGUAS <- corregir_caracteres(LENGUAS)
LISTAMEX <- corregir_caracteres(LISTAMEX)
OCUPACIONES <- corregir_caracteres(OCUPACIONES)
PARENTESCO <- corregir_caracteres(PARENTESCO)

#Nota: esto no funcionó al 100%, todavía hay unos que interpreta mal pero son menos que con "latin1", por ahora lo dejamos así, 
#con más tiempo podríamos generar una función que incluya cada caso y que esté totalmente limpios los diccionarios 


#Hacemos los JOIN con una función que llamaré aplica_diccionario y luego por variable voy agregando la descripción


aplica_diccionario <- function(df, dic, var_df, var_dic, var_desc) {
  df %>%
    left_join(
      dic %>% select(!!var_dic, !!var_desc),
      by = setNames(var_dic, var_df)
    ) %>%
    rename(!!paste0(tolower(var_df), "_desc") := !!var_desc)
}

#PARENTESCO
DEF <- aplica_diccionario(
  DEF, PARENTESCO,
  var_df   = "PAR_AGRE",
  var_dic  = "CVE",
  var_desc = "DESCRIP"
)

#OCUPACION
DEF <- aplica_diccionario(
  DEF, OCUPACIONES,
  var_df = "OCUPACION",
  var_dic = "CVE",
  var_desc = "DESCRIP"
)

#LISTA_MEX
DEF <- aplica_diccionario(
  DEF, LISTAMEX,
  var_df = "LISTA_MEX",
  var_dic = "CVE",
  var_desc = "DESCRIP"
)

#LENGUAS
DEF <- aplica_diccionario(
  DEF, LENGUAS,
  var_df = "CVE_LENGUA",
  var_dic = "CLAVE",
  var_desc = "DESCRIP"
)

#ENT_REGIS
#En este caso el diccionario CATEMLDE24 solo incluye los nombres de las localidades no de entidades entonces lo hacemos un poco más manual
dicc_estados <- c(
  "01" = "Aguascalientes",
  "02" = "Baja California",
  "03" = "Baja California Sur",
  "04" = "Campeche",
  "05" = "Coahuila",
  "06" = "Colima",
  "07" = "Chiapas",
  "08" = "Chihuahua",
  "09" = "Ciudad De Mexico",
  "10" = "Durango",
  "11" = "Guanajuato",
  "12" = "Guerrero",
  "13" = "Hidalgo",
  "14" = "Jalisco",
  "15" = "Estado De Mexico",
  "16" = "Michoacan",
  "17" = "Morelos",
  "18" = "Nayarit",
  "19" = "Nuevo Leon",
  "20" = "Oaxaca",
  "21" = "Puebla",
  "22" = "Queretaro",
  "23" = "Quintana Roo",
  "24" = "San Luis Potosi",
  "25" = "Sinaloa",
  "26" = "Sonora",
  "27" = "Tabasco",
  "28" = "Tamaulipas",
  "29" = "Tlaxcala",
  "30" = "Veracruz",
  "31" = "Yucatan",
  "32" = "Zacatecas"
)
  
#LUGAR_OCUR
#en este caso no hay catalogo así que creamos uno con lo que dice el doc de descripción
dicc_lugarocur <- c(
  "0" = "Vivienda particular",
  "1" = "Vivienda colectiva",
  "2" = "Escuela u oficina pública",
  "3" = "Área deportiva",
  "4" = "Calle o carretera (vía pública)",
  "5" = "Área comercial o de servicios",
  "6" = "Área industrial (taller, fabrica u obra)",
  "7" = "Granja (rancho o parcela)",
  "8" = "Otro",
  "9" = "Se ignora",
  "88" = "No aplica para muerte natural"
)

#LENGUA
#en este caso no hay catalogo así que creamos uno con lo que dice el doc de descripción
dicc_lengua <- c(
  "1" = "Si",
  "2" = "No",
  "8" = "No aplica a menores de 3 años",
  "9" = "Se ignora"
)

#SEXO
#en este caso no hay catalogo así que creamos uno con lo que dice el doc de descripción
dicc_sexo <- c(
  "1" = "Hombre",
  "2" = "Mujer",
  "9" = "No especificado"
)

#AFROMEX
#en este caso no hay catalogo así que creamos uno con lo que dice el doc de descripción
dicc_afromex <- c(
  "1" = "Si",
  "2" = "No",
  "8" = "No aplica",
  "9" = "No especificado"
)

#CONINDIG 
#en este caso no hay catalogo así que creamos uno con lo que dice el doc de descripción
dicc_condig <- c(
  "1" = "Si",
  "2" = "No",
  "8" = "No aplica",
  "9" = "No especificado"
)

#ESCOLARIDA
#en este caso no hay catalogo así que creamos uno con lo que dice el doc de descripción
dicc_escol <- c(
  "1" = "Sin escolaridad",
  "2" = "Preescolar", 
  "3" = "Primaria incompleta",
  "4" = "Primaria completa",
  "5" = "Secundaria incompleta",
  "6" = "Secundaria completa",
  "7" = "Bachillerato o preparatoria incompleto",
  "8" = "Bachillerato o preparatoria completo",
  "9" = "Profesional",
  "10" = "Posgrado",
  "88" = "No aplica a menores de 3 años",
  "99" = "No especificado"
)


#AREA_UR
#en este caso no hay catalogo así que creamos uno con lo que dice el doc de descripción
dicc_area <- c(
  "1" = "Urbana", 
  "2" = "Rural",
  "9" = "No especificada"
)

#EDAD_AGRU
#en este caso no hay catalogo así que creamos uno con lo que dice el doc de descripción
dicc_edad <- c(
  "01" = "Menores de un año",
  "02" = "De un año",
  "03" = "De 2",
  "04" = "De 3",
  "05" = "De 4",
  "06" = "De 5 a 9",
  "07" = "De 10 a 14",
  "08" = "De 15 a 19",
  "09" = "De 20 a 24",
  "10" = "De 25 a 29",
  "11" = "De 30 a 34",
  "12" = "De 35 a 39",
  "13" = "De 40 a 44",
  "14" = "De 45 a 49",
  "15" = "De 50 a 54",
  "16" = "De 55 a 59",
  "17" = "De 60 a 64",
  "18" = "De 65 a 69",
  "19" = "De 70 a 74",
  "20" = "De 75 a 79",
  "21" = "De 80 a 84",
  "22" = "De 85 a 89",
  "23" = "De 90 a 94",
  "24" = "De 95 a 99",
  "25" = "De 100 a 104",
  "26" = "De 105 a 109",
  "27" = "De 110 a 114",
  "28" = "De 115 a 119",
  "29" = "De 120 y más",
  "30" = "No especificada"
)


#Para las variables que creamos los catalogos manualmente los aplicamos
DEF <- DEF %>%
  mutate(
    estado_desc = dicc_estados[as.character(ENT_REGIS)],
    sexo_desc = dicc_sexo[as.character(SEXO)],
    afromex = dicc_afromex[as.character(AFROMEX)],
    lengua_desc = dicc_lengua[as.character(LENGUA)],
    escolaridad_desc = dicc_escol[as.character(ESCOLARIDA)],
    lugar_ocur_desc = dicc_lugarocur[as.character(LUGAR_OCUR)],
    edad_desc = dicc_edad[as.character(EDAD_AGRU)],
    area_desc = dicc_area[as.character(AREA_UR)],
    condig_desc = dicc_condig[as.character(CONINDIG)]
  )

#Eliminamos todas las variables que no vamos a utilizar en el análisis
vars_eliminar <- c(
  "MUN_REGIS", "TLOC_REGIS", "LOC_REGIS", "ENT_RESID", "MUN_RESID",
  "TLOC_RESID", "LOC_RESID", "ENT_OCURR", "MUN_OCURR", "TLOC_OCURR",
  "LOC_OCURR", "CAUSA_DEF", "COD_ADICIO", "ENT_NAC",
  "NACIONALID", "NACESP_CVE", "EDAD", "SEM_GEST", "GRAMOS",
  "DIA_OCURR", "MES_OCURR", "ANIO_OCUR", "DIA_REGIS", "MES_REGIS",
  "ANIO_REGIS", "DIA_NACIM", "MES_NACIM", "ANIO_NACIM", "COND_ACT",
  "EDO_CIVIL", "TIPO_DEFUN", "OCURR_TRAB", "VIO_FAMI", "ASIST_MEDI",
  "CIRUGIA", "NATVIOLE", "NECROPSIA", "USONECROPS", "ENCEFALICA",
  "DONADOR", "SITIO_OCUR", "COND_CERT", "DERECHOHAB", "EMBARAZO",
  "REL_EMBA", "HORAS", "MINUTOS", "CAPITULO", "GRUPO", "LISTA1",
  "GR_LISMEX", "COMPLICARO", "DIA_CERT", "MES_CERT", "ANIO_CERT",
  "MATERNAS", "ENT_OCULES", "MUN_OCULES", "LOC_OCULES", "RAZON_M",
  "DIS_RE_OAX"
)

df_analisis <- DEF %>%
  select(-all_of(vars_eliminar))


df_analisis <- clean_names(df_analisis)

# 4. Guardar la base ----
saveRDS(
  df_analisis,
  "data/processed/df_analisis.rds"
  )


