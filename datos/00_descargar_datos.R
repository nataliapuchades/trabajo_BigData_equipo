library(tidyverse)
library(ineapir) 
library(eurostat)
library(dplyr)

# 0.- Busco en el INE que tablas hay sobre vivienda
operaciones <- get_metadata_operations()

operaciones  |>  select(Id, Nombre, Codigo)  |>  slice(1:3)

operaciones |> 
  filter(str_detect(Nombre, "Vivienda")) |> 
  select(Id, Nombre, Codigo)

operaciones  |> 
  filter(str_detect(Nombre, "Transmisiones|Hipotecas"))  |> 
  select(Id, Nombre, Codigo)

operaciones  |> 
  filter(str_detect(Nombre, "Transmisi|Propiedad")) |> 
  select(Id, Nombre, Codigo)

tablas_ipv <- get_metadata_tables_operation(operation = "IPV")
tablas_ipv <- tablas_ipv|>  select(Id, Nombre, Anyo_Periodo_ini) 

tablas_vte <- get_metadata_tables_operation(operation = "VTE")
tablas_vte <- tablas_vte |>  select(Id, Nombre, Anyo_Periodo_ini) 

tablas_ipva <- get_metadata_tables_operation(operation = "IPVA")
tablas_ipva <- tablas_ipva |>  select(Id, Nombre, Anyo_Periodo_ini) 

tablas_hpt <- get_metadata_tables_operation(operation = "HPT")
tablas_hpt <- tablas_hpt  |>  select(Id, Nombre, Anyo_Periodo_ini) 

# 1.- índices de precios de vivienda por CCAA (79540), me quedo con la comunidad, el año y el IPV
df_ipv_ccaa <- get_data_table(idTable = 79540, 
                     unnest = TRUE,
                     tip = "A")  |> 
  select(Comunidad_Autónoma = Nombre, Anyo, IPV= Valor) |> #renombramos las columnas que usaremos
  write_csv("./datos/ine_ipv.csv") 


# 2.- Para el % de viviendas turísticas (39365)
df_turi <- get_data_table(idTable = 39365, 
                              unnest = TRUE,
                              tip = "A")  |> 
  select(Comunidad_Autónoma = Nombre, Anyo, Porcentaje = Valor) |> #elegimos y renombramos las columnas que usaremos
  write_csv("./datos/ine_turistic.csv") 


# 3.- Este para los tipos de interes de las hipotecas (24460)
df_tipo <- get_data_table(idTable = 24460, 
                          unnest = TRUE,
                          tip = "A") %>%
  select(Comunidad_Autónoma = Nombre, Anyo, valor = Valor) |> 
  write_csv("./datos/ine_tiposinteres.csv") 

# 4.- De EUROSTAT: régimen de tenencia por edad (ilc_lvho01)
# tabla cruda
df_9994_raw <- get_data_table(idTable = 9994,
                              unnest = TRUE,
                              tip = "A") |> 
  write_csv("./datos/tenencia.csv") 
  
df_9994_raw %>%
  distinct(Nombre) %>%
  head(20)


# 5.- EUROSTAT: Edad media de emancipación (yth_demo_030)
df_edad_emancipacion <- get_eurostat("yth_demo_030", time_format = "num") %>%
  filter(geo %in% c("ES", "EU27_2020"),
         sex == "T") %>%
  select(geo, anyo = TIME_PERIOD, edad_emancipacion = values) %>%
  arrange(geo, anyo)

# Para España:
df_edad_emancipacion <- df_edad_emancipacion %>%
  filter(geo == "ES") |> 
  write_csv("./datos/edad_emancipacion.csv") 
