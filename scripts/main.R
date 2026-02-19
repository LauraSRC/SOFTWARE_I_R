library("readxl")
library("dplyr")

tb_datos_00 <- read_excel("./data/muestra.xlsx", sheet="muestra") 

tb_datos_00 %>%
  glimpse()


## 1er Ejemplo: creamos tb_datos_01
tb_datos_00 %>%
  mutate(
    tiene_compu = if_else(ECON_SN_COMPUTADOR == 0, "NO TIENE", "SI TIENE"),
    tiene_cel = if_else(ECON_SN_CELULAR == 0, "NO TIENE", "SI TIENE"),
  ) <- tb_datos_01

tb_datos_01 %>%
  glimpse()

View(tb_datos_01)

## 2do Ejemplo: Creamos el tb_datos_02

tb_datos_00 %>%
  select(
    MATEMATICAS_PUNT ,
    CIENCIAS_SOCIALES_PUNT ,
    LENGUAJE_PUNT ,
    FILOSOFIA_PUNT ,
    BIOLOGIA_PUNT ,
    QUIMICA_PUNT ,
    FISICA_PUNT ,
    INGLES_PUNT ,
    PROFUNDIZACION_PUNT ,
    INTERDISCIPLINAR_PUNT
  ) -> tb_datos_02

tb_datos_02 %>%
  mutate(
    stem_punt= 0.4*MATEMATICAS_PUNT + 0.2*QUIMICA_PUNT + 0.2*BIOLOGIA_PUNT + 0.2*FISICA_PUNT,
    csh_punt= 0.3+CIENCIAS_SOCIALES_PUNT + 0.3*LENGUAJE_PUNT + 0.4*FILOSOFIA_PUNT
  ) -> tb_datos_02

View(tb_datos_02)

## Ejemplo 3: creamos tb_datos_03

tb_datos_00 %>%
  mutate(
    grupo_etario = case_when(
      ESTU_EDAD <= 6 ~ "primera infancia",
      6 < ESTU_EDAD & ESTU_EDAD <=12 ~ "Infancia",
      12< ESTU_EDAD & ESTU_EDAD <=17 ~ "Adolecencia",
      17< ESTU_EDAD & ESTU_EDAD <=30 ~ "Adulto joven",
      30< ESTU_EDAD ~ "Adulto"
    )
  ) %>% 
  select(ESTU_EDAD, grupo_etario) -> tb_datos_03

View(tb_datos_03)

## ejemplo 4

tb_datos_00 %>%
  filter(
    ESTU_EXAM_COD_MPIOPRESENTACION == 5001
  ) ->tb_datos_04

#EJEMPLO 5

tb_datos_00 %>%
  filter(
    ESTU_EDAD >= 18
  )->tb_datos_05

tb_datos_05 %>%
  glimpse()

##EJEMPLO 6

tb_datos_00 %>%
  slice_max(ESTU_EDAD, n = 1) %>%
  select(COLE_INST_NOMBRE) ->tb_datos_06

tb_datos_06 %>%
  glimpse()

##Ejemplo 7

tb_datos_00 %>%
  slice_min(ESTU_EDAD, n = 1) %>%
  select(COLE_INST_NOMBRE, ESTU_EDAD)->tb_datos_07

tb_datos_07 %>%
  glimpse()

##Ejemplo 8

tb_datos_00 %>%
  group_by(ESTU_EXAM_COD_MPIOPRESENTACION) %>%
  summarise(
    ESTU_EDAD = mean(ESTU_EDAD)
  )%>%
  
  slice_max(ESTU_EDAD, n =1)%>%
  select(ESTU_EXAM_COD_MPIOPRESENTACION)->tb_datos_08

tb_datos_08 %>%
  glimpse()

View(tb_datos_08)

##ejemplo 9

tb_datos_00 %>%
  select(COLE_NATURALEZA,
         MATEMATICAS_PUNT
  )%>%
  group_by(COLE_NATURALEZA)%>%
  summarise(
    MATEMATICAS_PUNT= mean(MATEMATICAS_PUNT)
  )->tb_repaso_02

tb_repaso_02 %>%
  glimpse()

View(tb_repaso_02)
