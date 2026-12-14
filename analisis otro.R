
### Paquetes -----

library(dplyr)
library(stringr)
library(forcats)
library(ggplot2)
library(tidytext)
library(cowplot)

### Leer base ----

#base_GP_1_vieja <- read.csv2("C:/Users/user/Desktop/Juan/1. Proyectos investigacion/Trabajo Cancer de Piel/Base completa 2018 2022.csv")

base_GP_1 <- readxl::read_xlsx("Base_18_23.xlsx")

n_inicial <- nrow(base_GP_1)

### Funcion para clasificar codigos cie10 en sitios ----

clasificar_cancer_sitio <- function(data, var, nueva_var = NULL) {
  
  if (is.null(nueva_var)) {
    nueva_var <- paste0(rlang::as_name(rlang::ensym(var)), "_SITIO")
  }
  
  data %>% 
    dplyr::mutate(
      .cie_tmp = stringr::str_sub({{ var }}, 1, 3),
      "{nueva_var}" := dplyr::case_when(
        .cie_tmp == "C00" ~ "Labio",
        .cie_tmp == "C01" ~ "Lengua",
        .cie_tmp == "C02" ~ "Lengua",
        .cie_tmp == "C03" ~ "Boca",
        .cie_tmp == "C04" ~ "Boca",
        .cie_tmp == "C05" ~ "Boca",
        .cie_tmp == "C06" ~ "Boca",
        .cie_tmp == "C07" ~ "Glándulas salivales",
        .cie_tmp == "C08" ~ "Glándulas salivales",
        .cie_tmp == "C09" ~ "Amígdala",
        .cie_tmp == "C10" ~ "Otros órganos orofaríngeos",
        .cie_tmp == "C11" ~ "Nasofaringe",
        .cie_tmp == "C12" ~ "Hipofaringe",
        .cie_tmp == "C13" ~ "Hipofaringe",
        .cie_tmp == "C14" ~ "Faringe no especificada",
        .cie_tmp == "C15" ~ "Esófago",
        .cie_tmp == "C16" ~ "Estómago",
        .cie_tmp == "C17" ~ "Intestino delgado",
        .cie_tmp == "C18" ~ "Colon",
        .cie_tmp == "C19" ~ "Recto",
        .cie_tmp == "C20" ~ "Recto",
        .cie_tmp == "C21" ~ "Ano",
        .cie_tmp == "C22" ~ "Hígado",
        .cie_tmp == "C23" ~ "Vesícula biliar, etc.",
        .cie_tmp == "C24" ~ "Vesícula biliar, etc.",
        .cie_tmp == "C25" ~ "Páncreas",
        .cie_tmp == "C30" ~ "Nariz, senos paranasales, etc.",
        .cie_tmp == "C31" ~ "Nariz, senos paranasales, etc.",
        .cie_tmp == "C32" ~ "Laringe",
        .cie_tmp == "C33" ~ "Tráquea, bronquios y pulmón",
        .cie_tmp == "C34" ~ "Tráquea, bronquios y pulmón",
        .cie_tmp == "C37" ~ "Otros órganos torácicos",
        .cie_tmp == "C38" ~ "Otros órganos torácicos",
        .cie_tmp == "C40" ~ "Hueso",
        .cie_tmp == "C41" ~ "Hueso",
        .cie_tmp == "C43" ~ "Melanoma cutáneo",
        .cie_tmp == "C44" ~ "Otros de piel",
        .cie_tmp == "C45" ~ "Mesotelioma",
        .cie_tmp == "C46" ~ "Sarcoma de Kaposi",
        .cie_tmp == "C47" ~ "Tejido conectivo y blando",
        .cie_tmp == "C49" ~ "Tejido conectivo y blando",
        .cie_tmp == "C50" ~ "Mama",
        .cie_tmp == "C51" ~ "Vulva",
        .cie_tmp == "C52" ~ "Vagina",
        .cie_tmp == "C53" ~ "Cérvix uterino",
        .cie_tmp == "C54" ~ "Cuerpo uterino",
        .cie_tmp == "C55" ~ "Útero no especificado",
        .cie_tmp == "C56" ~ "Ovario",
        .cie_tmp == "C57" ~ "Otros órganos genitales femeninos",
        .cie_tmp == "C58" ~ "Placenta",
        .cie_tmp == "C60" ~ "Pene",
        .cie_tmp == "C61" ~ "Próstata",
        .cie_tmp == "C62" ~ "Testículo",
        .cie_tmp == "C63" ~ "Otros órganos genitales masculinos",
        .cie_tmp == "C64" ~ "Riñón",
        .cie_tmp == "C65" ~ "Pelvis renal",
        .cie_tmp == "C66" ~ "Uréter",
        .cie_tmp == "C67" ~ "Vejiga",
        .cie_tmp == "C68" ~ "Otros órganos urinarios",
        .cie_tmp == "C69" ~ "Ojo",
        .cie_tmp == "C70" ~ "Cerebro, sistema nervioso",
        .cie_tmp == "C71" ~ "Cerebro, sistema nervioso",
        .cie_tmp == "C72" ~ "Cerebro, sistema nervioso",
        .cie_tmp == "C73" ~ "Tiroides",
        .cie_tmp == "C74" ~ "Glándula suprarrenal",
        .cie_tmp == "C75" ~ "Otros órganos endocrinos",
        .cie_tmp == "C76" ~ "Sitios no especificados/mal definidos",
        .cie_tmp == "C80" ~ "Sitios no especificados/mal definidos",
        .cie_tmp == "C81" ~ "Enfermedad de Hodgkin",
        .cie_tmp == "C82" ~ "Linfoma no Hodgkin",
        .cie_tmp == "C83" ~ "Linfoma no Hodgkin",
        .cie_tmp == "C84" ~ "Linfoma no Hodgkin",
        .cie_tmp == "C85" ~ "Linfoma no Hodgkin",
        .cie_tmp == "C96" ~ "Linfoma no Hodgkin",
        .cie_tmp == "C88" ~ "Enfermedades inmunoproliferativas",
        .cie_tmp == "C90" ~ "Mieloma múltiple",
        .cie_tmp == "C91" ~ "Leucemia linfoide",
        .cie_tmp == "C92" ~ "Leucemia mieloide",
        .cie_tmp == "C93" ~ "Leucemia mieloide",
        .cie_tmp == "C94" ~ "Leucemia mieloide",
        .cie_tmp == "C95" ~ "Leucemia no especificada",
        .cie_tmp == "D45" ~ "Trastornos mieloproliferativos",
        .cie_tmp == "D46" ~ "Síndromes mielodisplásicos",
        .cie_tmp == "D47" ~ "Trastornos mieloproliferativos",
        {{ var }} == "D090" ~ "Vejiga",
        TRUE ~ NA_character_
      )
    ) %>% 
    dplyr::select(-.cie_tmp)
}


### Paleta colores ------

paleta_colores <- c("Cerebro, sistema nervioso" = "#490092",
                    "Cérvix uterino" = "#009988", 
                    "Colon" = "#1b2cbf", 
                    "Cuerpo uterino"  = "#1aff1a",
                    "Esófago" = "#997700", 
                    "Estómago" = "#4B4B8f",
                    "Labio, cavidad oral, \n glándulas salivales y faringe" = "#77AADD",
                    "Labio, cavidad oral, glándulas salivales y faringe" = "#77AADD",
                    "Linfoma no Hodgkin" = "#dc3220",
                    "Mama" = "#E73F74",
                    "Mieloma múltiple" = "#008080",
                    "Melanoma cutáneo" = "#225522",
                    "Ovario" = "#8C564B", 
                    "Páncreas" = "#e66100",
                    "Próstata" = "#0c7bcd",
                    "Recto" = "#F1CE63",
                    "Riñón" = "#ffc20a",
                    #"Sistema hematopoyético \n y reticuloendotelial" = "#F1CE63",
                    "Testículo" = "#02c46a", 
                    "Tiroides" = "#882255",
                    "Tráquea, bronquios y pulmón" = "grey65", 
                    "Vejiga" = "#AAAA00")
                    

# 0. Procesamiento base ----

## 0.0 Filtrar la base en canceres como en informe ----

cuenta <- base_GP_1 %>% 
  mutate(CIE.10.codigo = stringr::str_sub(CIE.10,1,3),
         CIE.10.letra = stringr::str_sub(CIE.10,1,1),
         filtro = case_when(
           CIE.10.letra == "C" ~ "filtro",
           is.na(CIE.10.letra) ~ "filtro",
           CIE.10.codigo %in% c("D45","D46","D47") ~ "filtro",
           CIE.10 == "D090" ~ "filtro",
           .default = "no filtro")) %>% 
  filter(filtro == "no filtro") %>% 
  count(CIE.10)

base_GP_1 <- base_GP_1 %>% 
  mutate(CIE.10.codigo = stringr::str_sub(CIE.10,1,3),
         CIE.10.letra = stringr::str_sub(CIE.10,1,1)) %>% 
  filter(CIE.10.letra == "C" | is.na(CIE.10.letra) | CIE.10.codigo %in% c("D45","D46","D47") |
           CIE.10 == "D090") %>% 
  select(-CIE.10.codigo,-CIE.10.letra)

n_filtrados <- nrow(base_GP_1)

print(paste("Se eliminaron",n_inicial - n_filtrados,"casos con otro codigo"))

## 0.1 Sacar duplicados ----

base_GP_1 <- base_GP_1 %>% 
  filter(!duplicated(paste(Codigo,Fecha.Diagnós.,Topografía,Morfología)))

print(paste("Se eliminaron",n_filtrados - nrow(base_GP_1),"casos duplicados"))

## 0.2 Agregar variables ----

base_GP_1 <- base_GP_1 %>% 
  mutate(CIE.10_2_letras = stringr::str_sub(CIE.10,1,3),
         
         Piel = if_else(SITIO_DE_PRIMARIO == "Piel no melanoma","Piel",NA),
         Piel_cie = if_else(CIE.10_2_letras %in% c("C43","C44","D03","D04"),"Piel",NA),
         
         Año_2 = lubridate::year(lubridate::ymd(Fecha.Diagnós.)),
         BASE = Base.Diagnós.) %>% 
  
  clasificar_cancer_sitio(CIE.10) %>% 
  
  mutate(Grupo_edad = cut_interval(Edad,
                                   length = 5,
                                   right = F),
         Grupo_edad = as.character(Grupo_edad),
         Grupo_edad = str_sub(Grupo_edad,
                              start = 2, 
                              end = str_length(Grupo_edad)-1),
         x = str_split_fixed(Grupo_edad, ",",
                             n = 2),
         x2 = as.numeric(x[,2])-1,
         Grupo_edad = str_c(x[,1],"-",x2),
         Grupo_edad = if_else(Edad >= 85,
                              true ="85 y más", 
                              false = Grupo_edad),
         Grupo_edad = factor(Grupo_edad,
                             levels = c("0-4", "5-9", "10-14",
                                        "15-19", "20-24","25-29", "30-34",
                                        "35-39", "40-44", "45-49", "50-54",
                                        "55-59", "60-64", "65-69", "70-74",
                                        "75-79","80-84","85 y más")),
         
         # Sexo = as.factor(if_else(Sexo == 2, "Mujer", "Varón"))
         Sexo = as.factor(Sexo)) %>% 
  
  select(-x,-x2)

# Hay algunos codigos cie10 que no están clasificando para los sitios
# ver que hacemos con esto

codigos_no_clasificacion_sitio <- base_GP_1 %>% 
  filter(is.na(CIE.10_SITIO)) %>% 
  count(CIE.10)

codigos_no_clasificacion_sitio

# Codigos de pacientes con cancer de piel
cod_piel <- filter(base_GP_1,Piel == "Piel")$Codigo
# cie_10 de piel
cie_10_piel <- unique(filter(base_GP_1,Piel == "Piel")$CIE.10)

## 0.3 Base de pacientes con cancer y otro más ----

casos_piel_mas_otro <- base_GP_1 %>% 
  filter(Codigo %in% c(cod_piel)) %>% 
  filter(!duplicated(paste(Codigo,Fecha.Diagnós.,Topografía))) %>% 
  group_by(Codigo) %>% 
  mutate(mas_un_cancer = n_distinct(paste(Fecha.Diagnós.,Topografía)),
         Piel_piel = stringr::str_flatten(Piel,na.rm = T)) %>% 
  ungroup()%>% 
  filter(mas_un_cancer > 1)

## 0.4 Base de pacientes con cancer de piel y otro distinto -----

casos_piel_mas_otro_distinto <- casos_piel_mas_otro %>% 
  filter(Piel_piel == "Piel" | (Piel_piel == "PielPiel" & mas_un_cancer == 3)) %>% 
  group_by(Codigo) %>% 
  mutate(Fecha_max = max(lubridate::ymd(Fecha.Diagnós.)),
         Fecha_min = min(lubridate::ymd(Fecha.Diagnós.)),
         Fecha_medio = if_else(lubridate::ymd(Fecha.Diagnós.) != Fecha_max & 
                                 lubridate::ymd(Fecha.Diagnós.) != Fecha_min,
                               lubridate::ymd(Fecha.Diagnós.),NA)) %>% 
  mutate(Fecha_medio = stringr::str_flatten(unique(Fecha_medio),na.rm = T),
         Fecha_medio = lubridate::ymd(Fecha_medio),
         Cancer_min = if_else(lubridate::ymd(Fecha.Diagnós.) == Fecha_min,CIE.10,NA),
         Cancer_medio = if_else(lubridate::ymd(Fecha.Diagnós.) == Fecha_medio,CIE.10,NA),
         Cancer_max = if_else(lubridate::ymd(Fecha.Diagnós.) == Fecha_max,CIE.10,NA),
         
         Cancer_min = stringr::str_flatten(unique(Cancer_min),na.rm = T),
         Cancer_medio = stringr::str_flatten(unique(Cancer_medio),na.rm = T),
         Cancer_max = stringr::str_flatten(unique(Cancer_max),na.rm = T)) %>% 
  ungroup() %>% 
  filter(!duplicated(Codigo)) %>% 
  # Esto es para cuando la fecha max y fecha min son iguales que se pegan los dos codigos
  mutate(Cancer_min = if_else(Cancer_min == Cancer_max & mas_un_cancer == 2, 
                              stringr::str_sub(Cancer_min,1,4),Cancer_min),
         Cancer_max = if_else(Cancer_min == stringr::str_sub(Cancer_max,1,4) & mas_un_cancer == 2, 
                              stringr::str_sub(Cancer_max,5,8),Cancer_max),
         Piel_cie_min = if_else(Cancer_min %in% cie_10_piel,"Piel","Otro"),
         Piel_cie_max = if_else(Cancer_max %in% cie_10_piel,"Piel","Otro"),
         Piel_cie_medio = if_else(Cancer_medio %in% cie_10_piel,"Piel",
                                  if_else(Cancer_medio == "",NA,"Otro")))

# 1. Analisis ----

# Pacientes con al menos un cancer de piel
## Cuantos pacientes tienen cancer de piel con respecto al total de pacientes
## Cuantos cancer de piel con respecto al total de canceres diagnosticados
## Diagnosticos por año
## Sexo y edad 
## Sexo y edad comparacion con otros canceres

# Pacientes con cancer de piel y otro cancer

# Pacientes con cancer de piel y otro cancer posterior
## Piel y piel
## Piel y otro

### 1.1 Número de casos y pacientes ----

#### 1.1.1 Pac. con cancer de piel ----

base_GP_1 %>% 
  filter(Piel == "Piel") %>%
  filter(!duplicated(paste(Codigo,Fecha.Diagnós.,Topografía))) %>% 
  summarise(Pacientes_cancer_piel = n_distinct(Codigo),
            Casos_diagnosticados = NROW(Piel))

#### 1.1.2 Pac. con cancer de piel y otro cancer ----

base_GP_1 %>% 
  filter(Codigo %in% c(cod_piel)) %>%
  filter(!duplicated(paste(Codigo,Fecha.Diagnós.,Topografía))) %>% 
  group_by(Codigo) %>% 
  mutate(mas_un_cancer = n_distinct(paste(Fecha.Diagnós.,Topografía))) %>% 
  ungroup()%>% 
  count(mas_un_cancer)

# 5304 + 878/2 + 48/3 = 5759 pacientes

# Contar casos que tienen dos veces cancer de piel

casos_piel_mas_otro %>% 
  count(Piel_piel,mas_un_cancer)

#455 pacientes: 692/2 + 33/3 + 186/2 + 15/3

#5857 casos: 5304 + 692/2 + 33/3 + 186 + 15*2/3
#5759 pacientes: 5304 + 692/2 + 33/3 + 186/2 + 15/3

casos_piel_mas_otro_distinto %>% 
  count(Piel_cie_min,Piel_cie_medio,Piel_cie_max)
  

## 2. Distribuciones -----

### 2.1 Distribucion casos de piel por año -----

base_GP_1 %>% 
  filter(Piel == "Piel") %>%
  filter(!duplicated(paste(Codigo,Fecha.Diagnós.,Topografía))) %>% 
  count(Año) %>% 
  ggplot(aes(x = Año, y = n))+
  geom_bar(stat = "identity", fill = "steelblue")+
  geom_text(aes(label = n),vjust = -.2)+
  labs(x = "Año de diagnostico", y = "Casos diagnosticados")+
  theme_minimal()

base_GP_1 %>% 
  filter(!duplicated(paste(Codigo,Fecha.Diagnós.,Topografía))) %>% 
  mutate(Piel = if_else(is.na(Piel), "Otro","Piel")) %>%
  count(Año, Piel) %>% 
  group_by(Año) %>% 
  mutate(n_prop = round(n*100/sum(n),1),
         etiqueta = if_else(Piel == "Piel",
                            paste(n," (",n_prop,"%)",sep = ""),
                            NA)) %>% 
  ungroup() %>% 
  ggplot(aes(x = Año, y = n, fill = Piel))+
  geom_bar(stat = "identity")+
  geom_text(aes(label = etiqueta),vjust = -.5)+
  scale_fill_manual(values = c("darkgrey","steelblue"))+
  labs(x = "Año de diagnostico", y = "Casos diagnosticados")+
  theme_minimal()+
  theme(legend.title = element_blank())

#exportt: 840 - 456

### 2.2 Distribución por sexo y edad ----

#### 2.2.1 Pacientes con cancer de piel y otro ----

casos_piel_mas_otro_distinto %>% 
  #filter(Piel_cie_min == "Piel") %>%
  count(Sexo,Grupo_edad,.drop = NULL) %>% 
  ggplot(aes(x = Grupo_edad, y = n, fill = Sexo))+
  geom_bar(stat = "identity")+
  facet_wrap(~Sexo)+
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))

#### 2.2.2 Pacientes con cancer ----

base_GP_1 %>%
  filter(!duplicated(Codigo)) %>% 
  filter(!Codigo %in% c(unique(casos_piel_mas_otro_distinto$Codigo))) %>% 
  count(Sexo,Grupo_edad,.drop = NULL) %>% 
  ggplot(aes(x = Grupo_edad, y = n, fill = Sexo))+
  geom_bar(stat = "identity")+
  facet_wrap(~Sexo)+
  theme(legend.position = "none")

#### 2.2.3 Casos de cancer ----

base_GP_1 %>%
  #filter(!duplicated(Codigo)) %>% 
  filter(!Codigo %in% c(unique(casos_piel_mas_otro_distinto$Codigo))) %>% 
  count(Sexo,Grupo_edad,.drop = NULL) %>% 
  ggplot(aes(x = Grupo_edad, y = n, fill = Sexo))+
  geom_bar(stat = "identity")+
  facet_wrap(~Sexo)+
  theme(legend.position = "none")

#### 2.2.4 Casos de cancer piel y otro vs cancer piel ----

plot_grid(
  
  casos_piel_mas_otro_distinto %>% 
    count(Sexo,Grupo_edad,.drop = NULL) %>% 
    ggplot(aes(x = Grupo_edad, y = n, fill = Sexo))+
    geom_bar(stat = "identity")+
    facet_wrap(~Sexo)+
    scale_fill_manual(values = c("Varón" = "#3B5BA5", "Mujer" = "#B07AA1"))+
    theme_minimal()+
    theme(legend.position = "none",
          axis.text.x = element_text(angle = 45, hjust = 1)),
  
  base_GP_1 %>% 
    filter(Codigo %in% cod_piel) %>%
    mutate(Piel_otro = if_else(Codigo %in% casos_piel_mas_otro_distinto$Codigo,"Piel_otro",
                               "No")) %>% 
    count(Sexo,Grupo_edad,Piel_otro,.drop = NULL) %>% 
    ggplot(aes(x = Grupo_edad, y = n, fill = interaction(Sexo, Piel_otro)))+
    geom_bar(stat = "identity")+
    scale_fill_manual(values = c("Varón.Piel_otro" = "#3B5BA5", "Mujer.Piel_otro" = "#B07AA1",
                                 "Varón.No" = "lightgrey","Mujer.No" = "lightgrey"))+
    facet_wrap(~Sexo)+
    theme_minimal()+
    theme(legend.position = "none",
          axis.text.x = element_text(angle = 45, hjust = 1))
)

### 2.3 Canceres segundo más frecuentes ----

#library(ggalluvial)
#library(ggplot2)
require(tidytext)
require(cowplot)

#### 2.3.1 Cancer mas frecuente en general con cancer de piel ----

freq10_varon <- casos_piel_mas_otro %>% 
  filter(is.na(Piel)) %>% 
  filter(Sexo == "Varón") %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  arrange(-n) %>% 
  head(10) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = 1.1)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  tidytext::scale_y_reordered(position = "right") +
  scale_x_reverse(limits = c(0,70),breaks = c(0,10,20,30,40,50,60,70))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank()) 

freq10_mujer <- casos_piel_mas_otro %>% 
  filter(is.na(Piel)) %>% 
  filter(Sexo == "Mujer") %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  arrange(-n) %>% 
  head(10) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = -.2)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  scale_x_continuous(limits = c(0,70),breaks = c(0,10,20,30,40,50,60,70))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank()) 

plot_grid(freq10_mujer,freq10_varon)

#### 2.3.2 Cancer mas frecuente cuando cancer de piel primero ----

freq10_varon <- casos_piel_mas_otro_distinto %>% 
  filter(Piel_cie_min == "Piel") %>% 
  filter(Sexo == "Varón") %>% 
  mutate(Cancer_max_2 = if_else(is.na(Piel_cie_medio),Cancer_max,
                                if_else(Piel_cie_medio == "Otro",
                                        Cancer_medio,Cancer_max))) %>% 
  clasificar_cancer_sitio(Cancer_max_2) %>% 
  #clasificar_cancer_sitio(Cancer_min) %>% 
  #clasificar_cancer_sitio(Cancer_medio) %>% 
  count(Cancer_max_2_SITIO,Sexo) %>% 
  mutate(CIE.10_SITIO = Cancer_max_2_SITIO) %>% 
  arrange(-n) %>% 
  head(10) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = 1.1)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  tidytext::scale_y_reordered(position = "right") +
  scale_x_reverse(limits = c(0,30),breaks = c(0,10,20,30))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank()) 

freq10_mujer <- casos_piel_mas_otro_distinto %>% 
  filter(Piel_cie_min == "Piel") %>% 
  filter(Sexo == "Mujer") %>% 
  mutate(Cancer_max_2 = if_else(is.na(Piel_cie_medio),Cancer_max,
                                if_else(Piel_cie_medio == "Otro",
                                        Cancer_medio,Cancer_max))) %>% 
  clasificar_cancer_sitio(Cancer_max_2) %>% 
  #clasificar_cancer_sitio(Cancer_min) %>% 
  #clasificar_cancer_sitio(Cancer_medio) %>% 
  count(Cancer_max_2_SITIO,Sexo) %>% 
  mutate(CIE.10_SITIO = Cancer_max_2_SITIO) %>% 
  arrange(-n) %>% 
  head(10) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = -.2)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  scale_x_continuous(limits = c(0,30),breaks = c(0,10,20,30))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank())


plot_grid(freq10_mujer,freq10_varon)

#### 2.3.2 Cancer mas frecuente cuando cancer de piel segundo o tercero ----

freq10_varon <- casos_piel_mas_otro_distinto %>% 
  filter(Piel_cie_min != "Piel") %>% 
  filter(Sexo == "Varón") %>% 
  # mutate(Cancer_max_2 = if_else(is.na(Piel_cie_medio),Cancer_max,
  #                               if_else(Piel_cie_medio == "Otro",
  #                                       Cancer_medio,Cancer_max))) %>% 
  #clasificar_cancer_sitio(Cancer_max_2) %>% 
  clasificar_cancer_sitio(Cancer_min) %>% 
  #clasificar_cancer_sitio(Cancer_medio) %>% 
  count(Cancer_min_SITIO,Sexo) %>% 
  mutate(CIE.10_SITIO = Cancer_min_SITIO) %>% 
  arrange(-n) %>% 
  head(10) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = 1.1)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  tidytext::scale_y_reordered(position = "right") +
  scale_x_reverse(limits = c(0,30),breaks = c(0,10,20,30))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank()) 

freq10_mujer <- casos_piel_mas_otro_distinto %>% 
  filter(Piel_cie_min != "Piel") %>% 
  filter(Sexo == "Mujer") %>% 
  # mutate(Cancer_max_2 = if_else(is.na(Piel_cie_medio),Cancer_max,
  #                               if_else(Piel_cie_medio == "Otro",
  #                                       Cancer_medio,Cancer_max))) %>% 
  #clasificar_cancer_sitio(Cancer_max_2) %>% 
  clasificar_cancer_sitio(Cancer_min) %>% 
  #clasificar_cancer_sitio(Cancer_medio) %>% 
  count(Cancer_min_SITIO,Sexo) %>% 
  mutate(CIE.10_SITIO = Cancer_min_SITIO) %>% 
  arrange(-n) %>% 
  head(10) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = -.2)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  scale_x_continuous(limits = c(0,30),breaks = c(0,10,20,30))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank())


plot_grid(freq10_mujer,freq10_varon)


### 2.4 Cancer mas frecuente en general ----

#### 2.4.1 Gráfico ----

freq10_varon <- base_GP_1 %>% 
  filter(is.na(Piel)) %>% 
  filter(!duplicated(paste(Codigo,Fecha.Diagnós.,Topografía))) %>% 
  filter(Sexo == "Varón") %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  arrange(-n) %>% 
  head(10) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = 1.1)+
  facet_wrap(~Sexo) +
  #scale_x_reordered() +
  tidytext::scale_y_reordered(position = "right") +
  scale_x_reverse(limits = c(0,3000),breaks = c(0,1000,2000,3000))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank()) 

freq10_mujer <- base_GP_1 %>% 
  filter(is.na(Piel)) %>% 
  filter(!duplicated(paste(Codigo,Fecha.Diagnós.,Topografía))) %>% 
  filter(Sexo == "Mujer") %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  arrange(-n) %>% 
  head(10) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = -.1)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  scale_x_continuous(limits = c(0,4000),breaks = c(0,1000,2000,3000))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank()) 

plot_grid(freq10_mujer,freq10_varon)

#### 2.4.2 Tabla ----

library(gt)
library(htmltools)

tabla_M <- base_GP_1 %>% 
  filter(is.na(Piel)) %>% 
  filter(!duplicated(paste(Codigo, Fecha.Diagnós., Topografía))) %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  group_by(Sexo) %>% 
  mutate(n_prop = round(n * 100 / sum(n), 1)) %>% 
  slice_max(n, n = 10, with_ties = FALSE) %>% 
  ungroup() %>% 
  filter(Sexo == "Varón") %>% 
  select(CIE.10_SITIO, n, n_prop) %>% 
  gt() %>% 
  cols_label(
    CIE.10_SITIO = "Sitio",
    n = "Casos",
    n_prop = "%"
  ) %>% 
  tab_header(title = "Masculino")

tabla_F <- base_GP_1 %>% 
  filter(is.na(Piel)) %>% 
  filter(!duplicated(paste(Codigo, Fecha.Diagnós., Topografía))) %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  group_by(Sexo) %>% 
  mutate(n_prop = round(n * 100 / sum(n), 1)) %>% 
  slice_max(n, n = 10, with_ties = FALSE) %>% 
  ungroup() %>% 
  filter(Sexo == "Mujer") %>% 
  select(CIE.10_SITIO, n, n_prop) %>% 
  gt() %>% 
  cols_label(
    CIE.10_SITIO = "Sitio",
    n = "Casos",
    n_prop = "%"
  ) %>% 
  tab_header(title = "Femenino")

# Mostrar juntas en HTML
print(
  htmltools::tagList(
    tags$div(
      style = "display: flex; gap: 30px;",
      tags$div(tabla_M, style = "width: 50%;"),
      tags$div(tabla_F, style = "width: 50%;")
    )
  ),
  browse = TRUE
)

### 2.5 Tabla comparanda 2dos mas frecuentes vs generales por sexo ----

#### 2.5.1 Sexo Masculino ----

library(gt)
library(htmltools)

tabla_M_piel <- casos_piel_mas_otro %>% 
  filter(is.na(Piel)) %>% 
  filter(Sexo == "Varón") %>% 
  count(CIE.10_SITIO, Sexo) %>%  
  group_by(Sexo) %>% 
  mutate(n_prop = round(n * 100 / sum(n), 1)) %>% 
  slice_max(n, n = 10, with_ties = FALSE) %>% 
  ungroup() %>% 
  filter(Sexo == "Varón") %>% 
  select(CIE.10_SITIO, n, n_prop) %>% 
  gt() %>% 
  cols_label(
    CIE.10_SITIO = "Sitio",
    n = "Casos",
    n_prop = "%"
  ) %>% 
  tab_header(title = "Casos en pob. con cancer de piel")

tabla_M <- base_GP_1 %>% 
  filter(is.na(Piel)) %>% 
  filter(!duplicated(paste(Codigo, Fecha.Diagnós., Topografía))) %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  group_by(Sexo) %>% 
  mutate(n_prop = round(n * 100 / sum(n), 1)) %>% 
  slice_max(n, n = 10, with_ties = FALSE) %>% 
  ungroup() %>% 
  filter(Sexo == "Varón") %>% 
  select(CIE.10_SITIO, n, n_prop) %>% 
  gt() %>% 
  cols_label(
    CIE.10_SITIO = "Sitio",
    n = "Casos",
    n_prop = "%"
  ) %>% 
  tab_header(title = "Casos en pob. general")

# Mostrar juntas en HTML
print(
  htmltools::tagList(
    tags$div(
      style = "display: flex; gap: 30px;",
      tags$div(tabla_M, style = "width: 50%;"),
      tags$div(tabla_M_piel, style = "width: 50%;")
    )
  ),
  browse = TRUE
)


#### 2.5.2 Sexo Femenino ----

require(gt)
require(htmltools)

tabla_F_piel <- casos_piel_mas_otro %>% 
  filter(is.na(Piel)) %>% 
  filter(Sexo == "Mujer") %>% 
  count(CIE.10_SITIO, Sexo) %>%  
  group_by(Sexo) %>% 
  mutate(n_prop = round(n * 100 / sum(n), 1)) %>% 
  slice_max(n, n = 10, with_ties = FALSE) %>% 
  ungroup() %>% 
  select(CIE.10_SITIO, n, n_prop) %>% 
  gt() %>% 
  cols_label(
    CIE.10_SITIO = "Sitio",
    n = "Casos",
    n_prop = "%"
  ) %>% 
  tab_header(title = "Casos en pob. con cancer de piel")

tabla_F <- base_GP_1 %>% 
  filter(is.na(Piel)) %>% 
  filter(!duplicated(paste(Codigo, Fecha.Diagnós., Topografía))) %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  group_by(Sexo) %>% 
  mutate(n_prop = round(n * 100 / sum(n), 1)) %>% 
  slice_max(n, n = 10, with_ties = FALSE) %>% 
  ungroup() %>% 
  filter(Sexo == "Mujer") %>% 
  select(CIE.10_SITIO, n, n_prop) %>% 
  gt() %>% 
  cols_label(
    CIE.10_SITIO = "Sitio",
    n = "Casos",
    n_prop = "%"
  ) %>% 
  tab_header(title = "Casos en pob. general")

# Mostrar juntas en HTML
print(
  htmltools::tagList(
    tags$div(
      style = "display: flex; gap: 30px;",
      tags$div(tabla_F, style = "width: 50%;"),
      tags$div(tabla_F_piel, style = "width: 50%;")
    )
  ),
  browse = TRUE
)


### 2.6 Comparacion casos Linfoma no Hodgkin en sexo masculino ----

#### 2.6.0 N° casos ----

base_GP_1 %>% 
  filter(CIE.10_SITIO == "Linfoma no Hodgkin") %>% 
  group_by(Codigo) %>% 
  mutate(n = NROW(Codigo)) %>% 
  ungroup() %>% 
  filter(!duplicated(Codigo)) %>% 
  summarise(Casos = sum(n),
             Pacientes = NROW(Codigo))

base_GP_1 %>% 
  mutate(Hodgkin = if_else(CIE.10_SITIO == "Linfoma no Hodgkin",
                           "Hodgkin",NA)) %>% 
  group_by(Codigo) %>% 
  mutate(mas_un_cancer = n_distinct(paste(Fecha.Diagnós.,Topografía)),
         Piel = stringr::str_flatten(Piel,na.rm = T),
         Hodgkin = stringr::str_flatten(Hodgkin,na.rm = T)) %>% 
  ungroup() %>% 
  filter(!duplicated(paste(Codigo,Fecha.Diagnós.,Topografía))) %>% 
  filter(mas_un_cancer > 1) %>% 
  filter(!duplicated(Codigo)) %>% 
  count(Hodgkin)

#### 2.6.1 Edad casos ----

plot_grid(

casos_piel_mas_otro_distinto %>% 
  filter(str_sub(Cancer_max,1,3) %in% c("C82","C83","C84","C85","C96") |
           str_sub(Cancer_medio,1,3) %in% c("C82","C83","C84","C85","C96") | 
           str_sub(Cancer_min,1,3) %in% c("C82","C83","C84","C85","C96")) %>%
  count(Sexo,Grupo_edad,.drop = NULL) %>% 
  ggplot(aes(x = Grupo_edad, y = n, fill = Sexo))+
  geom_bar(stat = "identity")+
  facet_wrap(~Sexo)+
  scale_fill_manual(values = c("Varón" = "#3B5BA5", "Mujer" = "#B07AA1"))+
  theme_minimal()+
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1)),

base_GP_1 %>% 
  filter(CIE.10_SITIO == "Linfoma no Hodgkin") %>%
  mutate(Piel = if_else(Codigo %in% cod_piel,"Piel","No")) %>% 
  count(Sexo,Grupo_edad,Piel,.drop = NULL) %>% 
  ggplot(aes(x = Grupo_edad, y = n, fill = interaction(Sexo, Piel)))+
  geom_bar(stat = "identity")+
  scale_fill_manual(values = c("Varón.Piel" = "#3B5BA5", "Mujer.Piel" = "#B07AA1",
                               "Varón.No" = "lightgrey","Mujer.No" = "lightgrey"))+
  facet_wrap(~Sexo)+
  theme_minimal()+
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))
)

#### 2.6.2 Casos hodgkin - piel  ----

#### Base de casos de hodgkin y otro ----
  
casos_hodgkin_mas_uno <- base_GP_1 %>% 
  mutate(Hodgkin = if_else(CIE.10_SITIO == "Linfoma no Hodgkin",
                           "Hodgkin",NA)) %>% 
  group_by(Codigo) %>% 
  mutate(mas_un_cancer = n_distinct(paste(Fecha.Diagnós.,Topografía)),
         Piel = stringr::str_flatten(Piel,na.rm = T),
         Hodgkin = stringr::str_flatten(Hodgkin,na.rm = T)) %>% 
  ungroup() %>% 
  filter(!duplicated(paste(Codigo,Fecha.Diagnós.,Topografía))) %>% 
  filter(mas_un_cancer > 1) %>% 
  filter(Hodgkin == "Hodgkin" | (Hodgkin == "Hodgkin" & mas_un_cancer == 3)) %>% 
  group_by(Codigo) %>% 
  mutate(Fecha_max = max(lubridate::ymd_hms(Fecha.Diagnós.)),
         Fecha_min = min(lubridate::ymd_hms(Fecha.Diagnós.)),
         Fecha_medio = if_else(lubridate::ymd_hms(Fecha.Diagnós.) != Fecha_max & 
                                 lubridate::ymd_hms(Fecha.Diagnós.) != Fecha_min,
                               lubridate::ymd_hms(Fecha.Diagnós.),NA)) %>% 
  mutate(Fecha_medio = stringr::str_flatten(unique(Fecha_medio),na.rm = T),
         Fecha_medio = lubridate::ymd(Fecha_medio),
         Cancer_min = if_else(lubridate::ymd_hms(Fecha.Diagnós.) == Fecha_min,CIE.10,NA),
         Cancer_medio = if_else(lubridate::ymd_hms(Fecha.Diagnós.) == Fecha_medio,CIE.10,NA),
         Cancer_max = if_else(lubridate::ymd_hms(Fecha.Diagnós.) == Fecha_max,CIE.10,NA),
         
         Cancer_min = stringr::str_flatten(unique(Cancer_min),na.rm = T),
         Cancer_medio = stringr::str_flatten(unique(Cancer_medio),na.rm = T),
         Cancer_max = stringr::str_flatten(unique(Cancer_max),na.rm = T)) %>% 
  ungroup() %>% 
  filter(!duplicated(Codigo)) %>% 
  # Esto es para cuando la fecha max y fecha min son iguales que se pegan los dos codigos
  mutate(Cancer_min = if_else(Cancer_min == Cancer_max & mas_un_cancer == 2, 
                              stringr::str_sub(Cancer_min,1,4),Cancer_min),
         Cancer_max = if_else(Cancer_min == stringr::str_sub(Cancer_max,1,4) & mas_un_cancer == 2, 
                              stringr::str_sub(Cancer_max,5,8),Cancer_max),
         Hodgkin_cie_min = if_else(str_sub(Cancer_min,1,3) %in% c("C82","C83","C84","C85","C96"),
                                   "Hodgkin","Otro"),
         Hodgkin_cie_medio = if_else(str_sub(Cancer_medio,1,3) %in% c("C82","C83","C84","C85","C96"),
                                   "Hodgkin",
                                   if_else(Cancer_medio == "",NA,"Otro")),
         Hodgkin_cie_max = if_else(str_sub(Cancer_max,1,3) %in% c("C82","C83","C84","C85","C96"),
                                   "Hodgkin","Otro"))
  #filter(Sexo == "Varón") %>% 
  

#### 2.6.2.0 Tabla cancer de hodgkin - otro ----

casos_hodgkin_mas_uno %>%
  count(Sexo,Piel)

casos_hodgkin_mas_uno %>% 
  count(Sexo,Hodgkin_cie_min)

casos_hodgkin_mas_uno %>% 
  count(Sexo,Hodgkin_cie_min,Piel) %>% 
  filter(Piel == "Piel")
  

#### 2.6.2.1 Cancer mas frecuente en general con cancer de hodgkin ----

require(tidyr)

freq10_varon <- casos_hodgkin_mas_uno %>% 
  select(Cancer_min, Cancer_medio, Cancer_max,Sexo) %>% 
  pivot_longer(cols = 1:3,values_to = "CIE.10") %>% 
  filter(CIE.10 != "") %>% 
  filter(!str_sub(CIE.10,1,3) %in% c("C82","C83","C84","C85","C96")) %>% 
  clasificar_cancer_sitio(CIE.10) %>% 
  mutate(CIE.10_SITIO = if_else(CIE.10 %in% c(cie_10_piel),"Piel",CIE.10_SITIO)) %>% 
  filter(Sexo == "Varón") %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  arrange(-n) %>% 
  head(20) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = 1.1)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  tidytext::scale_y_reordered(position = "right") +
  scale_x_reverse(limits = c(0,15),breaks = c(0,5,10,15))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank()) 

freq10_mujer <- casos_hodgkin_mas_uno %>% 
  select(Cancer_min, Cancer_medio, Cancer_max,Sexo) %>% 
  pivot_longer(cols = 1:3,values_to = "CIE.10") %>% 
  filter(CIE.10 != "") %>% 
  filter(!str_sub(CIE.10,1,3) %in% c("C82","C83","C84","C85","C96")) %>% 
  clasificar_cancer_sitio(CIE.10) %>% 
  mutate(CIE.10_SITIO = if_else(CIE.10 %in% c(cie_10_piel),"Piel",CIE.10_SITIO)) %>% 
  filter(Sexo == "Mujer") %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  arrange(-n) %>% 
  head(20) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = -.2)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  scale_x_continuous(limits = c(0,15),breaks = c(0,5,10,15))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank()) 

plot_grid(freq10_mujer,freq10_varon)
  
#### 2.6.2.2 Cancer mas frecuente en general con cancer de hodgkin primero ----

freq10_varon <- casos_hodgkin_mas_uno %>% 
  filter(Hodgkin_cie_min == "Hodgkin") %>% 
  mutate(Cancer_max_2 = if_else(is.na(Hodgkin_cie_medio),Cancer_max,
                                if_else(Hodgkin_cie_medio == "Otro",
                                        Cancer_medio,Cancer_max))) %>% 
  clasificar_cancer_sitio(Cancer_max_2) %>% 
  mutate(CIE.10_SITIO = Cancer_max_2_SITIO) %>% 
  mutate(CIE.10_SITIO = if_else(Cancer_max_2 %in% c(cie_10_piel),"Piel",CIE.10_SITIO)) %>% 
  filter(Sexo == "Varón") %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  arrange(-n) %>% 
  head(20) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = 1.1)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  tidytext::scale_y_reordered(position = "right") +
  scale_x_reverse(limits = c(0,15),breaks = c(0,5,10,15))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank()) 

freq10_mujer <- casos_hodgkin_mas_uno %>% 
  filter(Hodgkin_cie_min == "Hodgkin") %>% 
  mutate(Cancer_max_2 = if_else(is.na(Hodgkin_cie_medio),Cancer_max,
                                if_else(Hodgkin_cie_medio == "Otro",
                                        Cancer_medio,Cancer_max))) %>% 
  clasificar_cancer_sitio(Cancer_max_2) %>% 
  mutate(CIE.10_SITIO = Cancer_max_2_SITIO) %>% 
  mutate(CIE.10_SITIO = if_else(Cancer_max_2 %in% c(cie_10_piel),"Piel",CIE.10_SITIO)) %>% 
  filter(Sexo == "Mujer") %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  arrange(-n) %>% 
  head(20) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = -.2)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  scale_x_continuous(limits = c(0,15),breaks = c(0,5,10,15))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank()) 

plot_grid(freq10_mujer,freq10_varon)


#### 2.6.2.2 Cancer mas frecuente en general con cancer de hodgkin segundo/tercero ----

freq10_varon <- casos_hodgkin_mas_uno %>% 
  filter(Hodgkin_cie_min == "Otro") %>% 
  clasificar_cancer_sitio(Cancer_min) %>% 
  mutate(CIE.10_SITIO = Cancer_min_SITIO) %>% 
  mutate(CIE.10_SITIO = if_else(Cancer_min %in% c(cie_10_piel),"Piel",CIE.10_SITIO)) %>% 
  filter(Sexo == "Varón") %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  arrange(-n) %>% 
  head(20) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = 1.1)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  tidytext::scale_y_reordered(position = "right") +
  scale_x_reverse(limits = c(0,15),breaks = c(0,5,10,15))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank()) 

freq10_mujer <- casos_hodgkin_mas_uno %>% 
  filter(Hodgkin_cie_min == "Otro") %>% 
  clasificar_cancer_sitio(Cancer_min) %>% 
  mutate(CIE.10_SITIO = Cancer_min_SITIO) %>% 
  mutate(CIE.10_SITIO = if_else(Cancer_min %in% c(cie_10_piel),"Piel",CIE.10_SITIO)) %>% 
  filter(Sexo == "Mujer") %>% 
  count(CIE.10_SITIO, Sexo) %>% 
  arrange(-n) %>% 
  head(20) %>% 
  ggplot(aes(y = reorder_within(CIE.10_SITIO, n, Sexo), x = n)) +
  geom_bar(aes(fill = CIE.10_SITIO), stat = "identity") +
  geom_text(aes(label = n),hjust = -.2)+
  facet_wrap(~Sexo) +
  scale_y_reordered() +
  scale_x_continuous(limits = c(0,15),breaks = c(0,5,10,15))+
  scale_fill_manual(name = "", values = paleta_colores)+
  theme(legend.position = "none",
        axis.title = element_blank()) 

plot_grid(freq10_mujer,freq10_varon)

#### 2.6.2.4 Morfologia hodgkin piel ----

base_GP_1 |> 
  filter(CIE.10_SITIO == "Linfoma no Hodgkin") %>%  
  #filter(Codigo %in% c(cod_piel)) %>% 
  count(Morfología)

base_GP_1 |> 
  filter(CIE.10_SITIO == "Linfoma no Hodgkin") %>% 
  #between(Morfología, 9670, 9729))
  #filter(Codigo %in% c(cod_piel)) %>% 
  mutate(Morfo = case_when(
    between(Morfología, 9667, 9699) ~ "Células B maduras",
    between(Morfología, 9670, 9719) ~ "Células T maduras y NK",
    between(Morfología, 9720, 9729) ~ "Linfoblástico de celulas precursoras", 
    between(Morfología, 9730, 9739) ~ "Células plasmáticas", 
    between(Morfología, 9740, 9749) ~ "Mastocitos",
    between(Morfología, 9750, 9759) ~ "Histiocitos y células linfoides accesorias",
    .default = "Otro"
  )) |> 
  summarise(frecuencia = n(),
            media = round(mean(Edad)),
            .by = c(Morfo)) |>
  mutate(prop = round(frecuencia/sum(frecuencia)*100,1)) |> 
  #filter(!is.na(Morfo)) |> 
  arrange(desc(frecuencia)) |> 
  #slice_head(n = 3) |> 
  mutate(Morfo = fct_reorder(.f = Morfo, .x = frecuencia),
         Etiqueta = paste0(prop,"% - (",media," años)")) |> 
  ggplot(aes(x = Morfo, y = frecuencia, fill = Morfo)) +
  geom_bar(stat = "identity", width=.4) +
  geom_text(aes(label = Etiqueta), size.unit = "pt", size = 8, hjust = -0.1, show.legend = F) +
  #scale_fill_manual(values = c("#e38c83", "#e36254", "#df3d2b")) +
  scale_y_continuous(expand = expansion(mult = c(0, .6)), 
                     breaks = function(x) pretty(seq(0, x[2], length.out = 6)),
                     name = "Frecuencia") +
  coord_flip() +
  xlab("") +
  #labs(title = "No Hodgkin",
  #     subtitle = "3 morfologías más frecuentes") +
  theme_light() + 
  theme(legend.position = "none",
        axis.title = element_text(size = 9),
        axis.text.y = element_text(size = 12))
  
#### 2.6.2.5 Localizaciones hodgkin piel ----

base_GP_1 |> 
  filter(CIE.10_SITIO == "Linfoma no Hodgkin") %>% 
  merge(ss,
        by.x = c("CIE.10_2_letras","Topografía"),
        by.y = c("CIE.10.codigo","Topografía")) %>% 
  # mutate(Morfo = case_when(
  #   str_detect(as.character(Morfología), "^96[56]") ~ "Hodgkin", 
  #   between(Morfología, 9670, 9729) ~ "No Hodgkin")) |> 
  mutate(Morfo = "No Hodgkin",
         `Topografía (desc)` = Topografía..desc.) %>% 
  summarise(frecuencia = n(),
            media = round(mean(Edad)),
            .by = c(`Topografía (desc)`, Morfo)) |>
  mutate(prop = round(frecuencia/sum(frecuencia)*100,1),
         `Topografía (desc)` = if_else(`Topografía (desc)` == "C77.0 Gangl. linfaticos de la cabeza, cara y c", 
                                       "C77.0 G.linfaticos cabeza y cuello", 
                                       `Topografía (desc)`)) |> 
  filter(`Topografía (desc)` != "C77.9 Gangl. linfatico, SAI", !is.na(Morfo)) |> 
  arrange(desc(frecuencia)) |> 
  slice_head(n = 3) |> 
  mutate(Topo_Morfo = paste0(`Topografía (desc)`, "-(", Morfo, ")"),
         Topo_Morfo = fct_reorder(.f = Topo_Morfo, .x = frecuencia),
         Etiqueta = paste0(prop,"% - (",media," años)")) |> 
  ggplot(aes(x = Topo_Morfo, y = frecuencia, fill = Topo_Morfo)) +
  geom_bar(stat = "identity", width=.4) +
  geom_text(aes(label = Etiqueta), size.unit = "pt", size = 8, hjust = -0.1, show.legend = F) +
  scale_fill_manual(values = c("#e38c83", "#e36254", "#df3d2b")) +
  scale_y_continuous(expand = expansion(mult = c(0, .9)), 
                     breaks = function(x) pretty(seq(0, x[2], length.out = 6)),
                     name = "Frecuencia") +
  coord_flip() +
  xlab("") +
  #labs(title = "3 localizaciones más frecuentes") +
  theme_light() + 
  theme(legend.position = "none",
        axis.title = element_text(size = 9),
        axis.text.y = element_text(size = 12))

### ___FIN______ ----------

# Otros -----

cuenta <- casos_piel_mas_otro_distinto %>% 
  filter(Piel_cie_min == "Piel") %>% 
  mutate(Cancer_max_2 = if_else(is.na(Piel_cie_medio),Cancer_max,
                                if_else(Piel_cie_medio == "Otro",
                                        Cancer_medio,Cancer_max))) %>% 
  clasificar_cancer_sitio(Cancer_max) %>% 
  clasificar_cancer_sitio(Cancer_min) %>% 
  #clasificar_cancer_sitio(Cancer_medio) %>% 
  count(Piel_cie_min,Cancer_max_SITIO) %>% 
  mutate(porcentaje = n*100/sum(n)) %>% 
  merge(count(base_GP_1,CIE.10_SITIO) %>% 
          mutate(n_total = n,
                 proporcion_total = n_total*100/sum(n_total)) %>% 
          select(CIE.10_SITIO,n_total,proporcion_total),
        by.x = "Cancer_max_SITIO",
        by.y = "CIE.10_SITIO",
        all.x = T)

casos_piel_mas_otro_distinto %>% 
  filter(Piel_cie_min == "Piel") %>% 
  mutate(Cancer_max = if_else(Piel_cie_medio == "Otro",Cancer_medio,Cancer_max)) %>% 
  clasificar_cancer_sitio(Cancer_max) %>% 
  clasificar_cancer_sitio(Cancer_min) %>% 
  #clasificar_cancer_sitio(Cancer_medio) %>% 
  count(Piel_cie_min,Cancer_max_SITIO) %>% 
  ggplot(aes(axis1 = Piel_cie_min, axis2 = Cancer_max_SITIO, y = n)) +
  geom_alluvium(aes(fill = Cancer_max_SITIO)) +
  geom_stratum() +
  geom_text(stat = "stratum",
            aes(label = after_stat(stratum))) +
  scale_x_discrete(limits = c("Encuesta", "Respuesta"),
                   expand = c(0.05, 0.25)) +
  theme_void()+
  theme(legend.position = "none")

casos_piel_mas_otro_distinto %>% 
  filter(Piel_cie_min == "Piel") %>% 
  mutate(Cancer_max_2 = if_else(is.na(Piel_cie_medio),Cancer_max,
                                if_else(Piel_cie_medio == "Otro",
                                        Cancer_medio,Cancer_max))) %>% 
  clasificar_cancer_sitio(Cancer_max) %>% 
  clasificar_cancer_sitio(Cancer_min) %>% 
  count(Cancer_max_SITIO,Sexo) %>% 
  ggplot(aes(x = forcats::fct_reorder(Cancer_max_SITIO, -n), y = n))+
  geom_bar(aes(fill = Cancer_max_SITIO),stat = "identity") +
  facet_wrap(~Sexo, scales = "free_x")+
  #theme_void()+
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))




#_______________ FIN ______________________------ ################


casos_piel_mas_otro_distinto %>% 
  filter(mas_un_cancer == 2) %>% 
  #filter(Fecha_min != Fecha_max) %>% 
  count(Piel_cie_min)

casos_piel_mas_otro_distinto %>% 
  #filter(Fecha_min != Fecha_max) %>% 
  filter(mas_un_cancer == 2) %>% 
  count(Piel_cie_max)

s <- casos_piel_mas_otro_distinto %>% 
  filter(mas_un_cancer == 2) %>% 
  #filter(Fecha_min != Fecha_max) %>% 
  filter(Piel_cie_min == "Piel") %>% 
  count(stringr::str_sub(Cancer_max,1,3))


a <- base_piel %>% 
  filter(Piel_piel == "PielPiel") %>% 
  filter(mas_un_cancer == 2) %>% 
  filter(!duplicated(Codigo))

writexl::write_xlsx(a[,1:16],"./dos_cancer_piel.xlsx")




casos_piel_mas_otro_distinto <- casos_piel_mas_otro_distinto %>% 
  mutate(SITIO = case_when(
    CIE.10_2_letras == "C00" ~ "Labio",
    CIE.10_2_letras == "C01" ~ "Lengua",
    CIE.10_2_letras == "C02" ~ "Lengua",
    CIE.10_2_letras == "C03" ~ "Boca",
    CIE.10_2_letras == "C04" ~ "Boca",
    CIE.10_2_letras == "C05" ~ "Boca",
    CIE.10_2_letras == "C06" ~ "Boca",
    CIE.10_2_letras == "C07" ~ "Glándulas salivales",
    CIE.10_2_letras == "C08" ~ "Glándulas salivales",
    CIE.10_2_letras == "C09" ~ "Amígdala",
    CIE.10_2_letras == "C10" ~ "Otros órganos orofaríngeos",
    CIE.10_2_letras == "C11" ~ "Nasofaringe",
    CIE.10_2_letras == "C12" ~ "Hipofaringe",
    CIE.10_2_letras == "C13" ~ "Hipofaringe",
    CIE.10_2_letras == "C14" ~ "Faringe no especificada",
    CIE.10_2_letras == "C15" ~ "Esófago",
    CIE.10_2_letras == "C16" ~ "Estómago",
    CIE.10_2_letras == "C17" ~ "Intestino delgado",
    CIE.10_2_letras == "C18" ~ "Colon",
    CIE.10_2_letras == "C19" ~ "Recto",
    CIE.10_2_letras == "C20" ~ "Recto",
    CIE.10_2_letras == "C21" ~ "Ano",
    CIE.10_2_letras == "C22" ~ "Hígado",
    CIE.10_2_letras == "C23" ~ "Vesícula biliar, etc.",
    CIE.10_2_letras == "C24" ~ "Vesícula biliar, etc.",
    CIE.10_2_letras == "C25" ~ "Páncreas",
    CIE.10_2_letras == "C30" ~ "Nariz, senos paranasales, etc.",
    CIE.10_2_letras == "C31" ~ "Nariz, senos paranasales, etc.",
    CIE.10_2_letras == "C32" ~ "Laringe",
    CIE.10_2_letras == "C33" ~ "Tráquea, bronquios y pulmón",
    CIE.10_2_letras == "C34" ~ "Tráquea, bronquios y pulmón",
    CIE.10_2_letras == "C37" ~ "Otros órganos torácicos",
    CIE.10_2_letras == "C38" ~ "Otros órganos torácicos",
    CIE.10_2_letras == "C40" ~ "Hueso",
    CIE.10_2_letras == "C41" ~ "Hueso",
    CIE.10_2_letras == "C43" ~ "Melanoma cutáneo",
    CIE.10_2_letras == "C44" ~ "Otros de piel",
    CIE.10_2_letras == "C45" ~ "Mesotelioma",
    CIE.10_2_letras == "C46" ~ "Sarcoma de Kaposi",
    CIE.10_2_letras == "C47" ~ "Tejido conectivo y blando",
    CIE.10_2_letras == "C49" ~ "Tejido conectivo y blando",
    CIE.10_2_letras == "C50" ~ "Mama",
    CIE.10_2_letras == "C51" ~ "Vulva",
    CIE.10_2_letras == "C52" ~ "Vagina",
    CIE.10_2_letras == "C53" ~ "Cérvix uterino",
    CIE.10_2_letras == "C54" ~ "Cuerpo uterino",
    CIE.10_2_letras == "C55" ~ "Útero no especificado",
    CIE.10_2_letras == "C56" ~ "Ovario",
    CIE.10_2_letras == "C57" ~ "Otros órganos genitales femeninos",
    CIE.10_2_letras == "C58" ~ "Placenta",
    CIE.10_2_letras == "C60" ~ "Pene",
    CIE.10_2_letras == "C61" ~ "Próstata",
    CIE.10_2_letras == "C62" ~ "Testículo",
    CIE.10_2_letras == "C63" ~ "Otros órganos genitales masculinos",
    CIE.10_2_letras == "C64" ~ "Riñón",
    CIE.10_2_letras == "C65" ~ "Pelvis renal",
    CIE.10_2_letras == "C66" ~ "Uréter",
    CIE.10_2_letras == "C67" ~ "Vejiga",
    CIE.10_2_letras == "D090" ~ "Vejiga",
    CIE.10_2_letras == "C68" ~ "Otros órganos urinarios",
    CIE.10_2_letras == "C69" ~ "Ojo",
    CIE.10_2_letras == "C70" ~ "Cerebro, sistema nervioso",
    CIE.10_2_letras == "C71" ~ "Cerebro, sistema nervioso",
    CIE.10_2_letras == "C72" ~ "Cerebro, sistema nervioso",
    CIE.10_2_letras == "C73" ~ "Tiroides",
    CIE.10_2_letras == "C74" ~ "Glándula suprarrenal",
    CIE.10_2_letras == "C75" ~ "Otros órganos endocrinos",
    CIE.10_2_letras == "C80" ~ "Sin especificar",
    CIE.10_2_letras == "C81" ~ "Enfermedad de Hodgkin",
    CIE.10_2_letras == "C82" ~ "Linfoma no Hodgkin",
    CIE.10_2_letras == "C83" ~ "Linfoma no Hodgkin",
    CIE.10_2_letras == "C84" ~ "Linfoma no Hodgkin",
    CIE.10_2_letras == "C85" ~ "Linfoma no Hodgkin",
    CIE.10_2_letras == "C96" ~ "Linfoma no Hodgkin",
    CIE.10_2_letras == "C88" ~ "Enfermedades inmunoproliferativas",
    CIE.10_2_letras == "C90" ~ "Mieloma múltiple",
    CIE.10_2_letras == "C91" ~ "Leucemia linfoide",
    CIE.10_2_letras == "C92" ~ "Leucemia mieloide",
    CIE.10_2_letras == "C93" ~ "Leucemia mieloide",
    CIE.10_2_letras == "C94" ~ "Leucemia mieloide",
    CIE.10_2_letras == "C95" ~ "Leucemia no especificada",
    CIE.10_2_letras == "D45" ~ "Trastornos mieloproliferativos",
    CIE.10_2_letras == "D47" ~ "Trastornos mieloproliferativos",
    CIE.10_2_letras == "D46" ~ "Síndromes mielodisplásicos",
    CIE.10 == "D090" ~ "Vejiga",
    .default = NA))
    
  
a <- casos_piel_mas_otro_distinto %>% 
  filter(Piel_cie_min == "Piel") %>% 
  mutate(
    CIE.10_2_letras = stringr::str_sub(Cancer_max,1,3),
    Cancer_max_SITIO = case_when(
    CIE.10_2_letras == "C00" ~ "Labio",
    CIE.10_2_letras == "C01" ~ "Lengua",
    CIE.10_2_letras == "C02" ~ "Lengua",
    CIE.10_2_letras == "C03" ~ "Boca",
    CIE.10_2_letras == "C04" ~ "Boca",
    CIE.10_2_letras == "C05" ~ "Boca",
    CIE.10_2_letras == "C06" ~ "Boca",
    CIE.10_2_letras == "C07" ~ "Glándulas salivales",
    CIE.10_2_letras == "C08" ~ "Glándulas salivales",
    CIE.10_2_letras == "C09" ~ "Amígdala",
    CIE.10_2_letras == "C10" ~ "Otros órganos orofaríngeos",
    CIE.10_2_letras == "C11" ~ "Nasofaringe",
    CIE.10_2_letras == "C12" ~ "Hipofaringe",
    CIE.10_2_letras == "C13" ~ "Hipofaringe",
    CIE.10_2_letras == "C14" ~ "Faringe no especificada",
    CIE.10_2_letras == "C15" ~ "Esófago",
    CIE.10_2_letras == "C16" ~ "Estómago",
    CIE.10_2_letras == "C17" ~ "Intestino delgado",
    CIE.10_2_letras == "C18" ~ "Colon",
    CIE.10_2_letras == "C19" ~ "Recto",
    CIE.10_2_letras == "C20" ~ "Recto",
    CIE.10_2_letras == "C21" ~ "Ano",
    CIE.10_2_letras == "C22" ~ "Hígado",
    CIE.10_2_letras == "C23" ~ "Vesícula biliar, etc.",
    CIE.10_2_letras == "C24" ~ "Vesícula biliar, etc.",
    CIE.10_2_letras == "C25" ~ "Páncreas",
    CIE.10_2_letras == "C30" ~ "Nariz, senos paranasales, etc.",
    CIE.10_2_letras == "C31" ~ "Nariz, senos paranasales, etc.",
    CIE.10_2_letras == "C32" ~ "Laringe",
    CIE.10_2_letras == "C33" ~ "Tráquea, bronquios y pulmón",
    CIE.10_2_letras == "C34" ~ "Tráquea, bronquios y pulmón",
    CIE.10_2_letras == "C37" ~ "Otros órganos torácicos",
    CIE.10_2_letras == "C38" ~ "Otros órganos torácicos",
    CIE.10_2_letras == "C40" ~ "Hueso",
    CIE.10_2_letras == "C41" ~ "Hueso",
    CIE.10_2_letras == "C43" ~ "Melanoma cutáneo",
    CIE.10_2_letras == "C44" ~ "Otros de piel",
    CIE.10_2_letras == "C45" ~ "Mesotelioma",
    CIE.10_2_letras == "C46" ~ "Sarcoma de Kaposi",
    CIE.10_2_letras == "C47" ~ "Tejido conectivo y blando",
    CIE.10_2_letras == "C49" ~ "Tejido conectivo y blando",
    CIE.10_2_letras == "C50" ~ "Mama",
    CIE.10_2_letras == "C51" ~ "Vulva",
    CIE.10_2_letras == "C52" ~ "Vagina",
    CIE.10_2_letras == "C53" ~ "Cérvix uterino",
    CIE.10_2_letras == "C54" ~ "Cuerpo uterino",
    CIE.10_2_letras == "C55" ~ "Útero no especificado",
    CIE.10_2_letras == "C56" ~ "Ovario",
    CIE.10_2_letras == "C57" ~ "Otros órganos genitales femeninos",
    CIE.10_2_letras == "C58" ~ "Placenta",
    CIE.10_2_letras == "C60" ~ "Pene",
    CIE.10_2_letras == "C61" ~ "Próstata",
    CIE.10_2_letras == "C62" ~ "Testículo",
    CIE.10_2_letras == "C63" ~ "Otros órganos genitales masculinos",
    CIE.10_2_letras == "C64" ~ "Riñón",
    CIE.10_2_letras == "C65" ~ "Pelvis renal",
    CIE.10_2_letras == "C66" ~ "Uréter",
    CIE.10_2_letras == "C67" ~ "Vejiga",
    CIE.10_2_letras == "D090" ~ "Vejiga",
    CIE.10_2_letras == "C68" ~ "Otros órganos urinarios",
    CIE.10_2_letras == "C69" ~ "Ojo",
    CIE.10_2_letras == "C70" ~ "Cerebro, sistema nervioso",
    CIE.10_2_letras == "C71" ~ "Cerebro, sistema nervioso",
    CIE.10_2_letras == "C72" ~ "Cerebro, sistema nervioso",
    CIE.10_2_letras == "C73" ~ "Tiroides",
    CIE.10_2_letras == "C74" ~ "Glándula suprarrenal",
    CIE.10_2_letras == "C75" ~ "Otros órganos endocrinos",
    CIE.10_2_letras == "C80" ~ "Sitios no especificados",
    CIE.10_2_letras == "C81" ~ "Enfermedad de Hodgkin",
    CIE.10_2_letras == "C82" ~ "Linfoma no Hodgkin",
    CIE.10_2_letras == "C83" ~ "Linfoma no Hodgkin",
    CIE.10_2_letras == "C84" ~ "Linfoma no Hodgkin",
    CIE.10_2_letras == "C85" ~ "Linfoma no Hodgkin",
    CIE.10_2_letras == "C96" ~ "Linfoma no Hodgkin",
    CIE.10_2_letras == "C88" ~ "Enfermedades inmunoproliferativas",
    CIE.10_2_letras == "C90" ~ "Mieloma múltiple",
    CIE.10_2_letras == "C91" ~ "Leucemia linfoide",
    CIE.10_2_letras == "C92" ~ "Leucemia mieloide",
    CIE.10_2_letras == "C93" ~ "Leucemia mieloide",
    CIE.10_2_letras == "C94" ~ "Leucemia mieloide",
    CIE.10_2_letras == "C95" ~ "Leucemia no especificada",
    CIE.10_2_letras == "D45" ~ "Trastornos mieloproliferativos",
    CIE.10_2_letras == "D47" ~ "Trastornos mieloproliferativos",
    CIE.10_2_letras == "D46" ~ "Síndromes mielodisplásicos",
    Cancer_max == "D090" ~ "Vejiga",
    .default = NA)) %>% 
  count(Cancer_max_SITIO)


b <- casos_piel_mas_otro_distinto %>% 
  filter(Piel_cie_min == "Piel") %>% 
  clasificar_cancer_sitio(Cancer_max) %>% 
  clasificar_cancer_sitio(Cancer_min) %>% 
  count(Cancer_min_SITIO,Cancer_max_SITIO)

sort(cie_10_piel)





