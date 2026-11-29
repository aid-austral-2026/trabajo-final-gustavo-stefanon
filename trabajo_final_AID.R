library(tidyverse)

# Evita que R muestre los importes en notación científica
options(scipen = 999)

activo_total <- tibble(
  fecha = c("dic-23", "dic-24", "dic-25"),
  activo_nominal = c(
    97401297.249,
    209479733.228,
    303007517.677
  ),
  ipc = c(
    3533.1922,
    7694.0075,
    10121.3715
  )
)

activo_total

activo_total <- activo_total %>%
  mutate(
    coeficiente = 10121.3715 / ipc,
    activo_dic25 = activo_nominal * coeficiente
  )

activo_total

# Composición del activo

activos <- tibble(
  fecha = c("dic-23", "dic-24", "dic-25"),
  
  ipc = c(
    3533.1922,
    7694.0075,
    10121.3715
  ),
  
  activo_total = c(
    97401297.249,
    209479733.228,
    303007517.677
  ),
  
  disponibilidades = c(
    16660952.934,
    37269159.789,
    53255009.891
  ),
  
  titulos_publicos = c(
    22903428.449,
    63454560.961,
    78168208.956
  ),
  
  titulos_privados = c(
    944951.962,
    2355842.548,
    3408372.823
  ),
  
  prestamos = c(
    22690317.493,
    76216785.326,
    138286047.967
  ),
  
  previsiones = c(
    -1189877.614,
    -1958919.161,
    -7064892.863
  )
)

activos <- activos %>%
  mutate(
    coeficiente = 10121.3715 / ipc,
    
    # Agrupación de títulos públicos y privados
    titulos = titulos_publicos + titulos_privados,
    
    # Las previsiones ya tienen signo negativo
    prestamos_netos = prestamos + previsiones,
    
    # Partidas restantes del activo
    otros_activos = activo_total -
      disponibilidades -
      titulos -
      prestamos_netos
  ) %>%
  select(
    fecha,
    ipc,
    coeficiente,
    activo_total,
    disponibilidades,
    titulos,
    prestamos_netos,
    otros_activos
  )

activos

# Lectura de los archivos originales
library(readxl)

excel_sheets("InfBanc_Anexo.xlsx")

# Importación del Estado de Situación Financiera
# Moneda nacional y extranjera - Total del sistema financiero

datos_bcra_crudos <- read_excel(
  "InfBanc_Anexo.xlsx",
  sheet = "Estado de Sit. Financiera",
  range = "A4:GS17"
)

dim(datos_bcra_crudos)

View(datos_bcra_crudos)

# Selección de los tres cierres anuales

datos_bcra_diciembre <- datos_bcra_crudos %>%
  select(
    partida = 1,
    dic_2023 = 177,
    dic_2024 = 189,
    dic_2025 = 201
  )

datos_bcra_diciembre

# Limpieza y selección de las partidas del activo

datos_bcra_limpios <- datos_bcra_diciembre %>%
  filter(!is.na(partida)) %>%
  mutate(
    partida = str_squish(partida),
    partida = str_remove(partida, "[12]$")
  ) %>%
  filter(
    partida %in% c(
      "Activo",
      "Disponibilidades",
      "Títulos públicos",
      "Títulos privados",
      "Préstamos",
      "Previsiones por préstamos"
    )
  )

datos_bcra_limpios

# Reorganización de los rubros y cálculo de otros activos

activo_resumido <- datos_bcra_limpios %>%
  pivot_longer(
    cols = starts_with("dic_"),
    names_to = "fecha",
    values_to = "importe"
  ) %>%
  pivot_wider(
    names_from = partida,
    values_from = importe
  ) %>%
  mutate(
    `Otros activos` = Activo - (
      Disponibilidades +
        `Títulos públicos` +
        `Títulos privados` +
        Préstamos +
        `Previsiones por préstamos`
    )
  ) %>%
  select(
    fecha,
    Activo,
    Disponibilidades,
    `Títulos públicos`,
    `Títulos privados`,
    Préstamos,
    `Previsiones por préstamos`,
    `Otros activos`
  )

activo_resumido

View(activo_resumido)

activo_resumido %>%
  select(
    fecha,
    `Previsiones por préstamos`,
    `Otros activos`
  )

# Identificación de la hoja con los índices de precios

excel_sheets("26.10 sh_ipc_divisiones.xls")

# Importación inicial de la hoja del IPC

ipc_crudo <- read_excel(
  "26.10 sh_ipc_divisiones.xls",
  sheet = "Índices IPC Cobertura Nacional",
  col_names = FALSE
)

View(ipc_crudo)

# Extracción del IPC de diciembre de 2023, 2024 y 2025

ipc_diciembre <- tibble(
  fecha_excel = as.numeric(unlist(ipc_crudo[6, -1])),
  ipc = as.numeric(unlist(ipc_crudo[10, -1]))
) %>%
  mutate(
    fecha_completa = as.Date(
      fecha_excel,
      origin = "1899-12-30"
    )
  ) %>%
  filter(
    format(fecha_completa, "%m") == "12",
    format(fecha_completa, "%Y") %in% c("2023", "2024", "2025")
  ) %>%
  transmute(
    fecha = paste0("dic_", format(fecha_completa, "%Y")),
    ipc
  )

ipc_diciembre

# Reexpresión de los importes a moneda de diciembre de 2025

ipc_base <- ipc_diciembre %>%
  filter(fecha == "dic_2025") %>%
  pull(ipc)

activo_reexpresado <- activo_resumido %>%
  left_join(ipc_diciembre, by = "fecha") %>%
  mutate(
    coeficiente = ipc_base / ipc
  ) %>%
  pivot_longer(
    cols = Activo:`Otros activos`,
    names_to = "rubro",
    values_to = "importe_nominal"
  ) %>%
  mutate(
    importe_dic2025 = importe_nominal * coeficiente
  )

activo_reexpresado

# Comprobación del activo total reexpresado

activo_reexpresado %>%
  filter(rubro == "Activo") %>%
  select(
    fecha,
    ipc,
    coeficiente,
    importe_nominal,
    importe_dic2025
  )

# Variación real anual del activo total

evolucion_activo <- activo_reexpresado %>%
  filter(rubro == "Activo") %>%
  arrange(fecha) %>%
  mutate(
    variacion_real_pct =
      (importe_dic2025 / lag(importe_dic2025) - 1) * 100
  ) %>%
  select(
    fecha,
    importe_dic2025,
    variacion_real_pct
  )

evolucion_activo

# Variación real anual de cada rubro del activo

evolucion_rubros <- activo_reexpresado %>%
  filter(rubro != "Activo") %>%
  group_by(rubro) %>%
  arrange(fecha, .by_group = TRUE) %>%
  mutate(
    variacion_real_pct =
      (importe_dic2025 / lag(importe_dic2025) - 1) * 100
  ) %>%
  ungroup() %>%
  select(
    fecha,
    rubro,
    importe_dic2025,
    variacion_real_pct
  )

View(evolucion_rubros)

# Cobertura de previsiones sobre préstamos

cobertura_previsiones <- activo_resumido %>%
  transmute(
    fecha,
    prestamos = Préstamos,
    previsiones = `Previsiones por préstamos`,
    cobertura_pct =
      abs(previsiones) / prestamos * 100
  )

cobertura_previsiones

# Participación de cada rubro en el activo total

composicion_activo <- activo_reexpresado %>%
  group_by(fecha) %>%
  mutate(
    activo_total = importe_dic2025[rubro == "Activo"],
    participacion_pct =
      importe_dic2025 / activo_total * 100
  ) %>%
  ungroup() %>%
  filter(rubro != "Activo") %>%
  select(
    fecha,
    rubro,
    importe_dic2025,
    participacion_pct
  )

View(composicion_activo)

# Comprobación de las participaciones

composicion_activo %>%
  group_by(fecha) %>%
  summarise(
    total_participacion = sum(participacion_pct)
  )

# Identificación de todas las partidas del estado de situación financiera

estructura_bcra <- read_excel(
  "InfBanc_Anexo.xlsx",
  sheet = "Estado de Sit. Financiera",
  col_names = FALSE
)

View(estructura_bcra %>%
       select(1))

# Localización de pasivo y patrimonio neto

estructura_bcra %>%
  transmute(
    fila_excel = row_number(),
    partida = as.character(`...1`)
  ) %>%
  filter(
    str_detect(
      str_to_lower(partida),
      "pasivo|patrimonio|capital|reserva|resultado"
    )
  ) %>%
  View()

# Partidas del pasivo y patrimonio neto del total del sistema financiero

estructura_bcra %>%
  transmute(
    fila_excel = row_number(),
    partida = as.character(`...1`)
  ) %>%
  filter(
    fila_excel >= 29,
    fila_excel <= 46
  ) %>%
  View()

# Importes del pasivo y patrimonio neto en los tres cierres

pasivo_bcra_crudo <- estructura_bcra %>%
  slice(29:46) %>%
  select(
    partida = 1,
    dic_2023 = 177,
    dic_2024 = 189,
    dic_2025 = 201
  )

pasivo_bcra_crudo

# Selección de los principales rubros del pasivo y patrimonio neto

pasivo_resumido <- pasivo_bcra_crudo %>%
  mutate(
    partida = str_squish(partida)
  ) %>%
  filter(
    partida %in% c(
      "Pasivo",
      "Depósitos",
      "Otras obligaciones por intermediación financiera",
      "Obligaciones subordinadas",
      "Otros pasivos",
      "Patrimonio neto"
    )
  )

pasivo_resumido

# Controles de la estructura patrimonial

control_patrimonial <- pasivo_resumido %>%
  pivot_longer(
    cols = starts_with("dic_"),
    names_to = "fecha",
    values_to = "importe"
  ) %>%
  pivot_wider(
    names_from = partida,
    values_from = importe
  ) %>%
  mutate(
    suma_componentes_pasivo =
      Depósitos +
      `Otras obligaciones por intermediación financiera` +
      `Obligaciones subordinadas` +
      `Otros pasivos`,
    
    diferencia_pasivo =
      Pasivo - suma_componentes_pasivo,
    
    activo_calculado =
      Pasivo + `Patrimonio neto`
  ) %>%
  left_join(
    activo_resumido %>%
      select(fecha, Activo),
    by = "fecha"
  ) %>%
  mutate(
    diferencia_patrimonial =
      Activo - activo_calculado
  )

control_patrimonial

# Visualización de las diferencias de control

control_patrimonial %>%
  select(
    fecha,
    diferencia_pasivo,
    diferencia_patrimonial
  )

# Reexpresión del pasivo y patrimonio neto a moneda de diciembre de 2025

pasivo_reexpresado <- pasivo_resumido %>%
  pivot_longer(
    cols = starts_with("dic_"),
    names_to = "fecha",
    values_to = "importe_nominal"
  ) %>%
  left_join(
    ipc_diciembre,
    by = "fecha"
  ) %>%
  mutate(
    coeficiente = ipc_base / ipc,
    importe_dic2025 =
      importe_nominal * coeficiente
  )

pasivo_reexpresado

# Evolución real del pasivo y patrimonio neto

evolucion_pasivo <- pasivo_reexpresado %>%
  group_by(partida) %>%
  arrange(fecha, .by_group = TRUE) %>%
  mutate(
    variacion_real_pct =
      (importe_dic2025 / lag(importe_dic2025) - 1) * 100
  ) %>%
  ungroup() %>%
  select(
    fecha,
    partida,
    importe_dic2025,
    variacion_real_pct
  )

View(evolucion_pasivo)

# Variaciones reales anuales del pasivo y patrimonio neto

evolucion_pasivo %>%
  filter(fecha != "dic_2023") %>%
  mutate(
    variacion_real_pct =
      round(variacion_real_pct, 2)
  ) %>%
  select(
    partida,
    fecha,
    variacion_real_pct
  )

# Composición porcentual del pasivo

composicion_pasivo <- pasivo_reexpresado %>%
  group_by(fecha) %>%
  mutate(
    pasivo_total =
      importe_dic2025[partida == "Pasivo"],
    participacion_pct =
      importe_dic2025 / pasivo_total * 100
  ) %>%
  ungroup() %>%
  filter(
    partida %in% c(
      "Depósitos",
      "Otras obligaciones por intermediación financiera",
      "Obligaciones subordinadas",
      "Otros pasivos"
    )
  ) %>%
  select(
    fecha,
    partida,
    importe_dic2025,
    participacion_pct
  )

View(composicion_pasivo)

# Comprobación de la composición porcentual del pasivo

composicion_pasivo %>%
  group_by(fecha) %>%
  summarise(
    total_participacion =
      round(sum(participacion_pct), 2)
  )

# Composición del pasivo con porcentajes redondeados

composicion_pasivo %>%
  mutate(
    participacion_pct =
      round(participacion_pct, 2)
  ) %>%
  select(
    partida,
    fecha,
    participacion_pct
  )

# Estructura de financiamiento: pasivo y patrimonio neto sobre el activo

estructura_financiamiento <- control_patrimonial %>%
  transmute(
    fecha,
    activo = Activo,
    pasivo = Pasivo,
    patrimonio_neto = `Patrimonio neto`,
    pasivo_sobre_activo_pct =
      pasivo / activo * 100,
    patrimonio_sobre_activo_pct =
      patrimonio_neto / activo * 100
  )

estructura_financiamiento

# Relación entre pasivo y patrimonio neto

endeudamiento <- estructura_financiamiento %>%
  transmute(
    fecha,
    pasivo_sobre_patrimonio =
      pasivo / patrimonio_neto
  ) %>%
  mutate(
    pasivo_sobre_patrimonio =
      round(pasivo_sobre_patrimonio, 2)
  )

endeudamiento

# Datos para el gráfico patrimonial

grafico_patrimonial <- bind_rows(
  activo_reexpresado %>%
    filter(rubro == "Activo") %>%
    transmute(
      fecha,
      concepto = "Activo",
      importe_dic2025
    ),
  
  pasivo_reexpresado %>%
    filter(
      partida %in% c(
        "Pasivo",
        "Patrimonio neto"
      )
    ) %>%
    transmute(
      fecha,
      concepto = partida,
      importe_dic2025
    )
)

# Gráfico comparativo

ggplot(
  grafico_patrimonial,
  aes(
    x = fecha,
    y = importe_dic2025,
    fill = concepto
  )
) +
  geom_col(
    position = "dodge"
  ) +
  scale_y_continuous(
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ","
    )
  ) +
  labs(
    title = "Evolución de la estructura patrimonial",
    subtitle = "Importes expresados en moneda de diciembre de 2025",
    x = NULL,
    y = "Millones de pesos",
    fill = NULL,
    caption = "Fuente: elaboración propia sobre datos del BCRA e INDEC"
  ) +
  theme_minimal()

# Gráfico de composición porcentual del activo

ggplot(
  composicion_activo,
  aes(
    x = rubro,
    y = participacion_pct,
    fill = fecha
  )
) +
  geom_col(
    position = "dodge"
  ) +
  geom_hline(
    yintercept = 0,
    color = "black"
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(
      suffix = " %",
      decimal.mark = ","
    )
  ) +
  labs(
    title = "Composición del activo",
    subtitle = "Participación de cada rubro sobre el activo total",
    x = NULL,
    y = "Participación porcentual",
    fill = "Período",
    caption = "Fuente: elaboración propia sobre datos del BCRA e INDEC"
  ) +
  theme_minimal()

# Gráfico horizontal de composición porcentual del pasivo

ggplot(
  composicion_pasivo,
  aes(
    x = partida,
    y = participacion_pct,
    fill = fecha
  )
) +
  geom_col(
    position = "dodge"
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(
      suffix = " %",
      decimal.mark = ","
    )
  ) +
  labs(
    title = "Composición del pasivo",
    subtitle = "Participación de cada rubro sobre el pasivo total",
    x = NULL,
    y = "Participación porcentual",
    fill = "Período",
    caption = "Fuente: elaboración propia sobre datos del BCRA e INDEC"
  ) +
  theme_minimal()

# Gráfico de cobertura de previsiones sobre préstamos

cobertura_grafico <- cobertura_previsiones %>%
  mutate(
    fecha = factor(
      fecha,
      levels = c(
        "dic_2023",
        "dic_2024",
        "dic_2025"
      ),
      labels = c(
        "Dic-2023",
        "Dic-2024",
        "Dic-2025"
      )
    )
  )

ggplot(
  cobertura_grafico,
  aes(
    x = fecha,
    y = cobertura_pct
  )
) +
  geom_col(
    fill = "steelblue"
  ) +
  geom_text(
    aes(
      label = scales::number(
        cobertura_pct,
        accuracy = 0.01,
        decimal.mark = ",",
        suffix = " %"
      )
    ),
    vjust = -0.4
  ) +
  scale_y_continuous(
    labels = scales::label_number(
      suffix = " %",
      decimal.mark = ","
    ),
    expand = expansion(
      mult = c(0, 0.12)
    )
  ) +
  labs(
    title = "Cobertura de previsiones sobre préstamos",
    subtitle = "Previsiones en valor absoluto como porcentaje de los préstamos",
    x = NULL,
    y = "Cobertura",
    caption = "Fuente: elaboración propia sobre datos del BCRA"
  ) +
  theme_minimal()

# Variaciones reales del activo, pasivo y patrimonio neto

variaciones_totales <- bind_rows(
  evolucion_activo %>%
    filter(
      !is.na(variacion_real_pct)
    ) %>%
    transmute(
      fecha,
      concepto = "Activo",
      variacion_real_pct
    ),
  
  evolucion_pasivo %>%
    filter(
      partida %in% c(
        "Pasivo",
        "Patrimonio neto"
      ),
      !is.na(variacion_real_pct)
    ) %>%
    transmute(
      fecha,
      concepto = partida,
      variacion_real_pct
    )
) %>%
  mutate(
    fecha = factor(
      fecha,
      levels = c(
        "dic_2024",
        "dic_2025"
      ),
      labels = c(
        "2024 vs. 2023",
        "2025 vs. 2024"
      )
    )
  )

ggplot(
  variaciones_totales,
  aes(
    x = concepto,
    y = variacion_real_pct,
    fill = fecha
  )
) +
  geom_col(
    position = position_dodge(
      width = 0.9
    )
  ) +
  geom_hline(
    yintercept = 0,
    color = "black"
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(
      suffix = " %",
      decimal.mark = ","
    )
  ) +
  labs(
    title = "Variación real de la estructura patrimonial",
    subtitle = "Cambios interanuales en moneda de diciembre de 2025",
    x = NULL,
    y = "Variación real",
    fill = "Comparación",
    caption = "Fuente: elaboración propia sobre datos del BCRA e INDEC"
  ) +
  theme_minimal()

