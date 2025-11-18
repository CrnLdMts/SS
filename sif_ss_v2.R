# ABOUT SCRIPT ------------------------------------------------------------

# Nome: Sífilis São Sebastião - Análise Completa
# Objetivo: Processar dados de VDRL e Teste Rápido por unidade/região
# Autor: Carina Matos
# Data: 10/09/2025
# Contato: carinamatos.svs@gmail.com


# LIMPEZA DE AMBIENTE ------------------------------------------------------
rm(list = ls())
gc()

# CARREGAMENTO DE PACOTES --------------------------------------------------
pacman::p_load(
  rio, here, janitor, lubridate, epikit, scales,
  officer, flextable, gtsummary, apyramid, RColorBrewer,
  gghighlight, ggExtra, viridis, tsibble, tidyverse,
  readxl, writexl, stringi
)


# ETAPA 1: IMPORTAÇÃO DE DADOS ---------------------


cat("=== ETAPA 1: IMPORTAÇÃO DE DADOS ===\n")

downloads <- file.path(Sys.getenv("USERPROFILE"), "Downloads")

# Busca arquivo Excel mais recente na pasta Downloads
excel_files <- list.files(
  path = downloads,
  pattern = "\\.(xls|xlsx|xlsm)$",
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(excel_files) == 0) {
  stop("Nenhum arquivo Excel encontrado na pasta Downloads.")
}

# Seleciona o arquivo mais recente
file_info <- file.info(excel_files)
file_path <- rownames(file_info)[which.max(file_info$mtime)]
cat("Arquivo selecionado:", basename(file_path), "\n")

# Validação de existência
if (!file.exists(file_path)) {
  stop("Arquivo não encontrado. Verifique o caminho e nome do arquivo.")
}

# Importação (cabeçalho na linha 4)
dados <- read_excel(file_path, skip = 3)
cat("Arquivo importado. Total de registros:", nrow(dados), "\n")
cat("Colunas detectadas:\n")
print(names(dados))

# ETAPA 2: PADRONIZAÇÃO E EXTRAÇÃO DE EXAMES -------------------------------

cat("\n=== ETAPA 2: PADRONIZAÇÃO E EXTRAÇÃO ===\n")

dados <- dados %>%
  clean_names() %>%
  mutate(
    # Identificar tipo de exame
    item_exame_lower = str_to_lower(item_de_exame),
    recebimento_lower = str_to_lower(recebimento_setor),
    resultado_lower = str_to_lower(resultado),
    
    # Flag para Título VDRL
    is_titulo_vdrl = str_detect(item_exame_lower, "título vdrl|titulo vdrl") |
      str_detect(recebimento_lower, "título vdrl|titulo vdrl"),
    
    # Extração de Teste Rápido
    teste_rapido_raw = coalesce(resultado, recebimento_setor),
    teste_rapido = case_when(
      str_detect(resultado_lower, "reagente") & 
        !str_detect(resultado_lower, "não|nao|titulo|título") ~ "Reagente",
      str_detect(resultado_lower, "não reagente|nao reagente") ~ "Não reagente",
      str_detect(recebimento_lower, "reagente") & 
        !str_detect(recebimento_lower, "não|nao|titulo|título") ~ "Reagente",
      str_detect(recebimento_lower, "não reagente|nao reagente") ~ "Não reagente",
      TRUE ~ NA_character_
    ),
    
    # Extração de VDRL e Titulação
    vdrl_raw = coalesce(resultado, recebimento_setor),
    
    # Busca titulação quando é "Título VDRL"
    titulacao_detectada = case_when(
      is_titulo_vdrl & str_detect(resultado, "1[:/\\-][0-9]+") ~ str_extract(resultado, "1[:/\\-][0-9]+"),
      str_detect(vdrl_raw, "1[:/\\-][0-9]+") ~ str_extract(vdrl_raw, "1[:/\\-][0-9]+"),
      TRUE ~ NA_character_
    ),
    
    # Classificação VDRL
    vdrl = case_when(
      # VDRL com titulação
      !is.na(titulacao_detectada) ~ "Reagente",
      # VDRL reagente sem titulação
      str_detect(resultado_lower, "vdrl") & str_detect(resultado_lower, "reagente") &
        !str_detect(resultado_lower, "não|nao") ~ "Reagente",
      # VDRL não reagente
      str_detect(resultado_lower, "não reagente|nao reagente") ~ "Não reagente",
      str_detect(recebimento_lower, "não reagente|nao reagente") ~ "Não reagente",
      TRUE ~ NA_character_
    ),
    
    # Titulação separada
    titulacao = titulacao_detectada,
    
    # Detecção de anotações fora do padrão
    resultado_atipico = case_when(
      # Padrão: "Não reagente a partir..."
      str_detect(vdrl_raw, "(?i)não reagente a partir|nao reagente a partir") ~ "Descrição fora do padrão",
      # VDRL reagente sem titulação
      vdrl == "Reagente" & is.na(titulacao) ~ "VDRL sem titulação",
      # Titulação com separador diferente de ':'
      !is.na(titulacao) & str_detect(titulacao, "[/\\-]") ~ "Titulação fora do padrão",
      # Ausência de resultado claro
      is.na(vdrl) & is.na(teste_rapido) & !is.na(vdrl_raw) ~ "Resultado indefinido",
      TRUE ~ NA_character_
    )
  )

cat("Exames extraídos e padronizados.\n")


# ETAPA 3: AGRUPAMENTO POR PACIENTE ----------------------------------------

cat("\n=== ETAPA 3: AGRUPAMENTO POR PACIENTE ===\n")

colunas_candidatas <- c("pep", "amostra", "cns", "nome", "data_de_nascimento", 
                        "sexo", "endereco", "local_da_solicitacao", "cnes")
colunas_presentes <- intersect(colunas_candidatas, names(dados))

if (length(colunas_presentes) == 0) {
  stop("Nenhum identificador de paciente encontrado.")
}

cat("Identificadores utilizados:", paste(colunas_presentes, collapse = ", "), "\n")

resultado_pacientes <- dados %>%
  group_by(across(all_of(colunas_presentes))) %>%
  summarise(
    teste_rapido = first(na.omit(teste_rapido)),
    vdrl = first(na.omit(vdrl)),
    titulacao = first(na.omit(titulacao)),
    resultado_atipico = first(na.omit(resultado_atipico)),
    .groups = "drop"
  ) %>%
  mutate(
    # Remove vírgulas do CNS
    cns = if("cns" %in% names(.)) str_remove_all(cns, ",") else NA_character_
  )

cat("✓ Pacientes únicos identificados:", nrow(resultado_pacientes), "\n")

# Contagem de resultados fora do padrão
n_atipicos <- sum(!is.na(resultado_pacientes$resultado_atipico))
cat("Resultados fora do padrão detectados:", n_atipicos, "\n")


# ETAPA 4: NORMALIZAÇÃO DE UNIDADES -----------------------------------------
cat("\n=== ETAPA 4: NORMALIZAÇÃO DE UNIDADES ===\n")

normalize_ascii_upper <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  toupper(trimws(x))
}

dict_unidades_leste <- tribble(
  ~pattern,                                      ~unidade_sigla,                      ~cnes_oficial,
  "^UBS 1 SAO SEBASTIAO",                        "UBS 01 - São Sebastião",            "10790",
  "^UBS 8 CAVAS",                                "UBS 08 - Cavas de Baixo",           "7975295",
  "^UBS 9 RES.*DO BOSQUE",                       "UBS 09 - Residencial do Bosque",    "3742873",
  "^UBS SETOR TRADICIONAL",                      "UBS - Setor Tradicional",           "3254887",
  "^UBS 1 JARDINS MANGUEIRAL",                   "UBS 01 - Jardins Mangueiral",       "736260",
  "^UBS JOAO CANDIDO|^UBS JOÃO CANDIDO",         "UBS - João Candido",                "3286932",
  "^10790$",                                     "UBS 01 - São Sebastião",            "10790",
  "^7975295$",                                   "UBS 08 - Cavas de Baixo",           "7975295",
  "^3742873$",                                   "UBS 09 - Residencial do Bosque",    "3742873",
  "^3254887$",                                   "UBS - Setor Tradicional",           "3254887",
  "^736260$",                                    "UBS 01 - Jardins Mangueiral",       "736260",
  "^3286932$",                                   "UBS - João Candido",                "3286932"
)

map_unidade <- function(local, cnes_val) {
  local_norm <- normalize_ascii_upper(local)
  cnes_norm <- normalize_ascii_upper(cnes_val)
  
  for (i in 1:nrow(dict_unidades_leste)) {
    if (str_detect(local_norm, dict_unidades_leste$pattern[i])) {
      return(dict_unidades_leste$unidade_sigla[i])
    }
  }
  
  for (i in 1:nrow(dict_unidades_leste)) {
    if (str_detect(cnes_norm, dict_unidades_leste$pattern[i])) {
      return(dict_unidades_leste$unidade_sigla[i])
    }
  }
  
  return("Endereço Residencial / Outros")
}

pacientes_consolidados <- resultado_pacientes %>%
  rowwise() %>%
  mutate(unidade_sigla = map_unidade(local_da_solicitacao, cnes)) %>%
  ungroup()

cat("Unidades normalizadas:\n")
print(count(pacientes_consolidados, unidade_sigla, sort = TRUE))

# ETAPA 5: ANÁLISES E ESTATÍSTICAS ------------------------------------------
cat("\n=== ETAPA 5: ANÁLISES ESTATÍSTICAS ===\n")

resumo_vdrl <- pacientes_consolidados %>%
  count(vdrl, name = "n") %>%
  mutate(percentual = scales::percent(n / sum(n), accuracy = 0.1)) %>%
  arrange(desc(n))

cat("RESUMO VDRL:\n")
print(resumo_vdrl)

resumo_titulacao <- pacientes_consolidados %>%
  filter(!is.na(titulacao)) %>%
  count(titulacao, name = "n") %>%
  arrange(titulacao) %>%
  mutate(percentual = scales::percent(n / sum(n), accuracy = 0.1))

if (nrow(resumo_titulacao) > 0) {
  cat("\nRESUMO TITULAÇÕES:\n")
  print(resumo_titulacao)
}

resumo_tr <- pacientes_consolidados %>%
  filter(!is.na(teste_rapido)) %>%
  count(teste_rapido, name = "n") %>%
  mutate(percentual = scales::percent(n / sum(n), accuracy = 0.1))

if (nrow(resumo_tr) > 0) {
  cat("\nRESUMO TESTE RÁPIDO:\n")
  print(resumo_tr)
}

resumo_atipicos <- pacientes_consolidados %>%
  filter(!is.na(resultado_atipico)) %>%
  count(resultado_atipico, name = "n") %>%
  arrange(desc(n))

if (nrow(resumo_atipicos) > 0) {
  cat("\n⚠️  RESUMO RESULTADOS FORA DO PADRÃO:\n")
  print(resumo_atipicos)
}

resumo_unidade <- pacientes_consolidados %>%
  group_by(unidade_sigla) %>%
  summarise(
    total = n(),
    vdrl_reagente = sum(vdrl == "Reagente", na.rm = TRUE),
    tr_reagente = sum(teste_rapido == "Reagente", na.rm = TRUE),
    atipicos = sum(!is.na(resultado_atipico)),
    .groups = "drop"
  ) %>%
  arrange(desc(total))

cat("\nRESUMO POR UNIDADE:\n")
print(resumo_unidade)

# ETAPA 6: EXPORTAÇÃO EXCEL COM FORMATAÇÃO CONDICIONAL ---------------------

cat("\n=== ETAPA 6: EXPORTAÇÃO EXCEL ===\n")

# (Re)defina downloads imediato, caso esteja em bloco separado
downloads <- file.path(Sys.getenv("USERPROFILE"), "Downloads")
output_dir <- file.path(downloads, "Relatorios_Sifilis")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
data_arquivo <- format(Sys.Date(), "%Y%m%d")

output_file_xlsx <- file.path(output_dir, paste0("sifilis_consolidado_", data_arquivo, ".xlsx"))

# Exportação direta, tudo em uma única aba "Sheet1"
writexl::write_xlsx(pacientes_consolidados, path = output_file_xlsx)
cat("✓ Arquivo Excel consolidado salvo em uma aba:\n  ", output_file_xlsx, "\n")

# ETAPA 7: RELATÓRIOS DOCX POR UNIDADE -------------------------------------
cat("\n=== ETAPA 7: RELATÓRIOS DOCX POR UNIDADE ===\n")

unidades <- sort(unique(na.omit(pacientes_consolidados$unidade_sigla)))

for (unidade in unidades) {
  dados_unidade <- pacientes_consolidados %>% filter(unidade_sigla == unidade)
  
  tabela_unidade <- dados_unidade %>%
    select(
      `Paciente` = nome,
      `CNS` = cns,
      `VDRL` = vdrl,
      `Titulação` = titulacao,
      `TR` = teste_rapido,
      `Alerta` = resultado_atipico
    )
  
  total_pac <- nrow(dados_unidade)
  vdrl_reag <- sum(dados_unidade$vdrl == "Reagente", na.rm = TRUE)
  tr_reag <- sum(dados_unidade$teste_rapido == "Reagente", na.rm = TRUE)
  atipicos_un <- sum(!is.na(dados_unidade$resultado_atipico))
  
  ft <- flextable::flextable(tabela_unidade) %>%
    flextable::theme_booktabs() %>%
    flextable::fontsize(size = 9, part = "all") %>%
    flextable::font(fontname = "Arial", part = "all") %>%
    flextable::align(align = "left", part = "body") %>%
    flextable::align(align = "center", part = "header") %>%
    flextable::bold(part = "header") %>%
    flextable::bg(bg = "#4472C4", part = "header") %>%
    flextable::color(color = "white", part = "header")
  
  # Destacar linhas com resultado fora do padrão em vermelho
  if (atipicos_un > 0) {
    linhas_atipicas <- which(!is.na(tabela_unidade$Alerta))
    for (linha in linhas_atipicas) {
      ft <- flextable::bg(ft, i = linha, bg = "#FF0000", part = "body")
      ft <- flextable::color(ft, i = linha, color = "white", part = "body")
    }
  }
  
  ft <- flextable::autofit(ft)
  
  doc <- officer::read_docx() %>%
    officer::body_add_par(paste("Relatório de Sífilis -", unidade), style = "heading 1") %>%
    officer::body_add_par(paste("Gerado em:", format(Sys.time(), "%d/%m/%Y às %H:%M")), style = "Normal") %>%
    officer::body_add_par("", style = "Normal") %>%
    officer::body_add_par(paste("Total de pacientes:", total_pac), style = "Normal") %>%
    officer::body_add_par(paste("VDRL Reagentes:", vdrl_reag), style = "Normal") %>%
    officer::body_add_par(paste("Teste Rápido Reagentes:", tr_reag), style = "Normal") %>%
    officer::body_add_par(paste("⚠️  Resultados fora do padrão:", atipicos_un), style = "Normal") %>%
    officer::body_add_par("", style = "Normal") %>%
    flextable::body_add_flextable(ft)
  
  nome_arquivo <- str_replace_all(unidade, "[^A-Za-z0-9]", "_")
  docx_path <- file.path(output_dir, paste0("Relatorio_", nome_arquivo, "_", data_arquivo, ".docx"))
  
  print(doc, target = docx_path)
  cat("Relatório DOCX salvo:", basename(docx_path), "\n")
}

# ETAPA 8: RELATÓRIO FINAL GERAL (WORD) ------------------------------------
cat("\n=== ETAPA 8: RELATÓRIO FINAL GERAL ===\n")

# Preparar tabelas resumo
ft_vdrl <- flextable::flextable(resumo_vdrl) %>%
  flextable::theme_booktabs() %>%
  flextable::autofit()

ft_tr <- flextable::flextable(resumo_tr) %>%
  flextable::theme_booktabs() %>%
  flextable::autofit()

ft_unidade <- flextable::flextable(resumo_unidade) %>%
  flextable::theme_booktabs() %>%
  flextable::autofit()

ft_atipicos <- flextable::flextable(resumo_atipicos) %>%
  flextable::theme_booktabs() %>%
  flextable::bg(bg = "#FF0000", part = "header") %>%
  flextable::color(color = "white", part = "header") %>%
  flextable::autofit()

# Documento final
doc_final <- officer::read_docx() %>%
  officer::body_add_par("RELATÓRIO CONSOLIDADO - SÍFILIS", style = "heading 1") %>%
  officer::body_add_par(paste("Gerado em:", format(Sys.time(), "%d/%m/%Y às %H:%M")), style = "Normal") %>%
  officer::body_add_par("", style = "Normal") %>%
  officer::body_add_par("ESTATÍSTICAS GERAIS", style = "heading 2") %>%
  officer::body_add_par(paste("• Total de pacientes:", nrow(pacientes_consolidados)), style = "Normal") %>%
  officer::body_add_par(paste("• VDRL Reagentes:", sum(pacientes_consolidados$vdrl == "Reagente", na.rm = TRUE)), style = "Normal") %>%
  officer::body_add_par(paste("• Teste Rápido Reagentes:", sum(pacientes_consolidados$teste_rapido == "Reagente", na.rm = TRUE)), style = "Normal") %>%
  officer::body_add_par(paste("• Unidades atendidas:", n_distinct(pacientes_consolidados$unidade_sigla)), style = "Normal") %>%
  officer::body_add_par(paste("• ⚠️  Resultados fora do padrão:", n_atipicos), style = "Normal") %>%
  officer::body_add_par("", style = "Normal") %>%
  officer::body_add_par("RESUMO VDRL", style = "heading 2") %>%
  flextable::body_add_flextable(ft_vdrl) %>%
  officer::body_add_par("", style = "Normal") %>%
  officer::body_add_par("RESUMO TESTE RÁPIDO", style = "heading 2") %>%
  flextable::body_add_flextable(ft_tr) %>%
  officer::body_add_par("", style = "Normal") %>%
  officer::body_add_par("RESUMO POR UNIDADE", style = "heading 2") %>%
  flextable::body_add_flextable(ft_unidade) %>%
  officer::body_add_par("", style = "Normal") %>%
  officer::body_add_par("⚠️  RESULTADOS FORA DO PADRÃO DETECTADOS", style = "heading 2") %>%
  flextable::body_add_flextable(ft_atipicos)

docx_final_path <- file.path(output_dir, paste0("RELATORIO_FINAL_GERAL_", data_arquivo, ".docx"))
print(doc_final, target = docx_final_path)
cat("Relatório Final Geral salvo:\n  ", docx_final_path, "\n")

# ETAPA 9: MENSAGEM FINAL ---------------------------------------------------
cat("\n=== RELATÓRIO COMPLETO ===\n")
cat("ESTATÍSTICAS GERAIS:\n")
cat("  • Total de pacientes:", nrow(pacientes_consolidados), "\n")
cat("  • VDRL Reagentes:", sum(pacientes_consolidados$vdrl == "Reagente", na.rm = TRUE), "\n")
cat("  • Teste Rápido Reagentes:", sum(pacientes_consolidados$teste_rapido == "Reagente", na.rm = TRUE), "\n")
cat("  • Unidades atendidas:", n_distinct(pacientes_consolidados$unidade_sigla), "\n")
cat("  • Resultados Fora do padrão:", n_atipicos, "\n")

cat("\n✓✓✓ PROCESSAMENTO CONCLUÍDO COM SUCESSO! ✓✓✓\n")
cat("\nArquivos salvos em:\n  ", output_dir, "\n")

