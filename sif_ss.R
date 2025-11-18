# about script ------------------------------------------------------------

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


cat("\n", rep("=", 80), "\n")
cat("ETAPA 1: IMPORTAÇÃO DE DADOS\n")
cat(rep("=", 80), "\n\n")

# Buscar arquivo mais recente na pasta Downloads
downloads <- file.path(Sys.getenv("USERPROFILE"), "Downloads")
pattern <- "^RelDivep.*\\.(xlsm|xlsx|xls)$"

# Listar APENAS arquivos (não pastas) que correspondem ao padrão
files <- list.files(downloads, pattern = pattern, full.names = TRUE, ignore.case = TRUE)

# Filtrar arquivos temporários do Excel (~$)
files <- files[!startsWith(basename(files), "~$")]

# Garantir que são arquivos (não diretórios)
files <- files[file.info(files)$isdir == FALSE]

if (length(files) == 0) {
  cat("❌ Nenhum arquivo 'RelDivep' encontrado.\n")
  cat("Arquivos esperados: RelDivep*.xlsx, RelDivep*.xls, RelDivep*.xlsm\n")
  cat("Pasta verificada:", downloads, "\n\n")
  cat("Arquivos disponíveis em Downloads:\n")
  all_files <- list.files(downloads, full.names = FALSE)
  print(head(all_files[order(file.info(file.path(downloads, all_files))$mtime, decreasing = TRUE)], 10))
  stop("Processo interrompido. Verifique o nome do arquivo.")
}

latest <- files[which.max(file.info(files)$mtime)]
cat("✓ Arquivo identificado:", basename(latest), "\n")
cat("  Tamanho:", round(file.info(latest)$size / 1024, 1), "KB\n")
cat("  Modificado:", format(file.info(latest)$mtime, "%d/%m/%Y %H:%M"), "\n\n")

# Ler arquivo Excel
ext <- tolower(tools::file_ext(latest))
if (ext %in% c("xlsm", "xlsx", "xls")) {
  # Ler primeiras linhas para encontrar cabeçalho
  sif_raw <- readxl::read_excel(latest, col_names = FALSE, n_max = 20)
  
  # Encontrar linha com "PEP" (cabeçalho real)
  header_row <- NA
  for (i in 1:nrow(sif_raw)) {
    primeira_celula <- as.character(sif_raw[i, 1])
    if (!is.na(primeira_celula) && str_detect(primeira_celula, "(?i)^PEP$|^PEP\\s")) {
      header_row <- i
      break
    }
  }
  
  if (is.na(header_row)) {
    warning("Cabeçalho 'PEP' não encontrado. Usando linha 3 (padrão).")
    header_row <- 3
  }
  
  cat("✓ Cabeçalho identificado na linha:", header_row, "\n")
  
  # Ler dados
  sif_ss <- readxl::read_excel(latest, skip = header_row - 1, col_types = "text")
  
  # Se primeira linha ainda contém "PEP", usar como cabeçalho
  if (nrow(sif_ss) > 0 && !is.na(sif_ss[1,1]) && as.character(sif_ss[1,1]) == "PEP") {
    col_names <- as.character(sif_ss[1,])
    col_names <- janitor::make_clean_names(col_names)
    names(sif_ss) <- col_names
    sif_ss <- sif_ss[-1,]
  }
} else {
  sif_ss <- rio::import(latest)
}

cat("✓ Dados importados:", nrow(sif_ss), "linhas x", ncol(sif_ss), "colunas\n")


# ETAPA 2: PADRONIZAÇÃO E LIMPEZA-------------------------------------

cat("\n=== PADRONIZAÇÃO E LIMPEZA ===\n")

col_names_map <- c(
  "pep", "amostra", "data_coleta", "cns", "nome_paciente", 
  "data_nascimento", "sexo", "endereco", "local_solicitacao", 
  "cnes", "data_liberacao", "item_exame", "resultado", 
  "recebimento_setor"
)

n_cols <- min(length(names(sif_ss)), length(col_names_map))
names(sif_ss)[1:n_cols] <- col_names_map[1:n_cols]

sif_ss <- sif_ss %>%
  filter(!if_all(everything(), is.na)) %>%
  filter(is.na(pep) | !str_detect(pep, "^Exame:"))

cat("✓ Após limpeza:", nrow(sif_ss), "linhas\n")


# ETAPA 3: IDENTIFICAÇÃO E CLASSIFICAÇÃO DE EXAMES----------------------

cat("\n=== IDENTIFICAÇÃO DE EXAMES ===\n")

sif_ss <- sif_ss %>%
  mutate(
    tipo_exame = case_when(
      str_detect(tolower(item_exame), "vdrl") ~ "VDRL",
      str_detect(tolower(item_exame), "treponema.*pallidum.*ic|sifilis.*ic") ~ "Teste Rápido",
      str_detect(tolower(item_exame), "t[ií]tul") ~ "Titulação",
      TRUE ~ "Outro"
    )
  )

exames_sifilis <- sif_ss %>%
  filter(tipo_exame %in% c("VDRL", "Teste Rápido", "Titulação"))

cat("✓ Exames identificados:\n")
cat("  - VDRL:", sum(exames_sifilis$tipo_exame == "VDRL"), "\n")
cat("  - Teste Rápido:", sum(exames_sifilis$tipo_exame == "Teste Rápido"), "\n")
cat("  - Titulação:", sum(exames_sifilis$tipo_exame == "Titulação"), "\n")

## ETAPA 4: CONSOLIDAÇÃO POR PACIENTE (1 LINHA = 1 PACIENTE) -----------------------------------------------

cat("\n", rep("=", 80), "\n")
cat("ETAPA 4: CONSOLIDAÇÃO - 1 PACIENTE = 1 LINHA\n")
cat(rep("=", 80), "\n\n")

# Função auxiliar: converter data de forma segura
safe_as_date <- function(x) {
  suppressWarnings(lubridate::dmy(x)) %>% 
    coalesce(suppressWarnings(lubridate::as_date(x)))
}

# Função auxiliar VETORIZADA: extrair número da titulação (ex: "1:8" → 8)
parse_titer_num <- function(text) {
  # Substituir NA por string vazia
  text <- ifelse(is.na(text), "", as.character(text))
  
  # Extrair padrão: número:número ou número/número ou númeroxnúmero
  matches <- stringr::str_extract(text, "[0-9]+\\s*[:/x]\\s*[0-9]+")
  
  # Função interna para processar cada match
  extract_second_num <- function(m) {
    if (is.na(m)) return(NA_real_)
    partes <- stringr::str_split(m, "[:/x]")[[1]]
    if (length(partes) < 2) return(NA_real_)
    return(as.numeric(stringr::str_trim(partes[2])))
  }
  
  # Aplicar para cada elemento do vetor
  sapply(matches, extract_second_num)
}

# Preparar dados com datas e ID único de paciente
exames_sifilis2 <- exames_sifilis %>%
  mutate(
    data_coleta_dt = safe_as_date(data_coleta),
    data_liberacao_dt = safe_as_date(data_liberacao),
    data_exame = coalesce(data_liberacao_dt, data_coleta_dt),
    
    # Criar ID único: prioriza CNS, depois PEP, depois nome+nascimento
    paciente_id = coalesce(
      cns,
      pep,
      paste0(
        stringi::stri_trans_general(toupper(trimws(nome_paciente)), "Latin-ASCII"),
        "::",
        format(safe_as_date(data_nascimento), "%Y-%m-%d")
      )
    )
  )

# Processar VDRL e Titulação (consolidar por paciente)
vdrl_base <- exames_sifilis2 %>%
  filter(tipo_exame %in% c("VDRL", "Titulação")) %>%
  mutate(
    # Extrair titulação numérica (agora vetorizado)
    vdrl_tit_resultado = parse_titer_num(resultado),
    vdrl_tit_item = parse_titer_num(item_exame),
    vdrl_tit_num = coalesce(vdrl_tit_resultado, vdrl_tit_item),
    
    # Identificar se é reagente
    vdrl_flag_reag = case_when(
      str_detect(str_to_lower(resultado), "reag") ~ TRUE,
      !is.na(vdrl_tit_num) & vdrl_tit_num > 0 ~ TRUE,
      TRUE ~ FALSE
    ),
    
    # Classificar resultado
    vdrl_resultado = case_when(
      vdrl_flag_reag ~ "Reagente",
      str_detect(str_to_lower(resultado), "não.*reag|negat|nr") ~ "Não Reagente",
      str_detect(str_to_lower(resultado), "amos") ~ "Amostra Insuficiente",
      TRUE ~ resultado
    )
  ) %>%
  group_by(paciente_id) %>%
  # Manter resultado com maior titulação ou mais recente
  arrange(desc(coalesce(vdrl_tit_num, -Inf)), desc(data_exame)) %>%
  slice(1) %>%
  ungroup() %>%
  transmute(
    paciente_id,
    vdrl_resultado,
    vdrl_titulacao = if_else(
      !is.na(vdrl_tit_num), 
      paste0("1:", vdrl_tit_num), 
      NA_character_
    ),
    vdrl_data = data_exame
  )

# Processar Teste Rápido (1 por paciente)
tr_base <- exames_sifilis2 %>%
  filter(tipo_exame == "Teste Rápido") %>%
  mutate(
    tr_resultado = case_when(
      str_detect(str_to_lower(resultado), "posit|reag") ~ "Positivo",
      str_detect(str_to_lower(resultado), "negat|não.*reag") ~ "Negativo",
      TRUE ~ resultado
    )
  ) %>%
  group_by(paciente_id) %>%
  arrange(desc(data_exame)) %>%
  slice(1) %>%
  ungroup() %>%
  transmute(paciente_id, tr_resultado, tr_data = data_exame)

# Base única de pacientes (dados demográficos)
pacientes_base <- exames_sifilis2 %>%
  arrange(desc(data_exame)) %>%
  group_by(paciente_id) %>%
  slice(1) %>%
  ungroup() %>%
  select(paciente_id, pep, cns, nome_paciente, data_nascimento, 
         sexo, endereco, local_solicitacao, cnes) %>%
  distinct(paciente_id, .keep_all = TRUE)

# CONSOLIDAR TUDO: 1 linha por paciente
pacientes_consolidados <- pacientes_base %>%
  left_join(vdrl_base, by = "paciente_id") %>%
  left_join(tr_base, by = "paciente_id") %>%
  mutate(
    data_nascimento = safe_as_date(data_nascimento),
    idade = as.numeric(floor((Sys.Date() - as.Date(data_nascimento)) / 365.25)),
    
    faixa_etaria = case_when(
      idade < 15 ~ "< 15 anos",
      idade >= 15 & idade < 25 ~ "15-24 anos",
      idade >= 25 & idade < 35 ~ "25-34 anos",
      idade >= 35 & idade < 45 ~ "35-44 anos",
      idade >= 45 & idade < 60 ~ "45-59 anos",
      idade >= 60 ~ "60+ anos",
      TRUE ~ "Não informado"
    ),
    
    # Marcar datas discrepantes (nascimento depois da coleta)
    data_discrepante = if_else(
      !is.na(data_nascimento) & (
        (!is.na(vdrl_data) & data_nascimento >= vdrl_data) |
          (!is.na(tr_data) & data_nascimento >= tr_data)
      ),
      "CONFERIR", 
      NA_character_
    )
  )

cat("✓ Pacientes únicos após consolidação:", nrow(pacientes_consolidados), "\n")

# Alertar sobre datas discrepantes
n_discrepantes <- sum(!is.na(pacientes_consolidados$data_discrepante))
if (n_discrepantes > 0) {
  cat("⚠️  ATENÇÃO:", n_discrepantes, "casos com data de nascimento APÓS coleta!\n")
}

cat("✓ Pacientes únicos após consolidação:", n_distinct(pacientes_consolidados$cns), "\n")

# ETAPA 5: NORMALIZAÇÃO DE UNIDADES (REGIÃO LESTE - OFICIAL)-----------------------------------------

cat("\n=== NORMALIZAÇÃO DE UNIDADES ===\n")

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
  cnes_norm  <- normalize_ascii_upper(cnes_val)
  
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


pacientes_consolidados <- pacientes_consolidados %>%
  rowwise() %>%
  mutate(unidade_sigla = map_unidade(local_solicitacao, cnes)) %>%
  ungroup()

cat("✓ Unidades normalizadas:\n")
print(count(pacientes_consolidados, unidade_sigla, sort = TRUE))
# ETAPA 6: ANÁLISES E ESTATÍSTICAS---------------------------------------------------

cat("\n=== ANÁLISES ESTATÍSTICAS ===\n")

resumo_vdrl <- pacientes_consolidados %>%
  count(vdrl_resultado, name = "n") %>%
  mutate(percentual = scales::percent(n / sum(n), accuracy = 0.1)) %>%
  arrange(desc(n))

cat("RESUMO VDRL:\n")
print(resumo_vdrl)

resumo_titulacao <- pacientes_consolidados %>%
  filter(!is.na(vdrl_titulacao)) %>%
  count(vdrl_titulacao, name = "n") %>%
  arrange(vdrl_titulacao) %>%
  mutate(percentual = scales::percent(n / sum(n), accuracy = 0.1))

if (nrow(resumo_titulacao) > 0) {
  cat("\nRESUMO TITULAÇÕES:\n")
  print(resumo_titulacao)
}

resumo_tr <- pacientes_consolidados %>%
  filter(!is.na(tr_resultado)) %>%
  count(tr_resultado, name = "n") %>%
  mutate(percentual = scales::percent(n / sum(n), accuracy = 0.1))

if (nrow(resumo_tr) > 0) {
  cat("\nRESUMO TESTE RÁPIDO:\n")
  print(resumo_tr)
}

resumo_unidade <- pacientes_consolidados %>%
  group_by(unidade_sigla) %>%
  summarise(
    total = n(),
    vdrl_reagente = sum(vdrl_resultado == "Reagente", na.rm = TRUE),
    tr_positivo = sum(tr_resultado == "Positivo", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total))

cat("\nRESUMO POR UNIDADE:\n")
print(resumo_unidade)



# ETAPA 7: EXPORTAÇÃO DE RESULTADOS-----------------------------------------------------------------

cat("\n=== EXPORTAÇÃO ===\n")

output_dir <- file.path(downloads, "Relatorios_Sifilis")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
data_arquivo <- format(Sys.Date(), "%Y%m%d")

output_file <- file.path(output_dir, paste0("sifilis_consolidado_", data_arquivo, ".xlsx"))

writexl::write_xlsx(
  list(
    "Pacientes" = pacientes_consolidados %>%
      select(pep, cns, nome_paciente, data_nascimento, idade, faixa_etaria, sexo,
             endereco, unidade_sigla,
             vdrl_resultado, vdrl_titulacao, vdrl_data,
             tr_resultado, tr_data, data_discrepante),
    "Resumo_VDRL" = resumo_vdrl,
    "Titulacoes" = resumo_titulacao,
    "Resumo_TR" = resumo_tr,
    "Por_Unidade" = resumo_unidade
  ),
  path = output_file
)

cat("✓ Arquivo consolidado salvo:\n  ", output_file, "\n\n")


# ETAPA 8: RELATÓRIO POR UNIDADE---------------------------------------------------

cat("\n=== GERANDO RELATÓRIOS DOCX POR UNIDADE ===\n")

unidades <- sort(unique(na.omit(pacientes_consolidados$unidade_sigla)))

for (unidade in unidades) {
  dados_unidade <- pacientes_consolidados %>% filter(unidade_sigla == unidade)
  
  # Preparar dados
  tabela_unidade <- dados_unidade %>%
    mutate(
      `CNS/PEP` = coalesce(cns, pep),
      `Data VDRL` = format(vdrl_data, "%d/%m/%Y"),
      `Data TR` = format(tr_data, "%d/%m/%Y")
    ) %>%
    select(
      `Paciente` = nome_paciente,
      `CNS/PEP`,
      `VDRL` = vdrl_resultado,
      `Título` = vdrl_titulacao,
      `Data VDRL`,
      `TR` = tr_resultado,
      `Data TR`
    )
  
  # Estatísticas
  total_pac <- nrow(dados_unidade)
  vdrl_reag <- sum(dados_unidade$vdrl_resultado == "Reagente", na.rm = TRUE)
  tr_pos <- sum(dados_unidade$tr_resultado == "Positivo", na.rm = TRUE)
  
  # Flextable
  ft <- flextable::flextable(tabela_unidade) %>%
    flextable::theme_booktabs() %>%
    flextable::fontsize(size = 9, part = "all") %>%
    flextable::font(fontname = "Arial", part = "all") %>%
    flextable::align(align = "left", part = "body") %>%
    flextable::align(align = "center", part = "header") %>%
    flextable::bold(part = "header") %>%
    flextable::bg(bg = "#4472C4", part = "header") %>%
    flextable::color(color = "white", part = "header") %>%
    flextable::autofit()
  
  # Documento
  doc <- officer::read_docx() %>%
    officer::body_add_par(paste("Relatório de Sífilis -", unidade), style = "heading 1") %>%
    officer::body_add_par(paste("Gerado em:", format(Sys.time(), "%d/%m/%Y às %H:%M")), style = "Normal") %>%
    officer::body_add_par("", style = "Normal") %>%
    officer::body_add_par(paste("Total de pacientes:", total_pac), style = "Normal") %>%
    officer::body_add_par(paste("VDRL Reagentes:", vdrl_reag), style = "Normal") %>%
    officer::body_add_par(paste("Teste Rápido Positivos:", tr_pos), style = "Normal") %>%
    officer::body_add_par("", style = "Normal") %>%
    flextable::body_add_flextable(ft)
  
  nome_arquivo <- str_replace_all(unidade, "[^A-Za-z0-9]", "_")
  docx_path <- file.path(output_dir, paste0("Relatorio_", nome_arquivo, "_", data_arquivo, ".docx"))
  
  print(doc, target = docx_path)
  cat("✓ Relatório DOCX salvo:", docx_path, "\n")
}

# ETAPA 9: RELATÓRIO FINAL---------------------------------------------------

cat("\n=== RELATÓRIO FINAL ===\n")

cat("Período analisado:", 
    format(min(c(pacientes_consolidados$vdrl_data, pacientes_consolidados$tr_data), na.rm = TRUE), "%d/%m/%Y"), "a",
    format(max(c(pacientes_consolidados$vdrl_data, pacientes_consolidados$tr_data), na.rm = TRUE), "%d/%m/%Y"), "\n\n")

cat("ESTATÍSTICAS GERAIS:\n")
cat("  • Total de pacientes:", nrow(pacientes_consolidados), "\n")
cat("  • VDRL Reagentes:", sum(pacientes_consolidados$vdrl_resultado == "Reagente", na.rm = TRUE), "\n")
cat("  • Teste Rápido Positivos:", sum(pacientes_consolidados$tr_resultado == "Positivo", na.rm = TRUE), "\n")
cat("  • Unidades atendidas:", n_distinct(pacientes_consolidados$unidade_sigla), "\n")

n_discrepantes <- sum(!is.na(pacientes_consolidados$data_discrepante))
if (n_discrepantes > 0) {
  cat("\n⚠️  ALERTAS:\n")
  cat("  •", n_discrepantes, "casos com data discrepante (CONFERIR)\n")
}

cat("\n✓✓✓ PROCESSAMENTO CONCLUÍDO COM SUCESSO! ✓✓✓\n")
cat("\nArquivos salvos em:\n  ", output_dir, "\n")