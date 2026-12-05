###############################################################################
##
## The Data Center Workforce in Brazil:
## Occupational Composition, Wages, and Worker Retention, 2015–2024
##
## Reference:
## Stivali, M., Campos, A. G., & Kubota, L. C. (2026).
## A força de trabalho dos data centers no Brasil: composição ocupacional,
## salários e retenção de trabalhadores, de 2015 a 2024.
## In Data centers no Brasil: análises para o fortalecimento da
## infraestrutura digital (Chapter 2, pp. 163–193). CGI.br.
##
## Author: Matheus Stivali
## Created: 2026-07-06
## Revised: 2026-12-05 (repository preparation)
##
## Script: 02_empirical_analysis.R
##
## Purpose:
## Conduct the empirical analysis of formal employment associated
## with data center operations in Brazil between 2015 and 2024.
##
## The script restructures the establishment-level longitudinal
## dataset imported by 01_import_data.R, classifies establishments
## by economic activity, and constructs employment, occupational,
## wage, educational attainment, and job tenure indicators.
##
## It also generates the empirical tables, maps, and charts used
## in the published chapter, as well as supplementary exploratory
## analyses.
##
## The original and intermediate datasets are not distributed
## with this repository.
##
###############################################################################


##########################################################
## Pacotes necessários
##########################################################
library("tidyverse")
library("geobr")
library("sf")
library("stringi")
library("openxlsx")


##########################################################
## Caminhos
##########################################################
# Ajustar o diretório antes de executar o script
project_dir <- "...path..."
data_dir <- file.path(project_dir, "dados")
outputs_dir <- file.path(project_dir, "figuras")


# Criando os diretórios de saída, caso não existam
dir.create(outputs_dir, recursive = TRUE, showWarnings = FALSE)

for (formato in c("eps", "png", "svg")) {
  dir.create(
    file.path(outputs_dir, formato),
    showWarnings = FALSE
  )
}


##########################################################
## Função para salvar a mesma figura em três formatos
##########################################################
salva_figura <- function(plot,
                         nome,
                         pasta = outputs_dir,
                         width = 8,
                         height = 5,
                         units = "in",
                         dpi = 300){
  
  # EPS
  ggsave(
    filename = file.path(pasta, paste0("eps/", nome, ".eps")),
    plot = plot,
    device = cairo_ps,
    width = width,
    height = height,
    units = units
  )
  
  # PNG
  ggsave(
    filename = file.path(pasta, paste0("png/", nome, ".png")),
    plot = plot,
    device = "png",
    dpi = dpi,
    width = width,
    height = height,
    units = units
  )
  
  # SVG
  ggsave(
    filename = file.path(pasta, paste0("svg/", nome, ".svg")),
    plot = plot,
    device = "svg",
    width = width,
    height = height,
    units = units
  )
}



##########################################################
## Carrega a base e ajusta os nomes
##########################################################
rais_dc_2015_2024 <- 
  readRDS(file.path(data_dir,
                    "rais_dc_2015_2024.rds"))

names(rais_dc_2015_2024) <- tolower(names(rais_dc_2015_2024))

vars_fixas <- c(
  "cnpj", "nome", "id",
  "fonte_ix", "cnpj_original", "se_cnpj_imputado",
  "cep", "municipio", "uf",
  "matriz_filial", "natureza_juridica", "se_nat_jur_imputada",
  "porte", "sit_cadastral", "se_sit_cad_imputada",
  "data_situacao_cadastral", "motivo_situacao_cadastral",
  "data_inicio_atividade",
  "descricao_cnae_principal", "se_cnae_principal_imputada",
  "opcao_simples", "data_opcao_simples", "data_exclusao_simples"
)


##########################################################
## Identificando estabelecimentos sem empregados no período
##########################################################
estab_sem_emprego <- rais_dc_2015_2024 %>%
  pivot_longer(
    cols = -all_of(vars_fixas),
    names_to = c(".value", "ano"),
    names_pattern = "(.+)_(\\d{4})$",
    values_drop_na = FALSE
  ) %>%
  mutate(
    ano = as.integer(ano),
    tem_emp_ano = if_else(!is.na(trab_tot), 1L, 0L)
  ) %>%
  group_by(cnpj_original) %>%
  summarise(
    anos_com_emprego = sum(tem_emp_ano, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(anos_com_emprego == 0)

# Foram identificados os 70 estabelecimentos identificados no cadastro 
# inicial que não apresentaram vínculos formais em nenhum ano entre 
# 2015 e 2024. 

##########################################################
## Colocando a base em formato tidy e criando variáveis
##########################################################
rais_tidy <- rais_dc_2015_2024 %>%
  pivot_longer(
    cols = -all_of(vars_fixas),
    names_to = c(".value", "ano"),
    names_pattern = "(.+)_(\\d{4})$",
    values_drop_na = FALSE
  ) %>%
  mutate(ano = as.integer(ano),
         tem_emp_ano = if_else(!is.na(trab_tot), 1L, 0L),
         trab_ti_cons = coalesce(trab_ti, 0) + coalesce(trab_cons, 0),
         share_ti = if_else(trab_tot > 0, 
                            trab_ti / trab_tot, 
                            NA_real_),
         share_cons = if_else(trab_tot > 0, 
                              trab_cons / trab_tot, 
                              NA_real_),
         share_ti_cons = if_else(trab_tot > 0, 
                                 trab_ti_cons / trab_tot, 
                                 NA_real_),
         tipo_dc = case_when(
           str_detect(descricao_cnae_principal,
                      "Tratamento de dados|hospedagem|provedores de serviços de aplicação") ~ "Data center especializado",
           str_detect(descricao_cnae_principal,
                      "Portais|provedores de conteúdo|acesso às redes") ~ "Data center especializado",
           str_detect(descricao_cnae_principal,
                      "Suporte técnico.*tecnologia da informação|Consultoria em tecnologia da informação|Desenvolvimento") ~ "Serviços de TI",
           str_detect(descricao_cnae_principal,
                      "telefonia|telecomunicações|SCM|STFC|VOIP|televisão por assinatura|SME") ~ "Telecom",
           str_detect(descricao_cnae_principal,
                      "Banco|seguradora|Bolsa de mercadorias|cobranças") ~ "Financeiro",
           str_detect(descricao_cnae_principal,
                      "Administração pública|Defesa|Justiça|Segurança e ordem pública") ~ "Setor público",
           TRUE ~ "Outros"
         )) %>% 
  # Identificando os estabelecimentos sem emprego em nenhum ano
  mutate(sem_emp = if_else(cnpj_original %in% estab_sem_emprego$cnpj_original,
                           1,
                           0)) %>% 
  relocate(ano, tem_emp_ano, tipo_dc)

saveRDS(rais_tidy,
        file = file.path(data_dir,
                         "rais_tidy.rds"))
        

####################################################################
## TABELAS ESTABELECIMENTOS, MUNICÍPIOS, ESTADOS, N EMPREGADOS MÉDIO
####################################################################

# O que queremos saber?
# Quantas pessoas trabalham na operação dos data centers brasileiros?
# Quantas pessoas trabalham nos estabelecimentos que possuem um 
# data center?

# No texto já existem 2 tabelas metodológicas, por isso a numeração
# começa no 3 aqui.

tabela3 <- rais_tidy %>% 
  filter(tem_emp_ano > 0) %>%
  group_by(ano) %>% 
  summarise(
    n_estab = n_distinct(cnpj_original),
    n_munic = n_distinct(municipio),
    n_uf = n_distinct(uf),
    n_cnae = n_distinct(descricao_cnae_principal),
    # Tamanho por n de empregados
    p50 = median(trab_tot, na.rm = TRUE),
    p75 = quantile(trab_tot, .75, na.rm = TRUE),
    p90 = quantile(trab_tot, .90, na.rm = TRUE),
    p95 = quantile(trab_tot, .95, na.rm = TRUE),
    p99 = quantile(trab_tot, .99, na.rm = TRUE),
    med = mean(trab_tot, na.rm = TRUE),
    max = max(trab_tot, na.rm = TRUE),
    tot = sum(trab_tot, na.rm = TRUE)
  )

## Cria o workbook para ir apensando tabelas e salva em xlsx
datacenter_wb <- createWorkbook()
addWorksheet(datacenter_wb,
             "Tabela 3")
writeData(datacenter_wb,
          "Tabela 3",
          tabela3)


####################################################################
## ANÁLISE EXPLORATÓRIA DAS CNAES COM MAIS VÍNCULOS
##
## Análise complementar não incorporada à publicação final.
####################################################################

# Temos 61 CNAEs na base
unique(rais_tidy$descricao_cnae_principal)

# Empregos e estabelecimentos por CNAE e por ano
tabela_cnae <- 
  rais_tidy %>%
  filter(tem_emp_ano == 1) %>%
  group_by(ano,
           descricao_cnae_principal) %>%
  summarise(
    estab = n_distinct(cnpj_original),
    emp_tot = sum(trab_tot, na.rm = TRUE),
    emp_ti_cons = sum(trab_ti_cons, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(ano, desc(emp_tot))


top_cnae <- tabela_cnae %>%
  filter(ano %in% c(2015, 2024)) %>%
  group_by(ano) %>%
  slice_max(emp_tot, n = 5, with_ties = FALSE) %>%
  ungroup() %>% 
  mutate(
    cnae = stringr::str_wrap(descricao_cnae_principal, width = 30)
  )


g1_cnae_emp_tot <-
  ggplot(top_cnae,
         aes(x = tidytext::reorder_within(cnae, 
                                          emp_tot, 
                                          ano),
             y = emp_tot)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ ano, scales = "free_y") +
  tidytext::scale_x_reordered() +
  labs(
    x = NULL,
    y = "Emprego total",
    title = "Setores CNAE com maior número de empregados"
  ) +
  theme_minimal()

top_cnae_ti_con <- tabela_cnae %>%
  arrange(ano, desc(emp_ti_cons)) %>% 
  filter(ano %in% c(2015, 2024)) %>%
  group_by(ano) %>%
  slice_max(emp_ti_cons, n = 5, with_ties = FALSE) %>%
  ungroup() %>% 
  mutate(
    cnae = stringr::str_wrap(descricao_cnae_principal, width = 30)
  )

g2_cnae_emp_ticons <-
  ggplot(top_cnae_ti_con,
         aes(x = tidytext::reorder_within(cnae, 
                                          emp_ti_cons, 
                                          ano),
             y = emp_ti_cons)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ ano, scales = "free_y") +
  tidytext::scale_x_reordered() +
  labs(
    x = NULL,
    y = "Emprego em TI e Conservação Predial",
    title = "Setores CNAE com maior número de empregados"
  ) +
  theme_minimal()

rm(tabela_cnae)

# salva_figura(g1_cnae_emp_tot, "emprego_total_cnae")
# salva_figura(g2_cnae_emp_ticons, "emprego_ti_cnae")

## Educação, Justiça e Administração Pública concentram muito emprego total, 
## mas pouca mão de obra de TI relativamente ao tamanho do estabelecimento. Já 
## hospedagem de dados, desenvolvimento de software, consultoria e suporte técnico 
## concentram proporção muito maior de trabalhadores diretamente associados à 
## operação digital.


####################################################################
##                          VÍNCULOS
####################################################################

####################################################################
##  MAPAS ESTABELECIMENTOS por TOTAL DE EMPREGO E TIPO DE DC
####################################################################

# rais_tidy <- 
#   readRDS(file = file.path(data_dir,
#                            "rais_tidy.rds"))


limpa_municipio <- function(x) {
  x %>%
    stringi::stri_trans_general("Latin-ASCII") %>% 
    stringr::str_to_upper() %>% 
    stringr::str_squish()
}

brasil <- geobr::read_state(code_state = "all",
                            year = 2020,
                            cache = FALSE)

municipios <- geobr::read_municipality(code_muni = "all",
                                       year = 2020,
                                       cache = FALSE) %>%
  mutate(municipio_join = limpa_municipio(name_muni),
         uf_join = str_to_upper(abbrev_state)) %>%
  sf::st_centroid()


dc_mapa <- rais_tidy %>%
  filter(tem_emp_ano == 1,
         ano %in% c(2015, 2024)) %>%
  mutate(municipio_join = limpa_municipio(municipio),
         uf_join = str_to_upper(uf)) %>%
  group_by(ano, uf_join, municipio_join, tipo_dc) %>%
  summarise(
    n_estab = n_distinct(cnpj_original),
    trab_tot = sum(trab_tot, na.rm = TRUE),
    trab_ti = sum(trab_ti, na.rm = TRUE),
    trab_cons = sum(trab_cons, na.rm = TRUE),
    share_ti_cons = (trab_ti + trab_cons) / trab_tot,
    .groups = "drop") %>%
  left_join(
    municipios %>% select(uf_join, municipio_join, geometry),
    by = c("uf_join", 
           "municipio_join")) %>%
  st_as_sf()


mapa_dc <- function(ano_mapa) {
  ggplot() +
    geom_sf(data = brasil,
            fill = "grey95",
            color = "grey70",
            linewidth = 0.2) +
    geom_sf(data = dc_mapa %>% filter(ano == ano_mapa),
            aes(color = tipo_dc,
                size = share_ti_cons),
            alpha = 0.75) +
    scale_size_continuous(
      labels = scales::percent,
      range = c(1, 8)) +
    labs(
      color = "Tipo de data center",
      size = "(TI + conservação) / total") +
    theme_void() +
    theme(legend.position = "right",
          legend.box = "vertical",
          plot.title = element_text(hjust = 0.5, vjust = 2),
          plot.margin = margin(t = 10, r = 20, b = 10, l = 10, unit = "pt")) +
    guides(color = guide_legend(override.aes = list(size = 5)))
}


p_dc_2015 <- mapa_dc(2015)
p_dc_2024 <- mapa_dc(2024)

salva_figura(p_dc_2015, 
             "fig1_mapa2015")
salva_figura(p_dc_2024, 
             "fig1_mapa2024")

# Limpeza
rm(p_dc_2015, p_dc_2024, dc_mapa, mapa_dc, limpa_municipio, municipios, brasil)


tabela_vinc <- rais_tidy %>%
  filter(tem_emp_ano == 1) %>%
  group_by(ano, tipo_dc) %>%
  summarise(
    estab = n_distinct(cnpj_original),
    emp_tot = sum(trab_tot, na.rm = TRUE),
    emp_ti = sum(trab_ti, na.rm = TRUE),
    emp_cons = sum(trab_cons, na.rm = TRUE),
    emp_dc_aprox = sum(trab_ti_cons, na.rm = TRUE),
    share_ti = emp_ti / emp_tot,
    share_cons = emp_cons / emp_tot,
    share_dc_aprox = emp_dc_aprox / emp_tot,
    .groups = "drop"
  ) %>%
  arrange(ano, desc(emp_tot))


g1_emp_ti <-
  ggplot(tabela_vinc, aes(x = ano, 
                      y = emp_ti, 
                      color = tipo_dc)) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = 2015:2024) + 
  labs(x = "Ano", 
       y = "Vínculos Empregatícios em Ocupações de TI", 
       color = "Tipo de data center") +
  theme_minimal()

g2_emp_cons <-
  ggplot(tabela_vinc, aes(x = ano, 
                      y = emp_cons, 
                      color = tipo_dc)) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = 2015:2024) + 
  labs(x = "Ano", 
       y = "Vínculos Empregatícios em Ocupações de Conservação Predial", 
       color = "Tipo de data center") +
  theme_minimal()

g3_share_ti <-
  ggplot(tabela_vinc,
         aes(x = ano,
             y = share_ti,
             colour = tipo_dc)) +
  geom_line(linewidth = 1.2) +
  scale_x_continuous(breaks = 2015:2024) + 
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Ano",
    y = "Participação dos vínculos de TI no total",
    colour = "Tipo de data center"
  ) +
  theme_minimal()

g4_share_cons <-
  ggplot(tabela_vinc,
         aes(x = ano,
             y = share_cons,
             colour = tipo_dc)) +
  geom_line(linewidth = 1.2) +
  scale_x_continuous(breaks = 2015:2024) + 
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Ano",
    y = "Participação dos vínculos de conservação no total",
    colour = "Tipo de data center"
  ) +
  theme_minimal()


salva_figura(g1_emp_ti, "graf1_emprego_ti_tipo_dc")
salva_figura(g2_emp_cons, "graf2_emprego_cons_tipo_dc")
salva_figura(g3_share_ti, "graf1_share_ti_tipo_dc")
salva_figura(g4_share_cons, "graf2_share_cons_tipo_dc")

# Limpeza
rm(tabela_vinc, g1_emp_ti, g2_emp_cons, g3_share_ti, g4_share_cons)





####################################################################
##                          REMUNERAÇÃO
####################################################################


## Séries de remuneração média por grupo ocupacional
series_rem_agr <- rais_tidy %>% 
  filter(tem_emp_ano == 1) %>%
  group_by(ano) %>% 
  summarise(tot = weighted.mean(avg_rm_tr_tot,
                                trab_tot,
                                na.rm = TRUE),
            ti = weighted.mean(avg_rm_tr_ti,
                               trab_ti,
                               na.rm=TRUE),
            ti_gerencial = weighted.mean(avg_rm_tr_ti_ger,
                                         trab_ti_gerencial,
                                         na.rm=TRUE),
            ti_superior = weighted.mean(avg_rm_tr_ti_sup,
                                        trab_ti_superior,
                                        na.rm=TRUE),
            ti_tecnico = weighted.mean(avg_rm_tr_ti_tec,
                                       trab_ti_tecnico,
                                       na.rm=TRUE),
            cons = weighted.mean(avg_rm_tr_cons,
                               trab_cons,
                               na.rm=TRUE),
            cons_gerencial = weighted.mean(avg_rm_tr_cons_ger,
                                         trab_cons_ger,
                                         na.rm=TRUE),
            cons_superior = weighted.mean(avg_rm_tr_cons_sup,
                                        trab_cons_sup,
                                        na.rm=TRUE),
            cons_tecnico = weighted.mean(avg_rm_tr_cons_tec,
                                       trab_cons_tec,
                                       na.rm=TRUE),
            .groups = "drop"
            ) %>% 
  pivot_longer(
    cols = c(tot, ti, ti_gerencial, ti_superior, ti_tecnico,
             cons, cons_gerencial, cons_superior, cons_tecnico),
    names_to = "grupo",
    values_to = "remuneracao"
  )


## Séries de remuneração média por grupo ocupacional e tipo de data center
series_rem_tipo <- rais_tidy %>% 
  filter(tem_emp_ano == 1) %>%
  group_by(ano, tipo_dc) %>% 
  summarise(tot = weighted.mean(avg_rm_tr_tot,
                                trab_tot,
                                na.rm = TRUE),
            ti = weighted.mean(avg_rm_tr_ti,
                               trab_ti,
                               na.rm=TRUE),
            ti_gerencial = weighted.mean(avg_rm_tr_ti_ger,
                                         trab_ti_gerencial,
                                         na.rm=TRUE),
            ti_superior = weighted.mean(avg_rm_tr_ti_sup,
                                        trab_ti_superior,
                                        na.rm=TRUE),
            ti_tecnico = weighted.mean(avg_rm_tr_ti_tec,
                                       trab_ti_tecnico,
                                       na.rm=TRUE),
            cons = weighted.mean(avg_rm_tr_cons,
                                 trab_cons,
                                 na.rm=TRUE),
            cons_gerencial = weighted.mean(avg_rm_tr_cons_ger,
                                           trab_cons_ger,
                                           na.rm=TRUE),
            cons_superior = weighted.mean(avg_rm_tr_cons_sup,
                                          trab_cons_sup,
                                          na.rm=TRUE),
            cons_tecnico = weighted.mean(avg_rm_tr_cons_tec,
                                         trab_cons_tec,
                                         na.rm=TRUE),
            .groups = "drop"
  ) %>% 
  pivot_longer(
    cols = c(tot, ti, ti_gerencial, ti_superior, ti_tecnico,
             cons, cons_gerencial, cons_superior, cons_tecnico),
    names_to = "grupo",
    values_to = "remuneracao"
  )


###################################
## Gráfico por grupo ocupacional de TI, todos DCs juntos
###################################
g4_rem_ti_grupo <-
  ggplot(data = series_rem_agr %>% 
           filter(grupo %in% c("ti_gerencial",
                               "ti_superior",
                               "ti_tecnico")),
         aes(x = ano,
             y = remuneracao,
             colour = grupo)) +
  geom_line(linewidth = 1.2) +
  scale_x_continuous(breaks = 2015:2024) + 
  scale_y_continuous(
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$"
    )) +
  scale_colour_discrete(
    labels = c(
      ti_gerencial = "Gerencial",
      ti_superior  = "Superior",
      ti_tecnico   = "Técnico") ) +
  labs(
    x = "Ano",
    y = "Remuneração média (R$ de março de 2026)",
    colour = "Grupo ocupacional"
  ) +
  theme_minimal()

## Gráfico por grupo ocupacional de Cons, todos DCs juntos
g4_rem_cons_grupo <-
  ggplot(data = series_rem_agr %>% 
           filter(grupo %in% c("cons_gerencial",
                               "cons_superior",
                               "cons_tecnico")),
         aes(x = ano,
             y = remuneracao,
             colour = grupo)) +
  geom_line(linewidth = 1.2) +
  scale_x_continuous(breaks = 2015:2024) + 
  scale_y_continuous(
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$"
    )) +
  scale_colour_discrete(
    labels = c(
      cons_gerencial = "Gerencial",
      cons_superior  = "Superior",
      cons_tecnico   = "Técnico") ) +
  labs(
    x = "Ano",
    y = "Remuneração média (R$ de março de 2026)",
    colour = "Grupo ocupacional"
  ) +
  theme_minimal()



salva_figura(g4_rem_ti_grupo, "graf3_rem_ti_ocup")
salva_figura(g4_rem_cons_grupo, "graf3_rem_cons_ocup")
# Limpeza
rm(g4_rem_cons_grupo, g4_rem_ti_grupo)


###################################
## Gráfico por tipo de DC, para grupo Gerencial de TI
###################################
grafico_rem_tipo <- function(grupo_escolhido, 
                             titulo_legenda = "Tipo de data center") {
  ggplot(
    data = series_rem_tipo %>% filter(grupo == grupo_escolhido),
    aes(x = ano, 
        y = remuneracao, 
        colour = tipo_dc)) +
    geom_line(linewidth = 1.2) +
    scale_x_continuous(breaks = 2015:2024) +
    scale_y_continuous(
      labels = scales::label_number(
        big.mark = ".",
        decimal.mark = ",",
        prefix = "R$ ")) +
    labs(x = "Ano",
         y = "Remuneração média (R$ de março de 2026)",
         colour = titulo_legenda) +
    theme_minimal()
}


g5_rem_ti_gerencial_tipo <- grafico_rem_tipo("ti_gerencial")
g5_rem_cons_tecnico_tipo   <- grafico_rem_tipo("cons_tecnico")

salva_figura(g5_rem_ti_gerencial_tipo, "graf4_rem_ti_ger_tipo")
salva_figura(g5_rem_cons_tecnico_tipo, "graf4_rem_cons_tec_tipo")
# Limpeza
rm(g5_rem_ti_gerencial_tipo, g5_rem_cons_tecnico_tipo)


####################################################################
##                          EDUCAÇÃO
####################################################################

## Séries de grau de instrução por grupo ocupacional
series_gri_agr <- rais_tidy %>% 
  filter(tem_emp_ano == 1) %>%
  group_by(ano) %>% 
  summarise(trab_tot = sum(trab_tot, na.rm = TRUE),
            #
            trab_ti = sum(trab_ti, na.rm = TRUE),
            f_inc_ti = sum(gri_f_inc_tr_ti, na.rm = TRUE),
            s_inc_ti = sum(gri_s_inc_tr_ti, na.rm = TRUE),
            s_cp_ti  = sum(gri_s_cp_tr_ti, na.rm = TRUE),
            #
            trab_cons = sum(trab_cons, na.rm = TRUE),
            f_inc_cons = sum(gri_f_inc_tr_cons, na.rm = TRUE),
            s_inc_cons = sum(gri_s_inc_tr_cons, na.rm = TRUE),
            s_cp_cons  = sum(gri_s_cp_tr_cons, na.rm = TRUE),
            .groups = "drop") %>% 
  transmute(ano,
            #
            ti_f_inc = 100 * f_inc_ti / trab_ti,
            ti_s_inc = 100 * s_inc_ti / trab_ti,
            ti_s_cp  = 100 * s_cp_ti  / trab_ti,
            #
            cons_f_inc = 100 * f_inc_cons / trab_cons,
            cons_s_inc = 100 * s_inc_cons / trab_cons,
            cons_s_cp  = 100 * s_cp_cons  / trab_cons) %>%
  pivot_longer(
    -ano,
    names_to = c("grupo", "grau"),
    names_pattern = "^(ti|cons)_(f_inc|s_inc|s_cp)$",
    values_to = "percentual") %>% 
  mutate(grau = factor(grau,
                       levels = c("f_inc", "s_inc", "s_cp")),
         grupo = factor(grupo,
                        levels = c("ti", "cons"),
                        labels = c("Profissionais de TI",
                                   "Profissionais de conservação predial"))
         )

## Barras empilhadas, composição dos grau de instrução
g6_gri_ti_cons <- 
  ggplot(series_gri_agr,
         aes(x = factor(ano),
             y = percentual,
             fill = grau)) +
  geom_col(width = .8) +
  facet_wrap(~ grupo) +
  scale_fill_manual(
    breaks = c("f_inc", "s_inc", "s_cp"),
    values = c(
      f_inc = "#d9d9d9",
      s_inc = "#969696",
      s_cp  = "#2171b5"
    ),
    labels = c(
      "Até fundamental incompleto",
      "Fundamental completo a superior incompleto",
      "Superior completo ou mais") ) +
  scale_y_continuous(
    limits = c(0, 100),
    labels = scales::label_percent(scale = 1)) +
  labs(x = "Ano",
       y = "Participação (%)",
       fill = "Grau de instrução") +
  theme_minimal() +
  theme(legend.position = "bottom",
        strip.text = element_text(face = "bold"))


## Séries de participação com ensino superior completo por tipo de data center
series_gri_sup_tipo <- rais_tidy %>% 
  filter(tem_emp_ano == 1) %>%
  group_by(ano, tipo_dc) %>% 
  summarise(trab_ti = sum(trab_ti, na.rm = TRUE),
            sup_ti  = sum(gri_s_cp_tr_ti, na.rm = TRUE),
            #
            trab_cons = sum(trab_cons, na.rm = TRUE),
            sup_cons  = sum(gri_s_cp_tr_cons, na.rm = TRUE),
            .groups = "drop") %>% 
  transmute(ano,
            tipo_dc,
            ti = 100 * sup_ti / trab_ti,
            cons = 100 * sup_cons / trab_cons) %>%
  pivot_longer(
    cols = c(ti, cons),
    names_to = "grupo",
    values_to = "percentual_sup") %>%
  mutate(grupo = factor(grupo,
                        levels = c("ti", "cons"),
                        labels = c("Profissionais de TI",
                                   "Profissionais de conservação predial")))



# Na série dos profissionais de conservação predial do setor
# financeiro, os percentuais iguais a zero são substituídos
# por NA, gerando descontinuidades no gráfico.
#
# Na base utilizada no estudo, esse tratamento afeta
# os anos de 2016 e 2020.
series_gri_sup_tipo <- series_gri_sup_tipo %>%
  mutate(
    percentual_sup = if_else(
      grupo == "Profissionais de conservação predial" &
        tipo_dc == "Financeiro" &
        percentual_sup == 0,
      NA_real_,
      percentual_sup
    )
  )

g7_gri_sup_tipo <- 
  ggplot(series_gri_sup_tipo,
         aes(x = ano,
             y = percentual_sup,
             colour = tipo_dc)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  facet_wrap(~ grupo) +
  scale_x_continuous(breaks = 2015:2024) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1)) +
  labs(x = "Ano",
       y = "Participação com superior completo ou mais (%)",
       colour = "Tipo de data center") +
  theme_minimal() +
  theme(legend.position = "bottom",
        strip.text = element_text(face = "bold"))


salva_figura(g6_gri_ti_cons, "graf5_gri_ti_cons")
salva_figura(g7_gri_sup_tipo, "graf6_gri_sup_tipo")
#Limpeza
rm(g6_gri_ti_cons, g7_gri_sup_tipo)


####################################################################
##                    TEMPO DE VÍNCULO
####################################################################
# Estatísticas descritivas do tempo médio de vínculo por
# estabelecimento, para os anos de 2015, 2020 e 2024.
#
# A média é ponderada pelo número de vínculos do respectivo
# grupo ocupacional em cada estabelecimento.
#
# O mínimo, os quartis, a mediana e o máximo são calculados
# sobre a distribuição não ponderada das médias dos
# estabelecimentos.
#
# Portanto, a média ponderada e os quantis caracterizam
# aspectos distintos da distribuição do tempo de vínculo.

# rais_tidy <- 
#   readRDS(file = file.path(data_dir,
#                            "rais_tidy.rds"))

anos_tabela <- c(2015, 2020, 2024)

tab_temp_ti <- rais_tidy %>%
  filter(tem_emp_ano == 1,
         ano %in% anos_tabela) %>%
  group_by(ano, tipo_dc) %>%
  summarise(
    Min. = min(avg_temp_tr_ti, na.rm = TRUE),
    `1º Quartil` = quantile(avg_temp_tr_ti, 0.25, na.rm = TRUE),
    Mediana = median(avg_temp_tr_ti, na.rm = TRUE),
    Média = weighted.mean(avg_temp_tr_ti,
                          trab_ti,
                          na.rm = TRUE),
    `3º Quartil` = quantile(avg_temp_tr_ti, 0.75, na.rm = TRUE),
    Máximo = max(avg_temp_tr_ti, na.rm = TRUE),
    `Obs.` = sum(!is.na(avg_temp_tr_ti)),
    .groups = "drop"
  ) %>%
  mutate(
    across(
      c(Min., `1º Quartil`, Mediana, Média, `3º Quartil`, Máximo),
      ~ round(.x, 1)
    )
  )

tab_temp_cons <- rais_tidy %>%
  filter(tem_emp_ano == 1,
         ano %in% anos_tabela) %>%
  group_by(ano, tipo_dc) %>%
  summarise(
    Min. = min(avg_temp_tr_cons, na.rm = TRUE),
    `1º Quartil` = quantile(avg_temp_tr_cons, 0.25, na.rm = TRUE),
    Mediana = median(avg_temp_tr_cons, na.rm = TRUE),
    Média = weighted.mean(
      avg_temp_tr_cons,
      trab_cons,
      na.rm = TRUE),
    `3º Quartil` = quantile(avg_temp_tr_cons, 0.75, na.rm = TRUE),
    Máximo = max(avg_temp_tr_cons, na.rm = TRUE),
    `Obs.` = sum(!is.na(avg_temp_tr_cons)),
    .groups = "drop") %>%
  mutate(
    across(
      c(Min., `1º Quartil`, Mediana, Média, `3º Quartil`, Máximo),
      ~ round(.x, 1)
    )
  )


addWorksheet(datacenter_wb,
             "Tabela 4")
addWorksheet(datacenter_wb,
             "Tabela 5")
writeData(datacenter_wb,
          "Tabela 4",
          tab_temp_ti)
writeData(datacenter_wb,
          "Tabela 5",
          tab_temp_cons)

saveWorkbook(
  datacenter_wb,
  file.path(outputs_dir,
            "tabelas.xlsx"),
  overwrite = TRUE
)
