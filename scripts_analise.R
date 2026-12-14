# ==============================================================================
# scripts_analise.R
# Trabalho Prático de Análise Exploratória de Dados (AED) — UFAM
# Base de dados: student-por.csv (649 estudantes, Língua Portuguesa)
# Autores: Igor Leonardo de Paiva Oliveira; Wallace dos Santos Alves Junior
#          e Heitor Gabriel Barroso Bentes
# Escopo: estritamente descritivo e exploratório (sem inferência ou causalidade)
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. Carregamento de pacotes, funções auxiliares e tema visual
# ------------------------------------------------------------------------------
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(scales)
  library(knitr)
})

# Formatação numérica no padrão brasileiro
fmt_num <- function(x, digits = 2) {
  formatC(x, format = "f", digits = digits, decimal.mark = ",", big.mark = ".")
}

fmt_int <- function(x) {
  formatC(x, format = "d", big.mark = ".", decimal.mark = ",")
}

# Variância descritiva com divisor n (convenção exigida na Etapa 5)
var_desc <- function(x) {
  mean((x - mean(x))^2)
}

# Paleta Obsidian & Lime de alto contraste para todas as figuras
bg_plot <- "#101214"
grid_col <- "#23272e"
txt_main <- "#f4f4f5"
txt_sub <- "#a1a1aa"
txt_axis <- "#d4d4d8"

cor_principal  <- "#ccff00"  # Neon Lime (principal / GP / Urbana)
cor_secundaria <- "#38bdf8"  # Ice Cyan (MS / reta descritiva / média)
cor_apoio      <- "#10b981"  # Emerald Glow (Rural / mediana / vizinhos próximos)
cor_alerta     <- "#ff5c5c"  # Coral vibrante (atípicas G3 = 0 / mais distantes)
cor_destaque   <- "#c084fc"  # Violeta suave (discrepâncias #1, #62, #173)

cores_escola <- c(
  "GP (Gabriel Pereira)" = cor_principal,
  "MS (Mousinho da Silveira)" = cor_secundaria
)

tema_aed <- theme_minimal(base_size = 11.5) +
  theme(
    plot.background = element_rect(fill = bg_plot, color = NA),
    panel.background = element_rect(fill = bg_plot, color = NA),
    plot.margin = margin(14, 16, 12, 14),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.title = element_text(face = "bold", color = txt_main, size = 12.6, margin = margin(b = 4)),
    plot.subtitle = element_text(color = txt_sub, size = 9.7, margin = margin(b = 10)),
    plot.caption = element_text(color = "#8b929e", size = 8.5, hjust = 0, margin = margin(t = 9)),
    axis.title = element_text(face = "bold", color = txt_axis, size = 10.1),
    axis.text = element_text(color = "#b4b4bd", size = 9.3),
    legend.position = "bottom",
    legend.background = element_rect(fill = bg_plot, color = NA),
    legend.key = element_rect(fill = bg_plot, color = NA),
    legend.title = element_text(face = "bold", color = txt_main, size = 9.6),
    legend.text = element_text(color = txt_axis, size = 9.3),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = grid_col, linewidth = 0.42),
    strip.text = element_text(face = "bold", color = txt_main, size = 10.4),
    strip.background = element_rect(fill = "#1a1e24", color = "#2a3038")
  )

theme_set(tema_aed)

# ------------------------------------------------------------------------------
# 1. Etapa 1 — Conhecendo a base student-por.csv
# ------------------------------------------------------------------------------
caminho_dados <- "student-por.csv"
if (!file.exists(caminho_dados)) {
  stop("Arquivo 'student-por.csv' não encontrado no diretório raiz do projeto.")
}

dados <- read.csv(caminho_dados, sep = ";", stringsAsFactors = FALSE)

n_obs <- nrow(dados)
n_vars <- ncol(dados)

# Cópia rotulada apenas para exibição em tabelas e gráficos
dados_rot <- dados %>%
  mutate(
    escola_rot = factor(
      school,
      levels = c("GP", "MS"),
      labels = c("GP (Gabriel Pereira)", "MS (Mousinho da Silveira)")
    ),
    residencia_rot = factor(
      address,
      levels = c("U", "R"),
      labels = c("Urbana (U)", "Rural (R)")
    )
  )

# Tabela 1: Estrutura dimensional do banco
estrutura_resumo <- tibble::tibble(
  Característica = c(
    "Arquivo analisado",
    "Observações (estudantes)",
    "Variáveis (colunas)",
    "Colunas de texto (character)",
    "Colunas inteiras (integer)"
  ),
  Valor = c(
    "student-por.csv",
    fmt_int(n_obs),
    fmt_int(n_vars),
    fmt_int(sum(sapply(dados, is.character))),
    fmt_int(sum(sapply(dados, is.integer)))
  )
)

# Tabela 2: Classificação estatística das variáveis selecionadas
tabela_classificacao <- tibble::tibble(
  `Variável` = c(
    "school", "address", "Mjob", "Medu", "studytime",
    "absences", "age", "G1", "G2", "G3"
  ),
  Significado = c(
    "Escola frequentada",
    "Tipo de residência",
    "Ocupação da mãe",
    "Escolaridade da mãe",
    "Tempo semanal de estudo",
    "Faltas na disciplina",
    "Idade do estudante",
    "Nota do 1º período (Português)",
    "Nota do 2º período (Português)",
    "Nota final (Português)"
  ),
  `Classificação` = c(
    "Qualitativa nominal",
    "Qualitativa nominal",
    "Qualitativa nominal",
    "Qualitativa ordinal",
    "Qualitativa ordinal",
    "Quantitativa discreta",
    "Quantitativa contínua*",
    "Quantitativa discreta**",
    "Quantitativa discreta**",
    "Quantitativa discreta**"
  ),
  `Unidade ou escala` = c(
    "GP ou MS",
    "U (Urbana) ou R (Rural)",
    "at_home, health, services, teacher, other",
    "0 (nenhuma) a 4 (ensino superior)",
    "1 (<2h), 2 (2–5h), 3 (5–10h), 4 (>10h/sem.)",
    "Contagem de faltas (0 a 93; obs.: 0 a 32)",
    "Anos completos (obs.: 15 a 22 anos)",
    "Pontos de 0 a 20 (obs.: inteiros 0 a 19)",
    "Pontos de 0 a 20 (obs.: inteiros 0 a 19)",
    "Pontos de 0 a 20 (obs.: inteiros 0 a 19)"
  )
)

# Checagem de consistência e qualidade dos dados
n_na_total <- sum(is.na(dados))
n_vazios_chr <- sum(sapply(dados[sapply(dados, is.character)], function(x) sum(trimws(x) == "")))
n_duplicadas <- sum(duplicated(dados))

dominios <- tibble::tibble(
  Variavel = c(
    "age", "Medu", "Fedu", "traveltime", "studytime", "failures",
    "famrel", "freetime", "goout", "Dalc", "Walc", "health",
    "absences", "G1", "G2", "G3"
  ),
  Min_teorico = c(15, 0, 0, 1, 1, 0, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0),
  Max_teorico = c(22, 4, 4, 4, 4, 4, 5, 5, 5, 5, 5, 5, 93, 20, 20, 20)
) %>%
  rowwise() %>%
  mutate(
    Min_obs = min(dados[[Variavel]]),
    Max_obs = max(dados[[Variavel]]),
    Fora_dominio = sum(dados[[Variavel]] < Min_teorico | dados[[Variavel]] > Max_teorico)
  ) %>%
  ungroup()

n_g3_zero <- sum(dados$G3 == 0)
n_g3_zero_ms <- sum(dados$G3 == 0 & dados$school == "MS")
n_g3_zero_gp <- sum(dados$G3 == 0 & dados$school == "GP")
n_g1_zero <- sum(dados$G1 == 0)
n_g2_zero <- sum(dados$G2 == 0)
tab_failures <- table(dados$failures)

# Tabela 3: Síntese da auditoria de integridade
tabela_qualidade <- tibble::tibble(
  `Item verificado` = c(
    "Valores ausentes (NA) ou vazios",
    "Linhas exatamente duplicadas",
    "Valores fora dos limites documentados",
    "Notas finais nulas (G3 = 0)",
    "Transições abruptas entre períodos",
    "Codificação no CSV (G1/G2 e failures)"
  ),
  `Achado no banco` = c(
    paste0(n_na_total + n_vazios_chr, " ocorrências"),
    paste0(n_duplicadas, " ocorrências"),
    paste0(sum(dominios$Fora_dominio), " ocorrências"),
    paste0(n_g3_zero, " alunos (", n_g3_zero_ms, " em MS; ", n_g3_zero_gp, " em GP; todos com absences = 0 e ", n_g2_zero, " com G2 = 0)"),
    "Obs. #1 (G1=0, G2=11, G3=11), #173 (10, 10, 1) e #62 (10, 10, 16)",
    paste0("G1/G2 vêm entre aspas mas entram como inteiros; failures só tem ", paste(names(tab_failures), collapse = ", "), " (sem código 4)")
  ),
  `Decisão` = c(
    "Sem imputação",
    "Sem remoção",
    "Mantido integralmente",
    "Mantidos e sinalizados",
    "Mantidos e comentados",
    "Documentado sem recodificação"
  )
)

# ------------------------------------------------------------------------------
# 2. Etapa 2 — Retrato das notas finais em Português (G3)
# ------------------------------------------------------------------------------

# Tabela 4: Distribuição de frequências de G3
freq_g3 <- dados %>%
  count(G3, name = "freq_abs") %>%
  arrange(G3) %>%
  mutate(
    freq_rel = freq_abs / sum(freq_abs),
    freq_pct = 100 * freq_rel,
    freq_acum = cumsum(freq_abs),
    pct_acum = 100 * freq_acum / sum(freq_abs)
  )

freq_g3_exib <- freq_g3 %>%
  mutate(
    G3 = as.character(G3),
    freq_abs_fmt = fmt_int(freq_abs),
    freq_rel_fmt = fmt_num(freq_rel, 4),
    freq_pct_fmt = paste0(fmt_num(freq_pct, 2), "%"),
    freq_acum_fmt = fmt_int(freq_acum),
    pct_acum_fmt = paste0(fmt_num(pct_acum, 2), "%")
  ) %>%
  select(G3, freq_abs_fmt, freq_rel_fmt, freq_pct_fmt, freq_acum_fmt, pct_acum_fmt) %>%
  bind_rows(
    tibble::tibble(
      G3 = "Total",
      freq_abs_fmt = fmt_int(nrow(dados)),
      freq_rel_fmt = fmt_num(1, 4),
      freq_pct_fmt = "100,00%",
      freq_acum_fmt = "—",
      pct_acum_fmt = "—"
    )
  )

# Medidas resumo de G3
g3 <- dados$G3
media_g3 <- mean(g3)
mediana_g3 <- median(g3)
q1_g3 <- unname(quantile(g3, 0.25))
q3_g3 <- unname(quantile(g3, 0.75))
aiq_g3 <- IQR(g3)
s_g3 <- sd(g3)
s_desc_g3 <- sqrt(mean((g3 - media_g3)^2))
min_g3 <- min(g3)
max_g3 <- max(g3)
amp_g3 <- max_g3 - min_g3
cv_g3 <- 100 * s_g3 / media_g3
moda_g3 <- as.integer(names(which.max(table(g3))))
skew_g3 <- mean(((g3 - media_g3) / s_desc_g3)^3)

lim_inf_g3 <- q1_g3 - 1.5 * aiq_g3
lim_sup_g3 <- q3_g3 + 1.5 * aiq_g3
n_out_inf_g3 <- sum(g3 < lim_inf_g3)

# Faixas de G3 para o painel de panorama inicial do relatório
aprov_topo  <- 100 * mean(g3 >= 10)
faixa_0_4   <- 100 * mean(g3 <= 4)
faixa_5_9   <- 100 * mean(g3 >= 5 & g3 <= 9)
faixa_10_12 <- 100 * mean(g3 >= 10 & g3 <= 12)
faixa_13_15 <- 100 * mean(g3 >= 13 & g3 <= 15)
faixa_16_19 <- 100 * mean(g3 >= 16)
max_faixa   <- max(faixa_0_4, faixa_5_9, faixa_10_12, faixa_13_15, faixa_16_19)
h_bar <- function(pct) round(max(12, 100 * pct / max_faixa), 1)

# Tabela 5: Medidas resumo de G3
tabela_medidas_g3 <- tibble::tibble(
  Medida = c(
    "Média ($\\bar{x}$)",
    "Mediana ($Md$)",
    "Moda",
    "Quartis ($Q_1$ e $Q_3$)",
    "Desvio-padrão ($s$, divisor $n-1$)",
    "Amplitude interquartílica ($AIQ$)",
    "Mínimo e máximo ($\\min$ – $\\max$)",
    "Amplitude total",
    "Coeficiente de variação ($CV$)",
    "Assimetria descritiva ($g_1$)"
  ),
  Valor = c(
    paste0(fmt_num(media_g3, 2), " pontos"),
    paste0(fmt_num(mediana_g3, 2), " pontos"),
    paste0(moda_g3, " pontos (", fmt_int(sum(g3 == moda_g3)), " alunos)"),
    paste0(fmt_num(q1_g3, 2), " e ", fmt_num(q3_g3, 2), " pontos"),
    paste0(fmt_num(s_g3, 2), " pontos"),
    paste0(fmt_num(aiq_g3, 2), " pontos"),
    paste0(min_g3, " e ", max_g3, " pontos"),
    paste0(amp_g3, " pontos"),
    paste0(fmt_num(cv_g3, 2), "%"),
    fmt_num(skew_g3, 2)
  )
)

# Figura 1: Histograma de G3
lab_media_g3 <- paste0("Média (", fmt_num(media_g3, 2), ")")
lab_mediana_g3 <- paste0("Mediana (", fmt_num(mediana_g3, 2), ")")

linhas_g3 <- tibble::tibble(
  Estatistica = factor(c(lab_media_g3, lab_mediana_g3), levels = c(lab_media_g3, lab_mediana_g3)),
  Valor = c(media_g3, mediana_g3)
)

fig_hist_g3 <- ggplot(dados, aes(x = G3)) +
  geom_histogram(binwidth = 1, boundary = -0.5, fill = cor_principal, color = bg_plot, alpha = 0.86) +
  geom_vline(data = linhas_g3, aes(xintercept = Valor, color = Estatistica, linetype = Estatistica), linewidth = 1.0) +
  scale_x_continuous(breaks = 0:20) +
  coord_cartesian(xlim = c(-0.6, 20.6)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  scale_color_manual(name = "Medidas centrais:", values = setNames(c(cor_secundaria, cor_apoio), c(lab_media_g3, lab_mediana_g3))) +
  scale_linetype_manual(name = "Medidas centrais:", values = setNames(c("dashed", "solid"), c(lab_media_g3, lab_mediana_g3))) +
  labs(
    title = "Distribuição da Nota Final em Língua Portuguesa (G3)",
    subtitle = "Barras de largura 1 centradas nos escores inteiros (n = 649)",
    x = "Nota final G3 (pontos, 0 a 20)",
    y = "Frequência absoluta (estudantes)",
    caption = "Fonte: student-por.csv (UCI Student Performance)."
  )

# Figura 2: Boxplot horizontal de G3 (semente fixa 42 para reprodutibilidade do jitter)
out_g3_df <- dados %>% filter(G3 < lim_inf_g3 | G3 > lim_sup_g3)
media_g3_df <- tibble::tibble(y = "G3", x = media_g3, Tipo = "Média aritmética")

fig_box_g3 <- ggplot(dados, aes(x = G3, y = "G3")) +
  geom_vline(xintercept = lim_inf_g3, linetype = "dotted", color = "#9ca3af", linewidth = 0.75) +
  geom_boxplot(fill = "#243010", color = cor_principal, width = 0.42, outlier.shape = NA, linewidth = 0.85) +
  geom_jitter(
    data = out_g3_df,
    aes(x = G3, y = "G3", shape = "Atípicas (Tukey: G3 < 4,0)"),
    height = 0.09, width = 0.05, color = cor_alerta, size = 2.5, alpha = 0.9
  ) +
  geom_point(data = media_g3_df, aes(x = x, y = y, shape = Tipo), color = cor_secundaria, size = 3.8) +
  annotate("text", x = lim_inf_g3 + 0.25, y = 1.36, label = paste0("Limite inferior = ", fmt_num(lim_inf_g3, 1)), hjust = 0, size = 3.2, color = "#d4d4d8") +
  annotate("text", x = q1_g3, y = 0.64, label = paste0("Q1 = ", q1_g3), size = 3.2, color = cor_principal, fontface = "bold") +
  annotate("text", x = mediana_g3, y = 1.35, label = paste0("Md = ", mediana_g3), size = 3.2, color = cor_principal, fontface = "bold") +
  annotate("text", x = q3_g3, y = 0.64, label = paste0("Q3 = ", q3_g3), size = 3.2, color = cor_principal, fontface = "bold") +
  scale_x_continuous(breaks = 0:20, limits = c(-0.5, 20)) +
  scale_shape_manual(name = "Destaques:", values = c("Atípicas (Tukey: G3 < 4,0)" = 16, "Média aritmética" = 18)) +
  labs(
    title = "Resumo Posicional e Valores Potencialmente Atípicos de G3",
    subtitle = "Intervalo interquartílico [10; 14] e 16 registros abaixo de Q1 − 1,5 × AIQ = 4,0",
    x = "Nota final G3 (pontos, 0 a 20)",
    y = NULL,
    caption = "Leve deslocamento vertical aplicado apenas nos 16 pontos atípicos (15 em G3 = 0 e 1 em G3 = 1)."
  ) +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())

plot_box_g3 <- function() {
  set.seed(42)
  print(fig_box_g3)
}

# ------------------------------------------------------------------------------
# 3. Etapa 3 — Escola e local de moradia: school x address
# ------------------------------------------------------------------------------

# Tabela 6: Tabela de contingência com marginais
tab_sa <- table(
  Escola = dados_rot$escola_rot,
  Residencia = dados_rot$residencia_rot
)
tab_sa_marg <- addmargins(tab_sa, FUN = list(Total = sum), quiet = TRUE)
tab_sa_df <- as.data.frame.matrix(tab_sa_marg) %>%
  tibble::rownames_to_column(var = "Escola")

# Tabela 7: Distribuições condicionais por linha
prop_linha <- 100 * prop.table(tab_sa, margin = 1)
prop_global <- 100 * colSums(tab_sa) / sum(tab_sa)

cond_df <- tibble::tibble(
  Escola = c(rownames(prop_linha), "Total global (marginal)"),
  Urbana = c(
    paste0(fmt_num(prop_linha[1, 1], 2), "% (", tab_sa[1, 1], ")"),
    paste0(fmt_num(prop_linha[2, 1], 2), "% (", tab_sa[2, 1], ")"),
    paste0(fmt_num(prop_global[1], 2), "% (", sum(tab_sa[, 1]), ")")
  ),
  Rural = c(
    paste0(fmt_num(prop_linha[1, 2], 2), "% (", tab_sa[1, 2], ")"),
    paste0(fmt_num(prop_linha[2, 2], 2), "% (", tab_sa[2, 2], ")"),
    paste0(fmt_num(prop_global[2], 2), "% (", sum(tab_sa[, 2]), ")")
  ),
  Total = c(
    paste0("100,00% (", fmt_int(rowSums(tab_sa)[1]), ")"),
    paste0("100,00% (", fmt_int(rowSums(tab_sa)[2]), ")"),
    paste0("100,00% (", fmt_int(n_obs), ")")
  )
)

# Figura 3: Barras proporcionais (100%)
df_cond_plot <- dados_rot %>%
  count(escola_rot, residencia_rot, name = "n") %>%
  group_by(escola_rot) %>%
  mutate(
    prop = n / sum(n),
    rotulo = paste0(fmt_num(100 * prop, 1), "%\n(n = ", n, ")"),
    cor_texto = ifelse(residencia_rot == "Urbana (U)", "#0a0a0a", "#041f15")
  ) %>%
  ungroup()

fig_barras_school_address <- ggplot(df_cond_plot, aes(x = escola_rot, y = prop, fill = residencia_rot)) +
  geom_col(width = 0.56, color = bg_plot, linewidth = 0.9) +
  geom_hline(yintercept = prop_global[2] / 100, linetype = "dashed", color = "#f4f4f5", linewidth = 0.75) +
  geom_label(
    aes(label = rotulo, fill = residencia_rot, color = cor_texto),
    position = position_stack(vjust = 0.5),
    fontface = "bold", size = 3.7, linewidth = 0, label.padding = unit(0.2, "lines"),
    show.legend = FALSE
  ) +
  scale_color_identity() +
  annotate(
    "label", x = 1.5, y = prop_global[2] / 100 + 0.05,
    label = paste0("Média rural global: ", fmt_num(prop_global[2], 1), "%"),
    hjust = 0.5, size = 3.1, color = "#f4f4f5", fill = "#181b20", linewidth = 0.3
  ) +
  scale_y_continuous(labels = label_percent(accuracy = 1), expand = expansion(mult = c(0, 0.04))) +
  scale_fill_manual(name = "Residência (address):", values = c("Urbana (U)" = cor_principal, "Rural (R)" = cor_apoio)) +
  labs(
    title = "Composição Residencial dos Estudantes por Escola",
    subtitle = "Percentuais por linha: GP (n = 423) e MS (n = 226)",
    x = "Escola (school)",
    y = "Proporção na escola (%)",
    caption = "Fonte: student-por.csv. A linha tracejada marca a média rural global (30,4%)."
  )

# Medidas descritivas de associação (sem teste de hipóteses)
n_tot <- sum(tab_sa)
esp_sa <- outer(rowSums(tab_sa), colSums(tab_sa)) / n_tot
qui2_desc <- sum((tab_sa - esp_sa)^2 / esp_sa)
v_cramer <- sqrt(qui2_desc / (n_tot * min(nrow(tab_sa) - 1, ncol(tab_sa) - 1)))
c_pearson <- sqrt(qui2_desc / (qui2_desc + n_tot))
c_max <- sqrt((min(nrow(tab_sa), ncol(tab_sa)) - 1) / min(nrow(tab_sa), ncol(tab_sa)))
c_corrigido <- c_pearson / c_max
diff_pp_urb <- prop_linha[1, 1] - prop_linha[2, 1]

# Tabela 8: Medidas descritivas de associação qualitativa
tabela_assoc_qual <- tibble::tibble(
  `Medida descritiva` = c(
    "Estatística $\\chi^2$ descritiva de Pearson",
    "Coeficiente $V$ de Cramér ($|\\phi|$ em $2 \\times 2$)",
    "Coeficiente de contingência ($C$) e corrigido ($C/C_{\\max}$)",
    "Diferença na fatia urbana (GP $-$ MS)"
  ),
  Valor = c(
    fmt_num(qui2_desc, 2),
    fmt_num(v_cramer, 4),
    paste0(fmt_num(c_pearson, 4), " (", fmt_num(c_corrigido, 4), ")"),
    paste0(fmt_num(diff_pp_urb, 2), " p.p.")
  )
)

# ------------------------------------------------------------------------------
# 4. Etapa 4 — Do primeiro período à nota final: G1 x G3
# ------------------------------------------------------------------------------

# Figura 4: Diagrama de dispersão G1 x G3 (semente fixa 42 para o jitter)
dados_disp <- dados %>%
  mutate(
    id = row_number(),
    Categoria_ponto = factor(
      case_when(
        G3 == 0 ~ "G3 = 0 (n = 15)",
        id %in% c(1, 173, 62) ~ "Discrepâncias (#1, #62, #173)",
        TRUE ~ "Demais estudantes (n = 631)"
      ),
      levels = c("Demais estudantes (n = 631)", "G3 = 0 (n = 15)", "Discrepâncias (#1, #62, #173)")
    )
  )

destaques_rot <- dados_disp %>%
  filter(id %in% c(1, 62, 164, 173)) %>%
  mutate(
    rotulo = case_when(
      id == 1 ~ "#1 (G1=0, G3=11)",
      id == 62 ~ "#62 (G1=10, G3=16)",
      id == 164 ~ "#164 (G1=11, G3=0)",
      id == 173 ~ "#173 (G1=10, G3=1)"
    ),
    x_lab = case_when(id == 1 ~ 0.6, id == 62 ~ 9.4, id == 164 ~ 11.7, id == 173 ~ 9.5),
    y_lab = case_when(id == 1 ~ 12.4, id == 62 ~ 17.5, id == 164 ~ 0.6, id == 173 ~ 2.7),
    alinh = ifelse(id == 173, 1, 0)
  )

fig_disp_g1_g3 <- ggplot(dados_disp, aes(x = G1, y = G3)) +
  geom_abline(aes(slope = 1, intercept = 0, linetype = "Identidade (G3 = G1)"), color = "#71717a", linewidth = 0.75) +
  geom_jitter(aes(color = Categoria_ponto, shape = Categoria_ponto), width = 0.15, height = 0.15, alpha = 0.62, size = 2.1) +
  geom_smooth(aes(linetype = "Tendência linear descritiva"), method = "lm", formula = y ~ x, se = FALSE, color = cor_secundaria, linewidth = 1.0) +
  geom_text(data = destaques_rot, aes(x = x_lab, y = y_lab, label = rotulo, hjust = alinh), size = 3.0, fontface = "bold", color = txt_main) +
  scale_x_continuous(breaks = seq(0, 20, 2), limits = c(-0.5, 20.5)) +
  scale_y_continuous(breaks = seq(0, 20, 2), limits = c(-0.5, 20.5)) +
  scale_color_manual(name = "Observações:", values = c("Demais estudantes (n = 631)" = cor_principal, "G3 = 0 (n = 15)" = cor_alerta, "Discrepâncias (#1, #62, #173)" = cor_destaque)) +
  scale_shape_manual(name = "Observações:", values = c(16, 17, 15)) +
  scale_linetype_manual(name = "Referências:", values = c("Identidade (G3 = G1)" = "dashed", "Tendência linear descritiva" = "solid")) +
  labs(
    title = "Diagrama de Dispersão entre Nota Inicial (G1) e Nota Final (G3)",
    subtitle = "Alinhamento positivo forte ao longo da diagonal, com desvios isolados na base (G3 = 0)",
    x = "Nota do 1º período — G1 (pontos, 0 a 20)",
    y = "Nota final — G3 (pontos, 0 a 20)",
    caption = "Jitter ±0,15 (semente fixa) para reduzir sobreposição. Reta ciano apenas descritiva (sem banda inferencial)."
  ) +
  theme(legend.box = "vertical", legend.spacing.y = unit(2, "pt")) +
  guides(color = guide_legend(nrow = 1), shape = guide_legend(nrow = 1), linetype = guide_legend(nrow = 1))

plot_disp_g1_g3 <- function() {
  set.seed(42)
  print(fig_disp_g1_g3)
}

# Covariância, Pearson e Spearman
cov_g1_g3 <- cov(dados$G1, dados$G3)
cov_desc_g1_g3 <- mean((dados$G1 - mean(dados$G1)) * (dados$G3 - mean(dados$G3)))
r_pearson <- cor(dados$G1, dados$G3, method = "pearson")
r_spearman <- cor(dados$G1, dados$G3, method = "spearman")

# Checagem diagnóstica sem excluir observações da base principal
r_pearson_sem_zero <- cor(dados$G1[dados$G3 > 0], dados$G3[dados$G3 > 0], method = "pearson")
r_spearman_sem_zero <- cor(dados$G1[dados$G3 > 0], dados$G3[dados$G3 > 0], method = "spearman")

# Tabela 9: Covariância e correlações entre G1 e G3
tabela_assoc_quant <- tibble::tibble(
  Medida = c(
    "Covariância $\\text{Cov}(G1, G3)$ (divisor $n-1$; divisor $n$)",
    "Correlação linear de Pearson ($r_P$)",
    "Correlação por postos de Spearman ($r_S$)"
  ),
  Valor = c(
    paste0(fmt_num(cov_g1_g3, 4), " (", fmt_num(cov_desc_g1_g3, 4), ") pontos²"),
    fmt_num(r_pearson, 4),
    fmt_num(r_spearman, 4)
  ),
  `Leitura` = c(
    "Covariação positiva (dependente da escala)",
    "Associação linear positiva forte",
    "Associação monotônica positiva ainda mais intensa"
  )
)

# ------------------------------------------------------------------------------
# 5. Etapa 5 — Desempenho por escola e partição da variância (school x G3)
# ------------------------------------------------------------------------------

# Tabela 10: Medidas resumo por escola
resumo_escola <- dados_rot %>%
  group_by(escola_rot) %>%
  summarise(
    n = n(),
    media = mean(G3),
    mediana = median(G3),
    s = sd(G3),
    q1 = unname(quantile(G3, 0.25)),
    q3 = unname(quantile(G3, 0.75)),
    aiq = IQR(G3),
    minimo = min(G3),
    maximo = max(G3),
    cv = 100 * s / media,
    pct_aprov = 100 * mean(G3 >= 10),
    .groups = "drop"
  )

resumo_escola_exib <- resumo_escola %>%
  transmute(
    Escola = as.character(escola_rot),
    n = fmt_int(n),
    Media = fmt_num(media, 2),
    Mediana = fmt_num(mediana, 2),
    s = fmt_num(s, 2),
    Q1 = fmt_num(q1, 2),
    Q3 = fmt_num(q3, 2),
    AIQ = fmt_num(aiq, 2),
    Min_Max = paste0(minimo, " – ", maximo),
    CV = paste0(fmt_num(cv, 2), "%")
  )

# Figura 5: Boxplot lado a lado por escola (semente fixa 123 para o jitter)
medias_esc_plot <- resumo_escola %>% select(escola_rot, media)

outliers_escola <- dados_rot %>%
  group_by(escola_rot) %>%
  mutate(
    lim_inf = quantile(G3, 0.25) - 1.5 * IQR(G3),
    lim_sup = quantile(G3, 0.75) + 1.5 * IQR(G3)
  ) %>%
  filter(G3 < lim_inf | G3 > lim_sup) %>%
  ungroup()

fig_box_school_g3 <- ggplot(dados_rot, aes(x = escola_rot, y = G3, fill = escola_rot, color = escola_rot)) +
  geom_boxplot(width = 0.46, alpha = 0.22, outlier.shape = NA, linewidth = 0.9) +
  geom_jitter(
    data = outliers_escola,
    aes(x = escola_rot, y = G3, shape = "Atípicas (Tukey)"),
    inherit.aes = FALSE, width = 0.08, height = 0.05, color = cor_alerta, size = 2.5, alpha = 0.9
  ) +
  geom_point(
    data = medias_esc_plot,
    aes(x = escola_rot, y = media, shape = "Média do grupo"),
    inherit.aes = FALSE, color = "#ffffff", size = 3.8
  ) +
  scale_y_continuous(breaks = seq(0, 20, 2), limits = c(-0.5, 20)) +
  scale_fill_manual(values = cores_escola, guide = "none") +
  scale_color_manual(values = cores_escola, guide = "none") +
  scale_shape_manual(name = "Destaques:", values = c("Média do grupo" = 18, "Atípicas (Tukey)" = 16)) +
  labs(
    title = "Comparação das Notas Finais (G3) entre GP e MS",
    subtitle = "Boxplot lado a lado com médias e atípicas internas de cada escola",
    x = "Escola (school)",
    y = "Nota final G3 (pontos, 0 a 20)",
    caption = "GP (n = 423): 5 atípicas inferiores (0, 1, 5, 6, 6) e 1 superior (19). MS (n = 226): 14 atípicas inferiores (todas 0)."
  )

plot_box_school_g3 <- function() {
  set.seed(123)
  print(fig_box_school_g3)
}

# Figura 6: Histogramas de densidade e curvas empíricas por escola
linhas_esc <- resumo_escola %>%
  select(escola_rot, media, mediana) %>%
  pivot_longer(cols = c(media, mediana), names_to = "Medida", values_to = "Valor") %>%
  mutate(Medida = recode(Medida, media = "Média do grupo", mediana = "Mediana do grupo"))

fig_hist_dens_school_g3 <- ggplot(dados_rot, aes(x = G3, fill = escola_rot)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 1, boundary = -0.5, alpha = 0.36, color = bg_plot) +
  geom_density(aes(color = escola_rot), linewidth = 1.0, fill = NA, adjust = 1.1) +
  geom_vline(data = linhas_esc, aes(xintercept = Valor, linetype = Medida), color = "#ffffff", linewidth = 0.85) +
  facet_wrap(~ escola_rot, ncol = 2) +
  scale_x_continuous(breaks = seq(0, 20, 2)) +
  coord_cartesian(xlim = c(-0.6, 20.6)) +
  scale_y_continuous(labels = function(x) fmt_num(x, 2)) +
  scale_fill_manual(values = cores_escola, guide = "none") +
  scale_color_manual(values = cores_escola, guide = "none") +
  scale_linetype_manual(name = "Medidas centrais:", values = c("Média do grupo" = "dashed", "Mediana do grupo" = "solid")) +
  labs(
    title = "Forma e Sobreposição das Distribuições de G3 por Escola",
    subtitle = "Escala de densidade compensa a diferença de tamanho entre GP (423) e MS (226)",
    x = "Nota final G3 (pontos, 0 a 20)",
    y = "Densidade relativa",
    caption = "Fonte: student-por.csv."
  )

# Decomposição descritiva da variância com divisores n e n_j
var_global <- var_desc(dados$G3)
decomp_grupos <- dados_rot %>%
  group_by(escola_rot) %>%
  summarise(n_j = n(), media_j = mean(G3), var_j = var_desc(G3), .groups = "drop")

var_media_pond <- sum(decomp_grupos$n_j * decomp_grupos$var_j) / sum(decomp_grupos$n_j)
var_entre <- sum(decomp_grupos$n_j * (decomp_grupos$media_j - mean(dados$G3))^2) / nrow(dados)
R2_school_g3 <- 1 - (var_media_pond / var_global)
R2_pct <- 100 * R2_school_g3

# Tabela 11: Decomposição da variância e grau de associação R²
tabela_r2 <- tibble::tibble(
  Componente = c(
    "Variância global $\\text{Var}(G3)$ ($n = 649$)",
    "Variância em GP ($n_{\\text{GP}} = 423$) e em MS ($n_{\\text{MS}} = 226$)",
    "Variância média ponderada intragrupos $\\overline{\\text{Var}}(G3)$",
    "Variância entre grupos (conferência: dentro + entre)",
    "Grau de associação $R^2$ (e em percentual)"
  ),
  Valor = c(
    fmt_num(var_global, 4),
    paste0(fmt_num(decomp_grupos$var_j[1], 4), " e ", fmt_num(decomp_grupos$var_j[2], 4)),
    fmt_num(var_media_pond, 4),
    paste0(fmt_num(var_entre, 4), " (soma = ", fmt_num(var_media_pond + var_entre, 4), ")"),
    paste0(fmt_num(R2_school_g3, 4), " (", fmt_num(R2_pct, 2), "%)")
  )
)

# ------------------------------------------------------------------------------
# 6. Etapa 6 — Olhar multivariado: age, absences, G1, G2 e G3
# ------------------------------------------------------------------------------

# Tabela 12: Comparação de escalas e dispersões
vars_multi <- c("age", "absences", "G1", "G2", "G3")
X_multi <- dados[, vars_multi]

escala_tbl <- tibble::tibble(
  Variavel = vars_multi,
  Unidade = c("Anos", "Faltas", "Pontos (0–20)", "Pontos (0–20)", "Pontos (0–20)"),
  Min = sapply(X_multi, min),
  Max = sapply(X_multi, max),
  Amplitude = sapply(X_multi, function(v) max(v) - min(v)),
  Media = sapply(X_multi, mean),
  DP = sapply(X_multi, sd),
  Variancia = sapply(X_multi, var),
  CV = 100 * sapply(X_multi, sd) / sapply(X_multi, mean)
)

escala_tbl_exib <- escala_tbl %>%
  transmute(
    `Variável` = Variavel,
    Unidade,
    `Mín–Máx` = paste0(Min, "–", Max),
    Amplitude = fmt_int(Amplitude),
    `Média` = fmt_num(Media, 2),
    `DP (s)` = fmt_num(DP, 2),
    `Var (s²)` = fmt_num(Variancia, 2),
    `CV` = paste0(fmt_num(CV, 2), "%")
  )

# Tabela 13: Padronização (escores Z) e verificação computacional
Z_multi <- as.data.frame(scale(X_multi))

verif_z <- tibble::tibble(
  `Variável` = paste0("Z_", vars_multi),
  `Média (cient.)` = formatC(sapply(Z_multi, mean), format = "e", digits = 2),
  `Média (6 casas)` = fmt_num(sapply(Z_multi, mean), 6),
  `DP (6 casas)` = fmt_num(sapply(Z_multi, sd), 6),
  `Mín (Z)` = fmt_num(sapply(Z_multi, min), 2),
  `Máx (Z)` = fmt_num(sapply(Z_multi, max), 2)
)

# Tabela 14: Matriz de correlações de Pearson
mat_cor <- cor(X_multi, method = "pearson")

mat_cor_exib <- as.data.frame(mat_cor) %>%
  mutate(across(everything(), ~ fmt_num(.x, 4))) %>%
  tibble::rownames_to_column(var = "Variável")

# Figura 7: Mapa de calor das correlações
cor_long <- as.data.frame(as.table(mat_cor)) %>%
  rename(Var1 = Var1, Var2 = Var2, Correlacao = Freq) %>%
  mutate(
    Var1 = factor(Var1, levels = vars_multi),
    Var2 = factor(Var2, levels = rev(vars_multi)),
    cor_texto = ifelse(Correlacao > 0.45, "#0a0a0a", "#f4f4f5")
  )

fig_heatmap_cor <- ggplot(cor_long, aes(x = Var1, y = Var2, fill = Correlacao)) +
  geom_tile(color = bg_plot, linewidth = 1.4) +
  geom_text(aes(label = fmt_num(Correlacao, 2), color = cor_texto), fontface = "bold", size = 4.2) +
  scale_color_identity() +
  scale_fill_gradient2(
    name = "Pearson (r):", low = "#d94848", mid = "#1b1f26", high = cor_principal,
    midpoint = 0, limits = c(-1, 1), labels = function(x) fmt_num(x, 1)
  ) +
  coord_fixed() +
  labs(
    title = "Mapa de Calor das Correlações Multivariadas",
    subtitle = "Bloco colinear de notas (G1, G2, G3) frente a age e absences (n = 649)",
    x = NULL, y = NULL, caption = "Fonte: student-por.csv."
  ) +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(face = "bold", size = 10.5, color = txt_main),
    axis.text.y = element_text(face = "bold", size = 10.5, color = txt_main)
  )

# Figura 8: Matriz de diagramas de dispersão (base R pairs)
plot_splom_multi <- function() {
  painel_hist <- function(x, ...) {
    usr <- par("usr"); on.exit(par(usr = usr))
    par(usr = c(usr[1:2], 0, 1.55))
    h <- hist(x, plot = FALSE, breaks = 12)
    rect(h$breaks[-length(h$breaks)], 0, h$breaks[-1], h$counts / max(h$counts), col = cor_apoio, border = bg_plot)
  }

  painel_cor <- function(x, y, ...) {
    usr <- par("usr"); on.exit(par(usr = usr))
    par(usr = c(0, 1, 0, 1))
    r <- cor(x, y)
    cor_txt <- if (r >= 0.5) cor_principal else if (r <= -0.1) cor_alerta else "#b4b4bd"
    text(0.5, 0.5, paste0("r = ", fmt_num(r, 2)), cex = 1.15 + 0.9 * abs(r), col = cor_txt, font = 2)
  }

  painel_rotulo <- function(x, y, labels, cex, font, ...) {
    text(0.5, 0.84, labels, cex = 1.05, font = 2, col = txt_main)
  }

  cores_pts <- ifelse(
    dados$school == "GP",
    adjustcolor(cor_principal, alpha.f = 0.44),
    adjustcolor(cor_secundaria, alpha.f = 0.52)
  )

  opar <- par(no.readonly = TRUE)
  on.exit(par(opar), add = TRUE)

  par(bg = bg_plot, fg = "#303640", col.axis = "#b4b4bd", col.lab = txt_main)
  pairs(
    X_multi,
    labels = c("Idade\n(anos)", "Faltas\n(contagem)", "G1\n(pontos)", "G2\n(pontos)", "G3\n(pontos)"),
    lower.panel = function(x, y, ...) points(x, y, pch = 16, cex = 0.68, col = cores_pts),
    diag.panel = painel_hist,
    upper.panel = painel_cor,
    text.panel = painel_rotulo,
    gap = 0.45,
    oma = c(4.6, 3.0, 5.8, 3.0),
    col.axis = "#b4b4bd"
  )
  par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
  plot(0, 0, type = "n", bty = "n", xaxt = "n", yaxt = "n")
  mtext("Matriz de Diagramas de Dispersão das Variáveis Quantitativas (n = 649)", side = 3, line = -2.2, cex = 1.2, font = 2, col = txt_main)
  legend(
    "bottom",
    legend = c("GP (Gabriel Pereira, n = 423)", "MS (Mousinho da Silveira, n = 226)"),
    col = c(cor_principal, cor_secundaria), text.col = txt_main,
    pch = 16, pt.cex = 1.25, horiz = TRUE, bty = "n", cex = 0.95
  )
}

# Distâncias euclidianas no espaço padronizado
dist_centroide <- sqrt(rowSums(Z_multi^2))
id_ref <- which.min(dist_centroide)
mat_dist <- as.matrix(dist(Z_multi, method = "euclidean"))

dist_ref <- mat_dist[id_ref, ]
ord_dist <- order(dist_ref)
ord_dist <- ord_dist[ord_dist != id_ref]

ids_proximas <- head(ord_dist, 3)
ids_distantes <- rev(tail(ord_dist, 3))
ids_comp <- c(id_ref, ids_proximas, ids_distantes)

# Tabela 15: Observação de referência, 3 mais próximas e 3 mais distantes
tabela_dist_df <- tibble::tibble(
  Grupo = c("Referência (típico)", rep("3 mais próximas", 3), rep("3 mais distantes", 3)),
  `Obs. (#)` = ids_comp,
  `Distância d` = fmt_num(dist_ref[ids_comp], 4),
  Escola = dados$school[ids_comp],
  `age` = dados$age[ids_comp],
  `absences` = dados$absences[ids_comp],
  G1 = dados$G1[ids_comp],
  G2 = dados$G2[ids_comp],
  G3 = dados$G3[ids_comp]
)

# Figura 9: Coordenadas paralelas em escores Z
Z_long_todos <- Z_multi %>%
  mutate(id = row_number()) %>%
  pivot_longer(cols = all_of(vars_multi), names_to = "Variavel", values_to = "Z") %>%
  mutate(Variavel = factor(Variavel, levels = vars_multi))

lab_ref  <- paste0("Referência (#", id_ref, ")")
lab_prox <- paste0("3 mais próximas (#", paste(ids_proximas, collapse = ", #"), ")")
lab_dist <- paste0("3 mais distantes (#", paste(ids_distantes, collapse = ", #"), ")")

Z_long_dest <- Z_long_todos %>%
  filter(id %in% ids_comp) %>%
  mutate(
    Grupo = factor(
      case_when(id == id_ref ~ lab_ref, id %in% ids_proximas ~ lab_prox, TRUE ~ lab_dist),
      levels = c(lab_ref, lab_prox, lab_dist)
    ),
    rotulo_fim = ifelse(Variavel == "G3", paste0("#", id), NA_character_)
  )

fig_perfis_distancias <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#71717a", linewidth = 0.65) +
  geom_line(data = Z_long_todos, aes(x = Variavel, y = Z, group = id), color = "#ffffff", alpha = 0.08, linewidth = 0.35) +
  geom_line(data = Z_long_dest, aes(x = Variavel, y = Z, group = id, color = Grupo, linewidth = Grupo, linetype = Grupo)) +
  geom_point(data = Z_long_dest, aes(x = Variavel, y = Z, color = Grupo), size = 2.5) +
  geom_text(
    data = filter(Z_long_dest, !is.na(rotulo_fim) & id %in% c(ids_distantes, id_ref)),
    aes(x = Variavel, y = Z, label = rotulo_fim, color = Grupo),
    nudge_x = 0.14, size = 3.2, fontface = "bold", show.legend = FALSE
  ) +
  scale_color_manual(name = "Perfil:", values = setNames(c(cor_principal, cor_apoio, cor_alerta), c(lab_ref, lab_prox, lab_dist))) +
  scale_linewidth_manual(name = "Perfil:", values = setNames(c(1.35, 0.95, 1.05), c(lab_ref, lab_prox, lab_dist))) +
  scale_linetype_manual(name = "Perfil:", values = setNames(c("solid", "solid", "longdash"), c(lab_ref, lab_prox, lab_dist))) +
  scale_y_continuous(labels = function(x) fmt_num(x, 1)) +
  scale_x_discrete(
    labels = c(age = "Idade\n(Z_age)", absences = "Faltas\n(Z_absences)", G1 = "1º per.\n(Z_G1)", G2 = "2º per.\n(Z_G2)", G3 = "Final\n(Z_G3)"),
    expand = expansion(add = c(0.25, 0.45))
  ) +
  labs(
    title = "Perfis Padronizados: Proximidade e Distância frente à Obs. #554",
    subtitle = "Coordenadas paralelas em escores Z (fundo discreto: todos os 649 alunos)",
    x = "Variáveis padronizadas",
    y = "Escore padronizado Z\n(desvios-padrão da média)",
    caption = "Fonte: student-por.csv. A linha tracejada Z = 0 indica o perfil médio global."
  )

# ------------------------------------------------------------------------------
# 7. Validação completa quando executado diretamente via Rscript scripts_analise.R
# ------------------------------------------------------------------------------
if (sys.nframe() == 0) {
  cat("======================================================================\n")
  cat("VERIFICAÇÃO REPRODUTÍVEL — scripts_analise.R (student-por.csv)\n")
  cat("======================================================================\n\n")

  cat("[Etapa 1] Dimensão e qualidade:\n")
  cat(sprintf("  n = %d | variáveis = %d | NA = %d | duplicadas = %d | fora_domínio = %d\n",
              n_obs, n_vars, n_na_total, n_duplicadas, sum(dominios$Fora_dominio)))
  cat(sprintf("  G3 == 0: %d (MS = %d, GP = %d) | G1 == 0: %d | G2 == 0: %d\n\n",
              n_g3_zero, n_g3_zero_ms, n_g3_zero_gp, n_g1_zero, n_g2_zero))

  cat("[Etapa 2] Univariada de G3:\n")
  cat(sprintf("  Média = %.4f | Md = %.2f | Moda = %d | Q1 = %.2f | Q3 = %.2f | AIQ = %.2f\n",
              media_g3, mediana_g3, moda_g3, q1_g3, q3_g3, aiq_g3))
  cat(sprintf("  s = %.4f | CV = %.2f%% | Mín = %d | Máx = %d | g1 = %.4f | Atípicas inf = %d\n",
              s_g3, cv_g3, min_g3, max_g3, skew_g3, n_out_inf_g3))
  cat(sprintf("  Faixas G3: 0-4=%.2f%% | 5-9=%.2f%% | 10-12=%.2f%% | 13-15=%.2f%% | 16-19=%.2f%%\n\n",
              faixa_0_4, faixa_5_9, faixa_10_12, faixa_13_15, faixa_16_19))

  cat("[Etapa 3] Qualitativas (school x address):\n")
  cat(sprintf("  GP Urbana = %.2f%% (%d/%d) | MS Rural = %.2f%% (%d/%d) | Dif = %.2f p.p.\n",
              prop_linha[1, 1], tab_sa[1, 1], rowSums(tab_sa)[1],
              prop_linha[2, 2], tab_sa[2, 2], rowSums(tab_sa)[2], diff_pp_urb))
  cat(sprintf("  chi2_desc = %.4f | V de Cramér = %.4f | C = %.4f | C_corr = %.4f\n\n",
              qui2_desc, v_cramer, c_pearson, c_corrigido))

  cat("[Etapa 4] Quantitativas (G1 x G3):\n")
  cat(sprintf("  Cov(n-1) = %.4f | Cov(n) = %.4f | r_P = %.4f | r_S = %.4f\n",
              cov_g1_g3, cov_desc_g1_g3, r_pearson, r_spearman))
  cat(sprintf("  Diagnóstico (G3 > 0): r_P = %.4f | r_S = %.4f\n\n",
              r_pearson_sem_zero, r_spearman_sem_zero))

  cat("[Etapa 5] school x G3 e decomposição descritiva da variância (n e n_j):\n")
  print(resumo_escola_exib)
  cat(sprintf("  Var(G3) = %.4f | Var_GP = %.4f | Var_MS = %.4f | Var_pond = %.4f | Var_entre = %.4f\n",
              var_global, decomp_grupos$var_j[1], decomp_grupos$var_j[2], var_media_pond, var_entre))
  cat(sprintf("  Soma (dentro + entre) = %.4f | R² = %.4f (%.2f%%)\n\n",
              var_media_pond + var_entre, R2_school_g3, R2_pct))

  cat("[Etapa 6] Multivariada (age, absences, G1, G2, G3):\n")
  print(verif_z)
  cat("\n  Matriz de correlações de Pearson:\n")
  print(round(mat_cor, 4))
  cat("\n  Distâncias euclidianas em Z (referência #554):\n")
  print(tabela_dist_df)

  # Teste empírico de renderização de todas as 9 figuras em dispositivo temporário
  tmp_pdf <- tempfile(fileext = ".pdf")
  pdf(tmp_pdf, width = 8.4, height = 6.2)
  print(fig_hist_g3)
  plot_box_g3()
  print(fig_barras_school_address)
  plot_disp_g1_g3()
  plot_box_school_g3()
  print(fig_hist_dens_school_g3)
  print(fig_heatmap_cor)
  plot_splom_multi()
  print(fig_perfis_distancias)
  dev.off()
  unlink(tmp_pdf)

  cat("\n[OK] Todas as 15 tabelas e 9 figuras foram executadas e validadas sem erros.\n")
}
