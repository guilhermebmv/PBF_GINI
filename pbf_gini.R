# ======================== CONFIGURAÇÃO: altere apenas este bloco ========================
# Pacotes: PNADcIBGE (microdados), dplyr, tidyr e ggplot2 e, como pacote extra,
# sidrar (só para baixar o INPC do SIDRA, usado nas linhas de pobreza do TD 2499).
# Pasta onde os dados e os resultados serão gravados.
pasta <- "C:/PBF_TD2499"
# Anos da 1ª visita (série principal do trabalho; o IBGE não publicou 1ª visita de 2020 e 2021).
anos_v1 <- c(2017, 2019, 2022, 2023, 2024, 2025)
# Anos da 5ª visita (a única que cobre 2020 e 2021, anos da pandemia e do Auxílio Emergencial).
anos_v5 <- c(2017, 2019, 2020, 2021, 2022, 2025)
# Períodos (ano inicial, ano final). Cada período é calculado em cada visita que tenha os dois anos.
periodos <- list(c(2017, 2021), c(2017, 2022), c(2017, 2025), c(2019, 2020), c(2019, 2021),
                 c(2019, 2022), c(2019, 2025), c(2020, 2021), c(2021, 2022), c(2022, 2025),
                 c(2023, 2025))
# Par de anos detalhado linha por linha no anexo (1ª visita).
par_anexo <- c(2019, 2025)
# Ano de preços do deflator da PNAD Contínua (rendas a preços médios deste ano).
ano_deflator <- 2025
# Pesos de replicação usados nos erros-padrão (200 = todos; 0 = sem erro-padrão, bem mais rápido).
replicas <- 200
# Salário mínimo de cada ano (R$); em anos com mais de um valor, informe todos.
sal_min <- list(`2017` = 937, `2018` = 954, `2019` = 998, `2020` = c(1039, 1045), `2021` = 1100,
                `2022` = 1212, `2023` = c(1302, 1320), `2024` = 1412, `2025` = 1518)
# =========================================================================================

options(timeout = 3600, scipen = 999)
dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
setwd(pasta)
for (p in c("dados_pnad", "resultados", "tabelas", "anexo", "graficos")) dir.create(p, showWarnings = FALSE)
for (p in c("PNADcIBGE", "dplyr", "tidyr", "ggplot2", "sidrar")) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(PNADcIBGE)
library(dplyr)
library(tidyr)
library(ggplot2)
library(sidrar)

vars <- c("V2005", "VD4019", "VD5008", "V5001A", "V5001A2", "V5002A", "V5002A2",
          "V5003A", "V5003A2", "V5004A", "V5004A2")
fontes <- c(f_trab = "Trabalho", f_prev = "Previdência acima do SM", f_1sm = "Transferências de 1 SM",
            f_pbf = "Bolsa Família", f_prog = "Outros programas sociais", f_outras = "Outras rendas")
regioes <- c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste")
siglas <- c(`11` = "RO", `12` = "AC", `13` = "AM", `14` = "RR", `15` = "PA", `16` = "AP", `17` = "TO",
            `21` = "MA", `22` = "PI", `23` = "CE", `24` = "RN", `25` = "PB", `26` = "PE", `27` = "AL",
            `28` = "SE", `29` = "BA", `31` = "MG", `32` = "ES", `33` = "RJ", `35` = "SP", `41` = "PR",
            `42` = "SC", `43` = "RS", `50` = "MS", `51` = "MT", `52` = "GO", `53` = "DF")

inpc <- function(periodo) {
  x <- get_sidra(x = 1736, period = periodo)
  mean(x$Valor[grepl("Número-índice", x$Variável)])
}
inpc_jun2018 <- inpc("201806")

le_pnad <- function(ano, visita) {
  tryCatch(get_pnadc(year = ano, interview = visita, vars = vars, labels = FALSE,
                     deflator = TRUE, defyear = ano_deflator, design = FALSE,
                     savedir = "dados_pnad", reload = FALSE),
           error = function(e) NULL)
}

prepara <- function(dados, ano) {
  sm <- sal_min[[as.character(ano)]]
  z <- function(x) ifelse(is.na(x), 0, x)
  dados %>%
    mutate(across(all_of(c(vars, "UF")), as.numeric)) %>%
    filter(!V2005 %in% 17:19) %>%
    mutate(prev = ifelse(V5004A %in% 1, z(V5004A2), 0),
           prev_1sm = ifelse(prev >= 0.98 * min(sm) & prev <= 1.02 * max(sm), prev, 0),
           bpc = ifelse(V5001A %in% 1, z(V5001A2), 0),
           pbf = ifelse(V5002A %in% 1, z(V5002A2), 0),
           prog = ifelse(V5003A %in% 1, z(V5003A2), 0)) %>%
    group_by(ID_DOMICILIO) %>%
    mutate(n_mor = n(),
           f_trab = sum(z(VD4019)) / n_mor,
           f_prev = sum(prev - prev_1sm) / n_mor,
           f_1sm = sum(prev_1sm + bpc) / n_mor,
           f_pbf = sum(pbf) / n_mor,
           f_prog = sum(prog) / n_mor,
           pbf_dom = sum(pbf),
           benef = any(V5002A %in% 1)) %>%
    ungroup() %>%
    filter(!is.na(VD5008)) %>%
    mutate(rdpc = VD5008,
           f_outras = rdpc - f_trab - f_prev - f_1sm - f_pbf - f_prog,
           regiao = regioes[UF %/% 10],
           uf = siglas[as.character(UF)],
           resp = V2005 == 1)
}

deflaciona <- function(d) {
  d %>%
    mutate(f_trab = f_trab * CO2,
           across(c(f_prev, f_1sm, f_pbf, f_prog, f_outras, pbf_dom), ~ .x * CO2e),
           rdpc = f_trab + f_prev + f_1sm + f_pbf + f_prog + f_outras)
}

fila <- function(y) {
  o <- order(y)
  ys <- y[o]
  list(o = o, inicio = match(ys, ys), fim = length(ys) + 1 - match(ys, rev(ys)))
}

posicao <- function(f, w) {
  ws <- w[f$o]
  cw <- cumsum(ws)
  p <- numeric(length(w))
  p[f$o] <- ((cw - ws)[f$inicio] + cw[f$fim]) / 2 / cw[length(cw)]
  p
}

conc <- function(x, w, p) {
  s <- sum(w * x)
  if (s == 0) return(0)
  2 * sum(w * x * p) / s - 1
}

decompoe <- function(X, w, p) {
  wX <- w * X
  s <- colSums(wX)
  C <- 2 * colSums(p * wX) / s - 1
  C[s == 0] <- 0
  data.frame(fonte = unname(fontes), media = s[names(fontes)] / sum(w),
             phi = s[names(fontes)] / s[["rdpc"]], C = C[names(fontes)], G = C[["rdpc"]])
}

fgt <- function(y, linha, alfa) ifelse(y < linha, ((linha - y) / linha)^alfa, 0)

auxiliares <- function(d, fator, completo) {
  sem <- cbind(pbf = pmax(d$rdpc - d$f_pbf, 0),
               prog = pmax(d$rdpc - d$f_prog, 0),
               ambos = pmax(d$rdpc - d$f_pbf - d$f_prog, 0))
  grupos <- c(split(seq_len(nrow(d)), d$regiao), split(seq_len(nrow(d)), d$uf))
  l89 <- 89 * fator
  l178 <- 178 * fator
  list(d = d, completo = completo, fator = fator,
       X = as.matrix(d[, c("rdpc", names(fontes))]),
       fila = fila(d$rdpc),
       sem = sem,
       fila_sem = list(pbf = fila(sem[, "pbf"]), prog = fila(sem[, "prog"]), ambos = fila(sem[, "ambos"])),
       grupos = grupos,
       recorte = ifelse(names(grupos) %in% regioes, "Região", "UF"),
       filas_g = lapply(grupos, function(i) fila(d$rdpc[i])),
       pob = cbind(ext_com = fgt(d$rdpc, l89, 0), ext_sem = fgt(sem[, "pbf"], l89, 0),
                   pob_com = fgt(d$rdpc, l178, 0), pob_sem = fgt(sem[, "pbf"], l178, 0),
                   hiato_com = fgt(d$rdpc, l89, 1), hiato_sem = fgt(sem[, "pbf"], l89, 1),
                   sev_com = fgt(d$rdpc, l89, 2), sev_sem = fgt(sem[, "pbf"], l89, 2)))
}

pobreza_focalizacao <- function(a, w, p, p_sem) {
  d <- a$d
  f <- colSums(w * a$pob) / sum(w) * 100
  fs <- a$fila_sem$pbf
  cw <- cumsum(w[fs$o])
  acum <- cw[fs$fim] / cw[length(cw)]
  p20 <- logical(length(w))
  p20[fs$o] <- acum <= min(acum[acum >= 0.2])
  wr <- w[d$resp]
  bf <- d$benef[d$resp]
  um <- d$n_mor[d$resp] == 1
  incid <- conc(d$f_pbf, w, p_sem)
  concent <- conc(d$f_pbf, w, p)
  c(f,
    red_ext = (1 - f[["ext_com"]] / f[["ext_sem"]]) * 100,
    red_pob = (1 - f[["pob_com"]] / f[["pob_sem"]]) * 100,
    red_hiato = (1 - f[["hiato_com"]] / f[["hiato_sem"]]) * 100,
    red_sev = (1 - f[["sev_com"]] / f[["sev_sem"]]) * 100,
    q20 = max(a$sem[p20, "pbf"]),
    pess_20_mi = sum(w * p20) / 1e6,
    pess_20_benef_mi = sum(w * p20 * d$benef) / 1e6,
    cobert_20 = sum(w * p20 * d$benef) / sum(w * p20) * 100,
    pbf_total_mi = sum(w * d$f_pbf) / 1e6,
    pbf_20_mi = sum(w * d$f_pbf * p20) / 1e6,
    parc_20 = sum(w * d$f_pbf * p20) / sum(w * d$f_pbf) * 100,
    incid = incid,
    concent = concent,
    dist_ci = concent - incid,
    n_dom_bf = sum(wr * bf) / 1e6,
    n_dom_bf_1 = sum(wr * bf * um) / 1e6,
    dom_bf = sum(wr * bf) / sum(wr) * 100,
    unipes = sum(wr * bf * um) / sum(wr * bf) * 100,
    bf_medio_real = sum(wr * bf * d$pbf_dom[d$resp]) / sum(wr * bf) / a$fator)
}

calcula <- function(a, w, r) {
  p <- posicao(a$fila, w)
  tot <- sum(w * a$X[, "rdpc"])
  brasil <- decompoe(a$X, w, p)
  brasil$recorte <- "Brasil"
  brasil$grupo <- "Brasil"
  brasil$pop <- 1
  brasil$phi_g <- brasil$phi
  brasil$phiC_g <- brasil$phi * brasil$C
  partes <- lapply(seq_along(a$grupos), function(k) {
    i <- a$grupos[[k]]
    Xi <- a$X[i, names(fontes), drop = FALSE]
    t <- decompoe(a$X[i, , drop = FALSE], w[i], posicao(a$filas_g[[k]], w[i]))
    t$recorte <- a$recorte[k]
    t$grupo <- names(a$grupos)[k]
    t$pop <- sum(w[i]) / sum(w)
    t$phi_g <- colSums(w[i] * Xi) / tot
    t$phiC_g <- colSums(w[i] * (2 * p[i] - 1) * Xi) / tot
    t
  })
  dec <- bind_rows(brasil, partes)
  dec$G_nac <- brasil$G[1]
  dec$rep <- r
  ps <- lapply(a$fila_sem, posicao, w = w)
  wr <- w[a$d$resp]
  bf <- a$d$benef[a$d$resp]
  ind <- c(gini = brasil$G[1],
           gini_sem_pbf = conc(a$sem[, "pbf"], w, ps$pbf),
           gini_sem_prog = conc(a$sem[, "prog"], w, ps$prog),
           gini_sem_ambos = conc(a$sem[, "ambos"], w, ps$ambos),
           media_rdpc = tot / sum(w),
           bf_medio = sum(wr * bf * a$d$pbf_dom[a$d$resp]) / sum(wr * bf))
  if (a$completo) ind <- c(ind, pobreza_focalizacao(a, w, p, ps$pbf))
  list(dec = dec, ind = data.frame(indicador = names(ind), valor = unname(ind), rep = r))
}

rodadas <- data.frame(ano = c(anos_v1, anos_v5), visita = c(rep(1, length(anos_v1)), rep(5, length(anos_v5))))
rodadas$serie <- paste0(rodadas$visita, "ª visita")
DEC <- list()
IND <- list()
fatores <- list()

for (i in seq_len(nrow(rodadas))) {
  ano <- rodadas$ano[i]
  serie <- rodadas$serie[i]
  t0 <- Sys.time()
  bruto <- le_pnad(ano, rodadas$visita[i])
  if (is.null(bruto) || !"V1032" %in% names(bruto)) {
    message("Sem microdados para ", ano, ", ", serie, ". Pulando.")
    next
  }
  base <- prepara(bruto, ano)
  rm(bruto)
  pesos <- as.matrix(base[, c("V1032", sprintf("V1032%03d", seq_len(replicas)))])
  fator <- inpc(paste0(ano, "01-", ano, "12")) / inpc_jun2018
  fatores[[length(fatores) + 1]] <- tibble(ano = ano, fator_inpc = fator, linha_89 = 89 * fator, linha_178 = 178 * fator)
  versoes <- list(nominal = base)
  if (all(c("CO2", "CO2e") %in% names(base))) versoes$deflacionada <- deflaciona(base)
  for (renda in names(versoes)) {
    a <- auxiliares(versoes[[renda]], fator, renda == "nominal")
    res <- lapply(0:replicas, function(r) calcula(a, pesos[, r + 1], r))
    marca <- function(t) mutate(t, serie = serie, ano = ano, renda = renda)
    DEC[[length(DEC) + 1]] <- marca(bind_rows(lapply(res, function(x) x$dec)))
    IND[[length(IND) + 1]] <- marca(bind_rows(lapply(res, function(x) x$ind)))
    if (renda == "nominal" && serie == "1ª visita" && ano %in% par_anexo) {
      p0 <- posicao(a$fila, pesos[, 1])
      g <- pmin(1000, floor(p0 * 1000) + 1)
      wX <- pesos[, 1] * a$X
      mil <- data.frame(grupo = sort(unique(g)), peso = rowsum(pesos[, 1], g)[, 1], rowsum(wX, g))
      names(mil) <- c("grupo", "peso", "renda_total", unname(fontes))
      write.csv2(mil, paste0("anexo/milesimos_", ano, ".csv"), row.names = FALSE, fileEncoding = "UTF-8")
    }
  }
  rm(base, pesos, versoes, a, res)
  gc()
  message(ano, ", ", serie, ": concluído em ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min.")
}

DEC <- bind_rows(DEC)
IND <- bind_rows(IND)
fatores <- distinct(bind_rows(fatores))

est <- function(x) x[1]
ep <- function(x) if (length(x) > 2 && !is.na(x[1])) sqrt(sum((x[-1] - x[1])^2) / (length(x) - 2)) else NA
ic_inf <- function(x) if (length(x) > 2 && !is.na(x[1])) quantile(x[-1], 0.025, names = FALSE, na.rm = TRUE) else NA
ic_sup <- function(x) if (length(x) > 2 && !is.na(x[1])) quantile(x[-1], 0.975, names = FALSE, na.rm = TRUE) else NA
resume <- function(tab, grupos, vars) {
  tab %>%
    arrange(rep) %>%
    group_by(across(all_of(grupos))) %>%
    summarise(across(all_of(vars), list(est = est, ep = ep, ic_inf = ic_inf, ic_sup = ic_sup)), .groups = "drop")
}
junta <- function(tab, chaves) {
  bind_rows(lapply(periodos, function(p) {
    inner_join(filter(tab, ano == p[1]), filter(tab, ano == p[2]), by = chaves, suffix = c("_a", "_b")) %>%
      mutate(periodo = paste0(p[1], "–", p[2]))
  }))
}
nomes_per <- sapply(periodos, function(p) paste0(p[1], "–", p[2]))
grava <- function(t, arq) write.csv2(t, arq, row.names = FALSE, fileEncoding = "UTF-8")

ind_res <- resume(IND, c("serie", "renda", "ano", "indicador"), "valor")
grava(ind_res, "resultados/indicadores_por_ano.csv")

fontes_ano <- DEC %>%
  filter(recorte == "Brasil") %>%
  mutate(parcela_G = phi * C / G * 100) %>%
  resume(c("serie", "renda", "ano", "fonte"), c("media", "phi", "C", "G", "parcela_G"))
grava(fontes_ano, "resultados/fontes_por_ano.csv")

din <- junta(DEC, c("serie", "renda", "recorte", "grupo", "fonte", "rep")) %>%
  mutate(ef_conc = (phi_a + phi_b) / 2 * (C_b - C_a),
         ef_part = ((C_a + C_b) / 2 - (G_a + G_b) / 2) * (phi_b - phi_a),
         ef_total = ef_conc + ef_part,
         dG = G_b - G_a,
         contrib = ef_total / dG * 100)
din_res <- resume(din, c("serie", "renda", "recorte", "grupo", "periodo", "fonte"),
                  c("phi_a", "phi_b", "C_a", "C_b", "G_a", "G_b", "dG", "ef_conc", "ef_part", "ef_total", "contrib"))
grava(filter(din_res, recorte == "Brasil"), "resultados/decomposicao_periodos.csv")
grava(filter(din_res, recorte != "Brasil"), "resultados/decomposicao_dentro_regioes_ufs.csv")

reg <- junta(filter(DEC, recorte != "Brasil"), c("serie", "renda", "recorte", "grupo", "fonte", "rep")) %>%
  mutate(ef = (phiC_g_b - phiC_g_a) - (G_nac_a + G_nac_b) / 2 * (phi_g_b - phi_g_a),
         dG_nac = G_nac_b - G_nac_a,
         contrib_pp = ef / dG_nac * 100) %>%
  group_by(serie, renda, recorte, periodo, fonte, rep) %>%
  mutate(pct_do_efeito_da_fonte = ef / sum(ef) * 100) %>%
  ungroup()
reg_res <- resume(reg, c("serie", "renda", "recorte", "grupo", "periodo", "fonte"),
                  c("pop_a", "pop_b", "phi_g_a", "phi_g_b", "ef", "contrib_pp", "pct_do_efeito_da_fonte"))
grava(reg_res, "resultados/regioes_ufs_parcela_do_efeito_nacional.csv")

reg_ano <- DEC %>%
  filter(recorte != "Brasil") %>%
  inner_join(filter(DEC, recorte == "Brasil") %>% select(serie, ano, renda, rep, fonte, phi_nac = phi),
             by = c("serie", "ano", "renda", "rep", "fonte")) %>%
  mutate(pct_da_renda_da_fonte = phi_g / phi_nac * 100, pop = pop * 100) %>%
  resume(c("serie", "renda", "ano", "recorte", "grupo", "fonte"), c("pop", "pct_da_renda_da_fonte", "phi", "C", "G"))
grava(reg_ano, "resultados/regioes_ufs_por_ano.csv")

cf <- IND %>%
  filter(indicador %in% c("gini_sem_pbf", "gini_sem_prog", "gini_sem_ambos")) %>%
  rename(gini_sem = valor) %>%
  inner_join(filter(IND, indicador == "gini") %>% select(serie, ano, renda, rep, gini = valor),
             by = c("serie", "ano", "renda", "rep")) %>%
  junta(c("serie", "renda", "indicador", "rep")) %>%
  mutate(dG = gini_b - gini_a,
         dG_sem = gini_sem_b - gini_sem_a,
         efeito = dG - dG_sem,
         contrib = efeito / dG * 100,
         retirado = recode(indicador, gini_sem_pbf = "Bolsa Família", gini_sem_prog = "Outros programas sociais",
                           gini_sem_ambos = "Bolsa Família + outros programas"))
cf_res <- resume(cf, c("serie", "renda", "periodo", "retirado"),
                 c("gini_a", "gini_sem_a", "gini_b", "gini_sem_b", "dG", "dG_sem", "efeito", "contrib"))
grava(cf_res, "resultados/contrafactual_periodos.csv")

base_dif <- IND %>% filter(ano == par_anexo[1]) %>% select(serie, renda, indicador, rep, valor_base = valor)
dif <- IND %>%
  filter(ano != par_anexo[1]) %>%
  inner_join(base_dif, by = c("serie", "renda", "indicador", "rep")) %>%
  mutate(diferenca = valor - valor_base) %>%
  resume(c("serie", "renda", "ano", "indicador"), "diferenca") %>%
  mutate(p_valor = 2 * pnorm(-abs(diferenca_est / diferenca_ep)))
grava(dif, paste0("resultados/diferencas_vs_", par_anexo[1], ".csv"))

ibge <- tibble(ano = c(2017, 2019, 2022, 2023, 2024, 2025),
               serie = c("1ª visita", "1ª visita", "5ª visita", "1ª visita", "1ª visita", "1ª visita"),
               gini_ibge = c(0.539, 0.543, 0.517, 0.517, 0.504, 0.511))
validacao <- ind_res %>%
  filter(indicador == "gini", renda == "nominal") %>%
  inner_join(ibge, by = c("ano", "serie")) %>%
  transmute(ano, serie, gini = round(valor_est, 3), gini_ibge, diferenca = gini - gini_ibge)
grava(validacao, "resultados/validacao_ibge.csv")
td_2017 <- tibble(indicador = c("ext_sem", "ext_com", "pob_sem", "pob_com", "gini_sem_pbf", "gini", "incid", "concent"),
                  TD_2499 = c(6.6, 4.9, 10.6, 9.1, 0.557, 0.549, -0.67, -0.63))
grava(ind_res %>% filter(ano == 2017, serie == "1ª visita", renda == "nominal") %>%
        inner_join(td_2017, by = "indicador") %>% transmute(indicador, TD_2499, nossa_estimativa = valor_est),
      "resultados/validacao_2017_vs_TD.csv")
grava(fatores, "resultados/inpc_e_linhas.csv")
writeLines(capture.output(sessionInfo()), "resultados/sessao_R.txt")

anos1 <- sort(unique(ind_res$ano[ind_res$serie == "1ª visita"]))
tabela_anos <- function(itens, rotulos, k) {
  ind_res %>%
    filter(serie == "1ª visita", renda == "nominal", indicador %in% itens) %>%
    mutate(Indicador = rotulos[match(indicador, itens)],
           valor = round(valor_est, k[match(indicador, itens)])) %>%
    arrange(match(indicador, itens), ano) %>%
    select(Indicador, ano, valor) %>%
    pivot_wider(names_from = ano, values_from = valor)
}
grava(tabela_anos(c("ext_sem", "ext_com", "red_ext", "red_pob", "hiato_sem", "hiato_com", "sev_sem", "sev_com", "bf_medio_real"),
                  c("Extrema pobreza sem PBF (%)", "Extrema pobreza observada (%)", "Redução da extrema pobreza (%)",
                    "Redução da pobreza (%)", "P1 sem PBF", "P1 observado", "P2 sem PBF", "P2 observado",
                    "Benefício médio por domicílio (R$ de jun./2018)"),
                  c(1, 1, 1, 1, 1, 1, 1, 1, 0)), "tabelas/Tabela_1_pobreza.csv")
grava(tabela_anos(c("parc_20", "cobert_20", "unipes", "incid", "concent", "dist_ci"),
                  c("Recursos recebidos pelos 20% mais pobres (%)", "Cobertura dos 20% mais pobres (%)",
                    "Domicílios beneficiários com um morador (%)", "Coeficiente de incidência",
                    "Coeficiente de concentração", "Distância (H3)"),
                  c(1, 1, 1, 3, 3, 3)), "tabelas/Tabela_2_focalizacao.csv")

per_anexo <- paste0(par_anexo[1], "–", par_anexo[2])
br <- din_res %>% filter(recorte == "Brasil", renda == "nominal")
grava(br %>% filter(serie == "1ª visita", periodo == per_anexo) %>%
        transmute(Fonte = fonte, phi_inicial_pct = round(phi_a_est * 100, 1), phi_final_pct = round(phi_b_est * 100, 1),
                  C_inicial = round(C_a_est, 3), C_final = round(C_b_est, 3),
                  efeito_concentracao = round(ef_conc_est, 4), efeito_participacao = round(ef_part_est, 4),
                  contribuicao_pct = round(contrib_est, 1), ic_inf = round(contrib_ic_inf, 1), ic_sup = round(contrib_ic_sup, 1)),
      "tabelas/Tabela_3_decomposicao.csv")
variacao <- br %>%
  filter(fonte == "Bolsa Família") %>%
  transmute(Serie = serie, Periodo = periodo, variacao_gini = round(dG_est, 3),
            vg_ic_inf = round(dG_ic_inf, 3), vg_ic_sup = round(dG_ic_sup, 3))
grava(bind_rows(br %>% filter(fonte == "Bolsa Família") %>% mutate(metodo = "TD"),
                cf_res %>% filter(renda == "nominal", retirado == "Bolsa Família") %>% mutate(metodo = "contrafactual")) %>%
        transmute(Serie = serie, Periodo = periodo, metodo, PBF_pct = round(contrib_est, 1),
                  ic_inf = round(contrib_ic_inf, 1), ic_sup = round(contrib_ic_sup, 1)) %>%
        pivot_wider(names_from = metodo, values_from = c(PBF_pct, ic_inf, ic_sup)) %>%
        left_join(variacao, by = c("Serie", "Periodo")) %>%
        select(Serie, Periodo, variacao_gini, vg_ic_inf, vg_ic_sup, ends_with("_TD"), ends_with("_contrafactual")) %>%
        arrange(Serie, match(Periodo, nomes_per)),
      "tabelas/Tabela_4_periodos.csv")
grava(br %>% arrange(serie, match(periodo, nomes_per)) %>%
        transmute(Serie = serie, Periodo = periodo, Fonte = fonte, variacao_gini = round(dG_est, 3),
                  efeito_total = round(ef_total_est, 4), ep_efeito = round(ef_total_ep, 4),
                  contribuicao_pct = round(contrib_est, 1), ic_inf = round(contrib_ic_inf, 1), ic_sup = round(contrib_ic_sup, 1)),
      "tabelas/Tabela_5_fontes_por_periodo.csv")
grava(fontes_ano %>% filter(renda == "nominal") %>% arrange(serie, ano) %>%
        transmute(Serie = serie, Ano = ano, Fonte = fonte, renda_media = round(media_est, 0), phi_pct = round(phi_est * 100, 1),
                  C = round(C_est, 3), pct_do_gini = round(parcela_G_est, 1)),
      "tabelas/Tabela_6_peso_das_fontes_por_ano.csv")
grava(reg_res %>% filter(renda == "nominal", fonte == "Bolsa Família") %>%
        arrange(serie, match(periodo, nomes_per), recorte, desc(ef_est)) %>%
        transmute(Serie = serie, Periodo = periodo, Recorte = recorte, Grupo = grupo,
                  pop_final_pct = round(pop_b_est * 100, 1), efeito_no_gini_nacional = round(ef_est, 4), ep = round(ef_ep, 4),
                  pct_do_efeito_do_PBF = round(pct_do_efeito_da_fonte_est, 1),
                  pontos_da_contribuicao_nacional = round(contrib_pp_est, 1)),
      "tabelas/Tabela_7_PBF_regioes_ufs.csv")
grava(din_res %>% filter(recorte == "Região", renda == "nominal", fonte == "Bolsa Família") %>%
        arrange(serie, match(periodo, nomes_per), grupo) %>%
        transmute(Serie = serie, Periodo = periodo, Regiao = grupo, gini_inicial = round(G_a_est, 3), gini_final = round(G_b_est, 3),
                  variacao_gini = round(dG_est, 3), PBF_contribuicao_pct = round(contrib_est, 1),
                  ic_inf = round(contrib_ic_inf, 1), ic_sup = round(contrib_ic_sup, 1)),
      "tabelas/Tabela_8_PBF_dentro_de_cada_regiao.csv")
defl <- din_res %>% filter(recorte == "Brasil", fonte == "Bolsa Família")
grava(defl %>%
        transmute(Serie = serie, Periodo = periodo, renda, variacao_gini = round(dG_est, 3),
                  PBF_pct = round(contrib_est, 1), ic_inf = round(contrib_ic_inf, 1), ic_sup = round(contrib_ic_sup, 1)) %>%
        arrange(desc(renda)) %>%
        pivot_wider(names_from = renda, values_from = c(variacao_gini, PBF_pct, ic_inf, ic_sup)) %>%
        arrange(Serie, match(Periodo, nomes_per)),
      "tabelas/Tabela_9_deflator.csv")
grava(ind_res %>%
        filter(indicador %in% c("gini", "media_rdpc", "bf_medio")) %>%
        transmute(Serie = serie, Ano = ano, indicador, renda, valor = round(valor_est, 3)) %>%
        arrange(desc(renda)) %>%
        pivot_wider(names_from = renda, values_from = valor) %>%
        arrange(Serie, Ano, indicador),
      "tabelas/Tabela_10_nominal_vs_deflator_por_ano.csv")

if (all(par_anexo %in% anos1)) {
  a1 <- fontes_ano %>% filter(serie == "1ª visita", renda == "nominal", ano %in% par_anexo)
  grava(a1 %>% transmute(Ano = ano, Fonte = fonte, renda_media = round(media_est, 2), phi = round(phi_est, 4), C = round(C_est, 4),
                         phi_x_C = round(phi_est * C_est, 4), G = round(G_est, 4), pct_do_gini = round(parcela_G_est, 1)),
        "anexo/Tabela_A1_estatica.csv")
  a2 <- br %>% filter(serie == "1ª visita", periodo == per_anexo)
  grava(a2 %>% transmute(Fonte = fonte, m_phi = round((phi_a_est + phi_b_est) / 2, 4), d_C = round(C_b_est - C_a_est, 4),
                         efeito_concentracao = round(ef_conc_est, 4),
                         m_C_menos_m_G = round((C_a_est + C_b_est) / 2 - (G_a_est + G_b_est) / 2, 4),
                         d_phi = round(phi_b_est - phi_a_est, 4), efeito_participacao = round(ef_part_est, 4),
                         efeito_total = round(ef_total_est, 4), pct_de_dG = round(contrib_est, 1),
                         ic_inf = round(contrib_ic_inf, 1), ic_sup = round(contrib_ic_sup, 1),
                         m_G = round((G_a_est + G_b_est) / 2, 4), dG = round(dG_est, 4)),
        "anexo/Tabela_A2_dinamica.csv")
  grava(cf_res %>% filter(serie == "1ª visita", renda == "nominal", periodo == per_anexo),
        "anexo/Tabela_A3_contrafactual.csv")
  grava(ind_res %>% filter(serie == "1ª visita", renda == "nominal", ano %in% par_anexo,
                           indicador %in% c("ext_sem", "ext_com", "red_ext", "hiato_sem", "hiato_com", "red_hiato",
                                            "sev_sem", "sev_com", "red_sev", "pob_sem", "pob_com", "red_pob")) %>%
          inner_join(fatores, by = "ano"),
        "anexo/Tabela_A4_pobreza.csv")
  grava(ind_res %>% filter(serie == "1ª visita", renda == "nominal", ano %in% par_anexo,
                           indicador %in% c("q20", "pess_20_mi", "pess_20_benef_mi", "cobert_20", "pbf_total_mi", "pbf_20_mi",
                                            "parc_20", "incid", "concent", "dist_ci", "n_dom_bf", "n_dom_bf_1", "unipes", "bf_medio_real")),
        "anexo/Tabela_A5_focalizacao.csv")
}

cores <- c("Trabalho" = "#1B2A5C", "Previdência acima do SM" = "#5B7BC0", "Transferências de 1 SM" = "#9DB4E6",
           "Bolsa Família" = "#B8862B", "Outros programas sociais" = "#E3B868", "Outras rendas" = "#A0A0A0")
fonte_txt <- "Elaboração própria com microdados da PNAD Contínua anual (IBGE)."
tema <- theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", legend.title = element_blank(), panel.grid.minor = element_blank(),
        plot.caption = element_text(hjust = 0, color = "grey40"))
salva <- function(g, nome, w = 10, h = 6) ggsave(file.path("graficos", nome), g, width = w, height = h, dpi = 300, bg = "white")

g1 <- br %>%
  mutate(periodo = factor(periodo, rev(nomes_per)), fonte = factor(fonte, unname(fontes))) %>%
  ggplot(aes(periodo, ef_total_est * 100, fill = fonte)) +
  geom_col() +
  geom_point(aes(y = dG_est * 100), shape = 21, fill = "white", size = 2.5) +
  geom_hline(yintercept = 0, color = "grey40") +
  scale_fill_manual(values = cores) +
  coord_flip() +
  facet_wrap(~ serie) +
  labs(x = NULL, y = "Efeito sobre o Gini (pontos de Gini × 100)",
       title = "Quanto cada fonte de renda mudou o Gini em cada período",
       caption = paste0(fonte_txt, "\nCírculo: variação total do Gini. Barras: efeito de cada fonte (método do TD 2499).")) +
  tema
salva(g1, "1_fontes_por_periodo.png", h = 7)

g2 <- fontes_ano %>%
  filter(renda == "nominal") %>%
  mutate(fonte = factor(fonte, unname(fontes))) %>%
  ggplot(aes(ano, phi_est * 100, color = serie)) +
  geom_line() +
  geom_point() +
  facet_wrap(~ fonte, scales = "free_y") +
  scale_color_manual(values = c("#1B2A5C", "#B8862B")) +
  labs(x = NULL, y = "% da renda total", title = "Peso de cada fonte na renda total, por ano",
       caption = paste0(fonte_txt, "\nEm 2020 e 2021, o Auxílio Emergencial aparece em 'Outros programas sociais'.")) +
  tema
salva(g2, "2_peso_das_fontes_por_ano.png", h = 6.5)

g3 <- ind_res %>%
  filter(renda == "nominal", indicador %in% c("gini", "gini_sem_pbf", "gini_sem_ambos")) %>%
  mutate(indicador = recode(indicador, gini = "Observado", gini_sem_pbf = "Sem o Bolsa Família",
                            gini_sem_ambos = "Sem o Bolsa Família e sem outros programas")) %>%
  ggplot(aes(ano, valor_est, color = indicador)) +
  geom_line() +
  geom_point() +
  facet_wrap(~ serie) +
  scale_color_manual(values = c("#1B2A5C", "#B8862B", "#A0A0A0")) +
  labs(x = NULL, y = "Coeficiente de Gini", title = "Gini observado e sem as transferências", caption = fonte_txt) +
  tema
salva(g3, "3_gini_com_e_sem_transferencias.png", h = 5)

g4 <- reg_res %>%
  filter(renda == "nominal", fonte == "Bolsa Família", recorte == "Região") %>%
  mutate(periodo = factor(periodo, rev(nomes_per)), grupo = factor(grupo, regioes)) %>%
  ggplot(aes(periodo, ef_est * 100, fill = grupo)) +
  geom_col() +
  geom_hline(yintercept = 0, color = "grey40") +
  coord_flip() +
  facet_wrap(~ serie) +
  scale_fill_manual(values = c("#2E7D32", "#B8862B", "#1B2A5C", "#5B7BC0", "#A0A0A0")) +
  labs(x = NULL, y = "Efeito do PBF sobre o Gini nacional (pontos de Gini × 100)",
       title = "De onde vem o efeito do Bolsa Família sobre o Gini nacional, por região",
       caption = paste0(fonte_txt, "\nAs barras das regiões somam o efeito nacional do PBF.")) +
  tema
salva(g4, "4_pbf_por_regiao.png", h = 7)

g5 <- reg_res %>%
  filter(renda == "nominal", fonte == "Bolsa Família", recorte == "UF", serie == "1ª visita", periodo == per_anexo) %>%
  mutate(regiao = regioes[as.numeric(names(siglas)[match(grupo, siglas)]) %/% 10],
         grupo = reorder(grupo, pct_do_efeito_da_fonte_est)) %>%
  ggplot(aes(grupo, pct_do_efeito_da_fonte_est, fill = factor(regiao, regioes))) +
  geom_col() +
  geom_point(aes(y = pop_b_est * 100), shape = 21, fill = "white", size = 2) +
  coord_flip() +
  scale_fill_manual(values = c("#2E7D32", "#B8862B", "#1B2A5C", "#5B7BC0", "#A0A0A0")) +
  labs(x = NULL, y = "%", title = paste0("Parcela de cada UF no efeito nacional do Bolsa Família, ", per_anexo),
       caption = paste0(fonte_txt, "\nBarras: % do efeito do PBF. Círculo: % da população.")) +
  tema
salva(g5, "5_pbf_por_uf.png", w = 8, h = 8)

g6 <- defl %>%
  mutate(periodo = factor(periodo, rev(nomes_per)), renda = recode(renda, nominal = "Renda nominal", deflacionada = "Deflator da PNAD")) %>%
  ggplot(aes(periodo, ef_total_est * 100, fill = renda)) +
  geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_errorbar(aes(ymin = ef_total_ic_inf * 100, ymax = ef_total_ic_sup * 100), position = position_dodge(0.8), width = 0.2, na.rm = TRUE) +
  coord_flip() +
  facet_wrap(~ serie) +
  scale_fill_manual(values = c("#B8862B", "#1B2A5C")) +
  labs(x = NULL, y = "Efeito do PBF sobre o Gini (pontos de Gini × 100)",
       title = "Efeito do Bolsa Família com renda nominal e com o deflator da PNAD",
       caption = paste0(fonte_txt, "\nBarras de erro: IC de 95% (réplicas do IBGE).")) +
  tema
salva(g6, "6_nominal_vs_deflator.png", h = 7)

soma_reg <- reg %>% filter(rep == 0, recorte == "Região") %>% group_by(serie, renda, periodo, fonte) %>% summarise(s = sum(ef), .groups = "drop") %>%
  inner_join(din %>% filter(rep == 0, recorte == "Brasil") %>% select(serie, renda, periodo, fonte, ef_total), by = c("serie", "renda", "periodo", "fonte"))
soma_uf <- reg %>% filter(rep == 0, recorte == "UF") %>% group_by(serie, renda, periodo, fonte) %>% summarise(s = sum(ef), .groups = "drop") %>%
  inner_join(din %>% filter(rep == 0, recorte == "Brasil") %>% select(serie, renda, periodo, fonte, ef_total), by = c("serie", "renda", "periodo", "fonte"))
soma_din <- din %>% filter(rep == 0, recorte == "Brasil") %>% group_by(serie, renda, periodo) %>% summarise(d = sum(ef_total) - dG[1], .groups = "drop")
ok <- function(cond, txt) cat(if (isTRUE(cond)) "OK    " else "AVISO ", txt, "\n")
cat("\n================ CONFERÊNCIA ================\n")
ok(all(abs(soma_din$d) < 1e-8), "a soma dos efeitos das fontes reproduz a variação do Gini")
ok(all(abs(soma_reg$s - soma_reg$ef_total) < 1e-8), "a soma das regiões reproduz o efeito nacional de cada fonte")
ok(all(abs(soma_uf$s - soma_uf$ef_total) < 1e-8), "a soma das UFs reproduz o efeito nacional de cada fonte")
ok(all(abs(validacao$diferenca) <= 0.003), "Gini a até 0,003 do publicado pelo IBGE")
cat("\nRodadas processadas:\n")
print(distinct(ind_res, serie, ano, renda) %>% arrange(serie, ano), n = Inf)
cat("\nValidação contra o IBGE:\n")
print(as.data.frame(validacao))
cat("=============================================\n")
message("Pronto. Resultados em ", pasta)
