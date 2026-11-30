# ======================== CONFIGURAÇÃO: altere apenas este bloco ========================
# Pasta onde os dados e os resultados serão gravados.
pasta <- "C:/PBF_TD2499"
# Anos da PNAD Contínua anual (1ª visita) a calcular. 2020 e 2021 não são comparáveis
# (Auxílio Emergencial). Exemplo com todos os anos do trabalho: c(2017, 2019, 2022, 2023, 2024, 2025).
anos <- c(2019, 2025)
# Ano contra o qual os demais anos são testados.
ano_base <- 2019
# Par de anos detalhado linha por linha na pasta "anexo".
par_anexo <- c("2019", "2025")
# Pares (ano inicial, ano final) cuja variação do Gini é decomposta. Use só anos listados em "anos".
# Exemplo: list(c("2017", "2025"), c("2019", "2022"), c("2019", "2025"), c("2022", "2025")).
periodos <- list(c("2019", "2025"))
# TRUE refaz 2022 com a 5ª visita, usada pelo IBGE em 2020-2022 (só vale se 2022 estiver em "anos").
robustez_2022_v5 <- FALSE
# TRUE calcula erros-padrão e intervalos com os 200 pesos de replicação do IBGE (mais lento).
calcular_ep <- TRUE
# Salário mínimo de cada ano (R$). Ao incluir um ano novo, acrescente o valor aqui;
# em anos com mais de um valor, informe todos.
sal_min <- list(`2017` = 937, `2018` = 954, `2019` = 998, `2022` = 1212,
                `2023` = c(1302, 1320), `2024` = 1412, `2025` = 1518)
# =========================================================================================

options(timeout = 3600)
dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
setwd(pasta)
for (p in c("dados_pnad", "resultados", "tabelas", "anexo", "graficos")) dir.create(p, showWarnings = FALSE)
pacotes <- c("PNADcIBGE", "survey", "sidrar", "dplyr", "tidyr", "ggplot2")
faltam <- pacotes[!sapply(pacotes, requireNamespace, quietly = TRUE)]
if (length(faltam) > 0) install.packages(faltam, repos = "https://cloud.r-project.org")
invisible(lapply(pacotes, library, character.only = TRUE))

vars <- c("V2005", "VD2003", "VD4019", "VD5008", "V5001A", "V5001A2", "V5002A", "V5002A2",
          "V5003A", "V5003A2", "V5004A", "V5004A2")
fontes <- c(Trabalho = "f_trab", `Previdência acima do SM` = "f_prev_acima",
            `Transferências de 1 SM` = "f_1sm", `Bolsa Família` = "f_bf", `Outras rendas` = "f_outras")

inpc <- function(periodo) {
  x <- get_sidra(x = 1736, period = periodo)
  v <- x$Valor[grepl("Número-índice", x$Variável)]
  if (length(v) == 0 || anyNA(v)) stop("INPC indisponível no SIDRA para ", periodo)
  mean(v)
}
inpc_jun2018 <- inpc("201806")

td_2017 <- c(ext_sem = 6.6, ext_com = 4.9, pob_sem = 10.6, pob_com = 9.1,
             gini_sem = 0.557, gini_com = 0.549, incid = -0.67, concent = -0.63,
             n_dom_bf = 9.5, bf_medio_real = 179)
ibge <- tibble(rotulo = c("2017", "2019", "2022v5", "2023", "2024", "2025"),
               gini_ibge = c(0.539, 0.543, 0.517, 0.517, 0.504, 0.511),
               dom_bf_ibge = c(NA, 14.3, NA, 18.9, 18.6, 17.2))

rodadas <- data.frame(rotulo = as.character(anos), ano = anos, visita = 1)
if (robustez_2022_v5 && 2022 %in% anos) rodadas <- rbind(rodadas, data.frame(rotulo = "2022v5", ano = 2022, visita = 5))
pares <- unique(c(list(par_anexo), periodos))
sem_sm <- setdiff(as.character(anos), names(sal_min))
if (length(sem_sm) > 0) stop("Informe o salário mínimo de ", paste(sem_sm, collapse = ", "), " em sal_min.")

carrega_ano <- function(ano, visita) {
  des <- get_pnadc(year = ano, interview = visita, vars = vars, design = TRUE,
                   labels = FALSE, deflator = FALSE, savedir = "dados_pnad", reload = FALSE)
  if (is.null(des)) stop("Microdados de ", ano, " (visita ", visita, ") indisponíveis no IBGE.")
  if (!inherits(des, "svyrep.design") || ncol(des$repweights) != 200) stop("Desenho de ", ano, " sem as 200 réplicas.")
  ausentes <- setdiff(c(vars, "ID_DOMICILIO"), names(des$variables))
  if (length(ausentes) > 0) stop("Ano ", ano, ": variáveis ausentes: ", paste(ausentes, collapse = ", "))
  des
}

prepara <- function(des, ano) {
  sm <- sal_min[[as.character(ano)]]
  lim <- c(0.98 * min(sm), 1.02 * max(sm))
  z <- function(x) ifelse(is.na(x), 0, x)
  v <- des$variables
  v <- v[, !grepl("^V1032[0-9]{3}$", names(v))]
  v <- v %>%
    mutate(across(all_of(vars), as.numeric),
           incl = !V2005 %in% 17:19,
           bf = ifelse(V5002A %in% 1, z(V5002A2), 0),
           outros_prog = ifelse(V5003A %in% 1, z(V5003A2), 0),
           bpc = ifelse(V5001A %in% 1, z(V5001A2), 0),
           prev = ifelse(V5004A %in% 1, z(V5004A2), 0),
           prev_1sm = ifelse(prev >= lim[1] & prev <= lim[2], prev, 0),
           prev_acima = prev - prev_1sm,
           trab = z(VD4019)) %>%
    group_by(ID_DOMICILIO) %>%
    mutate(n_mor = sum(incl),
           benef = as.numeric(any(V5002A %in% 1)),
           across(c(trab, prev_acima, prev_1sm, bpc, bf, outros_prog), ~ sum(.x[incl]), .names = "{.col}_dom")) %>%
    ungroup() %>%
    mutate(rdpc = VD5008,
           bf_pc = bf_dom / n_mor,
           rdpc_sem = pmax(rdpc - bf_pc, 0),
           rdpc_sem_amplo = pmax(rdpc - bf_pc - outros_prog_dom / n_mor, 0),
           f_trab = trab_dom / n_mor,
           f_prev_acima = prev_acima_dom / n_mor,
           f_1sm = (prev_1sm_dom + bpc_dom) / n_mor,
           f_bf = bf_pc,
           f_outras = rdpc - f_trab - f_prev_acima - f_1sm - f_bf,
           resp = V2005 == 1)
  des$variables <- as.data.frame(v)
  subset(des, incl & !is.na(VD5008))
}

prep_ordem <- function(y) {
  o <- order(y); ys <- y[o]; n <- length(ys)
  g <- cumsum(c(TRUE, diff(ys) != 0))
  list(o = o, first = match(g, g), last = n + 1 - match(g, rev(g)))
}
pos <- function(w, ord) {
  ws <- w[ord$o]; cw <- cumsum(ws)
  ((cw - ws)[ord$first] + cw[ord$last]) / 2 / cw[length(cw)]
}
conc_o <- function(x, w, ord) {
  p <- pos(w, ord); xs <- x[ord$o]; ws <- w[ord$o]
  2 * sum(ws * xs * p) / sum(ws * xs) - 1
}
media <- function(v, w) sum(w * v) / sum(w)

indicadores <- function(d, w, aux) {
  o <- aux$ord_sem$o
  cw <- cumsum(w[o]) / sum(w)
  q20 <- d$rdpc_sem[o][which(cw >= 0.2)[1]]
  p20 <- d$rdpc_sem <= q20
  wr <- w[d$resp]
  bfr <- d$benef[d$resp]
  ext_com <- media(aux$v$ext_com, w) * 100; ext_sem <- media(aux$v$ext_sem, w) * 100
  pob_com <- media(aux$v$pob_com, w) * 100; pob_sem <- media(aux$v$pob_sem, w) * 100
  incid <- conc_o(d$bf_pc, w, aux$ord_sem)
  concent <- conc_o(d$bf_pc, w, aux$ord_com)
  c(ext_com = ext_com, ext_sem = ext_sem,
    pob_com = pob_com, pob_sem = pob_sem,
    hiato_com = media(aux$v$hiato_com, w) * 100,
    hiato_sem = media(aux$v$hiato_sem, w) * 100,
    sev_com = media(aux$v$sev_com, w) * 100,
    sev_sem = media(aux$v$sev_sem, w) * 100,
    red_ext = (1 - ext_com / ext_sem) * 100,
    red_pob = (1 - pob_com / pob_sem) * 100,
    red_ext_amplo = (1 - ext_com / (media(aux$v$ext_amplo, w) * 100)) * 100,
    gini_com = conc_o(d$rdpc, w, aux$ord_com),
    gini_sem = conc_o(d$rdpc_sem, w, aux$ord_sem),
    cobert_20 = sum(w * d$benef * p20) / sum(w * p20) * 100,
    parc_20 = sum(w * d$bf_pc * p20) / sum(w * d$bf_pc) * 100,
    incid = incid,
    concent = concent,
    dist_ci = concent - incid,
    unipes = sum(wr * (d$n_mor[d$resp] == 1) * bfr) / sum(wr * bfr) * 100,
    dom_bf = sum(wr * bfr) / sum(wr) * 100,
    n_dom_bf = sum(wr * bfr) / 1e6,
    n_dom_bf_1 = sum(wr * bfr * (d$n_mor[d$resp] == 1)) / 1e6,
    bf_medio_nom = sum(wr * d$bf_dom[d$resp] * bfr) / sum(wr * bfr),
    bf_medio_real = sum(wr * d$bf_dom[d$resp] * bfr) / sum(wr * bfr) / aux$fator,
    tot_bf_bi = sum(wr * d$bf_dom[d$resp] * bfr) / 1e9,
    phi_bf = sum(w * d$bf_pc) / sum(w * d$rdpc) * 100,
    q20 = q20,
    pbf_total_mi = sum(w * d$bf_pc) / 1e6,
    pbf_20_mi = sum(w * d$bf_pc * p20) / 1e6,
    pess_20_mi = sum(w * p20) / 1e6,
    pess_20_benef_mi = sum(w * p20 * d$benef) / 1e6,
    setNames(sapply(c("rdpc", fontes), function(f) media(d[[f]], w)), paste0("media_", c("rdpc", fontes))))
}

decompoe <- function(d, w, ord) {
  p <- pos(w, ord); o <- ord$o; ws <- w[o]
  cc <- function(x) { xs <- x[o]; 2 * sum(ws * xs * p) / sum(ws * xs) - 1 }
  tot <- sum(w * d$rdpc)
  list(phi = sapply(fontes, function(f) sum(w * d[[f]]) / tot),
       C = sapply(fontes, function(f) cc(d[[f]])),
       G = cc(d$rdpc))
}

din <- function(pA, cA, gA, pB, cB, gB) {
  ef_conc <- (pA + pB) / 2 * (cB - cA)
  ef_part <- ((cA + cB) / 2 - (gA + gB) / 2) * (pB - pA)
  cbind(ef_conc = ef_conc, ef_part = ef_part, ef_total = ef_conc + ef_part)
}

ep_boot <- function(rep, est) sqrt(sum((rep - est)^2) / (length(rep) - 1))
ic_perc <- function(rep) quantile(rep, c(0.025, 0.975), names = FALSE)

pontual <- list(); ep <- list(); estatica <- list(); checagens <- list()
dec_pt <- list(); rep_ind <- list(); rep_dec <- list(); linhas <- list()
nf <- unname(fontes)

for (i in seq_len(nrow(rodadas))) {
  rot <- rodadas$rotulo[i]; ano <- rodadas$ano[i]; vis <- rodadas$visita[i]
  t0 <- Sys.time()
  des <- tryCatch(carrega_ano(ano, vis), error = function(e) { message(conditionMessage(e)); NULL })
  if (is.null(des)) { message("Pulando ", rot, "."); next }
  des <- prepara(des, ano)
  d <- des$variables
  w <- weights(des, "sampling")
  fator <- inpc(paste0(ano, "01-", ano, "12")) / inpc_jun2018
  l89 <- 89 * fator; l178 <- 178 * fator
  linhas[[rot]] <- c(fator = fator, l89 = l89, l178 = l178)
  fgt_v <- function(y, l, g) ifelse(y < l, ((l - y) / l)^g, 0)
  aux <- list(fator = fator,
              ord_com = prep_ordem(d$rdpc), ord_sem = prep_ordem(d$rdpc_sem),
              v = list(ext_com = fgt_v(d$rdpc, l89, 0), ext_sem = fgt_v(d$rdpc_sem, l89, 0),
                       pob_com = fgt_v(d$rdpc, l178, 0), pob_sem = fgt_v(d$rdpc_sem, l178, 0),
                       hiato_com = fgt_v(d$rdpc, l89, 1), hiato_sem = fgt_v(d$rdpc_sem, l89, 1),
                       sev_com = fgt_v(d$rdpc, l89, 2), sev_sem = fgt_v(d$rdpc_sem, l89, 2),
                       ext_amplo = fgt_v(d$rdpc_sem_amplo, l89, 0)))
  theta <- function(w, data) {
    dec <- decompoe(data, w, aux$ord_com)
    c(indicadores(data, w, aux), setNames(dec$phi, paste0("phi_", nf)), setNames(dec$C, paste0("C_", nf)), G = dec$G)
  }
  if (calcular_ep) {
    r <- withReplicates(des, theta, return.replicates = TRUE)
    th <- unclass(r$theta)[seq_along(r$theta)]
    R <- t(r$replicates)
  } else {
    th <- theta(w, d); R <- NULL
  }
  nomes_ind <- setdiff(names(th), c(paste0("phi_", nf), paste0("C_", nf), "G"))
  est <- th[nomes_ind]
  pontual[[rot]] <- c(ano = ano, visita = vis, est)
  dec <- list(phi = setNames(th[paste0("phi_", nf)], names(fontes)), C = setNames(th[paste0("C_", nf)], names(fontes)), G = th[["G"]])
  dec_pt[[rot]] <- dec
  estatica[[rot]] <- tibble(rotulo = rot, ano, fonte = factor(names(fontes), levels = names(fontes)),
                            media_RS = est[paste0("media_", nf)],
                            phi = dec$phi, C = dec$C, G = dec$G,
                            phi_x_C = dec$phi * dec$C,
                            parcela_G = dec$phi * dec$C / dec$G * 100,
                            progr = dec$G - dec$C,
                            elast = dec$phi * (dec$C - dec$G) / dec$G)
  checagens[[rot]] <- tibble(rotulo = rot,
                             moradores_ok = all(d$n_mor == d$VD2003, na.rm = TRUE),
                             decomp_ok = abs(sum(dec$phi * dec$C) - dec$G) < 1e-8,
                             pct_outras_neg = media(d$f_outras < -1, rep(1, nrow(d))) * 100)
  if (!is.null(R)) {
    rep_ind[[rot]] <- R[nomes_ind, , drop = FALSE]
    ep[[rot]] <- tibble(rotulo = rot, ano, indicador = nomes_ind, estimativa = est,
                        ep = sqrt(rowSums((R[nomes_ind, , drop = FALSE] - est)^2) / (ncol(R) - 1)))
    rep_dec[[rot]] <- list(phi = R[paste0("phi_", nf), , drop = FALSE], C = R[paste0("C_", nf), , drop = FALSE], G = R["G", ])
  }
  if (rot %in% par_anexo) {
    p_ <- numeric(nrow(d)); p_[aux$ord_com$o] <- pos(w, aux$ord_com)
    g_ <- pmin(1000, floor(p_ * 1000) + 1)
    ag <- function(x) as.vector(tapply(w * x, g_, sum))
    write.csv2(data.frame(grupo = sort(unique(g_)), peso = as.vector(tapply(w, g_, sum)),
                          renda_total = ag(d$rdpc), trabalho = ag(d$f_trab), prev_acima_sm = ag(d$f_prev_acima),
                          transf_1sm = ag(d$f_1sm), bolsa_familia = ag(d$f_bf), outras = ag(d$f_outras)),
               file.path("anexo", paste0("milesimos_", rot, ".csv")), row.names = FALSE)
  }
  rm(des, d); gc()
  message(rot, " concluído em ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min.")
}
ok <- names(pontual)

pct <- c("ext_com", "ext_sem", "pob_com", "pob_sem", "hiato_com", "hiato_sem", "sev_com", "sev_sem",
         "red_ext", "red_pob", "red_ext_amplo", "cobert_20", "parc_20", "unipes", "dom_bf", "n_dom_bf",
         "phi_bf", "bf_medio_nom", "bf_medio_real")
coef <- c("gini_com", "gini_sem", "incid", "concent", "dist_ci")
pontual_df <- bind_rows(lapply(ok, function(r) as_tibble(as.list(pontual[[r]])) %>% mutate(rotulo = r))) %>% relocate(rotulo)
write.csv2(pontual_df, "resultados/indicadores_completos.csv", row.names = FALSE)
resultados <- pontual_df %>%
  mutate(across(all_of(pct), ~ round(.x, 1)), across(all_of(coef), ~ round(.x, 3)), tot_bf_bi = round(tot_bf_bi, 2))
write.csv2(resultados, "resultados/indicadores.csv", row.names = FALSE)

tem_ep <- length(ep) > 0
if (tem_ep) {
  tab_ep <- bind_rows(ep) %>% mutate(ic_inf = estimativa - 1.96 * ep, ic_sup = estimativa + 1.96 * ep)
  write.csv2(tab_ep, "resultados/erros_padrao.csv", row.names = FALSE)
  base <- filter(tab_ep, rotulo == as.character(ano_base)) %>% select(indicador, est_base = estimativa, ep_base = ep)
  dif <- tab_ep %>% filter(rotulo != as.character(ano_base)) %>% left_join(base, by = "indicador") %>%
    mutate(diferenca = estimativa - est_base, ep_dif = sqrt(ep^2 + ep_base^2), z = diferenca / ep_dif,
           p_valor = 2 * pnorm(-abs(z)), signif_5 = p_valor < 0.05) %>%
    select(rotulo, indicador, est_base, estimativa, diferenca, ep_dif, z, p_valor, signif_5)
  write.csv2(dif, paste0("resultados/diferencas_vs_", ano_base, ".csv"), row.names = FALSE)
}

tab_est <- bind_rows(estatica)
write.csv2(tab_est, "resultados/decomposicao_estatica.csv", row.names = FALSE)

pares <- Filter(function(p) all(p %in% ok), pares)
tem_rep <- function(a, b) all(c(a, b) %in% names(rep_dec))

var_gini <- bind_rows(lapply(pares, function(p) {
  a <- p[1]; b <- p[2]
  out <- tibble(periodo = paste0(a, "–", b), G_ini = dec_pt[[a]]$G, G_fim = dec_pt[[b]]$G, dG = G_fim - G_ini)
  if (tem_rep(a, b)) {
    dr <- rep_dec[[b]]$G - rep_dec[[a]]$G
    out <- out %>% mutate(ep_dG = ep_boot(dr, dG), ic_inf = ic_perc(dr)[1], ic_sup = ic_perc(dr)[2],
                          p_valor = 2 * pnorm(-abs(dG / ep_dG)))
  }
  out
}))
write.csv2(var_gini, "resultados/variacao_gini.csv", row.names = FALSE)

dinamica <- function(a, b) {
  A <- dec_pt[[a]]; B <- dec_pt[[b]]
  e <- din(A$phi, A$C, A$G, B$phi, B$C, B$G)
  dG <- B$G - A$G
  out <- tibble(periodo = paste0(a, "–", b), fonte = factor(names(fontes), levels = names(fontes)),
                phi_a = A$phi, phi_b = B$phi, C_a = A$C, C_b = B$C,
                m_phi = (A$phi + B$phi) / 2, d_C = B$C - A$C, m_C = (A$C + B$C) / 2, m_G = (A$G + B$G) / 2,
                m_C_menos_m_G = (A$C + B$C) / 2 - (A$G + B$G) / 2, d_phi = B$phi - A$phi,
                ef_conc = e[, "ef_conc"], ef_part = e[, "ef_part"], ef_total = e[, "ef_total"],
                contrib = ef_total / dG * 100,
                contrib_sem_mG = (ef_conc + (A$C + B$C) / 2 * (B$phi - A$phi)) / dG * 100)
  stopifnot(abs(sum(out$ef_total) - dG) < 1e-8)
  if (tem_rep(a, b)) {
    RA <- rep_dec[[a]]; RB <- rep_dec[[b]]
    et <- sapply(seq_len(ncol(RA$phi)), function(r)
      din(RA$phi[, r], RA$C[, r], RA$G[r], RB$phi[, r], RB$C[, r], RB$G[r])[, "ef_total"])
    cr <- sweep(et, 2, RB$G - RA$G, "/") * 100
    out <- out %>% mutate(ep_ef_total = sapply(1:5, function(k) ep_boot(et[k, ], ef_total[k])),
                          ep_contrib = sapply(1:5, function(k) ep_boot(cr[k, ], contrib[k])),
                          ic_inf = apply(cr, 1, function(x) ic_perc(x)[1]),
                          ic_sup = apply(cr, 1, function(x) ic_perc(x)[2]))
  }
  out
}
tab_din <- bind_rows(lapply(pares, function(p) dinamica(p[1], p[2])))
write.csv2(tab_din, "resultados/decomposicao_dinamica.csv", row.names = FALSE)

contrafactual <- bind_rows(lapply(pares, function(p) {
  a <- p[1]; b <- p[2]
  gc_ <- function(r) unname(pontual[[r]]["gini_com"]); gs_ <- function(r) unname(pontual[[r]]["gini_sem"])
  dGc <- gc_(b) - gc_(a); dGs <- gs_(b) - gs_(a)
  out <- tibble(periodo = paste0(a, "–", b), G_com_a = gc_(a), G_sem_a = gs_(a), G_com_b = gc_(b), G_sem_b = gs_(b),
                dG_obs = dGc, dG_sem_pbf = dGs, efeito_pbf = dGc - dGs, contrib = (dGc - dGs) / dGc * 100)
  if (all(c(a, b) %in% names(rep_ind))) {
    rc <- rep_ind[[b]]["gini_com", ] - rep_ind[[a]]["gini_com", ]
    rs <- rep_ind[[b]]["gini_sem", ] - rep_ind[[a]]["gini_sem", ]
    cr <- (rc - rs) / rc * 100
    out <- out %>% mutate(ep_contrib = ep_boot(cr, contrib), ic_inf = ic_perc(cr)[1], ic_sup = ic_perc(cr)[2])
  }
  out
}))
write.csv2(contrafactual, "resultados/contrafactual_dinamico.csv", row.names = FALSE)

col_ic <- function(x) if (!"ic_inf" %in% names(x)) mutate(x, ic_inf = NA_real_, ic_sup = NA_real_) else x
metodos_pbf <- bind_rows(
  tab_din %>% filter(fonte == "Bolsa Família") %>% col_ic() %>%
    transmute(periodo, metodo = "Decomposição do TD", contrib, ic_inf, ic_sup),
  contrafactual %>% col_ic() %>% transmute(periodo, metodo = "Contrafactual com e sem PBF", contrib, ic_inf, ic_sup))
write.csv2(metodos_pbf, "resultados/contribuicao_pbf_metodos.csv", row.names = FALSE)

if ("2017" %in% ok) {
  r17 <- filter(resultados, rotulo == "2017")
  validacao <- tibble(indicador = names(td_2017), TD = td_2017,
                      nossa_estimativa = sapply(names(td_2017), function(i) r17[[i]]))
  write.csv2(validacao, "resultados/validacao_2017_vs_TD.csv", row.names = FALSE)
}
valid_ibge <- resultados %>% select(rotulo, gini_com, dom_bf) %>% inner_join(ibge, by = "rotulo") %>%
  mutate(dif_gini = round(gini_com - gini_ibge, 3), dif_dom_bf = round(dom_bf - dom_bf_ibge, 1))
write.csv2(valid_ibge, "resultados/validacao_ibge.csv", row.names = FALSE)
write.csv2(resultados %>% select(rotulo, n_dom_bf, bf_medio_nom, tot_bf_bi), "resultados/captacao_pnad.csv", row.names = FALSE)
tab_chec <- bind_rows(checagens)
write.csv2(tab_chec, "resultados/checagens.csv", row.names = FALSE)
writeLines(capture.output(sessionInfo()), "resultados/sessao_R.txt")

fmt <- function(x, k = 1) unname(sapply(x, function(v) {
  if (is.na(v)) return("")
  v <- round(v, k); if (v == 0) v <- 0
  formatC(v, format = "f", digits = k, big.mark = ".", decimal.mark = ",")
}))
ic_txt <- function(a, b, k = 1) ifelse(is.na(a), "", paste0(fmt(a, k), "; ", fmt(b, k)))
grava <- function(t, arq) write.csv2(t, arq, row.names = FALSE, fileEncoding = "UTF-8")
anos1 <- as.character(anos)[as.character(anos) %in% ok]
P <- function(v, k = 1) sapply(anos1, function(a) fmt(pontual[[a]][[v]], k))

grava(rbind(
  c("Extrema pobreza sem PBF", P("ext_sem")),
  c("Extrema pobreza observada", P("ext_com")),
  c("Redução da extrema pobreza (%)", P("red_ext")),
  c("Redução da pobreza (%)", P("red_pob")),
  c("P1 sem PBF / observado", paste(P("hiato_sem"), P("hiato_com"), sep = " / ")),
  c("P2 sem PBF / observado", paste(P("sev_sem"), P("sev_com"), sep = " / ")),
  c("Benefício médio por domicílio (R$ de jun./2018)", P("bf_medio_real", 0))) %>%
    `colnames<-`(c("Indicador", anos1)), "tabelas/Tabela_1_pobreza.csv")

grava(rbind(
  c("Recursos recebidos pelos 20% mais pobres (%)", P("parc_20")),
  c("Cobertura dos 20% mais pobres (%)", P("cobert_20")),
  c("Domicílios beneficiários com um morador (%)", P("unipes")),
  c("Coeficiente de incidência", P("incid", 3)),
  c("Coeficiente de concentração", P("concent", 3)),
  c("Distância (H3)", P("dist_ci", 3))) %>%
    `colnames<-`(c("Indicador", anos1)), "tabelas/Tabela_2_focalizacao.csv")

per_anexo <- paste0(par_anexo[1], "–", par_anexo[2])
t3 <- filter(tab_din, periodo == per_anexo)
if (nrow(t3) > 0) {
  t3f <- t3 %>% col_ic() %>% transmute(Fonte = as.character(fonte),
                                       `φ inicial (%)` = fmt(phi_a * 100), `φ final (%)` = fmt(phi_b * 100),
                                       `C inicial` = fmt(C_a, 3), `C final` = fmt(C_b, 3),
                                       `Efeito concentração` = fmt(ef_conc, 4), `Efeito participação` = fmt(ef_part, 4),
                                       `Contribuição % (IC 95%)` = paste0(fmt(contrib), ifelse(is.na(ic_inf), "", paste0(" (", ic_txt(ic_inf, ic_sup), ")"))))
  A <- dec_pt[[par_anexo[1]]]; B <- dec_pt[[par_anexo[2]]]
  t3f <- rbind(t3f, c("Total", "100,0", "100,0", fmt(A$G, 3), fmt(B$G, 3), fmt(sum(t3$ef_conc), 4), fmt(sum(t3$ef_part), 4), "100,0"))
  grava(t3f, "tabelas/Tabela_3_decomposicao.csv")
}

per4 <- sapply(periodos, function(p) paste0(p[1], "–", p[2]))
t4 <- var_gini %>% col_ic() %>% filter(periodo %in% per4) %>% arrange(match(periodo, per4)) %>%
  left_join(metodos_pbf %>% filter(metodo == "Decomposição do TD") %>% select(periodo, td = contrib, td_i = ic_inf, td_s = ic_sup), by = "periodo") %>%
  left_join(metodos_pbf %>% filter(metodo != "Decomposição do TD") %>% select(periodo, cf = contrib, cf_i = ic_inf, cf_s = ic_sup), by = "periodo") %>%
  transmute(Período = periodo,
            `Variação do Gini (IC 95%)` = paste0(fmt(dG, 3), ifelse(is.na(ic_inf), "", paste0(" (", ic_txt(ic_inf, ic_sup, 3), ")"))),
            `PBF, método do TD, % (IC 95%)` = paste0(fmt(td), ifelse(is.na(td_i), "", paste0(" (", ic_txt(td_i, td_s), ")"))),
            `PBF, contrafactual, % (IC 95%)` = paste0(fmt(cf), ifelse(is.na(cf_i), "", paste0(" (", ic_txt(cf_i, cf_s), ")"))))
grava(t4, "tabelas/Tabela_4_periodos.csv")

if (all(par_anexo %in% ok)) {
  a <- par_anexo[1]; b <- par_anexo[2]
  grava(tab_est %>% filter(rotulo %in% par_anexo), "anexo/A1_decomposicao_estatica_completa.csv")
  grava(bind_rows(lapply(par_anexo, function(r) {
    e <- filter(tab_est, rotulo == r)
    rbind(tibble(Fonte = c(r, as.character(e$fonte), "Total"),
                 `Renda média (R$/mês)` = c("", fmt(e$media_RS), fmt(pontual[[r]][["media_rdpc"]])),
                 `φ` = c("", fmt(e$phi, 4), "1,0000"), C = c("", fmt(e$C, 4), ""),
                 `φ × C` = c("", fmt(e$phi_x_C, 4), paste0(fmt(e$G[1], 4), " = G")),
                 `% do Gini` = c("", fmt(e$parcela_G), "100,0")))
  })), "anexo/Tabela_A1.csv")
  t2 <- filter(tab_din, periodo == per_anexo)
  grava(t2, "anexo/A2_decomposicao_dinamica_completa.csv")
  t2 <- col_ic(t2)
  vg <- filter(var_gini, periodo == per_anexo) %>% col_ic()
  grava(rbind(t2 %>% transmute(Fonte = as.character(fonte), `m(φ)` = fmt(m_phi, 4), `ΔC` = fmt(d_C, 4),
                              `Efeito conc.` = fmt(ef_conc, 4), `m(C) − m(G)` = fmt(m_C_menos_m_G, 4),
                              `Δφ` = fmt(d_phi, 4), `Efeito part.` = fmt(ef_part, 4), `Efeito total` = fmt(ef_total, 4),
                              `% de ΔG` = fmt(contrib), `IC 95%` = ic_txt(ic_inf, ic_sup),
                              `% sem m(G)` = fmt(contrib_sem_mG)),
              tibble(Fonte = "Total", `m(φ)` = fmt(sum(t2$m_phi), 4), `ΔC` = "", `Efeito conc.` = fmt(sum(t2$ef_conc), 4),
                     `m(C) − m(G)` = paste0("m(G) = ", fmt(t2$m_G[1], 4)), `Δφ` = fmt(sum(t2$d_phi), 4),
                     `Efeito part.` = fmt(sum(t2$ef_part), 4), `Efeito total` = fmt(sum(t2$ef_total), 4),
                     `% de ΔG` = "100,0", `IC 95%` = paste0("ΔG: ", ic_txt(vg$ic_inf, vg$ic_sup, 3)), `% sem m(G)` = "100,0")),
        "anexo/Tabela_A2.csv")
  cf <- filter(contrafactual, periodo == per_anexo) %>% col_ic()
  grava(cf, "anexo/A3_contrafactual_completo.csv")
  grava(tibble(Item = c("(1) Gini observado", "(2) Gini sem o PBF", "(3) Efeito do PBF no ano = (1) − (2)",
                        "(4) Contribuição do PBF = Δ(3) ÷ Δ(1)"),
               a = c(fmt(cf$G_com_a, 4), fmt(cf$G_sem_a, 4), fmt(cf$G_com_a - cf$G_sem_a, 4), ""),
               b = c(fmt(cf$G_com_b, 4), fmt(cf$G_sem_b, 4), fmt(cf$G_com_b - cf$G_sem_b, 4), ""),
               Variação = c(fmt(cf$dG_obs, 4), fmt(cf$dG_sem_pbf, 4), fmt(cf$efeito_pbf, 4),
                            paste0(fmt(cf$contrib), "% (IC 95%: ", ic_txt(cf$ic_inf, cf$ic_sup), ")"))) %>%
          `colnames<-`(c("Item", a, b, "Variação")), "anexo/Tabela_A3.csv")
  pob <- bind_rows(lapply(par_anexo, function(r) {
    e <- pontual[[r]]
    ind <- c(ext = "P0, extrema pobreza", hiato = "P1, extrema pobreza", sev = "P2, extrema pobreza", pob = "P0, pobreza")
    linha <- c(linhas[[r]][["l89"]], linhas[[r]][["l89"]], linhas[[r]][["l89"]], linhas[[r]][["l178"]])
    sem <- sapply(names(ind), function(k) e[[paste0(k, "_sem")]]); com <- sapply(names(ind), function(k) e[[paste0(k, "_com")]])
    epr <- if (r %in% names(rep_ind)) sapply(names(ind), function(k) {
      rr <- (1 - rep_ind[[r]][paste0(k, "_com"), ] / rep_ind[[r]][paste0(k, "_sem"), ]) * 100
      ep_boot(rr, (1 - com[[k]] / sem[[k]]) * 100) }) else rep(NA, 4)
    tibble(ano = r, indicador = unname(ind), linha_RS = linha, sem_PBF = sem, com_PBF = com,
           queda_pp = sem - com, reducao_pct = (sem - com) / sem * 100, ep_reducao = epr, fator_inpc = linhas[[r]][["fator"]])
  }))
  grava(pob, "anexo/A4_pobreza_completa.csv")
  grava(pob %>% transmute(Ano = ano, Indicador = indicador, `Linha (R$)` = fmt(linha_RS, 2), `Sem PBF` = fmt(sem_PBF, 2),
                          `Com PBF` = fmt(com_PBF, 2), `Queda (p.p.)` = fmt(queda_pp, 2), `Redução (%)` = fmt(reducao_pct),
                          `EP da redução` = fmt(ep_reducao)), "anexo/Tabela_A4.csv")
  itens <- c("q20", "pess_20_mi", "pess_20_benef_mi", "cobert_20", "pbf_total_mi", "pbf_20_mi", "parc_20",
             "incid", "concent", "dist_ci", "n_dom_bf", "n_dom_bf_1", "unipes", "bf_medio_real")
  rot5 <- c("(1) Renda sem o PBF que delimita os 20% mais pobres (R$)", "(2) Pessoas até esse limite (milhões)",
            "(3) Das quais em domicílio beneficiário (milhões)", "(4) Cobertura dos 20% mais pobres (%) = (3) ÷ (2)",
            "(5) Valor mensal do PBF declarado na PNAD (R$ milhões)", "(6) Parte recebida pelos 20% mais pobres (R$ milhões)",
            "(7) Recursos recebidos pelos 20% mais pobres (%) = (6) ÷ (5)", "(8) Coeficiente de incidência (fila pela renda sem o PBF)",
            "(9) Coeficiente de concentração (fila pela renda com o PBF)", "(10) Distância (H3) = (9) − (8)",
            "(11) Domicílios beneficiários (milhões)", "(12) Dos quais com um morador (milhões)",
            "(13) Domicílios beneficiários com um morador (%) = (12) ÷ (11)", "(14) Benefício médio por domicílio (R$ de junho de 2018)")
  kk <- c(2, 2, 2, 1, 1, 1, 1, 4, 4, 4, 3, 3, 1, 1)
  foc <- tibble(item = itens, v_a = sapply(itens, function(k) pontual[[a]][[k]]), v_b = sapply(itens, function(k) pontual[[b]][[k]]))
  if (all(par_anexo %in% names(ep))) foc <- foc %>%
    mutate(ep_a = sapply(itens, function(k) ep[[a]]$ep[ep[[a]]$indicador == k]),
           ep_b = sapply(itens, function(k) ep[[b]]$ep[ep[[b]]$indicador == k]))
  grava(foc, "anexo/A5_focalizacao_completa.csv")
  grava(tibble(Item = rot5, v_a = mapply(fmt, foc$v_a, kk), v_b = mapply(fmt, foc$v_b, kk)) %>% `colnames<-`(c("Item", a, b)),
        "anexo/Tabela_A5.csv")
}

virg <- function(x, k = 1) format(round(x, k), nsmall = k, decimal.mark = ",")
fonte_txt <- "Elaboração própria. PNAD Contínua anual, 1ª visita (IBGE)."
tema <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        legend.position = "bottom", legend.title = element_blank(),
        axis.title = element_blank(), plot.caption = element_text(hjust = 0, color = "grey40"))
folga <- scale_y_continuous(expand = expansion(mult = c(0.05, 0.15)))
salva <- function(g, nome, w = 8, h = 5) ggsave(file.path("graficos", nome), g, width = w, height = h, dpi = 300, bg = "white")
azul <- "#1B2A5C"; claro <- "#9DB4E6"; ocre <- "#B8862B"
res <- resultados %>% filter(visita == 1) %>% mutate(ano = factor(ano))
ep1 <- if (tem_ep) tab_ep %>% filter(rotulo %in% res$rotulo) %>% mutate(ano = factor(ano)) else NULL

com_sem <- function(v_sem, v_com, titulo, legenda, k = 1) {
  res %>% select(ano, `Sem o programa` = all_of(v_sem), Observado = all_of(v_com)) %>%
    pivot_longer(-ano) %>% mutate(name = factor(name, c("Sem o programa", "Observado"))) %>%
    ggplot(aes(ano, value, fill = name)) +
    geom_col(position = position_dodge(0.8), width = 0.75) +
    geom_text(aes(label = virg(value, k)), position = position_dodge(0.8), vjust = -0.4, size = 3.8) +
    scale_fill_manual(values = c(claro, azul)) + labs(title = titulo, caption = legenda) + tema + folga
}
salva(com_sem("ext_sem", "ext_com", "Extrema pobreza com e sem o programa (%)",
              paste(fonte_txt, "Linha de R$ 89 de jun./2018 (INPC).")), "h1_extrema_pobreza.png")
salva(com_sem("pob_sem", "pob_com", "Pobreza com e sem o programa (%)",
              paste(fonte_txt, "Linha de R$ 178 de jun./2018 (INPC).")), "pobreza_com_sem.png")
g4 <- res %>% select(ano, `Sem o programa` = gini_sem, Observado = gini_com) %>%
  pivot_longer(-ano) %>% mutate(name = factor(name, c("Sem o programa", "Observado"))) %>%
  ggplot(aes(ano, value, color = name, group = name)) +
  geom_line(linewidth = 1) + geom_point(size = 2.5) +
  geom_text(aes(label = virg(value, 3)), vjust = -1, size = 3.6, show.legend = FALSE) +
  scale_color_manual(values = c(claro, azul)) +
  labs(title = "Coeficiente de Gini com e sem o programa", caption = fonte_txt) + tema + folga
salva(g4, "gini_com_sem.png")
g5 <- ggplot(res, aes(ano, bf_medio_real)) + geom_col(fill = azul, width = 0.6) +
  geom_text(aes(label = virg(bf_medio_real, 0)), vjust = -0.4, size = 3.8) +
  labs(title = "Benefício médio por domicílio beneficiário (R$ de jun./2018)",
       caption = paste(fonte_txt, "Deflacionado pelo INPC, como no TD.")) + tema + folga
salva(g5, "beneficio_medio_real.png")
g6 <- ggplot(res, aes(ano, parc_20)) + geom_col(fill = ocre, width = 0.6) +
  geom_text(aes(label = virg(parc_20)), vjust = -0.6, size = 3.8) +
  labs(title = "Recursos do programa que chegam aos 20% mais pobres (%)", caption = fonte_txt) + tema + folga
if (tem_ep) g6 <- g6 + geom_errorbar(data = filter(ep1, indicador == "parc_20"),
                                     aes(x = ano, ymin = ic_inf, ymax = ic_sup), inherit.aes = FALSE, width = 0.15)
salva(g6, "h2_recursos_20_mais_pobres.png", w = 7)
g8 <- res %>% select(ano, Incidência = incid, Concentração = concent) %>% pivot_longer(-ano) %>%
  ggplot(aes(ano, value, color = name, group = name)) +
  geom_line(linewidth = 1) + geom_point(size = 2.5) +
  geom_text(aes(label = virg(value, 2)), vjust = -1, size = 3.6, show.legend = FALSE) +
  scale_color_manual(values = c(azul, ocre)) +
  labs(title = "Coeficientes de incidência e de concentração do benefício", caption = fonte_txt) + tema + folga
salva(g8, "h3_incidencia_concentracao.png")
d10 <- filter(tab_din, periodo == per_anexo)
if (nrow(d10) > 0) {
  g10 <- ggplot(d10, aes(contrib, fonte)) + geom_col(fill = azul, width = 0.6) +
    geom_vline(xintercept = 0, color = "grey50") + scale_y_discrete(limits = rev) +
    labs(title = paste0("Contribuição de cada fonte para a variação do Gini, ", per_anexo, " (%)"),
         caption = paste(fonte_txt, "Decomposição do TD; barras: IC de 95% (réplicas do IBGE).")) + tema
  if ("ic_inf" %in% names(d10)) g10 <- g10 + geom_errorbar(aes(xmin = ic_inf, xmax = ic_sup), width = 0.2, orientation = "y")
  salva(g10, "decomposicao_gini.png", w = 9, h = 5)
}
ano_fim <- as.character(max(anos))
d11 <- filter(metodos_pbf, periodo %in% per4, grepl(paste0("–", ano_fim, "$"), periodo))
if (nrow(d11) > 0) {
  g11 <- ggplot(d11, aes(periodo, contrib, fill = metodo)) +
    geom_col(position = position_dodge(0.85), width = 0.8) +
    geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), position = position_dodge(0.85), width = 0.2, na.rm = TRUE) +
    scale_fill_manual(values = c(azul, ocre)) +
    labs(title = "Contribuição do Bolsa Família para a variação do Gini (%)",
         caption = paste(fonte_txt, "Barras: IC de 95% (réplicas do IBGE).")) + tema
  salva(g11, "contribuicao_pbf_metodos.png", w = 9, h = 5.5)
}

banc <- tryCatch(read.csv2("https://api.bcb.gov.br/dados/serie/bcdata.sgs.25126/dados?formato=csv"),
                 error = function(e) NULL)
if (!is.null(banc) && nrow(banc) > 0) {
  banc$ano <- as.numeric(substr(banc$data, 7, 10))
  write.csv2(banc, "resultados/bancarizacao.csv", row.names = FALSE)
}

for (r in par_anexo) {
  arq <- file.path("anexo", paste0("milesimos_", r, ".csv"))
  if (file.exists(arq) && r %in% ok) {
    t <- read.csv2(arq)
    Pm <- (cumsum(t$peso) - t$peso / 2) / sum(t$peso)
    cat(r, "- Gini pelos milésimos:", round(2 * sum(t$renda_total / sum(t$renda_total) * Pm) - 1, 4),
        "| Gini exato:", round(dec_pt[[r]]$G, 4), "\n")
  }
}
msg <- function(cond, txt) cat(if (isTRUE(cond)) "OK    " else "AVISO ", txt, "\n")
cat("\n================ CONFERÊNCIA ================\n")
msg(all(tab_chec$moradores_ok), "moradores batem com VD2003 em todas as rodadas")
msg(all(tab_chec$decomp_ok), "soma de phi*C reproduz o Gini em todas as rodadas")
msg(all(tab_chec$pct_outras_neg < 1), "resíduo 'outras rendas' negativo em menos de 1% das pessoas")
msg(all(abs(valid_ibge$dif_gini) <= 0.003, na.rm = TRUE), "Gini a até 0,003 do publicado pelo IBGE")
msg(all(abs(valid_ibge$dif_dom_bf) <= 0.5, na.rm = TRUE), "% de domicílios com PBF a até 0,5 p.p. do IBGE")
cat("\nRodadas processadas:", paste(ok, collapse = ", "), "\n")
cat("\nValidação contra o IBGE:\n"); print(as.data.frame(valid_ibge))
cat("\nTabela 4:\n"); print(as.data.frame(t4))
if (exists("t3f")) { cat("\nTabela 3:\n"); print(as.data.frame(t3f)) }
cat("=============================================\n")
message("Pronto. Pastas: resultados, tabelas, anexo e graficos, em ", pasta)
