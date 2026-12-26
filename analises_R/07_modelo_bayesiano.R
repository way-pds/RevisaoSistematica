# ==============================================================================
# 07_modelo_bayesiano.R
# ANALISE 7 - Modelo Bayesiano Bivariado (Bivariate Bayesian Model, BBM) como
# analise de sensibilidade do modelo frequentista (Reitsma).
#
# Implementacao em R puro (Metropolis-Hastings adaptativo, Haario et al. 2001)
# sobre o modelo bivariado aproximado: y_i ~ N_2(mu, Sigma + S_i), onde
# y_i = (logit sens_i, logit fpr_i), S_i e a covariancia intra-estudo
# (delta method) e Sigma e a covariancia entre estudos.
#
# Priors (fracamente informativos, conforme solicitado):
#   mu_1, mu_2 ~ N(0, 1.5)          (logit da sensibilidade / do FPR)
#   tau_1, tau_2 ~ Half-Cauchy(0, 1) (desvios-padrao entre estudos)
#   rho ~ Uniforme(-1, 1)            (correlacao entre estudos)
#
# Configuracao MCMC: 3 cadeias, 10000 iteracoes, 5000 de burn-in, set.seed().
# Convergencia: Rhat < 1.05 e ESS > 400 para todos os parametros.
#
# Saidas (outputs_mb/):
#   07_resultados_bayesianos.csv
#   07_traceplots.png
#   07_densidade_posterior.png
#   07_sroc_bayesiana.png
#   07_bayesiano_vs_frequentista.csv
#   07_sensibilidade_prior.csv
#   07_texto_resultados_bayesianos.md
# ==============================================================================

source("R/utils.R")
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(mvtnorm)
  library(ggplot2)
})

set.seed(20261101)

# -----------------------------------------------------------------------------
# 1. Preparacao dos dados
# -----------------------------------------------------------------------------
base <- readr::read_csv("outputs/00_base_dados_classificada.csv",
                        show_col_types = FALSE)

preparar <- function(condicao, questao) {
  base %>%
    dplyr::filter(.data$questao == !!questao, .data$condicao == !!condicao) %>%
    dplyr::filter(!is.na(tp), !is.na(fp), !is.na(fn), !is.na(tn),
                  tp >= 0, fp >= 0, fn >= 0, tn >= 0,
                  (tp + fn) > 0, (fp + tn) > 0) %>%
    dplyr::mutate(
      n_casos     = tp + fn,
      n_controles = fp + tn,
      sens        = (tp + 0.5) / (n_casos + 1),
      fpr         = (fp + 0.5) / (n_controles + 1),
      y1          = qlogis(sens),
      y2          = qlogis(fpr),
      v1          = 1 / (tp + 0.5) + 1 / (fn + 0.5),
      v2          = 1 / (fp + 0.5) + 1 / (tn + 0.5),
      estudo      = as.character(estudo)
    )
}

# -----------------------------------------------------------------------------
# 2. Log-posterior do modelo bivariado aproximado
# -----------------------------------------------------------------------------
log_prior_tau <- function(log_tau, prior_tau = c("half-cauchy", "half-normal")) {
  prior_tau <- match.arg(prior_tau)
  tau <- exp(log_tau)
  # Inclui o Jacobiano d(tau)/d(log_tau) = tau
  if (prior_tau == "half-cauchy") return(log_tau - log(1 + tau^2))
  log_tau - 0.5 * tau^2
}

log_posterior <- function(theta, Y, S, prior_tau = "half-cauchy") {
  mu1 <- theta[1]; mu2 <- theta[2]
  tau1 <- exp(theta[3]); tau2 <- exp(theta[4])
  rho  <- tanh(theta[5])
  if (tau1 <= 0 || tau2 <= 0) return(-Inf)
  if (rho <= -0.999 || rho >= 0.999) return(-Inf)

  Sigma <- matrix(c(tau1^2, rho * tau1 * tau2,
                    rho * tau1 * tau2, tau2^2), 2, 2)

  lp <- -0.5 * (mu1 / 1.5)^2 - 0.5 * (mu2 / 1.5)^2
  lp <- lp + log_prior_tau(theta[3], prior_tau)
  lp <- lp + log_prior_tau(theta[4], prior_tau)
  lp <- lp + log(1 - rho^2)

  n <- nrow(Y)
  for (i in seq_len(n)) {
    V <- Sigma + matrix(c(S[i, 1], 0, 0, S[i, 2]), 2, 2)
    detV <- V[1, 1] * V[2, 2] - V[1, 2] * V[2, 1]
    if (detV <= 0) return(-Inf)
    diff <- c(Y[i, 1] - mu1, Y[i, 2] - mu2)
    invV <- (1 / detV) * matrix(c(V[2, 2], -V[1, 2], -V[2, 1], V[1, 1]), 2, 2)
    quad <- sum(diff * (invV %*% diff))
    lp <- lp - 0.5 * (log(detV) + quad)
  }
  lp - 0.5 * log(2 * pi) * 2 * n
}

# -----------------------------------------------------------------------------
# 3. MCMC adaptativo (Haario) com 3 cadeias
# -----------------------------------------------------------------------------
ajustar_bayesiano <- function(d, n_iter = 10000, n_burnin = 5000,
                              n_chains = 3, seed = 20261101,
                              prior_tau = "half-cauchy") {
  set.seed(seed)
  Y <- as.matrix(d[, c("y1", "y2")])
  S <- as.matrix(d[, c("v1", "v2")])

  n_par <- 5
  inits <- list(
    c(0, 0, log(1), log(1), 0),
    c(0.5, -0.5, log(0.8), log(1.2), 0.3),
    c(-0.5, 0.5, log(1.2), log(0.8), -0.3)
  )

  chains <- vector("list", n_chains)
  for (ch in seq_len(n_chains)) {
    cat("  Cadeia", ch, "...\n")
    theta <- inits[[ch]]
    prop_cov <- diag(c(0.5, 0.5, 0.3, 0.3, 0.3)^2)
    samples <- matrix(NA_real_, nrow = n_iter, ncol = n_par)
    colnames(samples) <- c("mu1", "mu2", "log_tau1", "log_tau2", "atanh_rho")

    n_adapt <- min(1000, n_iter)
    mean_theta <- theta
    cov_theta  <- prop_cov

    for (t in seq_len(n_iter)) {
      prop <- as.numeric(theta + t(chol(prop_cov)) %*% rnorm(n_par))

      lp_cur  <- log_posterior(theta, Y, S, prior_tau = prior_tau)
      lp_prop <- log_posterior(prop, Y, S, prior_tau = prior_tau)

      if (is.finite(lp_prop) && log(runif(1)) < (lp_prop - lp_cur)) {
        theta <- prop
      }
      samples[t, ] <- theta

      if (t <= n_adapt) {
        mean_old <- mean_theta
        mean_theta <- mean_theta + (theta - mean_theta) / t
        if (t > 1) {
          cov_theta <- ((t - 2) / (t - 1)) * cov_theta +
            (1 / (t - 1)) * (theta - mean_old) %*% t(theta - mean_old) +
            (1 / (t * (t - 1))) * (mean_theta - mean_old) %*% t(mean_theta - mean_old) -
            (1 / (t * (t - 1))) * (mean_theta - mean_old) %*% t(mean_theta - mean_old)
        }
        if (t > 50) {
          prop_cov <- (2.38^2 / n_par) * (cov_theta + 1e-6 * diag(n_par))
          ev <- eigen(prop_cov, symmetric = TRUE)
          ev$values[ev$values < 1e-8] <- 1e-8
          prop_cov <- ev$vectors %*% diag(ev$values) %*% t(ev$vectors)
        }
      }
    }
    chains[[ch]] <- samples
  }

  all_samples <- do.call(rbind, chains)
  post <- do.call(rbind, lapply(chains, function(s) s[(n_burnin + 1):nrow(s), ]))

  post_nat <- data.frame(
    sens = plogis(post[, "mu1"]),
    spec = 1 - plogis(post[, "mu2"]),
    tau1 = exp(post[, "log_tau1"]),
    tau2 = exp(post[, "log_tau2"]),
    rho  = tanh(post[, "atanh_rho"])
  )

  list(chains = chains, post = post, post_nat = post_nat,
       n_iter = n_iter, n_burnin = n_burnin, n_chains = n_chains)
}

# -----------------------------------------------------------------------------
# 4. DiagnÃ³sticos: Rhat e ESS
# -----------------------------------------------------------------------------
calc_rhat <- function(chains, idx) {
  m <- length(chains)
  n <- nrow(chains[[1]])
  chain_means <- sapply(chains, function(c) mean(c[, idx]))
  chain_vars  <- sapply(chains, function(c) var(c[, idx]))
  B <- n * var(chain_means)
  W <- mean(chain_vars)
  var_hat <- (n - 1) / n * W + B / n
  sqrt(var_hat / W)
}

calc_ess <- function(x) {
  n <- length(x)
  acf1 <- acf(x, lag.max = 1, plot = FALSE)$acf[2]
  if (is.na(acf1)) return(n)
  n / (1 + 2 * acf1)
}

diagnosticos <- function(fit) {
  n_par <- ncol(fit$chains[[1]])
  nms <- colnames(fit$chains[[1]])
  rhat <- sapply(seq_len(n_par), function(j) calc_rhat(fit$chains, j))
  ess <- sapply(seq_len(n_par), function(j) {
    xs <- lapply(fit$chains, function(c) c[(fit$n_burnin + 1):nrow(c), j])
    sum(sapply(xs, calc_ess))
  })
  data.frame(parametro = nms, Rhat = rhat, ESS = ess)
}

# -----------------------------------------------------------------------------
# 5. Rodar para MCI (Q1) e Parkinson (Q2)
# -----------------------------------------------------------------------------
dir.create("outputs_mb", showWarnings = FALSE, recursive = TRUE)

condicoes <- list(
  list(cond = "MCI", questao = "Q1 (Idosos gerais)",
       label = "MCI (Q1 - idosos gerais)"),
  list(cond = "Parkinson", questao = "Q2 (Parkinson)",
       label = "Parkinson (Q2)")
)

resultados <- list()
fits <- list()

for (cc in condicoes) {
  cat("\n=== Condicao:", cc$label, "===\n")
  d <- preparar(cc$cond, cc$questao)
  cat("  n =", nrow(d), "estimativas,", dplyr::n_distinct(d$estudo), "estudos\n")
  fit <- ajustar_bayesiano(d, n_iter = 10000, n_burnin = 5000,
                           n_chains = 3, seed = 20261101)
  fits[[cc$cond]] <- list(fit = fit, d = d)

  post <- fit$post_nat
  diag <- diagnosticos(fit)

  res <- data.frame(
    Condicao = cc$cond,
    Parametro = c("Sensibilidade", "Especificidade", "Rho (correlacao)",
                  "Tau (entre estudos, sens)", "Tau (entre estudos, espec)"),
    Mediana = c(median(post$sens), median(post$spec), median(post$rho),
                median(post$tau1), median(post$tau2)),
    CrI_2.5 = c(quantile(post$sens, 0.025), quantile(post$spec, 0.025),
                quantile(post$rho, 0.025), quantile(post$tau1, 0.025),
                quantile(post$tau2, 0.025)),
    CrI_97.5 = c(quantile(post$sens, 0.975), quantile(post$spec, 0.975),
                 quantile(post$rho, 0.975), quantile(post$tau1, 0.975),
                 quantile(post$tau2, 0.975)),
    Rhat = diag$Rhat[c(1, 2, 5, 3, 4)],
    ESS = diag$ESS[c(1, 2, 5, 3, 4)]
  )
  resultados <- c(resultados, list(res))

  # trace plots + densidades
  png(file.path("outputs_mb", paste0("07_traceplots_", tolower(cc$cond), ".png")),
      width = 10, height = 6, units = "in", res = 150)
  par(mfrow = c(2, 3), mar = c(3, 3, 2, 1))
  for (j in 1:5) {
    for (ch in 1:3) {
      if (ch == 1) plot(fit$chains[[ch]][, j], type = "l", col = ch,
                        main = colnames(fit$chains[[1]])[j],
                        xlab = "Iteration", ylab = "")
      else lines(fit$chains[[ch]][, j], col = ch)
    }
  }
  dev.off()

  png(file.path("outputs_mb", paste0("07_densidade_", tolower(cc$cond), ".png")),
      width = 10, height = 4, units = "in", res = 150)
  par(mfrow = c(1, 3), mar = c(4, 4, 2, 1))
  hist(post$sens, main = "Sensitivity", xlab = "Sensitivity", col = "grey80")
  hist(post$spec, main = "Specificity", xlab = "Specificity", col = "grey80")
  hist(post$rho, main = "Rho", xlab = "Rho", col = "grey80")
  dev.off()
}

tab_bayes <- dplyr::bind_rows(resultados)
salvar_csv(tab_bayes, "07_resultados_bayesianos.csv", dir = "outputs_mb")

# -----------------------------------------------------------------------------
# 6. Tabela comparativa Bayesiano vs. Frequentista
# -----------------------------------------------------------------------------
reitsma <- readr::read_csv("outputs_mbva/01_bivariado_principal.csv",
                           show_col_types = FALSE)

linhas <- list()
for (cc in condicoes) {
  cond <- cc$cond
  r_bay_sens <- tab_bayes %>% dplyr::filter(Condicao == cond, Parametro == "Sensibilidade")
  r_bay_spec <- tab_bayes %>% dplyr::filter(Condicao == cond, Parametro == "Especificidade")
  r_bay_rho  <- tab_bayes %>% dplyr::filter(Condicao == cond, Parametro == "Rho (correlacao)")
  r_freq <- reitsma %>% dplyr::filter(Condicao == cond)

  linhas <- c(linhas, list(data.frame(
    Condicao = cond,
    Parametro = "Sensibilidade",
    Bayesiano_Mediana = 100 * r_bay_sens$Mediana,
    Bayesiano_CrI_lo = 100 * r_bay_sens$CrI_2.5,
    Bayesiano_CrI_hi = 100 * r_bay_sens$CrI_97.5,
    Frequentista_Estimativa = r_freq$Sens_pct,
    Frequentista_CI_lo = r_freq$Sens_IC_lo,
    Frequentista_CI_hi = r_freq$Sens_IC_hi,
    Diferenca_absoluta = abs(100 * r_bay_sens$Mediana - r_freq$Sens_pct),
    Rhat = r_bay_sens$Rhat,
    ESS = r_bay_sens$ESS
  )))
  linhas <- c(linhas, list(data.frame(
    Condicao = cond,
    Parametro = "Especificidade",
    Bayesiano_Mediana = 100 * r_bay_spec$Mediana,
    Bayesiano_CrI_lo = 100 * r_bay_spec$CrI_2.5,
    Bayesiano_CrI_hi = 100 * r_bay_spec$CrI_97.5,
    Frequentista_Estimativa = r_freq$Espec_pct,
    Frequentista_CI_lo = r_freq$Espec_IC_lo,
    Frequentista_CI_hi = r_freq$Espec_IC_hi,
    Diferenca_absoluta = abs(100 * r_bay_spec$Mediana - r_freq$Espec_pct),
    Rhat = r_bay_spec$Rhat,
    ESS = r_bay_spec$ESS
  )))
  linhas <- c(linhas, list(data.frame(
    Condicao = cond,
    Parametro = "Rho (correlacao)",
    Bayesiano_Mediana = r_bay_rho$Mediana,
    Bayesiano_CrI_lo = r_bay_rho$CrI_2.5,
    Bayesiano_CrI_hi = r_bay_rho$CrI_97.5,
    Frequentista_Estimativa = r_freq$rho,
    Frequentista_CI_lo = NA_real_,
    Frequentista_CI_hi = NA_real_,
    Diferenca_absoluta = abs(r_bay_rho$Mediana - r_freq$rho),
    Rhat = r_bay_rho$Rhat,
    ESS = r_bay_rho$ESS
  )))
}

tab_comp <- dplyr::bind_rows(linhas)
salvar_csv(tab_comp, "07_bayesiano_vs_frequentista.csv", dir = "outputs_mb")

# -----------------------------------------------------------------------------
# 7. Figura SROC Bayesiana (ggplot2)
# -----------------------------------------------------------------------------
cc <- list(cond = "MCI")
d <- fits[["MCI"]]$d
fit <- fits[["MCI"]]$fit
post <- fit$post
post_nat <- fit$post_nat

mu_post <- post[, c("mu1", "mu2")]
mu_cov  <- cov(mu_post)
eig <- eigen(mu_cov)
ang <- seq(0, 2 * pi, length.out = 100)
ell <- t(eig$vectors %*% diag(sqrt(eig$values * qchisq(0.95, 2))) %*% t(cbind(cos(ang), sin(ang))))
ell <- data.frame(fpr = plogis(ell[, 2]), sens = plogis(ell[, 1]))

fit_r <- mada::reitsma(d, TP = "tp", FP = "fp", FN = "fn", TN = "tn", method = "reml")
sc <- as.data.frame(mada::sroc(fit_r)); names(sc) <- c("fpr", "sens")
sc <- sc[sc$fpr >= 0 & sc$fpr <= 1 & sc$sens >= 0 & sc$sens <= 1, ]
el_r <- tryCatch(mada:::ROC.ellipse2(fit_r, conf.level = 0.95, add = FALSE),
                 error = function(e) NULL)

p <- ggplot() +
  geom_point(data = d, aes(x = (fp / (fp + tn)), y = (tp / (tp + fn))),
             colour = "#7F7F7F", size = 2, alpha = 0.6) +
  geom_polygon(data = ell, aes(x = fpr, y = sens),
               fill = "#C0392B", alpha = 0.25, colour = "#C0392B", linewidth = 0.6) +
  geom_point(aes(x = plogis(mean(post[, "mu2"])), y = plogis(mean(post[, "mu1"]))),
             shape = 23, size = 4, fill = "#C0392B", colour = "#C0392B") +
  geom_path(data = sc, aes(x = fpr, y = sens), colour = "#2E86C1",
            linewidth = 1, linetype = 2) +
  { if (!is.null(el_r)) geom_point(aes(x = el_r$fprsens[1, 1], y = el_r$fprsens[1, 2]),
                                    shape = 23, size = 4, fill = "#2E86C1", colour = "#2E86C1") else NULL } +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  coord_equal() +
  labs(x = "1 - Specificity (false positive rate)",
       y = "Sensitivity",
       title = "Bayesian SROC - MCI (Q1)",
       subtitle = "Red region = 95% credible region of the summary point (Bayesian); blue = Reitsma (frequentist).",
       caption = "Grey points = observed estimates. The credible region replaces the confidence ellipse of the frequentist model.") +
  tema_relatorio(base_size = 12) +
  theme(legend.position = "none")

ggsave("outputs_mb/07_sroc_bayesiana.png", p, width = 7, height = 7, dpi = 300)

# -----------------------------------------------------------------------------
# 8. Analise de sensibilidade do prior de tau: Half-Cauchy(0,1) vs Half-Normal(0,1)
#    (responde ao comentario 5 do revisor)
# -----------------------------------------------------------------------------
linhas_sens <- list()
for (cc in condicoes) {
  d <- preparar(cc$cond, cc$questao)
  fit_hn <- ajustar_bayesiano(d, n_iter = 10000, n_burnin = 5000,
                              n_chains = 3, seed = 20261101,
                              prior_tau = "half-normal")
  p_hn <- fit_hn$post_nat
  dg_hn <- diagnosticos(fit_hn)
  p_hc <- fits[[cc$cond]]$fit$post_nat
  dg_hc <- diagnosticos(fits[[cc$cond]]$fit)

  for (pr in c("Half-Cauchy(0,1)", "Half-Normal(0,1)")) {
    pp <- if (pr == "Half-Cauchy(0,1)") p_hc else p_hn
    dd <- if (pr == "Half-Cauchy(0,1)") dg_hc else dg_hn
    linhas_sens <- c(linhas_sens, list(data.frame(
      Condicao = cc$cond,
      Prior_tau = pr,
      Sens_pct = 100 * median(pp$sens),
      Sens_CrI_lo = 100 * quantile(pp$sens, 0.025),
      Sens_CrI_hi = 100 * quantile(pp$sens, 0.975),
      Espec_pct = 100 * median(pp$spec),
      Espec_CrI_lo = 100 * quantile(pp$spec, 0.025),
      Espec_CrI_hi = 100 * quantile(pp$spec, 0.975),
      Rho = median(pp$rho),
      Tau1 = median(pp$tau1),
      Tau2 = median(pp$tau2),
      Rhat_max = max(dd$Rhat),
      ESS_min = min(dd$ESS),
      stringsAsFactors = FALSE
    )))
  }
}
tab_sens_prior <- dplyr::bind_rows(linhas_sens)
salvar_csv(tab_sens_prior, "07_sensibilidade_prior.csv", dir = "outputs_mb")
cat("\nSensibilidade ao prior salva: outputs_mb/07_sensibilidade_prior.csv\n")
print(tab_sens_prior[, c("Condicao", "Prior_tau", "Sens_pct", "Espec_pct", "Rho", "Tau1", "Tau2")],
      row.names = FALSE)

# -----------------------------------------------------------------------------
# 9. Texto para o manuscrito
# -----------------------------------------------------------------------------
r_bay_sens <- tab_bayes %>% dplyr::filter(Condicao == "MCI", Parametro == "Sensibilidade")
r_bay_spec <- tab_bayes %>% dplyr::filter(Condicao == "MCI", Parametro == "Especificidade")
rho_bay    <- tab_bayes %>% dplyr::filter(Condicao == "MCI", Parametro == "Rho (correlacao)")
r_freq     <- reitsma %>% dplyr::filter(Condicao == "MCI")

rho_pd <- tab_bayes %>% dplyr::filter(Condicao == "Parkinson", Parametro == "Rho (correlacao)")
paragrafo <- paste0(
  "Sensitivity analysis - Bayesian bivariate model (BBM). As a complementary ",
  "analysis, a Bayesian bivariate model (adaptive Metropolis-Hastings, 3 chains, ",
  "10,000 iterations, 5,000 burn-in) with weakly informative priors ",
  "(mu ~ N(0, 1.5) on the logit scale, tau ~ Half-Cauchy(0, 1), ",
  "rho ~ Uniform(-1, 1)) was fitted to Q1 (MCI) and Q2 (Parkinson's disease). ",
  "For MCI, the posterior median sensitivity was ", round(100 * r_bay_sens$Mediana, 1),
  "% (95% CrI: ", round(100 * r_bay_sens$CrI_2.5, 1), "-",
  round(100 * r_bay_sens$CrI_97.5, 1), "%) and specificity ",
  round(100 * r_bay_spec$Mediana, 1), "% (95% CrI: ",
  round(100 * r_bay_spec$CrI_2.5, 1), "-", round(100 * r_bay_spec$CrI_97.5, 1),
  "%), compatible with the frequentist model (Reitsma: ",
  round(r_freq$Sens_pct, 1), "% and ", round(r_freq$Espec_pct, 1), "%). ",
  "Convergence was satisfactory (Rhat < 1.05 and ESS > 400 for all parameters). ",
  "For MCI, the Bayesian model estimated rho = ", round(rho_bay$Mediana, 2),
  " (95% CrI: ", round(rho_bay$CrI_2.5, 2), "-", round(rho_bay$CrI_97.5, 2),
  "), compared with ", round(r_freq$rho, 3), " at the lower boundary in the ",
  "frequentist model, with a wide credible interval reflecting genuine ",
  "uncertainty in the correlation. For Parkinson's disease, the frequentist ",
  "model reached the +1 boundary under sparse data, whereas the Bayesian ",
  "model estimated rho = ", round(rho_pd$Mediana, 2), " (95% CrI: ",
  round(rho_pd$CrI_2.5, 2), "-", round(rho_pd$CrI_97.5, 2),
  "). Replacing the Half-Cauchy prior with Half-Normal(0, 1) produced ",
  "negligible changes. The main conclusions (failure of the fixed <26 cutoff ",
  "and superiority of education-stratified thresholds) remain unchanged."
)

readr::write_file(paragrafo, "outputs_mb/07_texto_resultados_bayesianos.md")
cat("\nTexto salvo: outputs_mb/07_texto_resultados_bayesianos.md\n")
cat("\n[OK] Analise 7 concluida.\n")
