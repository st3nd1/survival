# Instala as bibliotecas necessárias
install.packages(c("tidyverse", "survival","readxl", "flexsurv", "survminer", "gridExtra", "googledrive", "patchwork", "DescTools", "nortest", "ggcorrplot", "GGally", "EWGoF", "viridis", "muhaz", "dplyr"))

# Lista de bibliotecas necessários
pacotes <- c("tidyverse", "survival", "readxl", "flexsurv", "survminer", "gridExtra", "googledrive", "patchwork", "DescTools", "nortest", "ggcorrplot", "GGally", "EWGoF", "viridis", "muhaz", "dplyr")

# Carrega as bibliotecas necessárias
lapply(pacotes, library, character.only = TRUE)

# Diterotio
setwd("C:/Users/João Pedro Stênio/Documents/VSC/R/analise_sobrevivencia")

# Ler o arquivo localmente
df_bruto <- read_excel("turnover.xlsx")

# Configração para não mostrar em notação cientifíca
options(scipen = 999)

# Ler o arquivo direto do google drive
# drive_auth()
# arquivo <- drive_find(pattern = "turnover.xlsx", type = "xlsx", n = 1)
# caminho_local <- drive_download(arquivo, tempfile(fileext = ".xlsx"))
# df_bruto <- read_excel(caminho_local$local_path, sheet = 1)

# Limpando a base de dados
df <- df_bruto %>%

    # Renomeando algumas colunas
    rename(tempo = stag, censura = event, genero = gender, idade = age, mercado = industry, cargo = profession, recrutamento = traffic,
        treinador =  coach, genero_supervisor = head_gender, meio_transporte = way, extroversao = extraversion, independencia = independ,
        auto_controle = selfcontrol, ansiedade = anxiety) %>%

        # Verificando se há linhas duplicadas e eliminando-as
        distinct() %>%

            # Verificando valores ausentes e eliminando-os
            na.omit() %>%

                # Excluindo colunas
                select(-c(greywage, novator))

# Objeto surv
surv_obj <- Surv(time = df$tempo, event = df$censura)

# Ajustando o modelo Kaplan-Meier
km_fit <- survfit(surv_obj ~ 1, data = df)
hz_est <- muhaz(df$tempo, df$censura)

# Curva de sobrevivência pelo estimador de Kaplan-Meier
# Organizando os dados
df_km <- data.frame(tempo = km_fit$time,
                    sobrevivencia = km_fit$surv, surv_lower = km_fit$lower, surv_upper = km_fit$upper,
                    risco_instantaneo = approx(hz_est$est.grid, hz_est$haz.est, xout = km_fit$time, method = "linear", rule = 2)$y,
                    risco_lower = -log(km_fit$upper) / km_fit$time,
                    risco_upper = -log(km_fit$lower) / km_fit$time)

# Gráfico
km_plot <- ggplot(df_km, aes(x = tempo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = "Sobrevivência"), size = 1.2) +

    # Intervalo de confiança da curva de sobrevivência
    geom_ribbon(aes(ymin = surv_lower, ymax = surv_upper, fill =  "Sobrevivência"), alpha = 0.5) +

    # Curva de risco acumulado
    geom_line(aes(y = risco_instantaneo, color = "Risco Instantâneo"), size = 1.2) +

    # Intervalo de confiança do risco instantâneo
    geom_ribbon(aes(ymin = risco_lower, ymax = risco_upper, fill = "Risco Instantâneo"), alpha = 0.2) +

    # Nomeação do eixo Y
    scale_y_continuous(name = "Probabilidade de Sobrevivência S(t)", sec.axis = sec_axis(~ ., name = "Risco Instantâneo h(t)")) +

    # Legenda e cores - Funções de sobrevivência (Linhas)
    scale_color_manual(name = "Função", values = c("Sobrevivência" = "darkblue", "Risco Instantâneo" = "darkred")) +

    # Legenda e cores - Intervalos de confiança
    scale_fill_manual(name = "Intervalo de Confiança (95%)", values = c("Sobrevivência" = "lightblue", "Risco Instantâneo" = "salmon")) +

    # Títulos
    labs(x = "Tempo (meses)", title = "Curva de Sobrevivência", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "vertical",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank(),

        # Cores
        axis.title.y.left = element_text(color = "darkblue"),
        axis.title.y.right = element_text(color = "darkred")); km_plot

# Probabilidade de sobevivência por percentil de tempo

# Definição dos percentis
percentis <- c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0)

# Extrai os tempos em cada percentil
tempos_dos_percentis <- quantile(df$tempo, probs = percentis)

# Calculando estatísticas apenas nos percentis
sumario_km <- summary(km_fit, times = tempos_dos_percentis)

# Data frame com resultados
df_resultados_percentis <- data.frame(
    Percentil_do_Tempo = percentis,
    Tempo_em_Meses = round(sumario_km$time, 2),
    S_t = round(sumario_km$surv, 4)); View(df_resultados_percentis)


# Paramétrico
# Estimando a função de sobrevivência
exp_model <- flexsurvreg(surv_obj ~ 1, data = df, dist = "exp")
weibull_model <- flexsurvreg(surv_obj ~ 1, data = df, dist = "weibull")
gompertz_model <- flexsurvreg(surv_obj ~ 1, data = df, dist = "gompertz")
lnorm_model <- flexsurvreg(surv_obj ~ 1, data = df, dist = "lnorm")
llogis_model <- flexsurvreg(surv_obj ~ 1, data = df, dist = "llogis")
gamma_model <- flexsurvreg(surv_obj ~ 1, data = df, dist = "gamma")
gengamma_model <- flexsurvreg(surv_obj ~ 1, data = df, dist = "gengamma")

# Extraindo as funções de sobrevivência

# Função para extrair a função de sobreviencia
extrair_surv <- function(modelo) {

    # Extrai os valores da função de sobreviencia do modelo
    sumario <- summary(modelo, type = "survival")

    # Retorna um vetor com os valores da função de sobrevivência em cada unidade de tempo
    return (modelo = sumario[[1]]$est)
}

# Organizar em um data frame
df_parametric_km <- data.frame(Tempo = km_fit$time,
                    Kaplan_Meier = round(km_fit$surv, 5),
                    Exponencial = round(extrair_surv(exp_model), 5),
                    Weibull = round(extrair_surv(weibull_model), 5),
                    Gompertz = round(extrair_surv(gompertz_model), 5),
                    LogNormal = round(extrair_surv(lnorm_model), 5),
                    LogLogistic = round(extrair_surv(llogis_model), 5),
                    Gamma = round(extrair_surv(gamma_model), 5),
                    GenGamma = round(extrair_surv(gengamma_model), 5)); head(df_parametric_km);

# Extrair taxas de risco
# Função para extrair a taxa de risco
extrair_hazard <- function(modelo) {

    # Extrai a taxa de risco
    sumario <- summary(modelo, type = "hazard")

    # Retorna um vetor com os valores da taxa de risco em cada unidade de tempo
    return (modelo = sumario[[1]]$est)
}


# Armezena a taxa de risco
df_hazards <- data.frame(
    Tempo = km_fit$time,
    Kaplan_Meier = round(approx(hz_est$est.grid, hz_est$haz.est, xout = km_fit$time, method = "linear", rule = 2)$y, 5),
    Exponencial = round(extrair_hazard(exp_model), 5),
    Weibull = round(extrair_hazard(weibull_model), 5),
    Gompertz = round(extrair_hazard(gompertz_model), 5),
    LogNormal = round(extrair_hazard(lnorm_model), 5),
    LogLogistic = round(extrair_hazard(llogis_model), 5),
    Gamma = round(extrair_hazard(gamma_model), 5),
    GenGamma = round(extrair_hazard(gengamma_model), 5)); head(df_hazards); tail(df_hazards)

# Avaliando a sobrevivência estimada vs. KM

# Transformando para o formato longo
df_longo_estimacap <- df_parametric_km %>%

    # Pivotando em relação ao tempo
    pivot_longer(cols = -Tempo, names_to = "Modelo", values_to = "Valor_St")

# Gráfico
parametric_plot <- ggplot() +

    # Linhas dos modelos paramétricos
    geom_line(data = df_longo_estimacap, aes(x = Tempo, y = Valor_St, color = Modelo), size = 0.75) +

    # Linha Kaplan-Meier
    geom_step(data = df_longo_estimacap %>% filter(Modelo == "Kaplan_Meier"), aes(x = Tempo, y = Valor_St), color = "black", size = 0.75, linetype = "dashed") +

    # Títulos
    labs(title = "Curvas de Sobrevivência", subtitle = "Kaplan-Meier versus Paramétricas",  x = "Tempo", y = "Probabilidade de Sobrevivência S(t)", color = "Modelos" ) +

    # Tema
    theme_minimal() +

    # Paleta de cores
    scale_color_brewer(palette = "Spectral", limits = ~ setdiff(.x, "Kaplan_Meier")) +

    # Personalização
    theme(

        # Título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Legenda
        legend.position = c(0.925, 0.96),
        legend.justification = c("right", "top"),
        legend.title = element_text(face = "bold", hjust = 0.5),
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank()); parametric_plot

# Avaliando os parâmetos de cada distribuição

#  Aderência de modelos paramétricos com o Kaplan-Meier

# Transformando os dados do formtato largo para o longo
df_long_ader_surv <- df_parametric_km %>%

    # Seleciona apenas as colunas necessárias
    select(Kaplan_Meier, Exponencial, Weibull, Gompertz, LogNormal, LogLogistic, Gamma, GenGamma) %>%

        # Pivota os dados com base no modelo de Kaplan-Meier"
        pivot_longer(cols = -Kaplan_Meier, names_to = "Modelo", values_to = "Valor_St")

# Gráfico
aderencia_plot_final <- ggplot(df_long_ader_surv, aes(x = Kaplan_Meier, y = Valor_St)) +

    # Dispersão e linha
    geom_point(alpha = 0.5, color = "blue") +
    geom_smooth(method = "lm", se = FALSE, color = "red") +

    # Painel de subplots
    facet_wrap(~ Modelo, ncol = 2) +

    # Títulos
    labs(title = "Aderência dos Modelos Paramétricos vs. Kaplan-Meier", x = "S(t): Kaplan-Meier", y = "S(t): Modelo Paramétrico") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16), strip.text = element_text(face = "bold")); aderencia_plot_final

# Avaliando as forma das taxas de risco paramétricas vs. KM

# Transformando para o formato longo
df_longo_hazards <- df_hazards %>%

    # Pivotando em relação ao tempo
    pivot_longer(cols = -Tempo, names_to = "Modelo", values_to = "Valor_St")

# Gráfico
parametric_hazards_plot <- ggplot() +

    # Linhas dos modelos paramétricos
    geom_line(data = df_longo_hazards, aes(x = Tempo, y = Valor_St, color = Modelo), size = 0.75) +

    # Linha do Kaplan-Meier
    geom_step(data = df_longo_hazards %>% filter(Modelo == "Kaplan_Meier"), aes(x = Tempo, y = Valor_St), color = "black", size = 0.75, linetype = "dashed") +

    # Títulos
    labs(title = "Taxas de Risco Instantânea", subtitle = "Kaplan-Meier versus Paramétricas",  x = "Tempo", y = "Taxa de Risco h(t)", color = "Modelos") +

    # Tema
    theme_minimal() +

    # Paleta de cores
    scale_color_brewer(palette = "Spectral", limits = ~ setdiff(.x, "Kaplan_Meier")) +

    # Personalização
    theme(

        # Título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Legenda
        legend.position = c(0.075, 0.95),
        legend.justification = c("left", "top"),
        legend.title = element_text(face = "bold", hjust = 0.5),
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank()); parametric_hazards_plot

# AIC (tabela comparativa)

# Funçao para extrair AIC de cada modelo
extrair_aic_vic <- function(modelo) {

    # Obtém o AIC
    aic <- modelo$AIC

    # Retorna um vetor com os dois valores
    return (c(AIC = aic))
}

# Armezena AIC e BIC de cada modelo
df_aic <- data.frame(
    rbind(
        Exponencial = extrair_aic_vic(exp_model),
        Weibull = extrair_aic_vic(weibull_model),
        Gompertz = extrair_aic_vic(gompertz_model),
        LogNormal = extrair_aic_vic(lnorm_model),
        LogLogistic = extrair_aic_vic(llogis_model),
        Gamma = extrair_aic_vic(gamma_model),
        GenGamma = extrair_aic_vic(gengamma_model)
    )
); df_aic


# Razão de Verossimilhança (modelos aninhados)

# Função para realizar teste da razão de verossimilhança
TRV <- function(modelo_especial, modelo_completo) {

    # Obtém o log da verossimilhanca
    loglik_especial <- modelo_especial$loglik
    loglik_completo <- modelo_completo$loglik

    # Cálculo a estaística do teste
    LR_stat <- 2 * (loglik_completo - loglik_especial)

    # Graus de liberdade
    df <- length(coef(modelo_completo)) - length(coef(modelo_especial))

    # Cálculo do pvalue
    p_value <- pchisq(LR_stat, df = df, lower.tail = FALSE)

    # Retorna estatística do teste e pvalue
    return (c(LR_stat = round(LR_stat, 4), p_value = round(p_value, 4)))
}


#  Razão de Verossimilhança - Exponencial vs Weibull
exp_weib <- TRV(exp_model, weibull_model)

# Razão de Verossimilhança - Exponencial vs Gamma
exp_gam <- TRV(exp_model, gamma_model)

# Razão de Verossimilhança - Exponencial vs Gamma Generalizada
exp_gengam <- TRV(exp_model, gengamma_model)

# Razão de Verossimilhança - Weibull vs Gamma Generalizada
weib_gengam <- TRV(weibull_model, gengamma_model)

# Razão de Verossimilhança - Weibull vs Gamma
weib_gam <- TRV(weibull_model, gamma_model)

# Razão de Verossimilhança - Gamma vs Gamma Generalizada
gam_gengam <- TRV(gamma_model, gengamma_model)


# Armazendano para melhor comparção
df_TRV <- data.frame(
    rbind(
        `Exponencial vs Weibull` = exp_weib,
        `Exponencial vs Gamma` = exp_gam,
        `Exponencial vs Gengamma` = exp_gengam,
        `Weibull vs Gengamma` = weib_gengam,
        `Weibull vs Gamma` = weib_gam,
        `Gamma vs Gengamma` = gam_gengam)); df_TRV


# Resíduos de Cox-Snell e resíduos padronizados

# Função para calcular os resíduos de cox-snell
residuos_cox_snell <- function(modelo, dados) {

    # Extrai os tempos observados e status
    tempo <- dados$tempo
    status <- dados$censura

    # Estima a sobrevivência no tempo observado (formula)
    S_t <- summary(modelo, type = "survival", t = tempo)[[1]]$est

    # Calcula o resíduos de sox-snell (H(t) = -log(S(t))
    residuos <- -log(S_t)

    # Estima a função KM com base nos resíduos do modelo
    ajuste_km <- survfit(Surv(residuos, status) ~ 1, type = "fh")

    # Extrai o nome do modelo
    nome_modelo <- modelo$dlist$name

    # Data frame para retorno da função
    df <- data.frame(modelo = nome_modelo, tempo = ajuste_km$time, risco_acumulado = -log(ajuste_km$surv))

    return(df)
}

# Aplicando a função em cada modelo
exp_cs <- residuos_cox_snell(exp_model, df)
weib_cs <- residuos_cox_snell(weibull_model, df)
gomp_cs <- residuos_cox_snell(gompertz_model, df)
lnorm_cs <- residuos_cox_snell(lnorm_model, df)
llogis_cs <- residuos_cox_snell(llogis_model, df)
gam_cs <- residuos_cox_snell(gamma_model, df)
gengam_cs <- residuos_cox_snell(gengamma_model, df)

# Mescando as linhas
df_cs <- rbind(exp_cs, weib_cs, gomp_cs, lnorm_cs, llogis_cs, gam_cs, gengam_cs)

# Gráfico
ggplot(df_cs, aes(x = tempo, y = risco_acumulado)) +

    # Risco acumulado e linha reta
    geom_step(color = "blue", size = 1.2) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red", size = 1) +

    # Títulos
    labs(title = "Gráficos de Resíduos de Cox-Snell", x = "Resíduo de Cox-Snell",y = "Estimativa de Risco Acumulado") +

    # Esquema para subplots
    facet_wrap(~ modelo, scales = "free") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16), strip.text = element_text(face = "bold"))


# Probabilidade de sobevivência por percentil de tempo

# Definição dos percentis
percentis <- c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0)

# Extrai os tempos em cada percentil
tempos_dos_percentis <- quantile(df$tempo, probs = percentis)

# Obtém a sobrevivência estimada nos percentis do tempos
sumario_exp <- summary(exp_model, type = "survival", t = tempos_dos_percentis)
sumario_weib <- summary(weibull_model, type = "survival", t = tempos_dos_percentis)
sumario_gomp <- summary(gompertz_model, type = "survival", t = tempos_dos_percentis)
sumario_lnorm <- summary(lnorm_model, type = "survival", t = tempos_dos_percentis)
sumario_llogis <- summary(llogis_model, type = "survival", t = tempos_dos_percentis)
sumario_gam <- summary(gamma_model, type = "survival", t = tempos_dos_percentis)
sumario_gengam <- summary(gengamma_model, type = "survival", t = tempos_dos_percentis)

# Organiza cada modelo em colunas
st_exp <- bind_rows(sumario_exp)
st_weib <- bind_rows(sumario_weib)
st_gomp <- bind_rows(sumario_gomp)
st_lnorm <- bind_rows(sumario_lnorm)
st_llogis <- bind_rows(sumario_llogis)
st_gam <- bind_rows(sumario_gam)
st_gengam <- bind_rows(sumario_gengam)

# Mesclando as sobrevivências de cada modelo
percentis_parametric <- cbind(round(st_exp$time, 4), round(st_exp$est, 4), round(st_weib$est, 4), round(st_gomp$est, 4), round(st_lnorm$est, 4),
                            round(st_llogis$est, 4), round(st_gam$est, 4), round(st_gengam$est, 4))

# Trasnforma em data frame
df_percent_parametric <- as.data.frame(percentis_parametric)

# Renomeia as colunas
df_percent_parametric <- setNames(df_percent_parametric, c("Tempo_em_Meses", "Exponencial", "Weibull", "Gompertz", "LogNormal", "LogLogistic", "Gamma", "GenGamma"))

# Organiza o data frame final
df_percent_parametric <- df_percent_parametric %>%

    # Adiciona a coluna de percentil do tempo e a sobrevivência do modelo de Kaplan Meier
    mutate(Percentil_do_Tempo = percentis, Kaplan_Meier = df_resultados_percentis$S_t) %>%

            # Organiza a ordem das colunas, já que o mutate adiciona no final
            select(Percentil_do_Tempo, Tempo_em_Meses, Kaplan_Meier, everything())

# Transforma no formato longo para gráfio
df_long_perce_param <- df_percent_parametric %>%

    # Exclui a coluna do modelo de Kaplan Meier
    select(-Kaplan_Meier) %>%

        # Pivota os modelos
        pivot_longer(cols = -c(Percentil_do_Tempo, Tempo_em_Meses), names_to = "Modelo", values_to = "S_t")

# Gráfico
compração_percentis <- ggplot(df_long_perce_param, aes(x = factor(Percentil_do_Tempo), y = S_t, fill = Modelo)) +

    # Gráfico de barras para comparar modelos paramétricos
    geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +

    # Linha reta que representa o modelo de Kaplan Meier
    geom_segment(data = df_percent_parametric, aes(x = as.numeric(factor(Percentil_do_Tempo)) - 0.4,
            xend = as.numeric(factor(Percentil_do_Tempo)) + 0.4, y = Kaplan_Meier,
            yend = Kaplan_Meier, color = "Kaplan-Meier"), inherit.aes = FALSE, alpha = 0.75, size = 1.0) +

    # Paleta de cores modelos paramétricos
    scale_fill_brewer(palette = "Spectral") +

    # Cor da linha representante do modelo Kaplan Meier
    scale_color_manual(name = "Referência", values = c("Kaplan-Meier" = "black")) +

    # Títulos
    labs(title = "Probabilidade de Sobrevivência por Percentil", subtitle = "Modelos Paramétricos e Kaplan-Meier", x = "Percentil do Tempo", y = "S(t) - Probabilidade de Sobrevivência") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Legenda
        legend.position = c(0.75, 0.98),
        legend.justification = c("left", "top"),
        legend.title = element_text(face = "bold", hjust = 0.5),
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank()); compração_percentis

## Curvas por grupo
# Categorizando as variáveis quantitativas

# Data fram sem valores quantitativos
df_para_reg <- df %>%

    # Crias as colunas e preenche com base na regra para categorização
    mutate(idade_categorizada = ifelse(idade < 18, 'Adolecente', ifelse(idade >= 18 & idade < 30, 'Jovem', ifelse(idade >= 30 & idade < 50, 'Adulto', 'Idoso'))),
            extroversao_categorizada = ifelse(extroversao < 2.5, 'Baixa', ifelse(extroversao >= 2.5 & extroversao < 5.0, 'Média', ifelse(extroversao >= 5.0 & extroversao <= 7.5, 'Alta', 'Muito alta'))),
            independencia_categorizada = ifelse(independencia < 2.5, 'Baixa', ifelse(independencia >= 2.5 & independencia < 5.0, 'Média', ifelse(independencia >= 5.0 & independencia <= 7.5, 'Alta', 'Muito alta'))),
            auto_controle_categorizado = ifelse(auto_controle < 2.5, 'Baixa', ifelse(auto_controle >= 2.5 & auto_controle < 5.0, 'Média', ifelse(auto_controle >= 5.0 & auto_controle <= 7.5, 'Alta', 'Muito alta'))),
            ansiedade_categorizada = ifelse(ansiedade < 2.5, 'Baixa', ifelse(ansiedade >= 2.5 & ansiedade < 5.0, 'Média', ifelse(ansiedade >= 5.0 & ansiedade <= 7.5, 'Alta', 'Muito alta')))) %>%

        # Seleciona apenas as colunas de interesse
        select(tempo, censura, genero, mercado, cargo, recrutamento, treinador, genero_supervisor, meio_transporte,tidade_categorizada, extroversao_categorizada, independencia_categorizada, auto_controle_categorizado, ansiedade_categorizada)

# Ajustando o modelo de Kaplan-Meier para cada grupo
km_fit_1 <- survfit(surv_obj ~ genero, data = df_para_reg)
km_fit_2 <- survfit(surv_obj ~ mercado, data = df_para_reg)
km_fit_3 <- survfit(surv_obj ~ cargo, data = df_para_reg)
km_fit_4 <- survfit(surv_obj ~ recrutamento, data = df_para_reg)
km_fit_5 <- survfit(surv_obj ~ treinador, data = df_para_reg)
km_fit_6 <- survfit(surv_obj ~ genero_supervisor, data = df_para_reg)
km_fit_7 <- survfit(surv_obj ~ meio_transporte, data = df_para_reg)
km_fit_8 <- survfit(surv_obj ~ idade_categorizada, data = df_para_reg)
km_fit_9 <- survfit(surv_obj ~ extroversao_categorizada, data = df_para_reg)
km_fit_10 <- survfit(surv_obj ~ independencia_categorizada, data = df_para_reg)
km_fit_11 <- survfit(surv_obj ~ auto_controle_categorizado, data = df_para_reg)
km_fit_12 <- survfit(surv_obj ~ ansiedade_categorizada, data = df_para_reg)

# Teste log rank
log_rank_km_fit_1 <- survdiff(surv_obj ~ genero, data = df_para_reg, rho=0);
log_rank_km_fit_2 <- survdiff(surv_obj ~ mercado, data = df_para_reg, rho=0);
log_rank_km_fit_3 <- survdiff(surv_obj ~ cargo, data = df_para_reg, rho=0)
log_rank_km_fit_4 <- survdiff(surv_obj ~ recrutamento, data = df_para_reg, rho=0)
log_rank_km_fit_5 <- survdiff(surv_obj ~ treinador, data = df_para_reg, rho=0)
log_rank_km_fit_6 <- survdiff(surv_obj ~ genero_supervisor, data = df_para_reg, rho=0)
log_rank_km_fit_7 <- survdiff(surv_obj ~ meio_transporte, data = df_para_reg, rho=0)
log_rank_km_fit_8 <- survdiff(surv_obj ~ idade_categorizada, data = df_para_reg, rho=0)
log_rank_km_fit_9 <- survdiff(surv_obj ~ extroversao_categorizada, data = df_para_reg, rho=0)
log_rank_km_fit_10 <- survdiff(surv_obj ~ independencia_categorizada, data = df_para_reg, rho=0)
log_rank_km_fit_11 <- survdiff(surv_obj ~ auto_controle_categorizado, data = df_para_reg, rho=0)
log_rank_km_fit_12 <- survdiff(surv_obj ~ ansiedade_categorizada, data = df_para_reg, rho=0)

# Tabela com pvalores

# Variáveis
vari_pvalue <- names(df_para_reg)[-c(1, 2)]

# Pvalue
log_rank <- c(log_rank_km_fit_1$pvalue, log_rank_km_fit_2$pvalue, log_rank_km_fit_3$pvalue, log_rank_km_fit_4$pvalue, log_rank_km_fit_5$pvalue, log_rank_km_fit_6$pvalue,
            log_rank_km_fit_7$pvalue, log_rank_km_fit_8$pvalue, log_rank_km_fit_9$pvalue, log_rank_km_fit_10$pvalue, log_rank_km_fit_11$pvalue, log_rank_km_fit_12$pvalue)

# Estatistica
stats_log_rank <- c(log_rank_km_fit_1$chisq, log_rank_km_fit_2$chisq, log_rank_km_fit_3$chisq, log_rank_km_fit_4$chisq, log_rank_km_fit_5$chisq, log_rank_km_fit_6$chisq,
                    log_rank_km_fit_7$chisq, log_rank_km_fit_8$chisq, log_rank_km_fit_9$chisq, log_rank_km_fit_10$chisq, log_rank_km_fit_11$chisq, log_rank_km_fit_12$chisq)

# Dataframe
df_log_rank <- data.frame(Variavel = vari_pvalue, Estatística = round(stats_log_rank, 5), p_value = round(log_rank, 4)) %>%

    # Decisão sobre o teste de hipótese (log rank)
    mutate(Decisao = ifelse(p_value <= 0.05, 'Rejeita-se H_0', 'Não se rejeita H_0'),
            Interpratação = ifelse(p_value <= 0.05, 'Há diferença entre os grupos', 'Não há diferença entre os grupos')); df_log_rank

##### Gráficos

# Curvas entre genêro

# Cria um objeto para acessar os dados
summary_km_fit_1 <- summary(km_fit_1)

# Extrai os dados necessários para plot
df_surv_km_fit_1 <- data.frame(tempo = summary_km_fit_1$time, sobrevivencia = summary_km_fit_1$surv, surv_lower = summary_km_fit_1$lower,
                            surv_upper = summary_km_fit_1$upper, grupo = summary_km_fit_1$strata) %>%

    # Substirui valores na colunas 'Grupo'
    mutate(grupo = ifelse(grupo == "genero=f", "Feminino", ifelse(grupo == "genero=m", "Masculino", "Sem Genêro")))

# Gráfico
km_fit_1_plot <- ggplot(df_surv_km_fit_1, aes(x = tempo, fill = grupo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = grupo), size = 0.9) +

    # Paleta
    scale_color_brewer(name = "Genêro", palette = "Spectral") +

    # Títulos
    labs(x = "Tempo (meses)", y = "Sobrevivência S(t)", title = "Curvas de Sobrevivência Entre Genêro", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "vertical",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank())


# Curvas entre Mercado

# Cria um objeto para acessar os dados
summary_km_fit_2 <- summary(km_fit_2)

# Extrai os dados necessários para plot
df_surv_km_fit_2 <- data.frame(tempo = summary_km_fit_2$time, sobrevivencia = summary_km_fit_2$surv, surv_lower = summary_km_fit_2$lower,
                                surv_upper = summary_km_fit_2$upper, grupo = summary_km_fit_2$strata) %>%

    # Substirui valores na colunas 'Grupo'
    mutate(grupo = case_when(grupo == "mercado=Banks" ~ "Bancos", grupo == "mercado=PowerGeneration" ~ "Geração de Energia", grupo == "mercado=Retail" ~ "Varejo",
                            grupo == "mercado=manufacture" ~ "Manufatura", grupo == "mercado=Consult" ~ "Consultoria", grupo == "mercado=State" ~ "Setor Público",
                            grupo == "mercado=Building" ~ "Construção Civil", grupo == "mercado=IT" ~ "TI", grupo == "mercado=HoReCa" ~ "HoReCa",
                            grupo == "mercado=Telecom" ~ "Telecomunicações", grupo == "mercado=Pharma" ~ "Farmacêutica", grupo == "mercado=Mining" ~ "Mineração",
                            grupo == "mercado=transport" ~ "Transporte", grupo == "mercado=Agriculture" ~ "Agricultura", grupo == "mercado=RealEstate" ~ "Imobiliário",
                            grupo == "mercado=etc" ~ "Não informado", TRUE ~ grupo))


# Gráfico
km_fit_2_plot <- ggplot(df_surv_km_fit_2, aes(x = tempo, fill = grupo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = grupo), size = 0.9) +

    # Títulos
    labs(x = "Tempo (meses)", y = "Sobrevivência S(t)", title = "Curvas de Sobrevivência Entre Mercado", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "horizontal",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank())

# Curvas entre Cargo

# Cria um objeto para acessar os dados
summary_km_fit_3 <- summary(km_fit_3)

# Extrai os dados necessários para plot
df_surv_km_fit_3 <- data.frame(tempo = summary_km_fit_3$time, sobrevivencia = summary_km_fit_3$surv, surv_lower = summary_km_fit_3$lower,
                                surv_upper = summary_km_fit_3$upper, grupo = summary_km_fit_3$strata) %>%

    # Substirui valores na colunas 'Grupo'
    mutate(grupo = case_when(grupo == "cargo=Accounting" ~ "Contabilidade", grupo == "cargo=BusinessDevelopment" ~ "Desenvolvimento de Negócios", grupo == "cargo=Commercial" ~ "Comercial",
                            grupo == "cargo=Consult" ~ "Consultoria", grupo == "cargo=Engineer" ~ "Engenharia", grupo == "cargo=etc" ~ "Outros", grupo == "cargo=FALSE" ~ "Não informado",
                            grupo == "cargo=HR" ~ "Recursos Humanos", grupo == "cargo=IT" ~ "TI", grupo == "cargo=Law" ~ "Jurídico", grupo == "cargo=manage" ~ "Gerência", grupo == "cargo=Marketing" ~ "Marketing",
                            grupo == "cargo=PR" ~ "Relações Públicas", grupo == "cargo=Sales" ~ "Vendas", grupo == "cargo=Teaching" ~ "Ensino", TRUE ~ grupo))

# Gráfico
km_fit_3_plot <- ggplot(df_surv_km_fit_3, aes(x = tempo, fill = grupo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = grupo), size = 0.9) +

    # Paleta
    scale_color_brewer(name = "Cargo", palette = "Spectral") +

    # Títulos
    labs(x = "Tempo (meses)", y = "Sobrevivência S(t)", title = "Curvas de Sobrevivência Entre Cargo", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "vertical",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank())

# Curvas entre Forma de Recrutamento

# Cria um objeto para acessar os dados
summary_km_fit_4 <- summary(km_fit_4)

# Extrai os dados necessários para plot
df_surv_km_fit_4 <- data.frame(tempo = summary_km_fit_4$time, sobrevivencia = summary_km_fit_4$surv, surv_lower = summary_km_fit_4$lower,
                                surv_upper = summary_km_fit_4$upper, grupo = summary_km_fit_4$strata) %>%

    # Substirui valores na colunas 'Grupo'
    mutate(grupo = case_when(grupo == "recrutamento=advert" ~ "Anúncio/Publicidade", grupo == "recrutamento=empjs" ~ "Feiras de Emprego",
                            grupo == "recrutamento=friends" ~ "Indicação de Amigos", grupo == "recrutamento=KA" ~ "Recrutamento Ativo/Headhunting",
                            grupo == "recrutamento=rabrecNErab" ~ "Recrutamento Interno/Recomendação Interna", grupo == "recrutamento=recNErab" ~ "Recrutamento Interno/Recomendação Interna",
                            grupo == "recrutamento=referal" ~ "Indicação", grupo == "recrutamento=youjs" ~ "Candidatura Espontânea/Site de Empregos (Candidato)", TRUE ~ grupo))


# Gráfico
km_fit_4_plot <- ggplot(df_surv_km_fit_4, aes(x = tempo, fill = grupo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = grupo), size = 0.9) +

    # Paleta
    scale_color_brewer(name = "Forma de Recrutamento", palette = "Spectral") +

    # Títulos
    labs(x = "Tempo (meses)", y = "Sobrevivência S(t)", title = "Curvas de Sobrevivência Entre Forma de Recrutamento", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "vertical",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank())

    # Esquema subplots
    (km_fit_1_plot + km_fit_2_plot) / (km_fit_3_plot + km_fit_4_plot)


# Curvas entre Treinamento

# Cria um objeto para acessar os dados
summary_km_fit_5 <- summary(km_fit_5)

# Extrai os dados necessários para plot
df_surv_km_fit_5 <- data.frame(tempo = summary_km_fit_5$time, sobrevivencia = summary_km_fit_5$surv, surv_lower = summary_km_fit_5$lower,
                            surv_upper = summary_km_fit_5$upper, grupo = summary_km_fit_5$strata) %>%

    # Substirui valores na colunas 'Grupo'
    mutate(grupo = case_when(grupo == "treinador=yes" ~ "Sim", grupo == "treinador=no" ~ "Não", grupo == "treinador=my head" ~ "My head", TRUE ~ grupo))


# Gráfico
km_fit_5_plot <- ggplot(df_surv_km_fit_5, aes(x = tempo, fill = grupo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = grupo), size = 0.9) +

    # Paleta
    scale_color_brewer(name = "Treinamento", palette = "Spectral") +

    # Títulos
    labs(x = "Tempo (meses)", y = "Sobrevivência S(t)", title = "Curvas de Sobrevivência Entre Treinamento", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "vertical",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank())

# Curvas entre Genêro do Líder

# Cria um objeto para acessar os dados
summary_km_fit_6 <- summary(km_fit_6)

# Extrai os dados necessários para plot
df_surv_km_fit_6 <- data.frame(tempo = summary_km_fit_6$time, sobrevivencia = summary_km_fit_6$surv, surv_lower = summary_km_fit_6$lower,
                            surv_upper = summary_km_fit_6$upper, grupo = summary_km_fit_6$strata) %>%

    # Substirui valores na colunas 'Grupo'
    mutate(grupo = case_when(grupo == "genero_supervisor=f" ~ "Líder Feminina", grupo == "genero_supervisor=m" ~ "Líder Masculino", TRUE ~ grupo))


# Gráfico
km_fit_6_plot <- ggplot(df_surv_km_fit_6, aes(x = tempo, fill = grupo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = grupo), size = 0.9) +

    # Paleta
    scale_color_brewer(name = "Genêro do Líder", palette = "Spectral") +

    # Títulos
    labs(x = "Tempo (meses)", y = "Sobrevivência S(t)", title = "Curvas de Sobrevivência Entre Genêro do Líder", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "vertical",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank())

# Curvas entre Meio de Transporte

# Cria um objeto para acessar os dados
summary_km_fit_7 <- summary(km_fit_7)

# Extrai os dados necessários para plot
df_surv_km_fit_7 <- data.frame(tempo = summary_km_fit_7$time, sobrevivencia = summary_km_fit_7$surv, surv_lower = summary_km_fit_7$lower,
                            surv_upper = summary_km_fit_7$upper, grupo = summary_km_fit_7$strata) %>%

    # Substirui valores na colunas 'Grupo'
    mutate(grupo = case_when(grupo == "meio_transporte=bus" ~ "Ônibus", grupo == "meio_transporte=car" ~ "Carro", grupo == "meio_transporte=foot" ~ "A pé", TRUE ~ grupo))


# Gráfico
km_fit_7_plot <- ggplot(df_surv_km_fit_7, aes(x = tempo, fill = grupo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = grupo), size = 0.9) +

    # Paleta
    scale_color_brewer(name = "Meio de Transporte", palette = "Spectral") +

    # Títulos
    labs(x = "Tempo (meses)", y = "Sobrevivência S(t)", title = "Curvas de Sobrevivência Entre Meio de Transporte", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "vertical",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank())

# Curvas entre Faixa Etária

# Cria um objeto para acessar os dados
summary_km_fit_8 <- summary(km_fit_8)

# Extrai os dados necessários para plot
df_surv_km_fit_8 <- data.frame(tempo = summary_km_fit_8$time, sobrevivencia = summary_km_fit_8$surv, surv_lower = summary_km_fit_8$lower,
                            surv_upper = summary_km_fit_8$upper, grupo = summary_km_fit_8$strata) %>%

    # Substirui valores na colunas 'Grupo'
    mutate(grupo = case_when(grupo == "idade_categorizada=Adulto" ~ "Adulto", grupo == "idade_categorizada=Idoso" ~ "Idoso", grupo == "idade_categorizada=Jovem" ~ "Jovem", TRUE ~ grupo))


# Gráfico
km_fit_8_plot <- ggplot(df_surv_km_fit_8, aes(x = tempo, fill = grupo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = grupo), size = 0.9) +

    # Paleta
    scale_color_brewer(name = "Faixa Etária", palette = "Spectral") +

    # Títulos
    labs(x = "Tempo (meses)", y = "Sobrevivência S(t)", title = "Curvas de Sobrevivência Entre Faixa Etária", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "vertical",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank())

# Esquema subplots
(km_fit_5_plot + km_fit_6_plot) / (km_fit_7_plot + km_fit_8_plot)


# Curvas entre Nível de Extroversão

# Cria um objeto para acessar os dados
summary_km_fit_9 <- summary(km_fit_9)

# Extrai os dados necessários para plot
df_surv_km_fit_9 <- data.frame(tempo = summary_km_fit_9$time, sobrevivencia = summary_km_fit_9$surv, surv_lower = summary_km_fit_9$lower,
                            surv_upper = summary_km_fit_9$upper, grupo = summary_km_fit_9$strata) %>%

    # Substirui valores na colunas 'Grupo'
    mutate(grupo = case_when(grupo == "extroversao_categorizada=Alta" ~ "Alta", grupo == "extroversao_categorizada=Baixa" ~ "Baixa",
                            grupo == "extroversao_categorizada=Média" ~ "Média", grupo == "extroversao_categorizada=Muito alta" ~ "Muito Alta", TRUE ~ grupo))


# Gráfico
km_fit_9_plot <- ggplot(df_surv_km_fit_9, aes(x = tempo, fill = grupo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = grupo), size = 0.9) +

    # Paleta
    scale_color_brewer(name = "Nível de Extroversão", palette = "Spectral") +

    # Títulos
    labs(x = "Tempo (meses)", y = "Sobrevivência S(t)", title = "Curvas de Sobrevivência Entre Nível de Extroversão", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "vertical",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank())


# Curvas entre Nível de Independência

# Cria um objeto para acessar os dados
summary_km_fit_10 <- summary(km_fit_10)

# Extrai os dados necessários para plot
df_surv_km_fit_10 <- data.frame(tempo = summary_km_fit_10$time, sobrevivencia = summary_km_fit_10$surv, surv_lower = summary_km_fit_10$lower,
                            surv_upper = summary_km_fit_10$upper, grupo = summary_km_fit_10$strata) %>%

    # Substirui valores na colunas 'Grupo'
    mutate(grupo = case_when(grupo == "independencia_categorizada=Alta" ~ "Alta", grupo == "independencia_categorizada=Baixa" ~ "Baixa",
                            grupo == "independencia_categorizada=Média" ~ "Média", grupo == "independencia_categorizada=Muito alta" ~ "Muito Alta", TRUE ~ grupo))


# Gráfico
km_fit_10_plot <- ggplot(df_surv_km_fit_10, aes(x = tempo, fill = grupo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = grupo), size = 0.9) +

    # Paleta
    scale_color_brewer(name = "Nível de Independência", palette = "Spectral") +

    # Títulos
    labs(x = "Tempo (meses)", y = "Sobrevivência S(t)", title = "Curvas de Sobrevivência Entre Nível de Independência", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "vertical",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank())


# Curvas entre Nível de Auto Controle

# Cria um objeto para acessar os dados
summary_km_fit_11 <- summary(km_fit_11)

# Extrai os dados necessários para plot
df_surv_km_fit_11 <- data.frame(tempo = summary_km_fit_11$time, sobrevivencia = summary_km_fit_11$surv, surv_lower = summary_km_fit_11$lower,
                            surv_upper = summary_km_fit_11$upper, grupo = summary_km_fit_11$strata) %>%

    # Substirui valores na colunas 'Grupo'
    mutate(grupo = case_when(grupo == "auto_controle_categorizado=Alta" ~ "Alta", grupo == "auto_controle_categorizado=Baixa" ~ "Baixa",
                            grupo == "auto_controle_categorizado=Média" ~ "Média", grupo == "auto_controle_categorizado=Muito alta" ~ "Muito Alta", TRUE ~ grupo))


# Gráfico
km_fit_11_plot <- ggplot(df_surv_km_fit_11, aes(x = tempo, fill = grupo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = grupo), size = 0.9) +

    # Paleta
    scale_color_brewer(name = "Nível de Auto Controle", palette = "Spectral") +

    # Títulos
    labs(x = "Tempo (meses)", y = "Sobrevivência S(t)", title = "Curvas de Sobrevivência Entre Níveis de Auto Controle", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "vertical",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank())

# Curvas entre Níveis de Ansiedade

# Cria um objeto para acessar os dados
summary_km_fit_12 <- summary(km_fit_12)

# Extrai os dados necessários para plot
df_surv_km_fit_12 <- data.frame(tempo = summary_km_fit_12$time, sobrevivencia = summary_km_fit_12$surv, surv_lower = summary_km_fit_12$lower,
                            surv_upper = summary_km_fit_12$upper, grupo = summary_km_fit_12$strata) %>%

    # Substirui valores na colunas 'Grupo'
    mutate(grupo = case_when(grupo == "ansiedade_categorizada=Alta" ~ "Alta", grupo == "ansiedade_categorizada=Baixa" ~ "Baixa",
                            grupo == "ansiedade_categorizada=Média" ~ "Média", grupo == "ansiedade_categorizada=Muito alta" ~ "Muito Alta", TRUE ~ grupo))

# Gráfico
km_fit_12_plot <- ggplot(df_surv_km_fit_12, aes(x = tempo, fill = grupo)) +

    # Curva de sobrevivência
    geom_step(aes(y = sobrevivencia, color = grupo), size = 0.9) +

    # Paleta
    scale_color_brewer(name = "Níveis de Ansiedade", palette = "Spectral") +

    # Títulos
    labs(x = "Tempo (meses)", y = "Sobrevivência S(t)", title = "Curvas de Sobrevivência Entre Níveis de Ansiedade", subtitle = "Estimador de Kaplan-Meier") +

    # Tema
    theme_minimal() +

    # Personalização
    theme(

        # Posição do título
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
        legend.position = c(0.99, 0.99),
        legend.justification = c("right", "top"),
        legend.direction = "vertical",
        legend.box = "vertical",

        # Fundo branco e borda da legenda
        legend.background = element_rect(fill = "white", color = "gray", linewidth = 0.5),
        legend.box.background = element_blank())

# Esquema subplots
(km_fit_9_plot + km_fit_10_plot) / (km_fit_11_plot + km_fit_12_plot)

## Regressões

### Covariáveis usadas
# Lista com os nomes das 12 covariáveis
covariaveis <- c('genero', 'idade_categorizada', 'meio_transporte', 'mercado', 'cargo', 'recrutamento', 'treinador', 'genero_supervisor', 'extroversao_categorizada', 'independencia_categorizada', 'auto_controle_categorizado', 'ansiedade_categorizada')
covariaveis <- covariaveis[1:3]

### Paramétricas

#### Exponencial
# Estimando as regressões

# Lista para armazenar os modelos
lista_modelos_exp <- list()
lista_variaveis_exp <- list()

# Contador de modelos
contador <- 1

# Loop para gerar todas as combinações possíveis
for (k in 1:length(covariaveis)) {

    # Todas as combinações de covariáveis
    combinacoes <- combn(covariaveis, k, simplify = FALSE)

    # Loop que aplica a combinação e estima a regressão paramétricas
    for (vars in combinacoes) {

        # Define a \"configuração\" do modelo
        formula_modelo <- as.formula(paste("surv_obj ~", paste(vars, collapse = " + ")))

        # Estima o modelo
        modelo <- flexsurvreg(formula_modelo, data = df_para_reg, dist = "exp")

        # Armazena na lista de estimação
        lista_modelos_exp[[contador]] <- modelo

        # Armazena na lista de variavies usadas
        lista_variaveis_exp[[contador]] <- paste(vars, collapse = ", ")

        # Renomeia o modelo
        names(lista_modelos_exp)[contador] <- paste0("modelo_", contador)

        # Contador de modeloa
        contador <- contador + 1
    }
}

# Transforma cada item da lista de variáveis usadas em um vetor de variáveis
lista_variaveis_exp <- lapply(lista_variaveis_exp, function(x) trimws(unlist(strsplit(x, ","))))

# Extraindo AIC e BIC

# Cria um data frame vazio para armazenar os resultados
df_aic_bic <- data.frame(
    Modelo_ID = character(),
    Variaveis = character(),
    AIC = numeric())

# Loop para preencher o data frame fazio
for (i in 1:length(lista_modelos_exp)) {

    # Define o modelo para acessar os dados
    modelo <- lista_modelos_exp[[i]]

    # Obtém o nome do objetvo flexsurvreg
    ID <- names(lista_modelos_exp[i])

    # Obtém as variáveis usadas na estimação
    variavies <- lista_variaveis_exp[[i]]
    nome_vari <- paste(paste(variavies, collapse = " + "))

    # Obtém AIC do modelo
    AIC <- modelo$AIC

    # Define uma nova linha
    nova_linha <- data.frame(Modelo_ID = ID, Variaveis = nome_vari, AIC = AIC)

    # Adicionar a linha no data frame
    df_aic_bic <- rbind(df_aic_bic, nova_linha)}

# Organiza pelo AIC (menor para o maior)
df_ordem_aic <- df_aic_bic %>% arrange(AIC); df_ordem_aic

#################################################
############### COLOCAR O BIC ###################
#################################################
############## FAZER O TRV DE: ##################
#### MELHOR MODELO AIC VS MELHOR MODELO BIC #####
#################################################

# Cria um data frame vazio para armazenar os resultados
df_TRV_exp <- data.frame(Comparacao = character(), Variaveis = character(), LR_stat = numeric(), p_value = numeric())

# Loop para preencher o data frame vazio
for (i in 1:(length(lista_modelos_exp))) {
    for (j in 1:(length(lista_modelos_exp))){

        # Obtém as variaveis usadas em cada modelo
        vars_i <- lista_variaveis_exp[[i]]
        vars_j <- lista_variaveis_exp[[j]]

        # Verifica se modelo i é aninhado em j e tem menos parâmetros
        if (all(vars_i %in% vars_j) && length(vars_i) < length(vars_j)) {
            modelo_1 <- lista_modelos_exp[[i]]
            modelo_2 <- lista_modelos_exp[[j]]

            # TRV - agora captura ambos os valores
            resultado_TRV <- TRV(modelo_1, modelo_2)

            # Obtém o nome do objeto flexsurvreg
            ID_1 <- names(lista_modelos_exp)[i]
            ID_2 <- names(lista_modelos_exp)[j]
            nome_TRV <- paste(ID_1, ID_2, sep = " vs ")

            # Obtém as variáveis usadas na estimação
            variaveis_1 <- lista_variaveis_exp[[i]]
            variaveis_2 <- lista_variaveis_exp[[j]]
            nome_vari <- paste(paste(variaveis_1, collapse = " + "), paste(variaveis_2, collapse = " + "), sep = " vs ")

            # Define uma nova linha com ambas as estatísticas
            nova_linha <- data.frame(Comparacao = nome_TRV, Variaveis = nome_vari, LR_stat = resultado_TRV["LR_stat"], p_value = resultado_TRV["p_value"])

            # Adicionar a linha no data frame
            df_TRV_exp <- bind_rows(df_TRV_exp, nova_linha) %>%

                # Retira a indexação
                `rownames<-`(NULL)}
        else {next}
    }
};

# Obtendo a decisao sobre o TRV
df_TRV_exp <- df_TRV_exp %>%

    # Decisão sobre o teste de hipótese (TRV)
    mutate(Decisao = ifelse(p_value <= 0.05, 'Rejeita-se H_0', 'Não se rejeita H_0'), Interpratação = ifelse(p_value <= 0.05, 'O modelo mais complexo possui um melhor ajuste', 'O modelo mais simples é suficiente')); df_TRV_exp

# Cria um data frame vazio para armazenar os resultados
df_surv_exp <- data.frame(Tempo = km_fit$time)

# Loop para preencher o data frame fazio
for (i in 1:length(lista_modelos_exp)) {

    # Obtém o nome do objetvo flexsurvreg
    ID <- names(lista_modelos_exp[i])

    # Define o modelo para acessar os dados
    modelo <- lista_modelos_exp[[i]]

    # Obtém o S(t) do modelo
    surv <- extrair_surv(modelo)

    # Define uma nova coluna
    nova_coluna <- data.frame(ID = surv)

    # Adicionar a coluna no data frame
    df_surv_exp <- cbind(df_surv_exp, nova_coluna)
}

# Gráfico
# ggplot(df_reg_exp, aes(x = Tempo)) +
#
    # Linhas de sobrevivência
#     geom_line(aes(y = S, color = Modelo)) +
#
    # Títulos
#     labs(x = \"Tempo (meses)\", y = \"Sobrevivência S(t)\", title = \"Curvas de Sobrevivência Paramétricas\", subtitle = \"Modelo Exponencial\") +

    # Tema
#     theme_minimal() +

    # Personalização
#     theme(

        # Posição do título
#         plot.title = element_text(hjust = 0.5, face = \"bold\"),
#         plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
#         legend.position = c(0.99, 0.99),
#         legend.justification = c(\"right\", \"top\"),
#         legend.direction = \"vertical\",
#         legend.box = \"vertical\",

        # Fundo branco e borda da legenda
#         legend.background = element_rect(fill = \"white\", color = \"gray\", linewidth = 0.5),
#         legend.box.background = element_blank())"

#### Weibull
# Estimando as regressões

# Lista para armazenar os modelos
lista_modelos_weib <- list()
lista_variaveis_weib <- list()

# Contador de modelos
contador <- 1

# Loop para gerar todas as combinações possíveis
for (k in 1:length(covariaveis)) {

    # Todas as combinações de covariáveis
    combinacoes <- combn(covariaveis, k, simplify = FALSE)

    # Loop que aplica a combinação e estima a regressão paramétricas
    for (vars in combinacoes) {

        # Define a \"configuração\" do modelo
        formula_modelo <- as.formula(paste("surv_obj ~", paste(vars, collapse = " + ")))

        # Estima o modelo
        modelo <- flexsurvreg(formula_modelo, data = df_para_reg, dist = "weibull")

        # Armazena na lista de estimação
        lista_modelos_weib[[contador]] <- modelo

        # Armazena na lista de variavies usadas
        lista_variaveis_weib[[contador]] <- paste(vars, collapse = ", ")

        # Renomeia o modelo
        names(lista_modelos_weib)[contador] <- paste0("modelo_", contador)

        # Contador de modeloa
        contador <- contador + 1
    }
}

# Transforma cada item da lista de variáveis usadas em um vetor de variáveis
lista_variaveis_weib <- lapply(lista_variaveis_weib, function(x) trimws(unlist(strsplit(x, ","))))

# Extraindo AIC e BIC

# Cria um data frame vazio para armazenar os resultados
df_aic_bic_wieb <- data.frame(
    Modelo_ID = character(),
    Variaveis = character(),
    AIC = numeric())

# Loop para preencher o data frame fazio
for (i in 1:length(lista_modelos_weib)) {

    # Define o modelo para acessar os dados
    modelo <- lista_modelos_weib[[i]]

    # Obtém o nome do objetvo flexsurvreg
    ID <- names(lista_modelos_weib[i])

    # Obtém as variáveis usadas na estimação
    variavies <- lista_variaveis[[i]]
    nome_vari <- paste(paste(variavies, collapse = " + "))

    # Obtém AIC do modelo
    AIC <- modelo$AIC

    # Define uma nova linha
    nova_linha <- data.frame(Modelo_ID = ID, Variaveis = nome_vari, AIC = AIC)

    # Adicionar a linha no data frame
    df_aic_bic_wieb <- rbind(df_aic_bic_wieb, nova_linha)}

# Organiza pelo AIC (menor para o maior)
df_ordem_aic_wieb <- df_aic_bic_wieb %>% arrange(AIC); df_ordem_aic_wieb

# Cria um data frame vazio para armazenar os resultados
df_TRV_weib <- data.frame(Comparacao = character(), Variaveis = character(), LR_stat = numeric(), p_value = numeric())

# Loop para preencher o data frame vazio
for (i in 1:(length(lista_modelos_weib))) {
    for (j in 1:(length(lista_modelos_weib))){

        # Obtém as variaveis usadas em cada modelo
        vars_i <- lista_variaveis_weib[[i]]
        vars_j <- lista_variaveis_weib[[j]]

        # Verifica se modelo i é aninhado em j e tem menos parâmetros
        if (all(vars_i %in% vars_j) && length(vars_i) < length(vars_j)) {
            modelo_1 <- lista_modelos_weib[[i]]
            modelo_2 <- lista_modelos_weib[[j]]

            # TRV - agora captura ambos os valores
            resultado_TRV <- TRV(modelo_1, modelo_2)

            # Obtém o nome do objeto flexsurvreg
            ID_1 <- names(lista_modelos_weib)[i]
            ID_2 <- names(lista_modelos_weib)[j]
            nome_TRV <- paste(ID_1, ID_2, sep = " vs ")

            # Obtém as variáveis usadas na estimação
            variaveis_1 <- lista_variaveis_weib[[i]]
            variaveis_2 <- lista_variaveis_weib[[j]]
            nome_vari <- paste(paste(variaveis_1, collapse = " + "), paste(variaveis_2, collapse = " + "), sep = " vs ")

            # Define uma nova linha com ambas as estatísticas
            nova_linha <- data.frame(Comparacao = nome_TRV, Variaveis = nome_vari, LR_stat = resultado_TRV["LR_stat"], p_value = resultado_TRV["p_value"])

            # Adicionar a linha no data frame
            df_TRV_weib <- bind_rows(df_TRV_weib, nova_linha) %>%

                # Retira a indexação
                `rownames<-`(NULL)}
        else {next}
    }
};

# Obtendo a decisao sobre o TRV
df_TRV_weib <- df_TRV_weib %>%

                # Decisão sobre o teste de hipótese (TRV)
                mutate(Decisao = ifelse(p_value <= 0.05, 'Rejeita-se H_0', 'Não se rejeita H_0'), Interpratação = ifelse(p_value <= 0.05, 'O modelo mais complexo possui um melhor ajuste', 'O modelo mais simples é suficiente')); df_TRV_exp

# Cria um data frame vazio para armazenar os resultados
df_surv_weib <- data.frame(Tempo = km_fit$time)

# Loop para preencher o data frame fazio
for (i in 1:length(lista_modelos_weib)) {

    # Obtém o nome do objetvo flexsurvreg
    ID <- names(lista_modelos_weib[i])

    # Define o modelo para acessar os dados
    modelo <- lista_modelos_weib[[i]]

    # Obtém o S(t) do modelo
    surv <- extrair_surv(modelo)

    # Define uma nova coluna
    nova_coluna <- data.frame(ID = surv)

    # Adicionar a coluna no data frame
    df_surv_weib <- cbind(df_surv_weib, nova_coluna)
}

# Gráfico
# ggplot(df_reg_exp, aes(x = Tempo)) +
#
    # Linhas de sobrevivência
#     geom_line(aes(y = S, color = Modelo)) +
#
    # Títulos
#     labs(x = \"Tempo (meses)\", y = \"Sobrevivência S(t)\", title = \"Curvas de Sobrevivência Paramétricas\", subtitle = \"Modelo Exponencial\") +

    # Tema
#     theme_minimal() +

    # Personalização
#     theme(

        # Posição do título
#         plot.title = element_text(hjust = 0.5, face = \"bold\"),
#         plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
#         legend.position = c(0.99, 0.99),
#         legend.justification = c(\"right\", \"top\"),
#         legend.direction = \"vertical\",
#         legend.box = \"vertical\",

        # Fundo branco e borda da legenda
#         legend.background = element_rect(fill = \"white\", color = \"gray\", linewidth = 0.5),
#         legend.box.background = element_blank())"

#### Gompertz

# Estimando as regressões

# Lista para armazenar os modelos
lista_modelos_gomp <- list()
lista_variaveis_gomp <- list()

# Contador de modelos
contador <- 1

# Loop para gerar todas as combinações possíveis
for (k in 1:length(covariaveis)) {

    # Todas as combinações de covariáveis
    combinacoes <- combn(covariaveis, k, simplify = FALSE)

    # Loop que aplica a combinação e estima a regressão paramétricas
    for (vars in combinacoes) {

        # Define a \"configuração\" do modelo
        formula_modelo <- as.formula(paste("surv_obj ~", paste(vars, collapse = " + ")))

        # Estima o modelo
        modelo <- flexsurvreg(formula_modelo, data = df_para_reg, dist = "gompertz")

        # Armazena na lista de estimação
        lista_modelos_gomp[[contador]] <- modelo

        # Armazena na lista de variavies usadas
        lista_variaveis_gomp[[contador]] <- paste(vars, collapse = ", ")

        # Renomeia o modelo
        names(lista_modelos_gomp)[contador] <- paste0("modelo_", contador)

        # Contador de modelos
        contador <- contador + 1
    }
}

# Transforma cada item da lista de variáveis usadas em um vetor de variáveis
lista_variaveis_gomp <- lapply(lista_variaveis_gomp, function(x) trimws(unlist(strsplit(x, ","))))

# Extraindo AIC e BIC

# Cria um data frame vazio para armazenar os resultados
df_aic_bic_gomp <- data.frame(
    Modelo_ID = character(),
    Variaveis = character(),
    AIC = numeric())

# Loop para preencher o data frame fazio
for (i in 1:length(lista_modelos_gomp)) {

    # Define o modelo para acessar os dados
    modelo <- lista_modelos_gomp[[i]]

    # Obtém o nome do objetvo flexsurvreg
    ID <- names(lista_modelos_gomp[i])

    # Obtém as variáveis usadas na estimação
    variavies <- lista_variaveis_gomp[[i]]
    nome_vari <- paste(paste(variavies, collapse = " + "))

    # Obtém AIC do modelo
    AIC <- modelo$AIC

    # Define uma nova linha
    nova_linha <- data.frame(Modelo_ID = ID, Variaveis = nome_vari, AIC = AIC)

    # Adicionar a linha no data frame
    df_aic_bic_gomp <- rbind(df_aic_bic_gomp, nova_linha)}

# Organiza pelo AIC (menor para o maior)
df_aic_bic_gomp <- df_aic_bic_gomp %>% arrange(AIC); df_aic_bic_gomp


# Cria um data frame vazio para armazenar os resultados
df_TRV_gomp <- data.frame(Comparacao = character(), Variaveis = character(), LR_stat = numeric(), p_value = numeric())

# Loop para preencher o data frame vazio
for (i in 1:(length(lista_modelos_gomp))) {
    for (j in 1:(length(lista_modelos_gomp))){

        # Obtém as variaveis usadas em cada modelo
        vars_i <- lista_variaveis_gomp[[i]]
        vars_j <- lista_variaveis_gomp[[j]]

        # Verifica se modelo i é aninhado em j e tem menos parâmetros
        if (all(vars_i %in% vars_j) && length(vars_i) < length(vars_j)) {
            modelo_1 <- lista_modelos_gomp[[i]]
            modelo_2 <- lista_modelos_gomp[[j]]

            # TRV - agora captura ambos os valores
            resultado_TRV <- TRV(modelo_1, modelo_2)

            # Obtém o nome do objeto flexsurvreg
            ID_1 <- names(lista_modelos_gomp)[i]
            ID_2 <- names(lista_modelos_gomp)[j]
            nome_TRV <- paste(ID_1, ID_2, sep = " vs ")

            # Obtém as variáveis usadas na estimação
            variaveis_1 <- lista_variaveis_gomp[[i]]
            variaveis_2 <- lista_variaveis_gomp[[j]]
            nome_vari <- paste(paste(variaveis_1, collapse = " + "), paste(variaveis_2, collapse = " + "), sep = " vs ")

            # Define uma nova linha com ambas as estatísticas
            nova_linha <- data.frame(Comparacao = nome_TRV, Variaveis = nome_vari, LR_stat = resultado_TRV["LR_stat"], p_value = resultado_TRV["p_value"])

            # Adicionar a linha no data frame
            df_TRV_gomp <- bind_rows(df_TRV_gomp, nova_linha) %>%

                # Retira a indexação
                `rownames<-`(NULL)}
        else {next}
    }
};

# Obtendo a decisao sobre o TRV
df_TRV_gomp <- df_TRV_gomp %>%

    # Decisão sobre o teste de hipótese (TRV)
    mutate(Decisao = ifelse(p_value <= 0.05, 'Rejeita-se H_0', 'Não se rejeita H_0'), Interpratação = ifelse(p_value <= 0.05, 'O modelo mais complexo possui um melhor ajuste', 'O modelo mais simples é suficiente')); df_TRV_gomp

# Cria um data frame vazio para armazenar os resultados
df_surv_gomp <- data.frame(Tempo = km_fit$time)

# Loop para preencher o data frame fazio
for (i in 1:length(lista_modelos_gomp)) {

    # Obtém o nome do objetvo flexsurvreg
    ID <- names(lista_modelos_gomp[i])

    # Define o modelo para acessar os dados
    modelo <- lista_modelos_gomp[[i]]

    # Obtém o S(t) do modelo
    surv <- extrair_surv(modelo)

    # Define uma nova coluna
    nova_coluna <- data.frame(ID = surv)

    # Adicionar a coluna no data frame
    df_surv_gomp <- cbind(df_surv_gomp, nova_coluna)
}

# Gráfico
# ggplot(df_reg_exp, aes(x = Tempo)) +
#
    # Linhas de sobrevivência
#     geom_line(aes(y = S, color = Modelo)) +
#
    # Títulos
#     labs(x = \"Tempo (meses)\", y = \"Sobrevivência S(t)\", title = \"Curvas de Sobrevivência Paramétricas\", subtitle = \"Modelo Exponencial\") +

    # Tema
#     theme_minimal() +

    # Personalização
#     theme(

        # Posição do título
#         plot.title = element_text(hjust = 0.5, face = \"bold\"),
#         plot.subtitle = element_text(hjust = 0.5),

        # Posição da legenda
#         legend.position = c(0.99, 0.99),
#         legend.justification = c(\"right\", \"top\"),
#         legend.direction = \"vertical\",
#         legend.box = \"vertical\",

        # Fundo branco e borda da legenda
#         legend.background = element_rect(fill = \"white\", color = \"gray\", linewidth = 0.5),
#         legend.box.background = element_blank())"

#### LogNormal

#### LogLogistica

#### Gamma

#### Gamma Generalizada

### Semi paramétricas