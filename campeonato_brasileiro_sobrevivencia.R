
library(dplyr)
library(survival)
library(readxl)

df_completo = read_excel("base_brasileiro_sobrevivencia.xlsx")

df_unico = df_completo |>
  group_by(time_referencia) |>
  filter(comeco == min(comeco)) |>
  ungroup()

df_comparacao = rbind( mutate(df_completo, grupo = 'completo') ,
                       mutate(df_unico, grupo = 'unico') )

KM_completo = survfit(data=df_completo, Surv(time=tempo, event=caiu) ~ 1, conf.int=F)
summary(KM_completo)
plot(KM_completo, conf.int = F, mark.time = T, xlab='Tempo', ylab='S(t)') # S(t)

KM_unico = survfit(data=df_unico, Surv(time=tempo, event=caiu) ~ 1, conf.int=F)
summary(KM_unico)
plot(KM_unico, conf.int = F, mark.time = T, xlab='Tempo', ylab='S(t)') # S(t)

KM_comparacao = survfit(data=df_comparacao, Surv(time=tempo, event=caiu) ~ grupo, conf.int=F)
summary(KM_comparacao)
plot(KM_comparacao, conf.int = F, mark.time = T, xlab='Tempo', ylab='S(t)',
     lty = 1:2, col = 1:2)
legend("topright", legend = c('completo', 'único'),
       lty = 1:2, col = 1:2, bty = 'n')


# Gráficos bonitos ----

# Determinar limites dos eixos
max_tempo <- max(df_comparacao$tempo, na.rm = TRUE)
x_breaks <- seq(0, ceiling(max_tempo/2)*2, by = 2)  # Intervalos de 2
y_breaks <- seq(0, 1, by = 0.25)                   # Intervalos de 0.25



## comaparaco ----

# png("km_comparacao.png",         # Nome do arquivo
#     width = 2000, height = 1600,         # Dimensões em pixels
#     res = 300,                           # Resolução (DPI)
#     pointsize = 12)  

# Criar o gráfico
plot(KM_comparacao, conf.int = F, mark.time = T, 
     xlab='Tempo', ylab='S(t)', main = "Curvas de Kaplan-Meier",
     xaxt = 'n',  # Desativa eixo X padrão
     yaxt = 'n',  # Desativa eixo Y padrão
     lty = 1:2, col = 1:2)

# Adicionar eixos personalizados
axis(1, at = x_breaks, labels = x_breaks)  # Eixo X com intervalos de 2
axis(2, at = y_breaks, labels = y_breaks)  # Eixo Y com intervalos de 0.25

# Adicionar grades
abline(h = y_breaks, col = "gray", lty = "dotted")  # Grades horizontais
abline(v = x_breaks, col = "gray", lty = "dotted")  # Grades verticais

legend("topright", legend = c('completo', 'único'),
       lty = 1:2, col = 1:2, bty = 'n')

#dev.off()



## apenas completo ----

# png("km_completo.png",         # Nome do arquivo
#     width = 2000, height = 1600,         # Dimensões em pixels
#     res = 300,                           # Resolução (DPI)
#     pointsize = 12)  

# Criar o gráfico
plot(KM_completo, conf.int = F, mark.time = T, 
     xlab='Tempo', ylab='S(t)', main = "Curva de Kaplan-Meier - Completo",
     xaxt = 'n',  # Desativa eixo X padrão
     yaxt = 'n')

# Adicionar eixos personalizados
axis(1, at = x_breaks, labels = x_breaks)  # Eixo X com intervalos de 2
axis(2, at = y_breaks, labels = y_breaks)  # Eixo Y com intervalos de 0.25

# Adicionar grades
abline(h = y_breaks, col = "gray", lty = "dotted")  # Grades horizontais
abline(v = x_breaks, col = "gray", lty = "dotted")  # Grades verticais

legend("topright", legend = 'completo',
       lty = 1, col = 1, bty = 'n')

#dev.off()



# testes de comparacao de curvas ----

# Rho=0: logRank
res = survdiff(data=df_comparacao, Surv(time=tempo, event=caiu) ~ grupo, rho = 0); res
# Razão de risco
rr = (res$obs[1]*res$exp[2]) / (res$obs[2]*res$exp[1]); rr # o G1 é rr vezes o G2
rr^(-1) # o G2 é rr^(-1) vezes o G1

# Rho=1: similar ao Wilcoxon
res = survdiff(data=df_comparacao, Surv(time=tempo, event=caiu) ~ grupo, rho = 1); res
# Razão de risco
rr = (res$obs[1]*res$exp[2]) / (res$obs[2]*res$exp[1]); rr # o G1 é rr vezes o G2
rr^(-1) # o G2 é rr^(-1) vezes o G1

