#install.packages("gstat")
#install.packages("sp")
#install.packages("writexl")

library(gstat)
library(sp)
library(writexl)

dados <- read.csv(
  "C:\\Users\\monal\\Desktop\\GEOSTAT\\dados_msavi.csv", # usar o caminho absoluto (pegar no explorador de arquivos)
  header = TRUE,
  sep = ";"
)

head(dados)

coordinates(dados) <- ~x+y #Alterar os nomes x e y de acordo com o nome de cada coluna no arquivo excel/csv

parametros_modelo <- data.frame(
  cutoff = 3000,
  width = 499,
  psill = 0.0018,
  model = "Sph", # Sph, Gau ou Exp
  range = 1000, # Caso seja comparado ou utilizado modelos do geoeas, usar aqui o range/3 se exponencial, range/raiz(3) se gaussiano ou range se esférico
  nugget = 0.0013
)

variograma <- variogram(
  z ~ 1, # quando não existe tendência
  dados,
  cutoff = parametros_modelo$cutoff,
  width = parametros_modelo$width
)

modelo <- vgm(
  psill = parametros_modelo$psill,
  model = parametros_modelo$model,
  range = parametros_modelo$range,
  nugget = parametros_modelo$nugget
)

plot(
  variograma,
  model = modelo,
  main = "Semivariograma",
  xlab = "Distância",
  ylab = "Semivariância"
)

resultado <- krige.cv(
  z ~ 1,
  locations = dados,
  model = modelo,
  nfold = nrow(dados)
)

View(as.data.frame(resultado))

Media_Z <- mean(resultado$zscore, na.rm = TRUE)

DP_Z <- sd(resultado$zscore, na.rm = TRUE)

zscore <- data.frame(
  Media_Z = Media_Z,
  DP_Z = DP_Z
)

print(zscore)

# ============================================================
# 9. EXPORTAÇÃO DOS RESULTADOS PARA EXCEL
# ============================================================

# Organizar resultados da validação cruzada
resultado_df <- as.data.frame(resultado)

# Organizar indicadores Z-score
zscore <- data.frame(
  Media_Z = Media_Z,
  DP_Z = DP_Z
)

# Exportar para Excel
write_xlsx(
  list(
    Dados_Validacao = as.data.frame(resultado),
    Indicadores_Zscore = zscore,
    Parametros_Modelo = parametros_modelo
  ),
  "C:/Users/monal/Desktop/GEOSTAT/resultados_usos_eric.xlsx" # usar o caminho absoluto (pegar no explorador de arquivos)
)

print("Arquivo Excel exportado com sucesso!")

