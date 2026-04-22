
library(car)
library(DHARMa)
library(MASS)
library(ggplot2)
library(glmmTMB)
library(multcomp)
library(lmtest)
library(dplyr)
library(emmeans)
library(writexl)



#### PERGUNTA 1: Efeito do lábio superior na perda de pólen pelo vento ####

modelo <- glmmTMB(total ~ treatments*time + (1|flower), family = nbinom1(link="log"), data = Pollenlostcompleto) 

simulationOutput <- simulateResiduals(fittedModel = modelo, plot = TRUE)

par(mfrow = c(1, 1))
testDispersion(modelo)

Anova(modelo, type = "III")

emm <- emmeans(modelo, pairwise ~ time*treatments, adjust = "tukey")
emm
multcomp::cld(emm, alpha = 0.05, Letters = LETTERS)



## valores preditos pelo modelo

valores_preditos1 <- predict(modelo, type = "response")

df_previsoes <- data.frame((Pollenlostcompleto),
  Previsoes = valores_preditos1)

write_xlsx(df_previsoes, path = "preditos_mod1.xlsx")




### calcular as m?dias marginais para a intera??o X1 * X2???

### como calcular o tamanho do efeito a partir do modelo predito, usando m?dias marginais??? ###




#### PERGUNTA 2: Efeito do lábio superior na perda de pólen pelas visitas ####


modeloV <- glmmTMB(total ~ time + (1|flower), family = nbinom1(link = "log"), data = PollenlostVisits) 

simulationOutput <- simulateResiduals(fittedModel = modeloV, plot = TRUE)

par(mfrow = c(1, 1))
testDispersion(modeloV)

summary(modeloV)
Anova(modeloV, type = "III")

emm <- emmeans(modeloV, pairwise ~ time, adjust = "tukey")
emm
multcomp::cld(emm, alpha = 0.05, Letters = LETTERS)




## valores preditos pelo modelo

valores_preditos2 <- predict(modeloV, type = "response")

df_previsoes2 <- data.frame((PollenlostVisits_completo),
                           Previsoes = valores_preditos2)

write_xlsx(df_previsoes2, path = "preditos_mod2.xlsx")







### Gr?fico experimento

dados_resumo <- preditos_mod1 %>%
  group_by(time, treatments) %>%
  summarize(Media = mean(previsoes),
            DesvioPadrao = sd(previsoes))

p <- ggplot() +
  geom_violin(data = preditos_mod1, aes(y = previsoes, x = treatments, fill = time), position = position_dodge(width = 1)) +
  geom_point(data = preditos_mod1, aes(y = previsoes, x = treatments, fill = time), position = position_jitterdodge(dodge.width = 1, jitter.height = 0.001, jitter.width = 0.1), color = "black", alpha = 0.4)+
  geom_point(data = dados_resumo, aes(y = Media, x = treatments, fill = time),color = "black", position = position_dodge(width = 1), size = 2) +
  geom_errorbar(data = dados_resumo, aes(x = treatments, ymin = Media - DesvioPadrao, ymax = Media + DesvioPadrao, fill = time),color = "black",position = position_dodge(width = 1), width = 0.2, size = 1) +
  labs(x = "Treatments", y = "Number of pollen grains") +
  ggtitle("A")+
  scale_fill_manual(values=c("#d8f79a","#b695c0"))+
  theme_classic()

p



## Gr?fico visitas

dados_resumo2 <- PollenlostVisits_completo %>%
  group_by(time, treatments) %>%
  summarize(Media = mean(total),
            DesvioPadrao = sd(total))

p2 <- ggplot() +
  geom_violin(data = PollenlostVisits_completo, aes(y = total, x = treatments, fill = time), position = position_dodge(width = 1)) +
  geom_point(data = PollenlostVisits_completo, aes(y = total, x = treatments, fill = time), position = position_jitterdodge(dodge.width = 1, jitter.height = 0.001, jitter.width = 0.1), color = "black", alpha = 0.4)+
  geom_point(data = dados_resumo2, aes(y = Media, x = treatments, fill = time),color = "black", position = position_dodge(width = 1), size = 2) +
  geom_errorbar(data = dados_resumo2, aes(x = treatments, ymin = Media - DesvioPadrao, ymax = Media + DesvioPadrao, fill = time),color = "black",position = position_dodge(width = 1), width = 0.2, size = 1) +
  labs(x = "Treatments", y = "Number of pollen grains") +
  ggtitle("A")+
  scale_fill_manual(values=c("#eeeae1","#d8f79a","#b695c0"))+
  theme_classic()

p2



### Densidade do vento ###

library(ggplot2)
library(hrbrthemes)
library(dplyr)
library(tidyr)
library(viridis)


cores <- c("#b695c0","#eeeae1","#d8f79a")

p3 <- ggplot(data=vento, aes(x=vento, group=dias, fill=dias)) +
  geom_density(adjust=1.5, alpha=0.8) +
  scale_fill_manual(values = cores) +
  theme_ipsum()
p3






