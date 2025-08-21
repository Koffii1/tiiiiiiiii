# Vector dates (26 week)
dates <- seq(as.Date("2024-12-01"), by= "week", length.out= 26)

# Function to simulate action price 
simulate_price <- function(start_price, nb_weeks, rendement_moyen, volatility) {
  rendement <- rnorm(nb_weeks, mean = rendement_moyen, sd = volatility)
  price <- start_price * cumprod(1 + rendement)
  return(price)
}

#Price simulation
set.seed(42)
price_df<- data.frame(
  Date= dates,
  NSIA     = simulate_price(9000, 26, 0.008, 0.022),
  SODECI   = simulate_price(5500, 26, 0.009, 0.030),
  BOA_CI   = simulate_price(4500, 26, 0.007, 0.018),
  SIB      = simulate_price(4000, 26, 0.004, 0.025),
  PALM_CI  = simulate_price(2800, 26, 0.002, 0.035)
)

head(price_df) 
print(price_df)

# Function to calculate the rendements 

calculate_rendement <- function(price) {
  rendement <- (price - lag(price)) / lag(price)
  return(rendement)
}

# Apply the function to all column except dates 
rendements_df <- price_df %>%
  mutate(across(-Date, calculate_rendement))

head(rendements_df)
print(rendements_df)

# Graph for rendement 
rendements_long<- rendements_df %>% 
  pivot_longer(cols = -Date, names_to= "Action" , values_to= "Rendement")

#histogram 
ggplot (rendements_long, aes(x= Rendement))+ 
  geom_histogram(bins = 20, fill= "steelblue", color = "red")+
  facet_wrap(~Action, scales= "free") + 
  theme_minimal() + 
  labs(title = "Histogrammes des rendements hebdomadaires")

stats_rendement <- rendements_long %>% 
  group_by(Action) %>% 
  summarise(
    Moyenne = mean(Rendement, na.rm = TRUE),
    Mediane = median(Rendement, na.rm = TRUE),
    Ecart_type = sd(Rendement, na.rm = TRUE)
  )

print(stats_rendement)

shapiro.test(rendements_df$SODECI)
shapiro.test(rendements_df$BOA_CI)

t.test(rendements_df$SODECI, rendements_df$NSIA, paired = TRUE)

# t.test 
Actions -> names(rendements_sans_na)[-1]
comparaisons <- combn(actions, 2, simplify = FALSE)

resultats_t <- lapply(comparaisons, function(paire) {
  test <- t.test(rendements_sans_na[[paire[1]]], rendements_sans_na[[paire[2]]])
  data.frame(
    Action1 = paire[1],
    Action2 = paire[2],
    p_value = test$p.value,
    Moyenne1 = mean(rendements_sans_na[[paire[1]]]),
    Moyenne2 = mean(rendements_sans_na[[paire[2]]])
  )
})

resultats_df <- do.call(rbind, resultats_t)
resultats_df %>%
  mutate(Significatif = ifelse(p_value < 0.05, "Oui", "Non"))
