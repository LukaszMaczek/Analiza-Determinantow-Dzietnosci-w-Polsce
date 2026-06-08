library(readxl)
library(plm)
library(psych)
library(dplyr)
library(ggplot2)
library(lmtest)
library(sandwich)
library(tseries)
library(nortest)


dane=read_excel("Duliński_Maczek_projekt.xlsx", sheet = "Wszystko")

dane_panel = pdata.frame(dane,
                         index = c("województwo", "rok"),
                         row.names = T)

#Analiza zmiennych
describe(dane_panel)

#Współczynnik zmienności
apply(dane[,3:12], 2, function(x) sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE))
#wyrzucamy z modelu zmienną "wsp_feminizacji" (zbyt mała zmienność)

dane = dane[,!names(dane) %in% "wsp_feminizacji"]

dane_panel = pdata.frame(dane,
                         index = c("województwo", "rok"),
                         row.names = T)


#Analiza zależności między zmiennymi
cor(dane[ , !names(dane) %in% c("dzietnosc", "województwo", "rok")], 
    use = "pairwise.complete.obs")


#Model regresji łącznej
model_OLS = plm(dzietnosc ~ wsk_urbanizacji + przychodnie + wynagrodzenia + polozne + przedszkola +
                 sr_cena_m2 + rozwody + pkb + st_bezrobocia,
               data = dane_panel,
               model = "pooling") 
summary(model_OLS)
  
#Model z efektami ustalonymi jednokierunkowy
model_FE_oneway = plm(dzietnosc ~ wsk_urbanizacji + przychodnie + wynagrodzenia + polozne + przedszkola +
                  sr_cena_m2 + rozwody + pkb + st_bezrobocia,
                data = dane_panel,
                model="within",
                effect = "individual")
summary(model_FE_oneway)

#Model z efektami ustalonymi dwukierunkowy
model_FE_twoway = plm(dzietnosc ~ wsk_urbanizacji + przychodnie + wynagrodzenia + polozne + przedszkola +
                        sr_cena_m2 + rozwody + pkb + st_bezrobocia,
                      data = dane_panel,
                      model="within",
                      effect = "twoways")
summary(model_FE_twoway)

#Model z efektami losowymi jednokierunkowy
model_RE_oneway = plm(dzietnosc ~ wsk_urbanizacji + przychodnie + wynagrodzenia + polozne + przedszkola +
                 sr_cena_m2 + rozwody + pkb + st_bezrobocia,
               data = dane_panel,
               model="random",
               effect = "individual")
summary(model_RE_oneway)

#Model z efektami losowymi dwukierunkowy
model_RE_twoway = plm(dzietnosc ~ wsk_urbanizacji + przychodnie + wynagrodzenia + polozne + przedszkola +
                        sr_cena_m2 + rozwody + pkb + st_bezrobocia,
                      data = dane_panel,
                      model="random",
                      effect = "twoways")
summary(model_RE_twoway)


#TESTY (wybór najlepszego modelu)

#1 FE jednok. vs OLS
pFtest(model_FE_oneway, model_OLS) #odrzucamy H0 -> lepszy FE jednok.

#2 FE dwuk. vs OLS
pFtest(model_FE_twoway, model_OLS) #odrzucamy H0 -> lepszy FE dwuk.

#3 FE dwuk. vs jednok.
pFtest(model_FE_twoway, model_FE_oneway) #odrzucamy H0 -> lepszy FE dwuk.

# RE jednok. vs FE jednok.
#Test Hausmana
phtest(model_FE_oneway, model_RE_oneway) #odrzucamy H0 -> lepszy FE jednok.

# RE dwuk. vs FE dwuk.
phtest(model_FE_twoway, model_RE_twoway) #odrzucamy H0 -> lepszy FE dwuk.

#NAJLEPSZY MODEL -> FE dwukierunkowy
summary(model_FE_twoway)

model_FE_twoway_final = plm(dzietnosc ~ wsk_urbanizacji + polozne + przedszkola +
                        sr_cena_m2 + st_bezrobocia,
                      data = dane_panel,
                      model="within",
                      effect = "twoways")
summary(model_FE_twoway_final)

#Badanie autokorelacji
dane_panel$res = residuals(model_FE_twoway_final)
dane_panel$res1 = lag(dane_panel$res) # nie działa
dane_panel[which(dane_panel$rok == 2010), "res1"] = NA

#Autokorelacja I rzędu
summary(lm(res~ -1 + res1, data=dane_panel)) #reszty opóźnione o 1 są istotnie związane z resztami
#wynika z tego, że występuje autokorelacja pierwszego rzędu
pwartest(model_FE_twoway_final)

#Test Breuscha-Godfrey'a
pbgtest(model_FE_twoway_final, order=1) #występuje autokorelacja I rzędu
pbgtest(model_FE_twoway_final, order=2) # autokorelacja do rzędu II
pbgtest(model_FE_twoway_final, order=3) # autokorelacja do rzędu III



# przekształcanie zmiennych (logarytm z zmiennej zależnej)
model_FE_twoway_final = plm(log(dzietnosc) ~ wsk_urbanizacji + polozne + przedszkola +
                              sr_cena_m2 + st_bezrobocia,
                            data = dane_panel,
                            model="within",
                            effect = "twoways")
summary(model_FE_twoway_final) #zlogarytmizowanie zmiennej zależnej nieco poprawiło wyniki modelu (większe R^2)

#Test Breuscha-Godfrey'a dla przekształconego y
pbgtest(model_FE_twoway_final, order=1) #autokorelacja I rzędu
pbgtest(model_FE_twoway_final, order=2) # autokorelacja do rzędu II
pbgtest(model_FE_twoway_final, order=3) # autokorelacja do rzędu III
#autokorelacja nadal występuje, jednak p-value w teście Breuscha-Godfrey'a jest trochę mniejsze



#Przekształcanie x
model_FE_twoway_final = plm(log(dzietnosc) ~ wsk_urbanizacji + I(polozne^2) + I(przedszkola^2) +
                              sr_cena_m2 + st_bezrobocia,
                            data = dane_panel,
                            model="within",
                            effect = "twoways")
summary(model_FE_twoway_final) #gorsze wyniki dla takiego modelu
pbgtest(model_FE_twoway_final, order=1) #autokorelacja I rzędu
pbgtest(model_FE_twoway_final, order=2) # autokorelacja do rzędu II
pbgtest(model_FE_twoway_final, order=3) # autokorelacja do rzędu III


model_FE_twoway_final = plm(log(dzietnosc) ~ wsk_urbanizacji + log(polozne) + log(przedszkola) +
                              sr_cena_m2 + log(st_bezrobocia),
                            data = dane_panel,
                            model="within",
                            effect = "twoways")
summary(model_FE_twoway_final) #gorsze R^2
pbgtest(model_FE_twoway_final, order=1) #autokorelacja I rzędu
pbgtest(model_FE_twoway_final, order=2) # autokorelacja do rzędu II
pbgtest(model_FE_twoway_final, order=3) # autokorelacja do rzędu III

acf(dane_panel$res, plot = T, main = "Wykres autokorelacji")



#Nie udało się usunąć autokorelacji, jednak najlepsze wyniki uzyskano dla modelu:
model_FE_twoway_final = plm(log(dzietnosc) ~ wsk_urbanizacji + polozne + przedszkola +
                              sr_cena_m2 + st_bezrobocia,
                            data = dane_panel,
                            model="within",
                            effect = "twoways")
summary(model_FE_twoway_final)
dane_panel$res = residuals(model_FE_twoway_final)
dane_panel$res1 = lag(dane_panel$res) # nie działa
dane_panel[which(dane_panel$rok == 2010), "res1"] = NA


#Z uwagi na wystapienie autokorelacji, dalsza analiza heteroskedastyczności i normalności nie ma sensu



#Ostateczna ocena modelu
#finalny model
model_FE_twoway_final = plm(log(dzietnosc) ~ wsk_urbanizacji + polozne + przedszkola +
                              sr_cena_m2 + st_bezrobocia,
                            data = dane_panel,
                            model="within",
                            effect = "twoways")
summary(model_FE_twoway_final)

#Model zwykły
#efekty indywidualne
fe_eff <- fixef(model_FE_twoway_final, effect = "individual")
fe_vec <- as.numeric(fe_eff)

barplot(fe_vec, las=2, col="skyblue", main="Efekty indywidualne województw",
        names.arg = 1:16,
        xlab = "województwa",
        ylab = "efekt indywidualny")

nazwy_wojewodztw = data.frame(Województwo = c("Dolnośląskie", "Kujawsko-Pomorskie", "Lubelskie", "Lubuskie",
                                              "Łódzkie", "Małopolskie", "Mazowieckie", "Opolskie",
                                              "Podkarpackie", "Podlaskie", "Pomorskie", "Śląskie",
                                              "Świętokrzyskie", "Warmińsko-Mazurskie", "Wielkopolskie",
                                              "Zachodniopomorskie"))
nazwy_wojewodztw

#efekty czasowe
time_eff <- fixef(model_FE_twoway_final, effect = "time")
plot(as.numeric(names(time_eff)), time_eff, type="b", main="Efekty czasowe (lata)",
     xlab = "lata",
     ylab = "efekt czasowy")


#=================
#MODEL DYNAMICZNY
#=================

#dzietność z przeszłości
dane_panel$dzietnosc1 = lag(dane_panel$dzietnosc)
dane_panel[which(dane_panel$rok == 2010), "dzietnosc1"] = NA


model_dyn_OLS = plm(dzietnosc ~ dzietnosc1 + wsk_urbanizacji + 
                  przychodnie + polozne + przedszkola +
                  sr_cena_m2 + rozwody + st_bezrobocia + 
                  wynagrodzenia + pkb,
                data = dane_panel,
                model = "pooling")
summary(model_dyn_OLS)

model_dyn_FE1 = plm(dzietnosc ~ dzietnosc1 + wsk_urbanizacji + 
                      przychodnie + polozne + przedszkola +
                      sr_cena_m2 + rozwody + st_bezrobocia + 
                      wynagrodzenia + pkb,
                    data = dane_panel,
                    model = "within",
                    effect = "individual")
summary(model_dyn_FE1)

model_dyn_FE2 = plm(dzietnosc ~ dzietnosc1 + wsk_urbanizacji + 
                      przychodnie + polozne + przedszkola +
                      sr_cena_m2 + rozwody + st_bezrobocia + 
                      wynagrodzenia + pkb,
                    data = dane_panel,
                    model = "within",
                    effect = "twoways")
summary(model_dyn_FE2)

model_dyn_RE1 = plm(dzietnosc ~ dzietnosc1 + wsk_urbanizacji + 
                      przychodnie + polozne + przedszkola +
                      sr_cena_m2 + rozwody + st_bezrobocia + 
                      wynagrodzenia + pkb,
                    data = dane_panel,
                    model = "random",
                    effect = "individual")
summary(model_dyn_RE1)

model_dyn_RE2 = plm(dzietnosc ~ dzietnosc1 + wsk_urbanizacji + 
                      przychodnie + polozne + przedszkola +
                      sr_cena_m2 + rozwody + st_bezrobocia + 
                      wynagrodzenia + pkb,
                    data = dane_panel,
                    model = "random",
                    effect = "twoways")
summary(model_dyn_RE2)

#TESTY (wybór najlepszego modelu)

#1 FE jednok. vs OLS
pFtest(model_dyn_FE1, model_dyn_OLS) #odrzucamy H0 -> lepszy FE jednok.

#2 FE dwuk. vs OLS
pFtest(model_dyn_FE2, model_OLS) #odrzucamy H0 -> lepszy FE dwuk.

#3 FE dwuk. vs jednok.
pFtest(model_dyn_FE2, model_dyn_FE1) #odrzucamy H0 -> lepszy FE dwuk.

# RE jednok. vs FE jednok.
#Test Hausmana
phtest(model_dyn_FE1, model_dyn_RE1) #odrzucamy H0 -> lepszy FE jednok.

# RE dwuk. vs FE dwuk.
phtest(model_dyn_FE2, model_dyn_RE2) #odrzucamy H0 -> lepszy FE dwuk.

#Najlepszy model Dynamiczny FE dwukierunkowy
model_dyn_FE2 = plm(dzietnosc ~ dzietnosc1 + wsk_urbanizacji + 
                      przychodnie + polozne + przedszkola +
                      sr_cena_m2 + rozwody + st_bezrobocia + 
                      wynagrodzenia + pkb,
                    data = dane_panel,
                    model = "within",
                    effect = "twoways")
summary(model_dyn_FE2)

#finalny (Konieczne przyjęcie współczynnika istotności alfa = 0.1)
model_dyn_finalny = plm(dzietnosc ~ dzietnosc1 + wsk_urbanizacji + przedszkola,
                    data = dane_panel,
                    model = "within",
                    effect = "twoways")
summary(model_dyn_finalny)


#Badanie autokorelacji
pwartest(model_dyn_finalny) #brak autokorelacji I rzędu

#Test Breuscha-Godfrey'a
pbgtest(model_dyn_finalny, order=1) #brak autokorelacji I rzędu
pbgtest(model_dyn_finalny, order=2) #brak autokorelacji II rzędu
pbgtest(model_dyn_finalny, order=3) #brak autokorelacji III rzędu


#heteroskedastyczność

#Test Breuscha-Pagana
plmtest(model_dyn_finalny, type = "bp") #nie odrzucamy H0 -> brak heteroskedastyczności

#Test White'a
bptest(model_dyn_finalny, studentize = FALSE) #nie odrzucamy H0 -> brak heteroskedastyczności


dyn_res = residuals(model_dyn_finalny)
#Testowanie normalności rozkładu reszt
shapiro.test(dyn_res) #odrzucamy H0, więc reszty nie mają rozkładu normalnego

#test jarque-bera
jarque.bera.test(dyn_res) #odrzucamy H0, reszty nie mają rozkładu normalnego


#Model Dynamiczny
#efekty indywidualne
fe_eff_dyn <- fixef(model_dyn_finalny, effect = "individual")
fe_vec_dyn <- as.numeric(fe_eff_dyn)

barplot(fe_vec_dyn, las=2, col="skyblue", main="Efekty indywidualne województw",
        names.arg = 1:16,
        xlab = "województwa",
        ylab = "efekt indywidualny")

nazwy_wojewodztw

#efekty czasowe
time_eff_dyn <- fixef(model_dyn_finalny, effect = "time")
plot(as.numeric(names(time_eff_dyn)), time_eff_dyn, type="b", main="Efekty czasowe (lata)",
     xlab = "lata",
     ylab = "efekt czasowy")
