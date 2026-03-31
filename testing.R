library(tidyverse)

load("data/wolf_train.rda")
load("data/wolf_test.rda")

# usethis::use_r("breakpoints")
devtools::document()
devtools::load_all()

# create trainng data
data_training <- mvmt(data = wolf_train,
                      x = x,
                      y = y,
                      id = id,
                      time = timestamp,
                      crs = 3035,
                      training = TRUE,
                      behavior  = behavior)

# create training data
wolf_test <-  wolf_test |>
  distinct(id, timestamp, x, y, .keep_all = TRUE)

data_test <- mvmt(data = wolf_test |> filter(id %in% c("CZE01", "CZE15"
                                                       )),
                      x = x,
                      y = y,
                      id = id,
                      time = timestamp,
                      crs = 3035)

# nested souhrna tabulka (mvmt class); stage = raw
data_training
data_test

# sour jen pro jednotivého jedince
data_training$AUT01_seg1
data_test$CZE15


plot(data_test) #plot pro všechny jedince napříč datasetem
plot(data_test, id = "CZE01") # plot jen pro jednoho
plot(data_training, id = "AUT01") # v případě training data i vizualizace pohybových strategii

# vytvoř centroidy, interval řeší agregaci, daily či po hodinách (např. 1, 2, 12); stage = cnetroidy
centroids_training <- centroids(data = data_training,
                                interval = "daily")
centroids_test <- centroids(data = data_test,
                                interval = "daily")

centroids_training
centroids_test
centroids_test$AUT02

plot(centroids_training, id = "AUT01")
plot(centroids_test, id = "CZE01")

# vypočet nsd (type = 2D/3D), při 3D je potřeba z (elevation nebo ekvivalent); stage = NSD
nsd_training <- nsd(centroids_training, type = "2D")
nsd_test <- nsd(centroids_test, type = "2D")

nsd_training
nsd_test

# plotování NSD 3 varianty, trajectory (trajectory centroidů), nsd (NSD v čase), both (oboje)
plot(nsd_training, id = "AUT01", type = "both")
plot(nsd_training, id = "AUT01")
plot(nsd_test, id = "CZE01")
plot(nsd_test, id = "CZE15", type = "both")
plot(nsd_test, type = "nsd", id = "CZE07")


# v případě zvířat s velkým rangem NSD je možné použít plot_interactive pro nalezení vhodný bp range
plot_interactive(data = nsd_test, id = "CZE13")


# najití bp... v případě zvířete bez více strategii, stačí jen nevyplnit bp_range
animal_bp <- nsd_test |>
  breakpoints(id = "CZE13", plot = T,
              bp_range = list(c(27, 50), c(150, 210), c(230, 260)
                              ),
              step_size = 1,
              min_points = 10,
              gap = 1)

classify(training_data =  nsd_training, animal_bp, id = "CZE13",
         metrics = selected_metrics, bootstrap = "double", n_boot = 100) |> view()


animal_bp <- nsd_test |>
  breakpoints(id = "CZE15", plot = TRUE,
              bp_range = list(c(150, 220), c(220, 300)),
              step_size = 1,
              min_points = 10,
              gap = 1
              ) |>
  breakpoints(id = "CZE01")




# Metrics used for classification
selected_metrics <- c("slope", "r_squared", "rolling_var",
                      "volatility", "reversal_rate", "autocorrelation")

# ukáže metriky profilových strategii (bez bootstrpingu)
profiles(nsd_training, metrics = selected_metrics)

# klasifikace, bootsraping = single (training data)| | double (treining + test) | NULL
# pokud není id, tak se spustí všechny zvířata, pokud id = "CZE15", jen jedno zvíře,
# pokud id ("CZE01", "CZE15"), tak jen ty 2 zvířata

# doplnit tempreture jako argunment.. defaultně 0

classify(training_data =  nsd_training, animal_bp, id = "CZE01",
         metrics = selected_metrics, bootstrap = NULL, n_boot = 1000)

classify(training_data =  nsd_training, animal_bp, id = "CZE01",
         metrics = selected_metrics, bootstrap = "single", n_boot = 1000)

classify(training_data =  nsd_training, animal_bp, id = "CZE01",
         metrics = selected_metrics, bootstrap = "double", n_boot = 100)

classify(training_data =  nsd_training, animal_bp, id = c("CZE01", "CZE15"),
         metrics = selected_metrics, bootstrap = "double", n_boot = 100)

resluts <- classify(training_data =  nsd_training, animal_bp,
                    metrics = selected_metrics, bootstrap = "double", n_boot = 100)

# přiřazení strategie
final <- review(resluts)

# přiřazení výsledků k gps
gps_classified <- add_class(animal_bp, results = final)
