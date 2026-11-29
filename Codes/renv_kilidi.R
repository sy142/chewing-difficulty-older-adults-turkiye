paketler <- c("data.table", "survey", "tmle", "SuperLearner", "glmnet", "gam", "earth", "ranger", "xgboost", "grf", "EValue", "WeightedROC", "nnls", "arrow", "jsonlite", "digest",
              "flextable", "officer", "openxlsx", "rlang", "renv")
options(repos = c(CRAN = "https://cloud.r-project.org"))
kilit <- renv::lockfile_create(type = "custom", packages = paketler, project = getwd(), prompt = FALSE)
renv::lockfile_write(kilit, file = "renv.lock")
cat("renv.lock:", length(kilit$Packages), "paket (doğrudan kullanılanlar ve bağımlılıkları); R", kilit$R$Version, "\n")
