

              

bdata <- list(knn_tune =knn_tune, rf_tune = rf_tune, svm_tune= svm_tune, ridge_tune= ridge_tune, lasso_tune = lasso_tune, lm_val_fit= lm_val_fit,
              xgb_tune_fit = xgb_tune_fit, mars_tune_fit = mars_tune_fit, nnr_tune = nnr_tune, enet_tune = enet_tune, cart_tune = cart_tune, gbm_tune_fit = gbm_tune_fit)
save(bdata, file = "datas/bdata.RData")





rdata <- list(knn_tune =knn_tune, rf_tune = rf_tune, svm_tune= svm_tune, ridge_tune= ridge_tune, lasso_tune = lasso_tune, lm_val_fit= lm_val_fit,
              xgb_tune_fit = xgb_tune_fit, mars_tune_fit = mars_tune_fit, nnr_tune = nnr_tune, enet_tune = enet_tune, cart_tune = cart_tune, gbm_tune_fit = gbm_tune_fit)
save(rdata, file = "datas/rdata.RData")
