build_sem_model = function(waves = 1:3,
                           vac_items = paste0("vac_", 1:10),
                           thr_items = paste0("thr_covid_", 1:3),
                           intent_items = paste0("vac_covid_", 1:2)) {
  
  # Measurement blocks per wave
  meas_blocks = purrr::map_chr(waves, function(w) {
    vac_line   = paste(vac_items,   "_w", w, collapse = " + ", sep = "")
    thr_line   = paste(thr_items,   "_w", w, collapse = " + ", sep = "")
    intent_line= paste(intent_items,"_w", w, collapse = " + ", sep = "")
    
    paste0(
      "# Wave ", w, " measurement\n",
      "covid_threat_w", w, " =~ ", thr_line, "\n",
      "covid_intent_w", w, " =~ ", intent_line, "\n"
    )
  }) %>% paste(collapse = "\n")
  
  # Growth model (no trailing '+')
  growth_block = paste0(
    "\n# Latent growth for intention\n",
    "i =~ ", paste0("1*covid_intent_w", waves, collapse = " + "), "\n",
    "s =~ ", paste0((waves - min(waves)), "*covid_intent_w", waves, collapse = " + "), "\n",
    "\n# Regressions\n",
    "i ~ covid_threat_w1 +  party_num\n",
    "s ~ covid_threat_w1 +  party_num\n",
    # Free latent means
    'i ~ 1\n',
    's ~ 1'
    
  )
  
  paste(meas_blocks, growth_block)
}