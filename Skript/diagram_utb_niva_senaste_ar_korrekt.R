diag_utbniva_senaste <- function(region_vekt = "20",
                                 output_mapp = "G:/skript/jon/Slask/",
                                 spara_figur = TRUE,
                                 valda_farger = rddiagram::diagramfarger("kon"),
                                 returnera_data = TRUE) {
  
  ## =================================================================================================================
  # Skapar ett liggande stapeldiagram över utbildningsnivå (25-64 år) per kön för senaste tillgängliga år.
  # Fungerar för län, kommun och riket. Om flera regioner skickas in skapas ett diagram per region.
  # =================================================================================================================
  
  # Ordning på utbildningsnivåerna i diagrammet (lägst nivå först)
  niva_ordning <- c("förgymnasial utbildning kortare än 9 år",
                    "förgymnasial utbildning, 9 (10) år",
                    "gymnasial utbildning, högst 2 år",
                    "gymnasial utbildning, 3 år",
                    "eftergymnasial utbildning, mindre än 3 år",
                    "eftergymnasial utbildning, 3 år eller mer")
  
  diagram_capt <- "Källa: SCB:s öppna statistikdatabas\nBearbetning: Samhällsanalys, Region Dalarna"
  
  # =============================================== API-uttag ===============================================
  
  # Befolkning 16-74 år efter region, utbildningsnivå, ålder och kön. År 1985-2025
  # Källa: https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__UF__UF0506__UF0506B/Utbildning/
  
  utbildning_df <- pxweb2r::pxweb2_get_data(
    table = "TAB3981",
    query = list(
      Region = region_vekt,
      Alder = as.character(25:64),
      UtbildningsNiva = c("1", "2", "3", "4", "5", "6", "7", "US"),
      Kon = c("1", "2"),
      ContentsCode = "UF0506A1",
      Tid = "9999"
    )) |>
    dplyr::rename(Antal = value) |>
    dplyr::select(-region_kod, -tabellinnehåll)
  
  # =============================================== Bearbetning ===============================================
  
  # Forskarutbildning slås ihop med eftergymnasial utbildning 3 år eller mer.
  # Andelen beräknas per region, kön och år. "Uppgift saknas" ingår i nämnaren (som tidigare)
  # men visas inte i diagrammet.
  utbildning_df <- utbildning_df |>
    dplyr::mutate(utbildningsnivå = dplyr::if_else(utbildningsnivå == "forskarutbildning",
                                                   "eftergymnasial utbildning, 3 år eller mer",
                                                   utbildningsnivå)) |>
    dplyr::summarise(antal = sum(Antal, na.rm = TRUE),
                     .by = c(region, kön, år, utbildningsnivå)) |>
    dplyr::mutate(andel = antal / sum(antal) * 100,
                  .by = c(region, kön, år)) |>
    dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region, byt_ut_riket_mot_sverige = TRUE))
  
  if (returnera_data) {
    assign("utbildning_df", utbildning_df, envir = .GlobalEnv)
  }
  
  diagram_df <- utbildning_df |>
    dplyr::filter(utbildningsnivå != "uppgift om utbildningsnivå saknas") |>
    dplyr::mutate(utbildningsnivå = factor(utbildningsnivå, levels = niva_ordning))
  
  # =============================================== Diagram ===============================================
  
  regioner <- unique(diagram_df$region)
  filnamn <- paste0("utbildningsniva_", regioner, "_senaste_ar")
  
  gg_list <- purrr::map2(regioner, filnamn, \(reg, fil) {
    
    reg_df <- dplyr::filter(diagram_df, region == reg)
    
    rddiagram::SkapaStapelDiagram(
      skickad_df = reg_df,
      skickad_x_var = "utbildningsnivå",
      skickad_y_var = "andel",
      skickad_x_grupp = "kön",
      x_axis_lutning = 0,
      diagram_liggande = TRUE,
      manual_color = valda_farger,
      manual_y_axis_title = "procent",
      diagram_titel = paste0("Utbildningsnivåer (25-64 år) i ", reg, " år ", max(reg_df$år)),
      diagram_capt = diagram_capt,
      stodlinjer_avrunda_fem = TRUE,
      output_mapp = output_mapp,
      filnamn_diagram = paste0(fil, ".png"),
      skriv_till_diagramfil = spara_figur
    )
  }) |>
    purrr::set_names(filnamn)
  
  return(gg_list)
}