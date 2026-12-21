
#' Title
#'
#' @param ds is a dataframe and out put of getSPrecommendations function
#' @param country
#' @param PD planting date
#' @param HD harest date
#'
#' @return the recommnendation for SP to be shown in the app
#' @export
#'
#' @examples
getSPrecText <- function(ds, country, lang, PD, HD) {

  if (is.null(ds)) {
    rec <- tr("sp_no_recommendation", lang)
  } else {
    if (ds[1,]$CP) {
        rec <- paste0(tr("sp_proposed_planting_prefix", lang, pd_date = format_long_date(ds[1,]$PD, lang)),
                      tr("sp_proposed_harvest_suffix", lang, hd_date = format_long_date(ds[1,]$HD, lang)),
                      tr("sp_no_change", lang))

      # NOTE: "no change" text gives no reason. Possible causes: unfavourable prices at
      # other dates, low starch at later harvest (starch factory sales), or unattractive
      # yields at earlier dates. Could also add cropping practice impact and pest/disease
      # risk guidance.

    } else {

      if (ds[1,]$PD != ds[which(ds$CP)[1],]$PD) {
        recP <- paste0(tr("sp_rec_plant_date", lang,
                          date      = format_long_date(ds[1,]$PD, lang),
                          weeks     = abs(ds[1,]$rPWnr),
                          direction = ifelse(ds[1,]$rPWnr < 0, tr("dir_earlier", lang), tr("dir_later", lang))), "\n")
      } else {
        recP <- tr("sp_planting_optimal", lang, date = format_long_date(ds[1,]$PD, lang))
      }


      if (ds[1,]$HD != ds[which(ds$CP)[1],]$HD) {
        recH <- paste0(tr("sp_rec_harvest_date", lang,
                          date      = format_long_date(ds[1,]$HD, lang),
                          weeks     = abs(ds[1,]$rHWnr),
                          direction = ifelse(ds[1,]$rHWnr < 0, tr("dir_earlier", lang), tr("dir_later", lang))), "\n")
      } else {
        recH <- tr("sp_harvest_optimal", lang, date = format_long_date(ds[1,]$HD, lang))
      }

      DP <- signif(ds[1,]$RP - ds[which(ds$CP)[1],]$RP, digits = 2)
      DP_fmt <- formatC(abs(DP), format = "f", big.mark = ",", digits = 0)
      currency <- get_currency(country)
      dGR <- formatC(signif(ds[1,]$dGR, digits = 3), format = "f", big.mark = ",", digits = 0)

      if (DP == 0) {
        if (dGR == 0) {
            recR <- tr("sp_no_yield_change", lang,
                       action = ifelse(!is.null(recH), tr("sp_action_harvest", lang), tr("sp_action_plant", lang)))
        } else {
            recR <- tr("sp_value_increase_only", lang, currency = currency, amount = dGR)
        }
      } else {
        direction_str <- ifelse(DP < 0, tr("sp_direction_decrease", lang), tr("sp_direction_increase", lang))
        action_str    <- ifelse(!is.null(recH), tr("sp_action_harvest", lang), tr("sp_action_plant", lang))
        if (dGR == 0) {
            recR <- tr("sp_rec_yield_only", lang,
                       direction = direction_str, amount = DP_fmt, action = action_str)
        } else {
            recR <- tr("sp_rec_full", lang,
                       direction = direction_str,
                       amount    = DP_fmt,
                       conj      = ifelse(DP < 0, tr("conj_but", lang), tr("conj_and", lang)),
                       currency  = currency,
                       value     = dGR)
        }
      }

      rec <- paste0(recP, recH, recR)


      # NOTE: recommendation text is minimal. Future enhancements could include:
      # 1. Risks of harvesting later (especially in CBSD-affected areas)
      # 2. Importance of using the right varieties
      # 3. Reasons underlying recommendations (driven by yield, price, or both)
      # 4. Implications on agronomic practices, requirements for ridging, fertilizer application
      # 5. Possible issues with the input data — especially unrealistic prices
    }
  }
  rec
}



## schedule planting and harvest dates is based on searching highest return on investemnt within 1- or 2-months window around the user intended plant/harvest dates;
## For every location,pecalculated INS for the FCY class and WLY are sourced and then current yield is modelled,
## a data frame is created constituting relevant planting and harvest windows, for every combination predicted yield is scaled
## based on farmer-reported current yield relative to modelled current and Water linited Yield and for every
## combiantion of planting and harest weeks, gross revenue is computed and a data frame is returned.

#' Title see pratmeters definition in R_Wrapper_5C.R
#'
#' @param areaHa
#' @param country
#' @param lat
#' @param lon
#' @param PD
#' @param HD
#' @param PD_window
#' @param HD_window
#' @param saleSF
#' @param nameSF
#' @param FCY
#' @param rootUP
#' @param rootUP_m1
#' @param rootUP_m2
#' @param rootUP_p1
#' @param rootUP_p2
#'
#' @return
#' @export
#'
#' @examples
# Why getSPrecommendations() returned no table; process_SP() turns each into its own response.
SP_NO_LOCATION_DATA   <- "sp_no_location_data"    # no planting-window yield or soil data for this cell
SP_DATES_OUT_OF_RANGE <- "sp_dates_out_of_range"  # PD/HD combination is outside the modelled window
SP_MODEL_FAILED       <- "sp_model_failed"        # QUEFTS failed for every row
SP_PLANTING_OUT_OF_SEASON <- "sp_planting_out_of_season"  # planting week has no data here; attr "weeks" lists the modelled ones

# "6, 7, 8, 37, 38" -> "6-14, 37-44"
format_week_ranges <- function(weeks) {
	weeks <- sort(unique(as.integer(weeks)))
	if (length(weeks) == 0) return("")
	grp <- cumsum(c(1, diff(weeks) != 1))
	paste(vapply(split(weeks, grp), function(w)
		if (length(w) == 1) as.character(w) else paste0(min(w), "-", max(w)), character(1)),
		collapse = ", ")
}

getSPrecommendations <- function(areaHa, country, lat, lon,
			PD, HD, PD_window, HD_window, saleSF, nameSF, FCY, 
			rootUP, rootUP_m1, rootUP_m2, rootUP_p1, rootUP_p2) {

  SoilData <- get_sp_soil(country, FCY, lon = lon, lat = lat)
	WLY <- get_data("WLY_15M_ncdf", country, lon=lon, lat=lat)

	if ((nrow(SoilData) == 0) || isTRUE(is.na(SoilData$soilN)) ||
	    isTRUE(is.na(SoilData$soilP)) || isTRUE(is.na(SoilData$soilK)) ||
	    (NROW(WLY) == 0)) {
		return(SP_NO_LOCATION_DATA)
	}

	WLY <- merge(WLY, data.frame(
		daysOnField = seq(SP_HAW_DAYS_MIN, SP_HAW_DAYS_MAX, SP_HAW_DAYS_STEP),
		haw = SP_HAW_WEEKS_MIN:SP_HAW_WEEKS_MAX
	), by = "daysOnField")

	# DEFERRED (LOG-12): QUEFTS() uses scalar max()/min() internally and cannot be
	# vectorised without a major rewrite of quefts.R. Each row requires a separate call.
	# For a 2-month planting × 2-month harvest window this is ~256 iterations per request.
	for (k in seq_len(nrow(WLY))) {
		Qinw <- data.frame(SoilData, WLY=WLY$WLY[k])
		WLY$Current_Yield[k] <- tryCatch(
			QUEFTS(Qinw, c(0,0,0), HI=.55), # in kg/ha dry
			error = function(e) {
				log_write("WARN", "SP: QUEFTS failed for row", k, "—", conditionMessage(e))
				NA_real_
			}
		)
	}
	# Drop rows where QUEFTS could not produce a valid yield estimate.
	WLY <- WLY[!is.na(WLY$Current_Yield), ]
	if (nrow(WLY) == 0) {
		log_write("WARN", "SP: all QUEFTS calls failed for", country, lon, lat)
		return(SP_MODEL_FAILED)
	}

    yld <- unique(data.frame(plw = WLY$PlweekNr, haw = WLY$haw, CY = WLY$Current_Yield, WY = WLY$WLY))

    yld$CY <- round(yld$CY / 1000)
    yld$WY <- round(yld$WY / 1000)

    #constituting df with yields within relevant planting and harvest windows
    ds <- expand.grid(rPWnr = seq((-4 * PD_window), (4 * PD_window), by = 2),
                      rHWnr = seq((-4 * HD_window), (4 * HD_window), by = 2))

    ds$PD <- as.Date(PD) + ds$rPWnr * 7
    ds$HD <- as.Date(HD) + ds$rHWnr * 7

    ds$plw <- as.numeric(format(ds$PD, format = "%W")) + 1
    ds$haw <- round(as.numeric(ds$HD - ds$PD) / 7)

    # The planting week of the current practice must be one the model has data for
    # (e.g. Rwanda has two planting seasons only); report that, not a harvest-age error.
    cp_plw <- as.numeric(format(as.Date(PD), format = "%W")) + 1
    if (!(cp_plw %in% yld$plw)) {
        return(structure(SP_PLANTING_OUT_OF_SEASON, weeks = sort(unique(yld$plw)), plw = cp_plw))
    }

    ds <- merge(ds, yld)

    #converting dry yields to fresh root yields
    # ds$RFCY <- getRFY(HD = ds$HD, RDY = ds$CY, country = country)
    # ds$RFWY <- getRFY(HD = ds$HD, RDY = ds$WY, country = country)
    #
    for (k in seq_len(nrow(ds))) {
      # NOTE: hardcoded to "NG" — TZ dry-to-fresh conversion in getRFY() produces
      # unreliable values and has not yet been validated for Tanzania.
      ds$RFCY[k] <- getRFY(HD = ds$HD[k], RDY = ds$CY[k], country = "NG")
      ds$RFWY[k] <- getRFY(HD = ds$HD[k], RDY = ds$WY[k], country = "NG")
    }

    # Scale predicted yield to farmer's self-reported current yield (FCY, t/ha FW).
    # Linear interpolation between RFCY (at FCY = SP_FCY_MIN) and RFWY (at FCY = SP_FCY_MAX):
    #   RY = RFCY + (RFWY - RFCY) * (FCY - SP_FCY_MIN * SP_FCY_DIV)
    #                               / ((SP_FCY_MAX - SP_FCY_MIN) * SP_FCY_DIV)
    # Simplifies to the expression below.  When FCY = SP_FCY_MIN * SP_FCY_DIV (= 3.75),
    # the multiplier is zero and RY == RFCY regardless of yield potential (design intent).
    if (FCY < SP_FCY_MIN || FCY > SP_FCY_MAX) {
        warning(sprintf(
            "getSPrecommendations: FCY %.2f is outside the expected range [%.1f, %.1f] t/ha — yield scaling will extrapolate",
            FCY, SP_FCY_MIN, SP_FCY_MAX))
    }
    ds$RY <- (ds$RFWY - ds$RFCY) / (SP_FCY_MAX - SP_FCY_MIN) / SP_FCY_DIV * (FCY - SP_FCY_MIN * SP_FCY_DIV) + ds$RFCY
    ds$RP <- ds$RY * areaHa

    #If selling to a starch factory: rootUP is determined by starch content of roots
    if (saleSF) {

      ds$SC <- 0.75 * ds$WY / ds$RFWY * 100
	  SF <- get_data("starch_prices")
      SF <- SF[SF$starchFactory == nameSF,]
      price <- NULL
      for (i in seq_len(nrow(ds))) {
        price <- c(price, max(SF[SF$minStarch < ds[i,"SC"], "price"]))
      }
      ds$rootUP <- price
      ds <- subset(ds, select = -SC)
      #If not selling to a starch factory, user needs to specify rootUP across the harvest window
    } else {
      dp <- data.frame(rHWnr = c(-8, -4, 0, 4, 8),
                       rootUP = c(rootUP_m2, rootUP_m1, rootUP, rootUP_p1, rootUP_p2))
      dpm <- suppressWarnings(loess(rootUP ~ rHWnr, data = dp))
      dpp <- data.frame(rHWnr = seq((-4 * HD_window), (4 * HD_window), by = 2),
                        rootUP = predict(dpm, data.frame(rHWnr = seq((-4 * HD_window), (4 * HD_window), by = 2))))
      ds <- merge(ds, dpp)
    }

    ds$GR <- ds$RP * ds$rootUP
    ds$CP <- (ds$rPWnr == 0) & (ds$rHWnr == 0)
	if (!any(ds$CP)) {
	    # Current-practice (rPWnr=0, rHWnr=0) is absent from the merged yield data —
	    # the requested PD/HD combination falls outside the modelled scheduling window.
	    warning(sprintf(
	        "getSPrecommendations: no yield data for current practice at lon=%.4f lat=%.4f PD=%s HD=%s",
	        lon, lat, PD, HD))
		return(SP_DATES_OUT_OF_RANGE)
	} else {
		ds$dGR <- ds$GR - ds[ds$CP, "GR"]
		#sort by decreasing GR, increasing HWnr, decreasing PWnr
		#recommendation is highest GR, earliest harvesting, latest planting combination
		ds <- ds[order(-ds$dGR, ds$rHWnr, -ds$rPWnr),]
	}
    write.csv(ds, tp("SP_rec.csv"), row.names = FALSE)
	ds
}


process_SP <- function(
  SPP, SPH, country, lang, PD_window, HD_window, areaHa, lat, lon, PD, HD, saleSF, nameSF, FCY,
  rootUP, rootUP_m1, rootUP_m2, rootUP_p1, rootUP_p2, user, userField,
  area, areaUnits, maxInv, ploughing, ridging, method_ploughing, method_ridging, CMP, riskAtt,
  cassPD, cassUW, cassUP, cassUP_m1, cassUP_m2, cassUP_p1, cassUP_p2) {


	success <- FALSE
	res <- NULL
	if ((PD_window == 0) && (HD_window == 0)) {
		recText <- tr("sp_info", lang)
	} else if ((HD - PD) <= 30) {
		recText <- tr("sp_harvest_date_error", lang)
	} else {

		res <- getSPrecommendations(
			areaHa = areaHa, country = country, lat = lat, lon = lon, PD = PD, HD = HD, 
			PD_window = PD_window, HD_window = HD_window, saleSF = saleSF, nameSF = nameSF,
			FCY = FCY, rootUP = rootUP, rootUP_m1 = rootUP_m1, rootUP_m2 = rootUP_m2, rootUP_p1 = rootUP_p1,
			rootUP_p2 = rootUP_p2)

		if (identical(res, SP_NO_LOCATION_DATA)) {
			return(bad_request(sprintf(
				"No scheduled planting data available for lat=%.3f, lon=%.3f in %s — fertilizer (FR) advice may still be available for this location",
				lat, lon, country)))
		} else if (is.character(res) && identical(res[1], SP_PLANTING_OUT_OF_SEASON)) {
			# Valid request, but no modelled data for this planting week: a normal
			# response with an explanatory text, like the other date messages above.
			recText <- tr("sp_planting_out_of_season", lang,
			              date = format_long_date(PD, lang),
			              weeks = format_week_ranges(attr(res, "weeks")))
			res <- NULL
		} else if (identical(res, SP_DATES_OUT_OF_RANGE)) {
			return(bad_request(sprintf(
				"Scheduled planting cannot be computed for PD=%s and HD=%s — the time from planting to harvest must be between %d and %d days",
				PD, HD, SP_HAW_DAYS_MIN, max(seq(SP_HAW_DAYS_MIN, SP_HAW_DAYS_MAX, SP_HAW_DAYS_STEP)))))
		} else if (!is.data.frame(res)) {
			stop(sprintf("Scheduled planting model failed for lat=%.3f, lon=%.3f in %s", lat, lon, country))
		} else {
			success <- TRUE

			recText <- getSPrecText(ds = res, country = country, lang = lang, PD = PD, HD = HD)
		}
	}

#	list(recom=success, data=list(recommendations=res, fertilizer_rates=NULL, 
#							message=recText, rec_type="SP"))

	list(rec_type="SP", recommendation=recText, data=res)

#  return(list(SPrecom = SPrecom, plumberRes = res, recText = recText))
#  return(list(SPrecom = SPrecom, plumberRes = list(rec=res, dummy="dummy to prevent bug in test 10"), recText = recText)) 
}
