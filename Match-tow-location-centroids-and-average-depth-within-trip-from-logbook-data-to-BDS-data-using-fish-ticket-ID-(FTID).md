
     
     library(JRWToolBox) # https://github.com/John-R-Wallace-NOAA/JRWToolBox
     library(Imap) # https://github.com/John-R-Wallace-NOAA/Imap
     
     
     # Using LB.ShortForm.with.Hake.Strat produced with code from the main repo
     load("LB.ShortForm.with.Hake.Strat 13 Apr 2021.RData") # Adjust the date as needed, this Wiki is ahead of the main repo
     Hake.2019.WA.OR <- LB.ShortForm.with.Hake.Strat[ LB.ShortForm.with.Hake.Strat$RYEAR %in% 2019 & LB.ShortForm.with.Hake.Strat$AGID %in% c('W', 'O'), ]
     
     # Factor levels are inconsistent with the data so re-factor
     Hake.2019.WA.OR$AGID <- JRWToolBox::refactor(Hake.2019.WA.OR$AGID) # 
     Table(Hake.2019.WA.OR$AGID)
     
     
     # Look at what strategy Hake are caught in
     r(aggregate(list(HAKE.mt = Hake.2019.WA.OR$HAKE.kg/1000), list(Strategy = Hake.2019.WA.OR$Strategy), sum, na.rm = TRUE),2)
     
     # #   Strategy  HAKE.mt
     # # 1      DWD     2.31
     # # 2     HAKE 98884.97
     # # 3      NSM     0.74
     # # 4    OTHER     0.04
     
     # Hake strategy only
     LB.2019.WA.OR.Hake <- LB.ShortForm.with.Hake.Strat[ LB.ShortForm.with.Hake.Strat$RYEAR %in% 2019 & LB.ShortForm.with.Hake.Strat$AGID %in% c('W', 'O') & 
                             LB.ShortForm.with.Hake.Strat$Strategy %in% 'HAKE', ]
     
     #Hake in metric tons                        
     LB.2019.WA.OR.Hake$Hake.mt <- LB.2019.WA.OR.Hake$HAKE.kg/1000
     
     
     # Net Depth in Meters    
     # PacFIN (https://pacfin.psmfc.org/pacfin_pub/table_cols.php > 'lbk_tow' table) has DEPTH1 in fathoms. They do have a 'depth_type1' column, but it is not populated. 
     # However, the figure below shows that 'DEPTH1' appears to be net depth.
     plot(LB.2019.WA.OR.Hake$BestBtmDepth.m, LB.2019.WA.OR.Hake$DEPTH1/1.8288)
     abline(0, 1, col='green')
     
     LB.2019.WA.OR.Hake$NetDepth.m <- LB.2019.WA.OR.Hake$DEPTH1/1.8288
       
      
     dev.new()
     # png('LB.2019.WA.OR.Hake.png', 1000, 1000)
     imap(longrange = c(-129.5, -123), latrange = c(41.5, 49), zoom = FALSE)
     plot.bubble.zero.cross(LB.2019.WA.OR.Hake[, c('Best_Long', 'Best_Lat', 'Hake.mt')], months(LB.2019.WA.OR.Hake$DDATE), add = TRUE,  scale.size = 0.02)
     # dev.off()
     
     # Find the major months of the hake fishery
     Table(months(LB.2019.WA.OR.Hake$DDATE))
     # #    April    August  December  February   January      July      June     March       May  November   October September 
     # #       44       377        27         5         7       404       332        13       168        24       176       331 
     
     # Major months for the Hake fishery
     Months <- c('May', 'June', 'July', 'August', 'September', 'October')
     
     LB.2019.WA.OR.Hake.Main.Months <- LB.2019.WA.OR.Hake[months(LB.2019.WA.OR.Hake$DDATE) %in% Months, ]
     
     
     
     # Hake 2019, months: May, Jun, Jul, Aug, Sep, Oct
     for(PNG in c(FALSE, TRUE)[2]) {
     
        if(PNG)
           png('LB.2019.WA.OR.Hake.png', 1000, 1000)
        else    
           dev.new()
           
        imap(longrange = c(-131, -123), latrange = c(41.5, 49), zoom = FALSE)
        plot.bubble.zero.cross(LB.2019.WA.OR.Hake.Main.Months[, c('Best_Long', 'Best_Lat', 'Hake.mt')], months(LB.2019.WA.OR.Hake.Main.Months$DDATE), add = TRUE, scale.size = 0.02, xDelta =  -1,
             fill.col = c("green", "magenta", "dodgerblue", "cyan", "red", 'purple'), verbose = !PNG)
        
        if(PNG)
           dev.off()
       
     }
     
     
     
     # ==================== Get Comp BDS and add in areas =========================================================================
     
     setwd(""W:/ALL_USR/JRW/PacFIN & RACEBASE.R/Main PacFIN Logbook Cleanup - 2021/Hake 2019 logbook matched to BDS for Sail Drone"")
     
     sourceFunctionURL("https://raw.githubusercontent.com/nwfsc-assess/PacFIN.Utilities/extraction/R/PacFIN.BDS.Extraction.R")
     
     
     PacFIN.Login <- UID <- "wallacej"
     PacFIN.PW <- PWD <- "#########"
     
        
     PacFIN_PWHT_BDS_20_Apr_2021 <- PacFIN.BDS.Extraction("'PWHT'") 
     
     # Remove vessel ID for confidentiality
     PacFIN_PWHT_BDS_20_Apr_2021$VESSEL_ID <- NULL
     
     
     save(PacFIN_PWHT_BDS_20_Apr_2021, file = 'PacFIN_PWHT_BDS_20_Apr_2021_RAW.RData')
     # load('PacFIN_PWHT_BDS_20_Apr_2021_RAW.RData')
     
     PacFIN_PWHT_BDS_2019.Major.Months.WA.OR <- PacFIN_PWHT_BDS_20_Apr_2021[PacFIN_PWHT_BDS_20_Apr_2021$SAMPLE_YEAR %in% 2019 & PacFIN_PWHT_BDS_20_Apr_2021$SAMPLE_MONTH %in% 5:10 & 
      
     PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$WEIGHT_OF_LANDING_mt <- PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$WEIGHT_OF_LANDING_LBS/2204.6226218
     
     
     # Create fish length in cm 
     Table(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_LENGTH_UNIT)
     
     PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_LENGTH_cm <- PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_LENGTH
     PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_LENGTH_cm[PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_LENGTH_UNIT == 'MM'] <- 
                 PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_LENGTH[PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_LENGTH_UNIT == 'MM']/10
                 
     
     # Create fish weight in kilograms
     Table(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_WEIGHT_UNITS_NAME)
     
     PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_WEIGHT_kg <- PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_WEIGHT
     PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_WEIGHT_kg[PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_WEIGHT_UNITS == 'Grams'] <- 
                PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_WEIGHT_kg[PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_WEIGHT_UNITS == 'Grams']/1000
     PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_WEIGHT_kg[PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_WEIGHT_UNITS == 'P'] <- 
                PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_WEIGHT_kg[PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FISH_WEIGHT_UNITS == 'P']/2.2046226218
     
     
     # Create keys from agency and FTID for both the BDS and logbook data
     Table(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$AGENCY_CODE)
     PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$Key <- paste(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$AGENCY_CODE, PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$FTID)
     
     LB.2019.WA.OR.Hake$AGID <- refactor(LB.2019.WA.OR.Hake$AGID)
     Table(LB.2019.WA.OR.Hake$AGID)
     LB.2019.WA.OR.Hake$Key <- paste(LB.2019.WA.OR.Hake$AGID,  LB.2019.WA.OR.Hake$FTID)
     
     
     
     # ------ Need number of tows per trip, a centroid per trip based on tow locations, and max distance of tow within a trip to the centroid ------
     
      sum(is.na(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$SET_LONG))
     # # [1] 300
     
     dim(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR)
     # # [1] 6749   70
     
     sum(is.na(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$SET_LONG))/nrow(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR)
     # # [1] 0.04445103
     
     
     # ------ Create centroids by key (FTID), weighted by hake catch within tow. ---------
     # First remove tows with less than 1 mt of catch. Small catches in the fish tickets, that are not in the logbooks, are spread evenly onto all tows - not what we want!
     
     LB.2019.WA.OR.Hake <- LB.2019.WA.OR.Hake[LB.2019.WA.OR.Hake$Hake.mt >= 1.0 , ]  # Was 2.20462 - not changed from using lbs below 
     
     
     
     # Look at examples of the number of tows within the same key
     for( i in 36:70) 
        cat(i, dim(LB.2019.WA.OR.Hake[LB.2019.WA.OR.Hake$Key %in% LB.2019.WA.OR.Hake$Key[i],]), "\n\n")
     
     LB.2019.WA.OR.Hake[LB.2019.WA.OR.Hake$Key %in% LB.2019.WA.OR.Hake$Key[5],]
     
     
     
     # Sort LB.2019.WA.OR.Hake by Key
     LB.2019.WA.OR.Hake <- sort.f(LB.2019.WA.OR.Hake, 'Key')
     
     
     # Find the trip centroid by using a weighted mean on lat/long, where the weighting is hake weight within a tow
     LB.2019.WA.OR.Hake$Centroid_Lat <- NA
     LB.2019.WA.OR.Hake$Centroid_Long <- NA
     LB.2019.WA.OR.Hake$Num_Tows_FTID <- NA
     
     KEYS <- unique(LB.2019.WA.OR.Hake$Key)
     
     for( i in 1:length(KEYS))  {
     
        TF <- LB.2019.WA.OR.Hake$Key %in% KEYS[i]
     
        LB.2019.WA.OR.Hake$Centroid_Lat[TF] <- JRWToolBox::meanw(LB.2019.WA.OR.Hake$SET_LAT[TF], LB.2019.WA.OR.Hake$Hake.mt[TF], na.rm = TRUE)
        LB.2019.WA.OR.Hake$Centroid_Long[TF]  <- JRWToolBox::meanw(LB.2019.WA.OR.Hake$SET_LONG[TF], LB.2019.WA.OR.Hake$Hake.mt[TF], na.rm = TRUE)
        
        LB.2019.WA.OR.Hake$Num_Tows_FTID[TF] <- min(c(sum(!is.na(LB.2019.WA.OR.Hake$Centroid_Lat[TF])),
                                                    sum(!is.na(LB.2019.WA.OR.Hake$Centroid_Long[TF]))))
     }
     
     # Look at the centroid results
     LB.2019.WA.OR.Hake[LB.2019.WA.OR.Hake$Key %in% KEYS[20:26], c('Key', 'TOWNUM', 'SET_LAT', 'SET_LONG', 'Centroid_Lat', 'Centroid_Long', 'Hake.mt', 'Num_Tows_FTID')]
     
     
     
     # Calc Great Circle distance of tow locations from the trip centroid
     LB.2019.WA.OR.Hake$Dist_from_Centroid_nm <- NA
     
     N <- nrow(LB.2019.WA.OR.Hake)
     
     for ( i in 1:N) {
     
            bar(i, N) 
            LB.2019.WA.OR.Hake$Dist_from_Centroid_nm[i] <- Imap::gdist(LB.2019.WA.OR.Hake$SET_LONG[i], LB.2019.WA.OR.Hake$SET_LAT[i], 
                                                                  LB.2019.WA.OR.Hake$Centroid_Long[i], LB.2019.WA.OR.Hake$Centroid_Lat[i])
     }
     
     # Look at the distance from centroid results
     r(LB.2019.WA.OR.Hake[LB.2019.WA.OR.Hake$Key %in% KEYS[20:26], c('Key', 'SET_LAT', 'SET_LONG', 'Centroid_Lat', 'Centroid_Long', 'Hake.mt', 'Num_Tows_FTID', 'Dist_from_Centroid_nm')])
     
     
     # Find max distance from centroid by FTID, and find mean depth and a range for both bottom and net depth also by FTID
     LB.2019.WA.OR.Hake$Max_Dist_from_Centroid_nm <- NA
     LB.2019.WA.OR.Hake$Mean_BestBtmDepth.m <- NA
     LB.2019.WA.OR.Hake$Range_BestBtmDepth.m <- NA
     LB.2019.WA.OR.Hake$Mean_NetDepth.m <- NA
     LB.2019.WA.OR.Hake$Range_NetDepth.m <- NA
     
     for( i in 1:length(KEYS))  {
     
         TF <- LB.2019.WA.OR.Hake$Key %in% KEYS[i]
         
         # LB.2019.WA.OR.Hake$Max_Dist_from_Centroid_nm[TF] <- max(LB.2019.WA.OR.Hake$Dist_from_Centroid_nm[TF], na.rm = TRUE)
         LB.2019.WA.OR.Hake$Mean_BestBtmDepth.m[TF] <- mean(LB.2019.WA.OR.Hake$BestBtmDepth.m[TF], na.rm = TRUE)
         LB.2019.WA.OR.Hake$Range_BestBtmDepth.m[TF] <- diff(range(LB.2019.WA.OR.Hake$BestBtmDepth.m[TF], na.rm = TRUE))
         LB.2019.WA.OR.Hake$Mean_NetDepth.m[TF] <- mean(LB.2019.WA.OR.Hake$NetDepth.m[TF], na.rm = TRUE)
         LB.2019.WA.OR.Hake$Range_NetDepth.m[TF] <- diff(range(LB.2019.WA.OR.Hake$NetDepth.m[TF], na.rm = TRUE))
     }
     
     # Look at max distance from centroid results
     r(LB.2019.WA.OR.Hake[LB.2019.WA.OR.Hake$Key %in% KEYS[20:26], c('Key', 'SET_LAT', 'SET_LONG', 'Centroid_Lat', 'Centroid_Long', 'Hake.mt', 'Num_Tows_FTID', 'Dist_from_Centroid_nm', 'Max_Dist_from_Centroid_nm')])
     
     # Checking for NA's
     dim(LB.2019.WA.OR.Hake[is.na(LB.2019.WA.OR.Hake$Max_Dist_from_Centroid_nm), ])
     # # [1]  0 63
     
     
     # Looking at large max distance from centroid data
     rbind(LB.2019.WA.OR.Hake[LB.2019.WA.OR.Hake$Max_Dist_from_Centroid_nm > 90 & LB.2019.WA.OR.Hake$Num_Tows_FTID >= 2, 
                         c('Key', 'SET_LAT', 'SET_LONG', 'Centroid_Lat', 'Centroid_Long', 'Hake.mt', 'Num_Tows_FTID', 'Dist_from_Centroid_nm', 'Max_Dist_from_Centroid_nm')],
       LB.2019.WA.OR.Hake[LB.2019.WA.OR.Hake$Max_Dist_from_Centroid_nm > 50 & LB.2019.WA.OR.Hake$Num_Tows_FTID > 2, 
                         c('Key', 'SET_LAT', 'SET_LONG', 'Centroid_Lat', 'Centroid_Long', 'Hake.mt', 'Num_Tows_FTID', 'Dist_from_Centroid_nm', 'Max_Dist_from_Centroid_nm')])
     
                      
       
     # Unique FTID with max dist from centroid to plot
     LB.2019.WA.OR.Hake_Uniq <- LB.2019.WA.OR.Hake[!duplicated(LB.2019.WA.OR.Hake$Key), c('Key', 'DDATE', 'Mean_BestBtmDepth.m', 'Range_BestBtmDepth.m', 'Mean_NetDepth.m', 'Range_NetDepth.m', 'Num_Tows_FTID', 'Centroid_Lat', 'Centroid_Long', 'Max_Dist_from_Centroid_nm')]
     
     # All the data
     LB.2019.WA.OR.Hake_Uniq[1:4, ]
     dim(LB.2019.WA.OR.Hake_Uniq)
     [1] 920   4
     
     # Major fishery months only
     LB.2019.WA.OR.Hake_Uniq <- LB.2019.WA.OR.Hake_Uniq[months(LB.2019.WA.OR.Hake_Uniq$DDATE) %in% Months, ]
     dim(LB.2019.WA.OR.Hake_Uniq)
     [1] 919   5
     
     
     # Hake 2019, months: May, Jun, Jul, Aug, Sep, Oct ### Circles are not to scale on the Lat/long scale - they are just relative to each other. ### (Note, scale.sixe arg back to default of 0.07)
     for(PNG in c(FALSE, TRUE)[2]) {
     
        if(PNG)
           png('LB.2019.WA.OR.Hake_Max_Dist_from_Centroid.png', 1000, 1000)
        else    
           dev.new()
           
        imap(longrange = c(-131, -123), latrange = c(41.5, 49), zoom = FALSE)
        plot.bubble.zero.cross(LB.2019.WA.OR.Hake_Uniq[, c('Centroid_Long', 'Centroid_Lat', 'Max_Dist_from_Centroid_nm')], months(LB.2019.WA.OR.Hake_Uniq$DDATE), Months, add = TRUE, scale.size = 0.07, xDelta = -1,
             fill.col = c("green", "magenta", "dodgerblue", "cyan", "red", 'purple'), Circle.Area.Prop.to.Z = FALSE, legUnits = "Max tow nm from Trip Centroid (radius)", legLoc = c(0.2, 0.25), verbose = !PNG)
        
        if(PNG)
           dev.off()
        else
            JRWToolBox::dev.con()   
     }
     
     
     
     # -------- Now match all back to PacFIN_PWHT_BDS_2019.Major.Months.WA.OR --------
     
     PacFIN_PWHT_BDS_2019.Major.Months.WA.OR <- match.f(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR, LB.2019.WA.OR.Hake_Uniq, "Key", "Key", c("Mean_BestBtmDepth.m", "Range_BestBtmDepth.m", "Mean_NetDepth.m", 
                                                         "Range_NetDepth.m", "Num_Tows_FTID", "Centroid_Lat", "Centroid_Long", "Max_Dist_from_Centroid_nm"))
     
     # 4.5% not matched
     sum(is.na(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$Centroid_Lat))
     # # [1] 300
     
     dim(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR)
     # # [1] 6709   74
     
     sum(is.na(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$Centroid_Lat))/nrow(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR)
     #  # [1] 0.04471605
     
                                                         
                                                         
     
     # WEIGHT_OF_LANDING_mt for 2 trips is less than 1 mt but all the rest are greater than 40 mt - remove those 2 small trips
     sort(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$WEIGHT_OF_LANDING_mt)[1:60]
      # # $$$ Metric ton results here $$$
     
     
     PacFIN_PWHT_BDS_2019.Major.Months.WA.OR <- PacFIN_PWHT_BDS_2019.Major.Months.WA.OR[PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$WEIGHT_OF_LANDING_mt >= 1.0, ]
     
     # Now no small hake catch
     sort(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$WEIGHT_OF_LANDING_mt)[1:10] 
     # #  [1] 40.12846 40.12846 40.12846 40.12846 40.12846 40.12846 40.12846 40.12846 40.12846 40.12846
     
     
     # All month names            
     (Months_ALL <- months(as.Date(paste0("2019-",1:12, "-1"), format = c("%Y-%m-%d"))))
       
     # ---- Figures ----
     for(PNG in c(FALSE, TRUE)) {
     
        if(PNG)
           png('LB.2019.WA.OR.Hake_Length_Weight_by_Month_and_Sex.png', 1800, 1000)
        else    
           dev.new((width = 1800, height = 1000)
           
        xyplot(FISH_WEIGHT_kg ~ FISH_LENGTH_cm | factor(SAMPLE_MONTH, labels = Months_ALL[sort(unique(SAMPLE_MONTH))]) + SEX_CODE, data = PacFIN_PWHT_BDS_2019.Major.Months.WA.OR[PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$SEX_CODE %in% c('F', 'M'), ])
        
        if(PNG)
           dev.off()
        else
           JRWToolBox::dev.con()   
     }
      
     
       
     for(PNG in c(FALSE, TRUE)) {
     
        if(PNG)
           png('LB.2019.WA.OR.Hake_Length_Age_by_Month_and_Sex.png', 1800, 1000)
        else    
           dev.new((width = 1800, height = 1000)
           
        xyplot(AGE_IN_YEARS ~ FISH_LENGTH_cm | factor(SAMPLE_MONTH, labels = Months_ALL[sort(unique(SAMPLE_MONTH))]) + SEX_CODE, data = PacFIN_PWHT_BDS_2019.Major.Months.WA.OR[PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$SEX_CODE %in% c('F', 'M'), ])
      
        if(PNG)
           dev.off()
        else
           JRWToolBox::dev.con()   
     }
     
      
     # Plot the BDS DEPTH_AVERAGE_FATHOMS aganist the logbook of mean net depth (both in meters)
     dev.new(width = 1000, height = 1000)
     plot(I(DEPTH_AVERAGE_FATHOMS/1.8288) ~ Mean_NetDepth.m, data = PacFIN_PWHT_BDS_2019.Major.Months.WA.OR)
     abline(0, 1, col = 'green')
      
     # Plot the BDS DEPTH_AVERAGE_FATHOMS aganist the logbook Mean_NetDepth.m where the number of tows in the trip is one (Hence, this is just NetDepth.m.)
     dev.new(width = 1000, height = 1000)
     plot(I(DEPTH_AVERAGE_FATHOMS/1.8288) ~ Mean_NetDepth.m, data = PacFIN_PWHT_BDS_2019.Major.Months.WA.OR[PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$ Num_Tows_FTID %in% 1, ])
     abline(0, 1, col = 'green')
     
     # Plot of the range vs mean for logbook net depth
     dev.new(width = 1000, height = 1000)
     plot(Range_NetDepth.m ~ Mean_NetDepth.m, data = PacFIN_PWHT_BDS_2019.Major.Months.WA.OR)
     abline(0, 1, col = 'green')
     
     
      
     # Plot the BDS DEPTH_AVERAGE_FATHOMS aganist the logbook mean of best bottom depth
     dev.new(width = 1000, height = 1000)
     plot(I(DEPTH_AVERAGE_FATHOMS/1.8288) ~ Mean_BestBtmDepth.m, data = PacFIN_PWHT_BDS_2019.Major.Months.WA.OR)
     abline(0, 1, col = 'green')
       
     
     
     # Hake 2019, months: May, Jun, Jul, Aug, Sep, Oct ### Circles are not to scale on the Lat/long scale - they are just relative to each other. ### (Note, scale.sixe arg back to default of 0.07)
     for(PNG in c(FALSE, TRUE)) {
     
        if(PNG)
           png('LB.2019.WA.OR.Hake_Len_Stacked.png', 1000, 1000)
        else    
           dev.new()
           
        imap(longrange = c(-127, -123), latrange = c(41.5, 49), zoom = FALSE)
        plot.bubble.zero.cross(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR[, c('Centroid_Long', 'Centroid_Lat', 'FISH_LENGTH_cm')], PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$SAMPLE_MONTH, 
             add = TRUE, scale.size = 0.07, xDelta = 0, fill.col = c("green", "magenta", "dodgerblue", "cyan", "red", 'purple'), fill.col.alpha = 0.01, Circle.Area.Prop.to.Z = FALSE, legend = FALSE, cross.cex = 0, verbose = !PNG)
        
        if(PNG)
           dev.off()
        else
           JRWToolBox::dev.con() 
     }
     
     
     
     # Hake 2019 spread out by months: May, Jun, Jul, Aug, Sep, Oct ### Circles are not to scale on the Lat/long scale - they are just relative to each other. ### (Note, scale.sixe arg back to default of 0.07)
     for(PNG in c(FALSE, TRUE)) {
     
        if(PNG)
           png('LB.2019.WA.OR.Hake_Max_Len_Spread_Out.png', 1000, 1000)
        else    
           dev.new()
           
        imap(longrange = c(-131, -123), latrange = c(41.5, 49), zoom = FALSE)
        plot.bubble.zero.cross(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR[, c('Centroid_Long', 'Centroid_Lat', 'FISH_LENGTH_cm')], PacFIN_PWHT_BDS_2019.Major.Months.WA.OR$SAMPLE_MONTH, 
             add = TRUE, scale.size = 0.065, xDelta = -1.1, fill.col = c("green", "magenta", "dodgerblue", "cyan", "red", 'purple'), fill.col.alpha = 0.05, Circle.Area.Prop.to.Z = FALSE, 
             legUnits = "Length (cm)", cross.cex = 0, verbose = !PNG)
        
        if(PNG)
           dev.off()
        else
           JRWToolBox::dev.con() 
     }
     
     
     # Write out and save the data
     write.csv(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR,  file = 'PacFIN_PWHT_BDS_2019.Major.Months.WA.OR.csv', row.names = FALSE)
     save(PacFIN_PWHT_BDS_2019.Major.Months.WA.OR, file = 'PacFIN_PWHT_BDS_2019.Major.Months.WA.OR.RData')   
     
