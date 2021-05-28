
     
     library(JRWToolBox) # https://github.com/John-R-Wallace-NOAA/JRWToolBox
     library(Imap) # https://github.com/John-R-Wallace-NOAA/Imap
     library(Imap) # https://github.com/John-R-Wallace-NOAA/Imap
     
     # Using LB.ShortForm.with.Hake.Strat produced with code from the main repo
     load("LB.ShortForm.with.Hake.Strat 13 Apr 2021.RData") # Adjust the date as needed, this Wiki is ahead of the main repo
     Hake.2019.WA.OR <- LB.ShortForm.with.Hake.Strat[ LB.ShortForm.with.Hake.Strat$RYEAR %in% 2019 & LB.ShortForm.with.Hake.Strat$AGID %in% c('W', 'O'), ]
     
     # Using LB.ShortForm.with.Hake.Strat produced with code from the main repo
     base::load("W:\\ALL_USR\\JRW\\PacFIN & RACEBASE.R\\Main PacFIN Logbook Cleanup - 2021\\Funcs and Data\\LB.ShortForm.with.Hake.Strat 13 Apr 2021.RData")
     Hake.2017.WA.OR <- LB.ShortForm.with.Hake.Strat[ LB.ShortForm.with.Hake.Strat$RYEAR %in% 2017 & LB.ShortForm.with.Hake.Strat$AGID %in% c('W', 'O'), ]
     
     # Factor levels still include 'C' and hence are inconsistent with the data - so re-factor
     levels(Hake.2017.WA.OR$AGID)
     Hake.2017.WA.OR$AGID <- JRWToolBox::refactor(Hake.2017.WA.OR$AGID) 
     Table(Hake.2017.WA.OR$AGID)
     
     
     # Look at what strategy Hake are caught in
     JRWToolBox::r(aggregate(list(HAKE.mt = Hake.2017.WA.OR$HAKE.kg/1000), list(Strategy = Hake.2017.WA.OR$Strategy), sum, na.rm = TRUE),2)
     
     # #   Strategy   HAKE.mt
     # # 1      DWD     15.58
     # # 2     HAKE 127167.58
     # # 3      NSM      2.71
     # # 4    OTHER      2.93
     
     
     # Hake strategy only
     LB.2017.WA.OR.Hake <- LB.ShortForm.with.Hake.Strat[ LB.ShortForm.with.Hake.Strat$RYEAR %in% 2017 & LB.ShortForm.with.Hake.Strat$AGID %in% c('W', 'O') & 
                             LB.ShortForm.with.Hake.Strat$Strategy %in% 'HAKE', ]
     LB.2017.WA.OR.Hake$AGID <- refactor(LB.2017.WA.OR.Hake$AGID)
     Table(LB.2017.WA.OR.Hake$AGID)                        
     
     #Hake in metric tons                        
     LB.2017.WA.OR.Hake$Hake.mt <- LB.2017.WA.OR.Hake$HAKE.kg/1000
     
     
     # Net Depth in Meters    
     # PacFIN (https://pacfin.psmfc.org/pacfin_pub/table_cols.php > 'lbk_tow' table) gives information that DEPTH1 is in fathoms. They do have a 'depth_type1' column, but it is not populated. 
     # However, the figure below shows that 'DEPTH1' appears to be net depth.
     dev.new()
     plot(LB.2017.WA.OR.Hake$BestBtmDepth.m, LB.2017.WA.OR.Hake$DEPTH1/1.8288, ylim = c(-5, max(LB.2017.WA.OR.Hake$DEPTH1/1.8288, na.rm = TRUE) + 5))
     abline(0, 1, col='green')
     abline(v = 15, h = 15, col= 'blue')
     
     # Look at the bad data
     LB.2017.WA.OR.Hake[LB.2017.WA.OR.Hake$DEPTH1 > LB.2017.WA.OR.Hake$BestBtmDepth.m, c('Key', 'Best_Lat', 'Best_Long', 'DEPTH1', 'DepthGIS.m', 'Month', 'BestBtmDepth.m')]
     
     
     # Predict a bottom depth for best bottom depth using a linear model when the GIS depth is less than the midwater tow depth.  Perhaps need to fix this in the main code and also add a column for the source of best depth.
     goodNetDepth.m <- LB.2017.WA.OR.Hake$DEPTH1[LB.2017.WA.OR.Hake$DEPTH1/1.8288 < LB.2017.WA.OR.Hake$DepthGIS.m]/1.8288
     goodGISDepth.m <- LB.2017.WA.OR.Hake$DepthGIS.m[LB.2017.WA.OR.Hake$DEPTH1/1.8288 < LB.2017.WA.OR.Hake$DepthGIS.m]
     
     dev.new()
     plot(goodNetDepth.m, goodGISDepth.m)
     abline(0, 1, col='green')
     
     Fit <- lm(goodGISDepth.m ~ goodNetDepth.m)
     abline(Fit, col = 'red')
     TF <- LB.2017.WA.OR.Hake$DEPTH1/1.8288 >= LB.2017.WA.OR.Hake$DepthGIS.m & !(is.na(LB.2017.WA.OR.Hake$DEPTH1) | is.na(LB.2017.WA.OR.Hake$DEPTH1))
     LB.2017.WA.OR.Hake$BestBtmDepth.m[TF] <- predict(Fit, data.frame(goodNetDepth.m = LB.2017.WA.OR.Hake$DEPTH1[TF]/1.8288))
     
     
     # Check the figure again
     dev.new()
     plot(LB.2017.WA.OR.Hake$BestBtmDepth.m, LB.2017.WA.OR.Hake$DEPTH1/1.8288, ylim = c(-5, max(LB.2017.WA.OR.Hake$DEPTH1/1.8288, na.rm = TRUE) + 5))
     abline(0, 1, col='green')
     abline(v = 15, h = 15, col= 'blue')
     
     dev.new()
     plot(LB.2017.WA.OR.Hake$BestBtmDepth.m, LB.2017.WA.OR.Hake$DEPTH1/1.8288, xlim = c(-250, 1600), ylim = c(-250, 1600))
     abline(0, 1, col='green')
     abline(v = 0, h = 0, col= 'blue')
     
     
     png('Hake PacFIN Logbook Data; Midwater Net Depth vs Best Bottom Depth.png', 1000, 1000)
     plot(LB.2017.WA.OR.Hake$BestBtmDepth.m, LB.2017.WA.OR.Hake$DEPTH1/1.8288, ylim = c(-5, max(LB.2017.WA.OR.Hake$DEPTH1/1.8288, na.rm = TRUE) + 5), xlab = 'Best Bottom Depth (m)', ylab = 'Midwater Net Depth (m)')
     abline(0, 1, col='green')
     dev.off()
     
     png('Hake PacFIN Logbook Data; Midwater Net Depth vs Best Bottom Depth; Equal Axes.png', 1000, 1000)
     plot(LB.2017.WA.OR.Hake$BestBtmDepth.m, LB.2017.WA.OR.Hake$DEPTH1/1.8288, xlim = c(-250, 1600), ylim = c(-250, 1600), xlab = 'Best Bottom Depth (m)', ylab = 'Midwater Net Depth (m)')
     abline(0, 1, col='green')
     abline(v = 0, h = 0, col= 'blue')
     dev.off()
     
     
     LB.2017.WA.OR.Hake$NetDepth.m <- LB.2017.WA.OR.Hake$DEPTH1/1.8288
       
     # First look over all months
     dev.new()
     imap(longrange = c(-129.5, -123), latrange = c(41.5, 49), zoom = FALSE)
     plot.bubble.zero.cross(LB.2017.WA.OR.Hake[, c('Best_Long', 'Best_Lat', 'Hake.mt')], months(LB.2017.WA.OR.Hake$DDATE), add = TRUE,  scale.size = 0.02)
     
     
     
     sort(Table(months(LB.2017.WA.OR.Hake$DDATE)))
     # #  February     March     April  December  November       May   October September      June    August      July 
     # #        1         1         5         5        27       178       263       310       428       429       516 
     
     
     # Major months for the Hake fishery
     Months <- c('May', 'June', 'July', 'August', 'September', 'October')
     
     LB.2017.WA.OR.Hake.Main.Months <- LB.2017.WA.OR.Hake[months(LB.2017.WA.OR.Hake$DDATE) %in% Months, ]
     
     
     
     # Hake 2017, months: May, Jun, Jul, Aug, Sep, Oct
     for(PNG in c(FALSE, TRUE)) {
     
        if(PNG)
           png('LB.2017.WA.OR.Hake.png', 1000, 1000)
        else    
           dev.new()
           
        imap(longrange = c(-131, -123), latrange = c(41.5, 49), zoom = FALSE)
        plot.bubble.zero.cross(LB.2017.WA.OR.Hake.Main.Months[, c('Best_Long', 'Best_Lat', 'Hake.mt')], months(LB.2017.WA.OR.Hake.Main.Months$DDATE), add = TRUE, scale.size = 0.02, xDelta =  -1,
             fill.col = c("green", "magenta", "dodgerblue", "cyan", "red", 'purple'), verbose = !PNG)
        
        if(PNG)
           dev.off()
       
     }
     
     
     
     # ==================== Get Comp BDS and add in areas =========================================================================
     
     
     rgit::sourceFunctionURL("https://raw.githubusercontent.com/nwfsc-assess/PacFIN.Utilities/extraction/R/PacFIN.BDS.Extraction.R")
     
     
     PacFIN.Login <- UID <- "wallacej"
     PacFIN.PW <- PWD <- "#########"
        
     PacFIN_PWHT_BDS_20_Apr_2021 <- PacFIN.BDS.Extraction("'PWHT'")  # Downloading all years for possibly looping over years (this download would be above the year looping)
     
     # Remove vessel ID for confidentiality
     PacFIN_PWHT_BDS_20_Apr_2021$VESSEL_ID <- NULL
     
     
     save(PacFIN_PWHT_BDS_20_Apr_2021, file = 'PacFIN_PWHT_BDS_20_Apr_2021_RAW.RData')
     # load('W:/ALL_USR/JRW/PacFIN & RACEBASE.R/Main PacFIN Logbook Cleanup - 2021/Hake 2019 logbook matched to BDS for Sail Drone/PacFIN_PWHT_BDS_20_Apr_2021_RAW.RData')
     
     PacFIN_PWHT_BDS_2017.Major.Months.WA.OR <- PacFIN_PWHT_BDS_20_Apr_2021[PacFIN_PWHT_BDS_20_Apr_2021$SAMPLE_YEAR %in% 2017 & PacFIN_PWHT_BDS_20_Apr_2021$SAMPLE_MONTH %in% 5:10, ]
      
     PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$WEIGHT_OF_LANDING_mt <- PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$WEIGHT_OF_LANDING_LBS/2204.6226218
     
     
     # Create fish length in cm 
     Table(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_LENGTH_UNIT)
     
     PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_LENGTH_cm <- PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_LENGTH
     PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_LENGTH_cm[PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_LENGTH_UNIT == 'MM'] <- 
                 PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_LENGTH[PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_LENGTH_UNIT == 'MM']/10
     
     
     dev.new()
     truehist(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_LENGTH_cm, xlab = 'Length (cm)')              
                 
     png('PacFIN_PWHT_BDS_2017.Major.Months.WA.OR_Len_Histogram.png')
     truehist(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_LENGTH_cm, xlab = 'Length (cm)')            
     dev.off()            
     
     # Create fish weight in kilograms
     Table(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_WEIGHT_UNITS_NAME)
     
     PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_WEIGHT_kg <- PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_WEIGHT
     PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_WEIGHT_kg[PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_WEIGHT_UNITS == 'Grams'] <- 
                PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_WEIGHT_kg[PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_WEIGHT_UNITS == 'Grams']/1000
     PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_WEIGHT_kg[PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_WEIGHT_UNITS == 'P'] <- 
                PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_WEIGHT_kg[PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FISH_WEIGHT_UNITS == 'P']/2.2046226218
     
     
     # Create key column from agency and FTID
     Table(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$AGENCY_CODE)
     PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$Key <- paste(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$AGENCY_CODE, PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$FTID)
     
     
     
     # ------ Need number of tows per trip, a centroid per trip based on tow locations, and max distance of tow within a trip to the centroid ------
     
     sum(is.na(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$SET_LONG))
     # # [1] 0
     
     dim(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR)
     # # [1] 9842   69
     
     sum(is.na(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$SET_LONG))/nrow(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR)
     # # [1] 0
     
     
     # ------ Create centroids by key (i.e., FTID), weighted by hake catch within tow. ---------
     # First remove tows with less than 1 mt of catch. Small catches in the fish tickets, that are not in the logbooks, are spread evenly onto all tows - not what we want!
     
     LB.2017.WA.OR.Hake <- LB.2017.WA.OR.Hake[LB.2017.WA.OR.Hake$Hake.mt >= 1.0 , ]  
     
     
     # Look at examples of the number of tows within the same key
     for( i in 36:70) 
        cat(i, dim(LB.2017.WA.OR.Hake[LB.2017.WA.OR.Hake$Key %in% LB.2017.WA.OR.Hake$Key[i],]), "\n\n")
     
     LB.2017.WA.OR.Hake[LB.2017.WA.OR.Hake$Key %in% LB.2017.WA.OR.Hake$Key[5],]
     
     
     # Sort LB.2017.WA.OR.Hake by Key
     LB.2017.WA.OR.Hake <- sort.f(LB.2017.WA.OR.Hake, 'Key')
     
     
     # Find the trip centroid by using a weighted mean on lat/long, where the weighting is hake weight within a tow
     LB.2017.WA.OR.Hake$Centroid_Lat <- NA
     LB.2017.WA.OR.Hake$Centroid_Long <- NA
     LB.2017.WA.OR.Hake$Num_Tows_FTID <- NA
     
     KEYS <- unique(LB.2017.WA.OR.Hake$Key)
     
     for( i in 1:length(KEYS))  {
     
        TF <- LB.2017.WA.OR.Hake$Key %in% KEYS[i]
     
        LB.2017.WA.OR.Hake$Centroid_Lat[TF] <- JRWToolBox::meanw(LB.2017.WA.OR.Hake$SET_LAT[TF], LB.2017.WA.OR.Hake$Hake.mt[TF], na.rm = TRUE)
        LB.2017.WA.OR.Hake$Centroid_Long[TF]  <- JRWToolBox::meanw(LB.2017.WA.OR.Hake$SET_LONG[TF], LB.2017.WA.OR.Hake$Hake.mt[TF], na.rm = TRUE)
        
        LB.2017.WA.OR.Hake$Num_Tows_FTID[TF] <- min(c(sum(!is.na(LB.2017.WA.OR.Hake$Centroid_Lat[TF])),
                                                    sum(!is.na(LB.2017.WA.OR.Hake$Centroid_Long[TF]))))
     }
     
     # Look at the centroid and number of tows per FTID results
     LB.2017.WA.OR.Hake[LB.2017.WA.OR.Hake$Key %in% KEYS[20:26], c('Key', 'TOWNUM', 'SET_LAT', 'SET_LONG', 'Centroid_Lat', 'Centroid_Long', 'Hake.mt', 'Num_Tows_FTID')]
     
     
     # Calc Great Circle distance of tow locations from the trip centroid
     LB.2017.WA.OR.Hake$Dist_from_Centroid_nm <- NA
     
     N <- nrow(LB.2017.WA.OR.Hake)
     
     for ( i in 1:N) {
     
            JRWToobBox::bar(i, N) 
            LB.2017.WA.OR.Hake$Dist_from_Centroid_nm[i] <- Imap::gdist(LB.2017.WA.OR.Hake$SET_LONG[i], LB.2017.WA.OR.Hake$SET_LAT[i], 
                                                                  LB.2017.WA.OR.Hake$Centroid_Long[i], LB.2017.WA.OR.Hake$Centroid_Lat[i])
     }
     
     # Look at the distance from centroid results
     r(LB.2017.WA.OR.Hake[LB.2017.WA.OR.Hake$Key %in% KEYS[20:26], c('Key', 'SET_LAT', 'SET_LONG', 'Centroid_Lat', 'Centroid_Long', 'Hake.mt', 'Num_Tows_FTID', 'Dist_from_Centroid_nm')])
     
     
     # Find max distance from centroid by FTID, and find mean depth and the span for both bottom and net depth also by FTID
     LB.2017.WA.OR.Hake$Max_Dist_from_Centroid_nm <- NA
     LB.2017.WA.OR.Hake$Mean_BestBtmDepth.m <- NA
     LB.2017.WA.OR.Hake$Span_BestBtmDepth.m <- NA
     LB.2017.WA.OR.Hake$Mean_NetDepth.m <- NA
     LB.2017.WA.OR.Hake$Span_NetDepth.m <- NA
     
     for( i in 1:length(KEYS))  {
     
         TF <- LB.2017.WA.OR.Hake$Key %in% KEYS[i]
         
         LB.2017.WA.OR.Hake$Max_Dist_from_Centroid_nm[TF] <- max(LB.2017.WA.OR.Hake$Dist_from_Centroid_nm[TF], na.rm = TRUE)
         LB.2017.WA.OR.Hake$Mean_BestBtmDepth.m[TF] <- mean(LB.2017.WA.OR.Hake$BestBtmDepth.m[TF], na.rm = TRUE)
         LB.2017.WA.OR.Hake$Span_BestBtmDepth.m[TF] <- diff(range(LB.2017.WA.OR.Hake$BestBtmDepth.m[TF], na.rm = TRUE))
         LB.2017.WA.OR.Hake$Mean_NetDepth.m[TF] <- mean(LB.2017.WA.OR.Hake$NetDepth.m[TF], na.rm = TRUE)
         LB.2017.WA.OR.Hake$Span_NetDepth.m[TF] <- diff(range(LB.2017.WA.OR.Hake$NetDepth.m[TF], na.rm = TRUE))
     }
     
     # Look at max distance from centroid results
     r(LB.2017.WA.OR.Hake[LB.2017.WA.OR.Hake$Key %in% KEYS[20:26], c('Key', 'SET_LAT', 'SET_LONG', 'Centroid_Lat', 'Centroid_Long', 'Hake.mt', 'Num_Tows_FTID', 'Dist_from_Centroid_nm', 'Max_Dist_from_Centroid_nm')])
     
     # Checking for NA's
     dim(LB.2017.WA.OR.Hake[is.na(LB.2017.WA.OR.Hake$Max_Dist_from_Centroid_nm), ])
     # # [1]  0 67
     
     
     # Looking at large max distance from centroid data
     rbind(LB.2017.WA.OR.Hake[LB.2017.WA.OR.Hake$Max_Dist_from_Centroid_nm > 90 & LB.2017.WA.OR.Hake$Num_Tows_FTID >= 2, 
                         c('Key', 'SET_LAT', 'SET_LONG', 'Centroid_Lat', 'Centroid_Long', 'Hake.mt', 'Num_Tows_FTID', 'Dist_from_Centroid_nm', 'Max_Dist_from_Centroid_nm')],
       LB.2017.WA.OR.Hake[LB.2017.WA.OR.Hake$Max_Dist_from_Centroid_nm > 50 & LB.2017.WA.OR.Hake$Num_Tows_FTID > 2, 
                         c('Key', 'SET_LAT', 'SET_LONG', 'Centroid_Lat', 'Centroid_Long', 'Hake.mt', 'Num_Tows_FTID', 'Dist_from_Centroid_nm', 'Max_Dist_from_Centroid_nm')])
                      
       
     # Unique FTID with max dist from centroid to plot
     LB.2017.WA.OR.Hake_Uniq <- LB.2017.WA.OR.Hake[!duplicated(LB.2017.WA.OR.Hake$Key), c('Key', 'DDATE', 'Mean_BestBtmDepth.m', 'Span_BestBtmDepth.m', 'Mean_NetDepth.m', 'Span_NetDepth.m', 'Num_Tows_FTID', 'Centroid_Lat', 'Centroid_Long', 'Max_Dist_from_Centroid_nm')]
     
     # All the data
     LB.2017.WA.OR.Hake_Uniq[1:4, ]
     dim(LB.2017.WA.OR.Hake_Uniq)
     # # [1] 1173   10
     
     # Major fishery months only
     LB.2017.WA.OR.Hake_Uniq <- LB.2017.WA.OR.Hake_Uniq[months(LB.2017.WA.OR.Hake_Uniq$DDATE) %in% Months, ]
     dim(LB.2017.WA.OR.Hake_Uniq)
     # # [1] 1162   10
     
     
     # Hake 2017, months: May, Jun, Jul, Aug, Sep, Oct ### Circles are not to scale on the Lat/long scale - they are just relative to each other. ### (Note, scale.sixe arg back to default of 0.07)
     for(PNG in c(FALSE, TRUE)) {
     
        if(PNG)
           png('LB.2017.WA.OR.Hake_Max_Dist_from_Centroid.png', 1000, 1000)
        else    
           dev.new()
           
        imap(longrange = c(-131, -123), latrange = c(41.5, 49), zoom = FALSE)
        plot.bubble.zero.cross(LB.2017.WA.OR.Hake_Uniq[, c('Centroid_Long', 'Centroid_Lat', 'Max_Dist_from_Centroid_nm')], months(LB.2017.WA.OR.Hake_Uniq$DDATE), Months, add = TRUE, scale.size = 0.07, xDelta = -1,
             fill.col = c("green", "magenta", "dodgerblue", "cyan", "red", 'purple'), Circle.Area.Prop.to.Z = FALSE, legUnits = "Max tow nm from Trip Centroid (radius)", legLoc = c(0.2, 0.25), verbose = !PNG)
        
        if(PNG)
           dev.off()
        else
            JRWToolBox::dev.con()   
     }
     
     
     
     # -------- Now match all back to PacFIN_PWHT_BDS_2017.Major.Months.WA.OR --------
     
     PacFIN_PWHT_BDS_2017.Major.Months.WA.OR <- match.f(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR, LB.2017.WA.OR.Hake_Uniq, "Key", "Key", c("Mean_BestBtmDepth.m", "Span_BestBtmDepth.m", "Mean_NetDepth.m", 
                                                         "Span_NetDepth.m", "Num_Tows_FTID", "Centroid_Lat", "Centroid_Long", "Max_Dist_from_Centroid_nm"))
     
     # 14.2% not matched
     sum(is.na(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$Centroid_Lat))
     # # [1] 1396
     
     dim(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR)
     # # [1] 9842   77
     
     sum(is.na(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$Centroid_Lat))/nrow(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR)
     #  # [1] 0.1418411
     
     
                                                         
                                                         
     
     # WEIGHT_OF_LANDING_mt for 3 trips is less than 100 lbs (0.0454 mt) but all the rest are greater than 450 lbs (0.204 mt) - removing those 3 small trips
     data.frame(WEIGHT_OF_LANDING_mt = r(sort(unique(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$WEIGHT_OF_LANDING_mt)),3), 
                     WEIGHT_OF_LANDING_lb = r(2204.6 * sort(unique(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$WEIGHT_OF_LANDING_mt)),1))
                     
     # #     WEIGHT_OF_LANDING_mt WEIGHT_OF_LANDING_lb
     # # 1                  0.014                 31.0
     # # 2                  0.024                 52.0
     # # 3                  0.040                 89.0
     # # 4                  0.218                480.0
     # # 5                  0.230                507.0
     # # 6                  0.327                722.0
     # # 7                  0.528               1165.0
     # # 8                  0.665               1465.0
     # # 9                  0.921               2030.0
     # # 10                 1.031               2272.0
     # # 11                 1.246               2748.0
     # # 12                 1.743               3843.0
     # # 13                 2.659               5862.9
     # # 14                 3.215               7086.9
     # # 15                11.057              24375.7
     # # 16                16.950              37368.6
     # # 17                30.860              68034.3
     
     
     
     PacFIN_PWHT_BDS_2017.Major.Months.WA.OR <- PacFIN_PWHT_BDS_2017.Major.Months.WA.OR[PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$WEIGHT_OF_LANDING_mt > 0.2, ]
     
     
     # All month names            
     (Months_ALL <- months(as.Date(paste0("2017-",1:12, "-1"), format = c("%Y-%m-%d"))))
     
       
     # ---- Figures ----
     for(PNG in c(FALSE, TRUE)) {
     
        if(PNG)
           png('LB.2017.WA.OR.Hake_Length_Weight_by_Month_and_Sex.png', 1800, 1000)
        else    
           dev.new(width = 1800, height = 1000)
           
        print(xyplot(FISH_WEIGHT_kg ~ FISH_LENGTH_cm | factor(SAMPLE_MONTH, labels = Months_ALL[sort(unique(SAMPLE_MONTH))]) + SEX_CODE, 
                 data = PacFIN_PWHT_BDS_2017.Major.Months.WA.OR[PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$SEX_CODE %in% c('F', 'M'), ]))
        
        if(PNG)
           dev.off()
        else
           JRWToolBox::dev.con()   
     }
      
     
       
     for(PNG in c(FALSE, TRUE)) {
     
        if(PNG)
           png('LB.2017.WA.OR.Hake_Length_Age_by_Month_and_Sex.png', 1800, 1000)
        else    
           dev.new(width = 1800, height = 1000)
           
        print(xyplot(AGE_IN_YEARS ~ FISH_LENGTH_cm | factor(SAMPLE_MONTH, labels = Months_ALL[sort(unique(SAMPLE_MONTH))]) + SEX_CODE, 
                 data = PacFIN_PWHT_BDS_2017.Major.Months.WA.OR[PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$SEX_CODE %in% c('F', 'M'), ]))
      
        if(PNG)
           dev.off()
        else
           JRWToolBox::dev.con()   
     }
     
      
     # Plot the BDS DEPTH_AVERAGE_FATHOMS aganist the logbook of mean net depth (both in meters)
     for(PNG in c(FALSE, TRUE)) {
     
        if(PNG)
           png('Hake, BDS Average Depth vs Logbook Mean Net Depth.png', 1000, 1000)
        else    
           dev.new(width = 1000, height = 1000)
           
        plot(I(DEPTH_AVERAGE_FATHOMS/1.8288) ~ Mean_NetDepth.m, data = PacFIN_PWHT_BDS_2017.Major.Months.WA.OR, ylim = c(-3, 150), xlim = c(30, 110),
                                         xlab = "Average Net Depth from Logbook Data(m)", ylab = "Average Net Depth from BDS Data(m)")
        abline(0, 1, col = 'green')
     
        if(PNG)
           dev.off()
        else
           JRWToolBox::dev.con() 
     }
     
      
     # Plot the BDS DEPTH_AVERAGE_FATHOMS aganist the logbook Mean_NetDepth.m where the number of tows in the trip is one (Hence, this is just NetDepth.m.)
     for(PNG in c(FALSE, TRUE)) {
     
        if(PNG)
           png('Hake, BDS Average Depth vs Logbook Mean Net Depth; One tow within trip.png', 1000, 1000)
        else    
           dev.new(width = 1000, height = 1000)
           
        plot(I(DEPTH_AVERAGE_FATHOMS/1.8288) ~ Mean_NetDepth.m, data = PacFIN_PWHT_BDS_2017.Major.Months.WA.OR[PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$Num_Tows_FTID %in% 1, ],
                                         ylim = c(-3, 150), xlim = c(30, 110), xlab = "Average Net Depth from Logbook Data(m)", ylab = "Average Net Depth from BDS Data(m)")
        abline(0, 1, col = 'green')
     
        if(PNG)
           dev.off()
        else
           JRWToolBox::dev.con() 
     }
     
     
     # Plot of the span vs mean for logbook net depth
     dev.new(width = 1000, height = 1000)
     plot(Span_NetDepth.m ~ Mean_NetDepth.m, data = PacFIN_PWHT_BDS_2017.Major.Months.WA.OR)
     abline(0, 1, col = 'green')
     
      
     # Plot the BDS DEPTH_AVERAGE_FATHOMS aganist the logbook mean of best bottom depth
     dev.new(width = 1000, height = 1000)
     plot(I(DEPTH_AVERAGE_FATHOMS/1.8288) ~ Mean_BestBtmDepth.m, data = PacFIN_PWHT_BDS_2017.Major.Months.WA.OR)
     abline(0, 1, col = 'green')
       
     
     
     # Hake 2017, months: May, Jun, Jul, Aug, Sep, Oct ### Circles are not to scale on the Lat/long scale - they are just relative to each other. ### (Note, scale.sixe arg back to default of 0.07)
     for(PNG in c(FALSE, TRUE)) {
     
        if(PNG)
           png('LB.2017.WA.OR.Hake_Len_Stacked.png', 1000, 1000)
        else    
           dev.new()
           
        imap(longrange = c(-127, -123), latrange = c(41.5, 49), zoom = FALSE)
        plot.bubble.zero.cross(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR[, c('Centroid_Long', 'Centroid_Lat', 'FISH_LENGTH_cm')], PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$SAMPLE_MONTH, 
             add = TRUE, scale.size = 0.07, xDelta = 0, fill.col = c("green", "magenta", "dodgerblue", "cyan", "red", 'purple'), fill.col.alpha = 0.01, Circle.Area.Prop.to.Z = FALSE, legend = FALSE, cross.cex = 0, verbose = !PNG)
        
        if(PNG)
           dev.off()
        else
           JRWToolBox::dev.con() 
     }
     
     
     
     # Hake 2017 spread out by months: May, Jun, Jul, Aug, Sep, Oct ### Circles are not to scale on the Lat/long scale - they are just relative to each other. ### (Note, scale.sixe arg back to default of 0.07)
     for(PNG in c(FALSE, TRUE)) {
     
        if(PNG)
           png('LB.2017.WA.OR.Hake_Max_Len_Spread_Out.png', 1000, 1000)
        else    
           dev.new()
           
        imap(longrange = c(-131, -123), latrange = c(41.5, 49), zoom = FALSE)
        plot.bubble.zero.cross(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR[, c('Centroid_Long', 'Centroid_Lat', 'FISH_LENGTH_cm')], PacFIN_PWHT_BDS_2017.Major.Months.WA.OR$SAMPLE_MONTH, 
             add = TRUE, scale.size = 0.065, xDelta = -1.1, fill.col = c("green", "magenta", "dodgerblue", "cyan", "red", 'purple'), fill.col.alpha = 0.05, Circle.Area.Prop.to.Z = FALSE, 
             legUnits = "Length (cm)", cross.cex = 0, verbose = !PNG)
        
        if(PNG)
           dev.off()
        else
           JRWToolBox::dev.con() 
     }
     
     
     # Write out and save() the data
     PacFIN_PWHT_BDS_2017.Major.Months.WA.OR <- renum(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR)
     write.csv(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR,  file = 'PacFIN_PWHT_BDS_2017.Major.Months.WA.OR.csv', row.names = FALSE)
     save(PacFIN_PWHT_BDS_2017.Major.Months.WA.OR, file = 'PacFIN_PWHT_BDS_2017.Major.Months.WA.OR.RData')
         

  