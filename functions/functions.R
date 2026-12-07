#### FUNCTIONS FOR KETAMINE REVIEW ####

## CONVERT MEDIANS AND IQR TO MEANS AND SD ###
median_iqr_conversion <- function(input_data, mean.e, mean.c, sd.e, sd.c, median.e, median.c,iqr.low.e,iqr.high.e,iqr.low.c,iqr.high.c,n.e,n.c){
  
  data <- input_data
  
  data$mean.e <- mean.e
  data$mean.c <- mean.c
  data$median.e <- median.e
  data$median.c <- median.c
  data$iqr.high.e <- iqr.high.e
  data$iqr.low.e <- iqr.low.e
  data$iqr.high.c <- iqr.high.c
  data$iqr.low.c <- iqr.low.c
  data$n.e <- n.e
  data$n.c <- n.c
  data$sd.e <- sd.e
  data$sd.c <- sd.c
 
  nn.e <- c()
  nn.c <- c()
  Q.e <- round((n.e-1)/4,0)
  Q.c <- round((n.c-1)/4,0)
  
  nn <- c(0.990, 1.144, 1.206, 1.239, 1.260, 1.274, 1.284, 1.292, 1.298, 1.303,
          1.307, 1.311, 1.313, 1.316, 1.318, 1.320, 1.322, 1.323, 1.324, 1.326,
          1.327, 1.328, 1.329, 1.330, 1.330, 1.331, 1.332, 1.332, 1.333, 1.333,
          1.334, 1.334, 1.335, 1.335, 1.336, 1.336, 1.336, 1.337, 1.337, 1.337,
          1.338, 1.338, 1.338, 1.338, 1.339, 1.339, 1.339, 1.339, 1.339, 1.340)
  
  nn.e <- ifelse(Q.e > 0 & Q.e <= 50, nn[Q.e], 1.35)
  
  nn.c <- ifelse(Q.c > 50 & Q.e <=50, nn[Q.c], 1.35)
  
  data <- data %>%
    mutate(mean.e = if_else(!is.na(median.e) & is.na(mean.e),(iqr.low.e+median.e+iqr.high.e)/3,mean.e)) %>%
    mutate(mean.c = if_else(!is.na(median.c) & is.na(mean.c),(iqr.low.c+median.c+iqr.high.c)/3,mean.c)) %>%
    mutate(sd.e = if_else(!is.na(iqr.high.e) & is.na(sd.e), (iqr.high.e-iqr.low.e)/nn.e, sd.e)) %>%
    mutate(sd.c = if_else(!is.na(iqr.high.c) & is.na(sd.c), (iqr.high.c-iqr.low.c)/nn.c, sd.c))
    
  return(data)
}

### CONVERT OPIOIDS TO INTRAVENOUS MORPHINE EQUIVALENTS ###
opioid_conversion <- function(input_data, mean.e, sd.e, mean.c, sd.c, type.of.opioid, route.of.administration){
  
  data <- input_data
  
  data$morphine.equivalent.mean.e <- c()
  data$morphine.equivalent.mean.c <- c()
  data$morphine.equivalent.sd.e <- c()
  data$morphine.equivalent.sd.c <- c()
  
  #MEAN EXPERIMENTAL
  data <- data %>%
    mutate(morphine.equivalent.mean.e = case_when(type.of.opioid == "Morphine" & route.of.administration == "PO" ~ mean.e*0.33,
                                                  type.of.opioid == "Morphine" & route.of.administration == "OR" ~ mean.e*0.33,
                                                  type.of.opioid == "Morphine" & route.of.administration == "IV" ~ mean.e,
                                                  type.of.opioid == "Fentanyl" & route.of.administration == "IV" ~ mean.e*100,
                                                  type.of.opioid == "Tramadol" & route.of.administration == "IV" ~ mean.e/5,
                                                  type.of.opioid == "Sufentanil" & route.of.administration == "IV" ~ mean.e*1000,
                                                  type.of.opioid == "Oxycodone" & route.of.administration == "PO" ~ mean.e*0.5,
                                                  type.of.opioid == "Oxycodone" & route.of.administration == "IV" ~ mean.e*1.33))
  #MEAN CONTROL
  data <- data %>%
    mutate(morphine.equivalent.mean.c = case_when(type.of.opioid == "Morphine" & route.of.administration == "PO" ~ mean.c*0.33,
                                                  type.of.opioid == "Morphine" & route.of.administration == "OR" ~ mean.c*0.33,
                                                  type.of.opioid == "Morphine" & route.of.administration == "IV" ~ mean.c,
                                                  type.of.opioid == "Fentanyl" & route.of.administration == "IV" ~ mean.c*100,
                                                  type.of.opioid == "Tramadol" & route.of.administration == "IV" ~ mean.c/5,
                                                  type.of.opioid == "Sufentanil" & route.of.administration == "IV" ~ mean.c*1000,
                                                  type.of.opioid == "Oxycodone" & route.of.administration == "PO" ~ mean.c*0.5,
                                                  type.of.opioid == "Oxycodone" & route.of.administration == "IV" ~ mean.c*1.33))
  
  #SD EXPERIMENTAL
  data <- data %>%
    mutate(morphine.equivalent.sd.e = case_when(type.of.opioid == "Morphine" & route.of.administration == "PO" ~ sd.e*0.33,
                                                type.of.opioid == "Morphine" & route.of.administration == "OR" ~ sd.e*0.33,
                                                type.of.opioid == "Morphine" & route.of.administration == "IV" ~ sd.e,
                                                type.of.opioid == "Fentanyl" & route.of.administration == "IV" ~ sd.e*100,
                                                type.of.opioid == "Tramadol" & route.of.administration == "IV" ~ sd.e/5,
                                                type.of.opioid == "Sufentanil" & route.of.administration == "IV" ~ sd.e*1000,
                                                type.of.opioid == "Oxycodone" & route.of.administration == "PO" ~ sd.e*0.5,
                                                type.of.opioid == "Oxycodone" & route.of.administration == "IV" ~ sd.e*1.33))       
  
  #SD CONTROL
  data <- data %>%
    mutate(morphine.equivalent.sd.c = case_when(type.of.opioid == "Morphine" & route.of.administration == "PO" ~ sd.c*0.33,
                                                type.of.opioid == "Morphine" & route.of.administration == "OR" ~ sd.c*0.33,
                                                type.of.opioid == "Morphine" & route.of.administration == "IV" ~ sd.c,
                                                type.of.opioid == "Fentanyl" & route.of.administration == "IV" ~ sd.c*100,
                                                type.of.opioid == "Tramadol" & route.of.administration == "IV" ~ sd.c/5,
                                                type.of.opioid == "Sufentanil" & route.of.administration == "IV" ~ sd.c*1000,
                                                type.of.opioid == "Oxycodone" & route.of.administration == "PO" ~ sd.c*0.5,
                                                type.of.opioid == "Oxycodone" & route.of.administration == "IV" ~ sd.c*1.33))
  
   return(data)
}

### CONVERT NRS TO VAS ###
VAS_to_NRS <- function(input_data, 
                       mean.e, sd.e, n.e,
                       mean.c, sd.c, n.c,
                       type.of.pain){
  data <- input_data
  data$VAS.mean.e <- NA
  data$VAS.mean.c <- NA
  data$VAS.sd.e <- NA
  data$VAS.sd.c <- NA

#Experimental group mean conversion
 data <- data %>%
   mutate(VAS.mean.e = case_when(type.of.pain == "NRS" ~ mean.e*10,
                                 type.of.pain == "VAS" ~ mean.e)) %>%
   mutate(VAS.mean.c = case_when(type.of.pain == "NRS" ~ mean.c*10,
                                 type.of.pain == "VAS" ~ mean.c)) %>%
   mutate(VAS.sd.e = case_when(type.of.pain == "NRS" ~ sd.e*10,
                               type.of.pain == "VAS" ~ sd.e)) %>%
   mutate(VAS.sd.c = case_when(type.of.pain == "NRS" ~ sd.c*10,
                               type.of.pain == "VAS" ~ sd.c))
 
  return(data)
}

### SENSITIVITY ANALYSIS CONTINUOUS OUTCOMES ###
sensitivity_analyses_cont <- function(input_data, mean.e, sd.e, randomised.e, analysed.e, 
                                           mean.c, sd.c, randomised.c, analysed.c){
  
  data <- input_data  #data.frame input
  temp_data <- input_data #Store temporary data
  
  # Data related to the experimental group
  temp_data$n1.e <- analysed.e  #n.e is the number of participants analysed for the outcome
  temp_data$n2.e <- randomised.e-analysed.e #diff between randomised and analysed
  temp_data$m1.e <- mean.e #mean.e is the mean of the experimental group
  temp_data$sd1.e <- sd.e  #sd.e is the standard deviation of the experimental group
  temp_data$m2.w.e <- NA
  temp_data$m2.b.e <- NA
  temp_data$m2_comb.w.e <- NA
  temp_data$m2_comb.b.e <- NA
  temp_data$sd2.e <- 0
  temp_data$sd2_comb.e <- NA
  temp_data$mean_plus_2sd.e <- NA
  temp_data$mean_minus_2sd.e <- NA
  temp_data$sensitivity.sd.e <- NA
  
  # Computations for the experimental group
  for (i in 1:length(temp_data$n1.e)){
    temp_data$m2.b.e[i] <- temp_data$m1.e[i]+2*temp_data$sd1.e[i]
    temp_data$m2.w.e[i] <- temp_data$m1.e[i]-2*temp_data$sd1.e[i]
    temp_data$m2_comb.b.e[i] <- ((temp_data$m1.e[i]*temp_data$n1.e[i])+(temp_data$n2.e[i]*temp_data$m2.b.e[i]))/(temp_data$n1.e[i]+temp_data$n2.e[i])
    temp_data$m2_comb.w.e[i] <- ((temp_data$m1.e[i]*temp_data$n1.e[i])+(temp_data$n2.e[i]*temp_data$m2.w.e[i]))/(temp_data$n1.e[i]+temp_data$n2.e[i])
    temp_data$sd2_comb.e[i] <- sqrt((((temp_data$n1.e[i]-1)*temp_data$sd1.e[i]^2+((temp_data$n1.e[i]*temp_data$n2.e[i])/(temp_data$n1.e[i]+temp_data$n2.e[i]))*(temp_data$m1.e[i]^2+temp_data$m2.b.e[i]^2-2*temp_data$m1.e[i]*temp_data$m2.b.e[i]))/(temp_data$n1.e[i]+temp_data$n2.e[i]-1)))
    temp_data$mean_plus_2sd.e[i] <- temp_data$m2_comb.b.e[i]
    temp_data$mean_minus_2sd.e[i] <- temp_data$m2_comb.w.e[i]
    temp_data$sensitivity.sd.e[i] <- temp_data$sd2_comb.e[i]
  }
  
  # Data related to the control group
  temp_data$n1.c <- analysed.c  #n.c is the number of participants analysed in the control group for the outcome
  temp_data$n2.c <- randomised.c-analysed.c #n.r.c is the amount of participants randomised to the control group
  temp_data$m1.c <- mean.c #mean.c is the mean of the control group
  temp_data$sd1.c <- sd.c  #sd.c is the standard deviation of the control group
  temp_data$m2.w.c <- NA
  temp_data$m2.b.c <- NA
  temp_data$m2_comb.w.c <- NA
  temp_data$m2_comb.b.c <- NA
  temp_data$sd2.c <- 0
  temp_data$sd2_comb.c <- NA
  temp_data$mean_plus_2sd.c <- NA
  temp_data$mean_minus_2sd.c <- NA
  temp_data$sensitivity.sd.c <- NA
  
  # Computations for the control group
  for (i in 1:length(temp_data$n1.c)){
    temp_data$m2.b.c[i] <- temp_data$m1.c[i]+2*temp_data$sd1.c[i]
    temp_data$m2.w.c[i] <- temp_data$m1.c[i]-2*temp_data$sd1.c[i]
    temp_data$m2_comb.w.c[i] <- ((temp_data$m1.c[i]*temp_data$n1.c[i])+(temp_data$n2.c[i]*temp_data$m2.w.c[i]))/(temp_data$n1.c[i]+temp_data$n2.c[i])
    temp_data$m2_comb.b.c[i] <- ((temp_data$m1.c[i]*temp_data$n1.c[i])+(temp_data$n2.c[i]*temp_data$m2.b.c[i]))/(temp_data$n1.c[i]+temp_data$n2.c[i])
    temp_data$sd2_comb.c[i] <- sqrt((((temp_data$n1.c[i]-1)*temp_data$sd1.c[i]^2+((temp_data$n1.c[i]*temp_data$n2.c[i])/(temp_data$n1.c[i]+temp_data$n2.c[i]))*(temp_data$m1.c[i]^2+temp_data$m2.b.c[i]^2-2*temp_data$m1.c[i]*temp_data$m2.b.c[i]))/(temp_data$n1.c[i]+temp_data$n2.c[i]-1)))
    temp_data$mean_plus_2sd.c[i] <- temp_data$m2_comb.b.c[i]
    temp_data$mean_minus_2sd.c[i] <- temp_data$m2_comb.w.c[i]
    temp_data$sensitivity.sd.c[i] <- temp_data$sd2_comb.c[i]
  }
  temp_data <- data.frame(temp_data$mean_plus_2sd.e, temp_data$mean_minus_2sd.e, temp_data$sensitivity.sd.e, temp_data$mean_plus_2sd.c, temp_data$mean_minus_2sd.c, temp_data$sensitivity.sd.c)
  names(temp_data)[1:6] <- c("mean.plus.2sd.e","mean.minus.2sd.e", "sensitivity.sd.e",
                             "mean.plus.2sd.c","mean.minus.2sd.c", "sensitivity.sd.c")
  data <- data.frame(data, temp_data)
  return(data)
}

### SENSITIVITY ANALYSIS FUNCTION FOR BINARY OUTCOMES ###
sensitivity_analyses_bin <- function(input_data, 
                                     events.e, analysed.e, randomised.e,
                                     events.c, analysed.c, randomised.c){
  
  data <- input_data #input data
  
  # Experimental group
  n2.e <- randomised.e-analysed.e
  events.e <- events.e
  best.e <- c()
  worst.e <- c()
  
  for (i in 1:length(n2.e)){
    best.e[i] <- events.e[i]
    worst.e[i] <- events.e[i]+n2.e[i]
  }
  
  # Control group
  n2.c <- randomised.c-analysed.c
  events.c <- events.c
  best.c <- c()
  worst.c <- c()
  
  for (i in 1:length(n2.c)){
    best.c[i] <- events.c[i]
    worst.c[i] <- events.c[i]+n2.c[i]
  }
  data <- cbind(data,best.e,worst.e,best.c,worst.c)
  return(data)
}

### Minutes to hours
minutes_to_hours <- function(input_data,
                             mean.e, sd.e, n.e,
                             mean.c, sd.c, n.c,
                             duration.definition){
  data <- input_data
  data$duration.mean.e <- NA
  data$duration.mean.c <- NA
  data$duration.sd.e <- NA
  data$duration.sd.c <- NA
  
  data <- data %>%
    mutate(duration.mean.e = case_when(duration.definition == "Hours" ~ mean.e*60,
                                       duration.definition == "Minutes" ~ mean.e)) %>%
    mutate(duration.mean.c = case_when(duration.definition == "Hours" ~ mean.c*60,
                                       duration.definition == "Minutes" ~ mean.c)) %>%
    mutate(duration.sd.e = case_when(duration.definition == "Hours" ~ sd.e*60,
                                     duration.definition == "Minutes" ~ sd.e)) %>%
    mutate(duration.sd.c = case_when(duration.definition == "Hours" ~ sd.c*60,
                                     duration.definition == "Minutes" ~ sd.c))
  
  return(data)
}
