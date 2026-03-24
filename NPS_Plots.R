library(plotly)
library(readxl)

Benefit <- read_excel("Benefit.xlsx")
Cost <- read_excel("Cost.xlsx")

## Plot against Pay level
#par(mfrow=c(2,1))
par(pty = "s")
plot(Benefit$Lev_OPS~Benefit$Level, type = 'l', xlab = "Pay Level", ylab = "Pension (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(25,300))
lines(Benefit$Lev_NPS~Benefit$Level, type = 'l', col = "red", lwd = 2)
legend("topleft", legend = c("OPS", "NPS"), col = c("blue", "red"), lwd = 2)
title(main = "Employee Benefits", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

plot(Cost$Lev_OPS~Cost$Level, type = 'l', xlab = "Pay Level", ylab ="Fiscal Cost (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(25,300))
lines(Cost$Lev_NPS~Cost$Level, type = 'l', col = "red", lwd = 2)
lines(Cost$Lev_Hybrid~Cost$Level, type = 'l', col = "green", lwd = 2)
legend("topleft", legend = c("OPS", "NPS", "Hybrid"), col = c("blue", "red", "green"), lwd = 2)
title(main = "Fiscal Cost", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

## Plot against Service Years
plot(Benefit$Ser_OPS~Benefit$Service_Period, type = 'l', xlab = "Service Years", ylab = "Pension (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(50, 250))
lines(Benefit$Ser_NPS~Benefit$Service_Period, type = 'l', col = "red", lwd = 2)
legend("topleft", legend = c("OPS", "NPS"), col = c("blue", "red"), lwd = 2)
title(main = "Employee Benefits", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

plot(Cost$Ser_OPS~Cost$Service_Year, type = 'l', xlab = "Service Years", ylab ="Fiscal Cost (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(-25,150))
lines(Cost$Ser_NPS~Cost$Service_Year, type = 'l', col = "red", lwd = 2)
lines(Cost$Ser_Hybrid~Cost$Service_Year, type = 'l', col = "green", lwd = 2)
legend("topleft", legend = c("OPS", "NPS", "Hybrid"), col = c("blue", "red", "green"), lwd = 2)
title(main = "Fiscal Cost", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

## Plot against Retirement Years
plot(Benefit$Ret_OPS~Benefit$Retirement_Years, type = 'l', xlab = "Retirement Years", ylab = "Pension (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(50, 150))
lines(Benefit$Ret_NPS~Benefit$Retirement_Years, type = 'l', col = "red", lwd = 2)
legend("bottomright", legend = c("OPS", "NPS"), col = c("blue", "red"), lwd = 2)
title(main = "Employee Benefits", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

plot(Cost$Ret_OPS~Cost$Retirement_Years, type = 'l', xlab = "Retirement Years", ylab ="Fiscal Cost (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(0,150))
lines(Cost$Ret_NPS~Cost$Retirement_Years, type = 'l', col = "red", lwd = 2)
lines(Cost$Ret_Hybrid~Cost$Retirement_Years, type = 'l', col = "green", lwd = 2)
legend("topleft", legend = c("OPS", "NPS", "Hybrid"), col = c("blue", "red", "green"), lwd = 2)
title(main = "Fiscal Cost", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

## Plot against interest rate
plot(Benefit$Rate_OPS~Benefit$Rate, type = 'l', xlab = "Average Annual Market Interest Rate (%)", ylab = "Pension (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(75, 225))
lines(Benefit$Rate_NPS~Benefit$Rate, type = 'l', col = "red", lwd = 2)
legend("topleft", legend = c("OPS", "NPS"), col = c("blue", "red"), lwd = 2)
title(main = "Employee Benefits", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

plot(Cost$Rate_OPS~Cost$Rate, type = 'l', xlab = "Average Annual Market Interest Rate (%)", ylab ="Fiscal Cost (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(-100,150))
lines(Cost$Rate_NPS~Cost$Rate, type = 'l', col = "red", lwd = 2)
lines(Cost$Rate_Hybrid~Cost$Rate, type = 'l', col = "green", lwd = 2)
abline(h = 0)
legend("bottomleft", legend = c("OPS", "NPS", "Hybrid"), col = c("blue", "red", "green"), lwd = 2)
title(main = "Fiscal Cost", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

## Plot against Discount Factor
plot(Benefit$DF_OPS~Benefit$DF, type = 'l', xlab = "Discount Factor (%)", ylab = "Pension (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(25, 500))
lines(Benefit$DF_NPS~Benefit$DF, type = 'l', col = "red", lwd = 2)
legend("topright", legend = c("OPS", "NPS"), col = c("blue", "red"), lwd = 2)
title(main = "Employee Benefits", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

plot(Cost$DF_OPS~Cost$DF, type = 'l', xlab = "Discount Factor (%)", ylab ="Fiscal Cost (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(25,500))
lines(Cost$DF_NPS~Cost$DF, type = 'l', col = "red", lwd = 2)
lines(Cost$DF_Hybrid~Cost$DF, type = 'l', col = "green", lwd = 2)
legend("topright", legend = c("OPS", "NPS", "Hybrid"), col = c("blue", "red", "green"), lwd = 2)
title(main = "Fiscal Cost", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

## Plot against Pay-commission
plot(Benefit$PC_OPS~Benefit$PC_year, type = 'l', xlab = "Pay commission year", ylab = "Pension (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(50, 150))
lines(Benefit$PC_NPS~Benefit$PC_year, type = 'l', col = "red", lwd = 2)
legend("topright", legend = c("OPS", "NPS"), col = c("blue", "red"), lwd = 2)
title(main = "Employee Benefits", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

plot(Cost$PC_OPS~Cost$PC_Year, type = 'l', xlab = "Pay commission year", ylab ="Fiscal Cost (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(25,150))
lines(Cost$PC_NPS~Cost$PC_Year, type = 'l', col = "red", lwd = 2)
lines(Cost$PC_Hybrid~Cost$PC_Year, type = 'l', col = "green", lwd = 2)
legend("topright", legend = c("OPS", "NPS", "Hybrid"), col = c("blue", "red", "green"), lwd = 2)
title(main = "Fiscal Cost", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

# Additional Plots
Extra <- read_excel("Extra.xlsx")

#for retirement years
plot(Extra$Ret_OPS_35~Extra$`Retirement Years`, type = 'l', xlab = "Retirement Years", ylab ="Fiscal Cost (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(-25,150))
lines(Extra$Ret_NPS_35~Extra$`Retirement Years`, type = 'l', col = "red", lwd = 2)
lines(Extra$Ret_Hybrid_35~Extra$`Retirement Years`, type = 'l', col = "green", lwd = 2)
legend("topleft", legend = c("OPS", "NPS", "Hybrid"), col = c("blue", "red", "green"), lwd = 2)
title(main = "35 year service", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

plot(Extra$Ret_OPS_25~Extra$`Retirement Years`, type = 'l', xlab = "Retirement Years", ylab ="Fiscal Cost (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(-25,150))
lines(Extra$Ret_NPS_25~Extra$`Retirement Years`, type = 'l', col = "red", lwd = 2)
lines(Extra$Ret_Hybrid_25~Extra$`Retirement Years`, type = 'l', col = "green", lwd = 2)
legend("topleft", legend = c("OPS", "NPS", "Hybrid"), col = c("blue", "red", "green"), lwd = 2)
title(main = "25 year service", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

# for interest rate
plot(Extra$Rate_OPS_35~Extra$Rate, type = 'l', xlab = "Average Annual Market Interest Rate (%)", ylab ="Fiscal Cost (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(-125,125))
lines(Extra$Rate_NPS_35~Extra$Rate, type = 'l', col = "red", lwd = 2)
lines(Extra$Rate_Hybrid_35~Extra$Rate, type = 'l', col = "green", lwd = 2)
legend("bottomleft", legend = c("OPS", "NPS", "Hybrid"), col = c("blue", "red", "green"), lwd = 2)
abline(h = 0)
title(main = "35 year service", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

plot(Extra$Rate_OPS_25~Extra$Rate, type = 'l', xlab = "Average Annual Market Interest Rate (%)", ylab ="Fiscal Cost (in lakh rupees)", lwd = 2, col = "blue", bty = 'L', ylim = c(-125,125))
lines(Extra$Rate_NPS_25~Extra$Rate, type = 'l', col = "red", lwd = 2)
lines(Extra$Rate_Hybrid_25~Extra$Rate, type = 'l', col = "green", lwd = 2)
legend("bottomleft", legend = c("OPS", "NPS", "Hybrid"), col = c("blue", "red", "green"), lwd = 2)
abline(h = 0)
title(main = "25 year service", col.main = "blue")
box(col = "black", lwd = 2)
grid(nx = NULL, ny = NULL, col = "lightgrey", lty = "dotted")

NPS_returns <- read_excel("NPS_returns.xlsx", 
                          col_types = c("date", "numeric", "numeric", 
                                        "numeric", "numeric", "numeric", 
                                        "numeric", "numeric", "numeric"))

plot(NPS_returns$Return~NPS_returns$Month, type = 'l', xlab = "Time", ylab = "NPS Returns", sub = "Source: NPS Trust", lwd = 3, bty = 'L')

nps<-NPS_returns
nps[,4]<-100*nps[,4]
plot(nps$Return~nps$Month, type = 'l', xlab = "Time", ylab = "NPS Returns (%)", sub = "Source: NPS Trust", lwd = 3, bty = 'L')
