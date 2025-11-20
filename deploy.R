install.packages('rsconnect')

library(rsconnect)
rsconnect::setAccountInfo(name='salehan',
                          token='F41014141BBB9AA8D794BFFFCD049593',
                          secret='OO+jhGuK10qH479Pss07LcYS4ifEbbPjGltKRtSx')



rsconnect::deployApp('C:/Users/SCPL/Desktop/SU_DASHBOARD')