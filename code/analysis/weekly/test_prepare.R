source('code/no_epsilon_rerun_20261123/prepare_inputs.R')
H <- data.frame(H_S=c(1L,1L,1L,1L,0L),H_E=c(1L,1L,1L,1L,0L),
                sc_in_usd=c(5,5.0000001,10,6,0),sc_out_usd=c(5,5,0,4,0))
H$eth_in_usd<-H$sc_in_usd; H$eth_out_usd<-H$sc_out_usd
H$A_S<-H$sc_in_usd+H$sc_out_usd; H$A_E<-H$A_S
H$I_S<-ifelse(H$A_S>0,(H$sc_in_usd-H$sc_out_usd)/H$A_S,NA_real_); H$I_E<-H$I_S
H$M_S_raw<-abs(H$I_S); H$M_S<-c(0,0,1,0,NA_real_); H$M_E<-H$M_S
H$D_S<-c(NA,NA,1L,NA,NA); H$D_E<-H$D_S; H$balanced_S<-c(1L,1L,0L,1L,0L)
z<-raw_panel(H)
stopifnot(z$M_S[1]==0,z$M_S[2]>0,z$M_S[2]<1e-6,z$M_S[3]==1,z$M_S[4]==.2,is.na(z$M_S[5]),
          identical(z$balanced_S,c(1L,0L,0L,0L,0L)),identical(z$M_S,H$M_S_raw),identical(z$A_S,H$A_S))
cat('PASS exact zero, tiny positive, one-sided, prefilter-flag reversal, inactivity, and unchanged flows\n')
