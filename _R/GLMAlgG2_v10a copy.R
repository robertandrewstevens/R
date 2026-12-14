# Gen2 GLM Algorithm. Version 10a
# 4/30/13
# Jim Phelan
# Matlab code refactored into R by Robert A. Stevens, starting 11/11/13

# Assumes raw sensor units are mV.
# -Added transfer function of analog input circuitry of DSP controller
#   to simulate attenuation and anti-alias filtering.
#   Sample rate of input signal is now always expected to be 100 KSamp/sec. 
# -Added downsampling from input raw sample rate to DSP sample rate.
#   This eliminates the need to downsample with DownSample2_TxtData_vn.m.
# -Input raw sample rate is defined in first element of sens_raw.
#   Filename must end in _r.
# -Changed raw sensor data variable from "x" to "sens_raw" and removed "_t" from
#   saved filename to indicate that time column is no longer used.
# -Reduced resolution of sensor data to that of the DSP's A/D converter.
# -Changed thr_off to thr_min.  thr is never allowed to go below this.
# -Made threshold hysteresis dependent on thr to deal with scaling issues.
# -Added option of whether to make detail plots.
# -Added holdoff time after a strike before another strike can be detected.
# -4/17/12  Added model of GLSP input network consisting of grain loss
#   sensor series capacitance and GLSP analog input circuitry defined
#   in schematic HXE38572A.
#   Made minor changes in reference and high and low amplifier saturation voltages.
#   Moved some initial sections to improve organization.
# -4/30/13  Added effects caused by capacitance between data acquisition
#   harness and ground and capacitance between GLSP harness and ground.
#   This allows direct recorded sensor voltage (assumed by high impedance data
#   acquisition system) to be used more correctly.

# Analog input network: Define component and parameter values:
# Units are [V, A, Ohms, Farads] or [mV, mA, Ohms, Farads]:
Cs   <- 740e-12   # Series capacitance of sensor
Chd  <- 600e-12   # Capacitance between sensor data acquisition harness and ground.
Ch   <- 600e-12   # Capacitance between sensor-to-GLSP harness and ground.
C277 <- 0.1e-6 
C261 <- 0.1e-6 
R241 <- 7.5e3 
R229 <- 7.5e3 
R274 <- 26.1e3 
R269 <- 26.1e3 
C242 <- 330e-12 
R236 <- 25.5e3 
C269 <- 0.22e-6 
C273 <- 1500e-12
R279 <- 1.0e3
R286 <- 332
R280 <- 1.0e3
R84  <- 3.32e3
R232 <- 3.32e3
Voff <- 3000.0   # [mV]

# Analog input network: Equivalent components and parameters:
Ahd <- Chd/Cs + 1 # Correction factor for data acquisition harness capacitance
Ce1 <- 1/((1/(Cs + Ch)) + (1/C277) + (1/C261)) # Equivalent sensor series capacitance  
Re1 <- R241 + R229 # Equivalent sensor series resistance
As  <- Cs/(Cs + Ch) # Sensor voltage attenuation factor due to GLSP harness capacitance
A1  <- 1 + R274/R269 # Sensor current gain
A2  <- R232/(R232 + R84) # Final voltage attenuation before DSP

# Analog input network: Transfer functions of stages:

# G1: 1st ord HP converts sensor voltage to input current:
b1 <- c(Ce1, 0)
a1 <- c(Re1*Ce1, 1)
G1 <- b1/a1 # ss(tf(b1, a1)), ss = state-space, tf = transfer function

# G2: 1st ord LP converts input current to 1st amplifier voltage re. Voff:
b2 <- -A1*R236
a2 <- c(R236*C242, 1)
G2 <- b2/a2 # ss(tf(b2, a2)), ss = state-space, tf = transfer function

# G3: 2nd ord LP converts 1st amplifier voltage to 2nd amplifier voltage
# (both voltages re Voff)
b3 <- -R280/R279
a3 <- c((R280*R286*C273*C269), ((R286 + R280 + (R286*R280)/R279)*C273), 1)
G3 <- b3/a3 # ss(tf(b3, a3)), ss = state-space, tf = transfer function

# Complete network.  Voltage to voltage:
GLSPin <- G1 %*% G2 %*% G3
#GLSPin

# Define amplifier saturation limits:
sat_H <- 5600 # [mV]
sat_L <- 400  # [mV]

# Define DSP A/D converter constants:
Fs_dsp <- 50000 # [samp/s] Sample rate of DSP
adbits <- 12    # Number of A/D converter bits on DSP
adref  <- 3000  # [mV]

# DSP sampling parameters:
Fnyq_dsp <- Fs_dsp/2
T_dsp    <- 1/Fs_dsp

# Define strike detection algorithm constants:
# Try to find values that give the correct number of strikes (20, not 9)
F_bp          <- c(2000, 1000) # [Hz]  low and high cutoff frequencies of bp filter.
ord_bp        <- 4             # Order of hp and lp parts each.  Overall order is twice this.
tau_rect_lp   <- 0.01          # [s]
rect_lp_ic    <- 2             # [mV] Initial condition of sens_bp_rect filter
thr_fact      <- 3             # Multiplier to convert avg rectified signal to thr.
thr_min       <- 2             # [mV]  (*Maybe make this dependent on A/D resolution on DSP)
thr_hyst_fact <- 0.05          # 
thr_hyst_min  <- 1             # [mV]
tau_env_rise  <- 0.0001        # [s]
tau_env_decay <- 0.002         # [s]
t_hold        <- 0.002         # Holdoff period following strike start before another can occur [s]

# Get raw sensor data.
# (Data must be recorded with sensor connected to high impedance load.)  
# Data is in sens_raw.
# First element contains sample rate [samples/s].  
# Remaining elements contain sensor outputs [mV].
library(R.matlab)
matFile <- readMat('GLSRawData.mat')
names(matFile)
matFile$FileName
str(matFile)
str(matFile$sens.raw)
head(matFile$sens.raw)
sens_raw <- matFile$sens.raw
sens_raw[1]
# can't find the samply rate in sens.raw
# skip for now and see if that causes problems
# Fs_raw <- sens_raw[1] # First element is raw sample rate [samples/s].
# Fs_raw
# if(Fs_raw < 20000) {
# 		Fs_raw <- 100000
# }
#sens_raw <- sens_raw[2:end] # Remaining elements are sensor data [mV].
nsamp_raw <- length(sens_raw)
nsamp_raw
t_raw <- c(0:(nsamp_raw - 1))/Fs_raw # Raw time data vector - need Fs_raw???

# ***** stopped here *****

# Analog input network: Simulate transformation of direct recorded raw sensor signal:
sens_anal <- A2*(lsim(GLSPin, As*Ahd*sens_raw, t_raw) + Voff) # [mV]

# Digital filter and misc coefficients:
# bp[1] = b_bp in Matlab and bp[2] = a_bp in Matlab???  Next to check "butter" data strcture (if availalbe)
bp <- butter(ord_bp, F_bp/Fnyq_dsp)
# rect[1] = b_rect in Matlab and rect[2] = a_rect in Matlab???  Next to check "butter" data strcture (if availalbe)
rect <- butter(1, (1/(2*pi*tau_rect_lp))/Fnyq_dsp) 
a_env_rise <- T_dsp/tau_env_rise
a_env_decay <- 1 - T_dsp/tau_env_decay

# Limit sens_anal to be between saturation limits:
sens_anal[sens_anal > sat_H] <- sat_H # Limit high elements
sens_anal[sens_anal < sat_L] <- sat_L # Limit low elements

# A/D converter of DSP:
# Downsample from raw to dsp sample rate:
sens_anal_dsp <- downsample(sens_anal, round(Fs_raw/Fs_dsp))

# Limit sens_anal_dsp to not exceed adref:
sens_anal_dsp[sens_anal_dsp > adref] <- adref

# Scale to A/D counts and round to nearest integer to produce A/D integer resolution.
# This is the result of the A/D converter:
sens_dsp_int <- round(sens_anal_dsp*((2^adbits - 1)/adref))

# Rescale A/D converter counts back to mV and subtract offset to recover signed
# floating point number:
sens_dsp <- sens_dsp_int*adref/(2^adbits - 1) - adref/2

# Initialize strike detection algorithm variables:
nsamp_dsp <- length(sens_dsp)
nsec <- ceil(nsamp_dsp/Fs_dsp)
env <- rep(0, nsamp_dsp) # zeros(nsamp_dsp, 1) 
strikes <- false(nsamp_dsp, 1)
t_dsp <- t(c(0:(nsamp_dsp - 1)))/Fs_dsp # DSP data time vector
n_hold <- floor(t_hold*Fs_dsp) # Number of samples of holdoff period between strikes
i_hold <- 0 # Holdoff samples left before next strike allowed
strike_active <- FALSE
strike_start <- FALSE
total_strikes <- 0
strikes_per_sec <- matrix(0, nrow = nsec, ncol = 2) # zeros(nsec, 2) # col 1: time [s], col 2: strikes
isec <- 1
isamp_thissec <- 1

# Strike detection algorithm:
# BP filter sensor data:
sens_bp <- filter(b_bp, a_bp, sens_dsp)

# Rectify BP filtered signal:
sens_bp_rect <- abs(sens_bp)

# Filter rectified signal to estimate noise, compute threshold:
thr <- filter(b_rect, a_rect, sens_bp_rect, rect_lp_ic)*thr_fact
thr[thr < thr_min] <- thr_min # Keep at or above thr_min

# Initial condition of envelope rise filter:
env[1] <- sens_bp_rect[1]

# Loop to compute envelope:
for(i in 2:nsamp_dsp) {
  im1 <- i - 1
  if(sens_bp_rect[i] > env[im1]) { # env rising
    env[i] <- env[im1] + a_env_rise*(sens_bp_rect[i] - env[im1])
	}
  else { # env decaying
    env[i] <- a_env_decay*env[im1]
  }
}

# Loop to detect and count strikes:
for(i in 1:nsamp_dsp) {
  if (!strike_active) # env below thr last time
    thr_hyst <- thr[i]*thr_hyst_fact # thr_hyst proportional to threshold
    thr_hyst[thr_hyst < thr_hyst_min] <- thr_hyst_min # Limit thr_hyst to min
    if(env[i] >= thr[i] + thr_hyst) { # env above thr this time
      strike_active <- TRUE
      if(i_hold <= 0) { # Holdoff inactive, new strike occurred
        i_hold <- n_hold # start holdoff
        strike_start <- TRUE
        total_strikes <- total_strikes + 1
        strikes_per_sec(isec, 2) <- strikes_per_sec(isec, 2) + 1
        strikes[i] <- true
      }
    }
    else { # env below thr this time
      strike_start = FALSE
  }
  else { # env above thr last time
    strike_start <- FALSE
    if(env[i] < thr[i]) { # env below thr this time
      strike_active <- FASLE
    }
  }
  if(isamp_thissec < Fs_dsp) { # 1 s interval not complete
    isamp_thissec <- isamp_thissec + 1
	}
  else { # 1 s interval complete
    isamp_thissec <- 1
    if (isec < nsec) {
      isec <- isec + 1
      strikes_per_sec(isec, 1) <- isec - 1
    }
  }
  if(i_hold > 0) { # Holdoff active, decrement
    i_hold <- i_hold - 1
  }
}

# Normalize strike rate in last interval in case it was not a full 1 sec:
strikes_per_sec(isec, 2) <- round((Fs_dsp/isamp_thissec)*strikes_per_sec(isec, 2))

# Display strikes during each sec:
strikes_per_sec

# Display total strikes:
total_strikes

# Compute and display overall average strike rate:
avg_strikes_per_sec <- round(total_strikes*Fs_dsp/nsamp_dsp)

# Plots
detail_plots <- TRUE
if (detail_plots) {
    figure(1)
    plot(t_raw, sens_raw, t_raw, sens_anal - adref/2)
    figure(2)
    plot(t_raw, sens_anal - adref/2, t_dsp,sens_dsp)
    figure(3)
    plot(t_dsp, sens_dsp, t_dsp,sens_bp)
    figure(4)
    plot(t_dsp, sens_bp_rect, t_dsp,thr, t_dsp, env, t_dsp, strikes*100)
}
figure(5)
plot(strikes_per_sec[ , 1], strikes_per_sec[ , 2])

cat("Done\n")
