$PARAM @annotated @input
CL   :  1 : Clearance (volume/time)
V2   : 20 : Central volume (volume)
Q    :  2 : Inter-compartmental clearance (volume/time)
V3   : 10 : Peripheral volume of distribution (volume)
KA   :  1 : Absorption rate constant (1/time)

$CMT @annotated
EV     : Extravascular compartment (mass)
CENT   : Central compartment (mass)
PERIPH : Peripheral compartment (mass) 
AUC    : Area under the plasma concentration curve (mass*time/volume)

$GLOBAL
#define CP (CENT/V2)

$MAIN
double K12 = KA;
double K20 = CL/V2;
double K23 = Q/V2;
double K32 = Q/V3;

$LINCMT
// hold AUC when advancing to steady state
dxdt_AUC = SS_ADVANCE ? 0.0 : CP;

$CAPTURE @annotated
CP : Plasma concentration (mass/volume)
