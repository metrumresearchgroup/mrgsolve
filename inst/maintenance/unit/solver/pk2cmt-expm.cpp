// Two compartment model, first-order absorption, AUC accumulator; 
// rate constants solved with the matrix exponential (k2expm, solver = "expm").
// CL scales with body weight (allometric, exponent 0.75).
$PLUGIN k2expm

$PARAM TVCL = 1.2, V2 = 20, Q = 2, V3 = 10, KA = 1, WT = 70

$CMT EV CENT PERIPH AUC

$GLOBAL
#define CP (CENT/V2)

$MAIN
double CL = TVCL * pow(WT/70.0, 0.75);
double K12 = KA;
double K20 = CL/V2;
double K23 = Q/V2;
double K32 = Q/V3;

$ODE
// hold AUC when advancing to steady state
dxdt_AUC = SS_ADVANCE ? 0 : CP;

$CAPTURE CP CL
