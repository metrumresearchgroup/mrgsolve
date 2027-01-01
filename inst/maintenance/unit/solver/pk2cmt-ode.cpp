// Two compartment model, first-order absorption, AUC accumulator; ODEs.
// Reused for lsoda, tsit and vern with update(mod, solver = ).
// CL scales with body weight (allometric, exponent 0.75); F, ALAG, D and R
// are modeled for the EV and CENT compartments.
$PARAM TVCL = 1.2, V2 = 20, Q = 2, V3 = 10, KA = 1, WT = 70

// Dosing features; off by default and turned on with data columns
// F1/F2: bioavailability for EV/CENT; ALAG1/ALAG2: lag time for EV/CENT
// DUR2/RATE2: duration/rate for CENT when rate = -2 (D) or -1 (R) in the data
$PARAM F1 = 1, F2 = 1, ALAG1 = 0, ALAG2 = 0, DUR2 = 0, RATE2 = 0

$CMT EV CENT PERIPH AUC

$GLOBAL
#define CP (CENT/V2)

$MAIN
double CL = TVCL * pow(WT/70.0, 0.75);
F_EV = F1;
F_CENT = F2;
ALAG_EV = ALAG1;
ALAG_CENT = ALAG2;
// duration and rate depend on weight so that individuals differ
D_CENT = DUR2 * WT/70.0;
R_CENT = RATE2 * WT/70.0;

$ODE
dxdt_EV = -KA*EV;
dxdt_CENT = KA*EV - (CL+Q)/V2*CENT + Q/V3*PERIPH;
dxdt_PERIPH = Q/V2*CENT - Q/V3*PERIPH;
// hold AUC when advancing to steady state
dxdt_AUC = SS_ADVANCE ? 0 : CP;

$CAPTURE CP CL
