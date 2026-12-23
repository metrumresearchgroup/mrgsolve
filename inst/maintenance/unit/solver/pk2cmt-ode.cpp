// Two compartment model, first-order absorption, AUC accumulator; ODEs.
// Reused for lsoda, tsit and vern with update(mod, solver = ).
// CL scales with body weight (allometric, exponent 0.75).
$PARAM TVCL = 1.2, V2 = 20, Q = 2, V3 = 10, KA = 1, WT = 70

$CMT EV CENT PERIPH AUC

$GLOBAL
#define CP (CENT/V2)

$MAIN
double CL = TVCL * pow(WT/70.0, 0.75);

$ODE
dxdt_EV = -KA*EV;
dxdt_CENT = KA*EV - (CL+Q)/V2*CENT + Q/V3*PERIPH;
dxdt_PERIPH = Q/V2*CENT - Q/V3*PERIPH;
// hold AUC when advancing to steady state
dxdt_AUC = SS_ADVANCE ? 0 : CP;

$CAPTURE CP CL
