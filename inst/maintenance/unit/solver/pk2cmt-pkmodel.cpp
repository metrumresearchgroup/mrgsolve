// Two compartment model, first-order absorption, AUC accumulator; 
// closed form solution ($PKMODEL, advan 4 with auc = TRUE).
// CL scales with body weight (allometric, exponent 0.75).
$PARAM TVCL = 1.2, V2 = 20, Q = 2, V3 = 10, KA = 1, WT = 70

$PKMODEL ncmt = 2, depot = TRUE, cmt = "EV CENT PERIPH", auc = TRUE

$GLOBAL
#define CP (CENT/V2)

$MAIN
double CL = TVCL * pow(WT/70.0, 0.75);

$CAPTURE CP CL
