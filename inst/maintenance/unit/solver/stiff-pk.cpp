// Three-compartment IV model. Amounts in mg, volumes in L, flows in L/h.
$PARAM CL = 0.5, VC = 5, QF = 10, VF = 10, QS = 0.05, VS = 50
$CMT CENT FAST SLOW

$MAIN
double K10 = CL/VC;
double K12 = QF/VC;
double K21 = QF/VF;
double K13 = QS/VC;
double K31 = QS/VS;

$LINCMT

$TABLE
capture CP = CENT/VC;
