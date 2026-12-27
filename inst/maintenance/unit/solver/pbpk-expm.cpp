
$PROB
# HUMAN PBPK MODEL, matrix exponential form

Same model as the modlib `pbpk` model, written as rate constants (K<from>_<to>)
for `$LINCMT` and solved with the matrix exponential (solver = "expm").
Every flow in the model is first order, so the 16 compartment system is linear.
Compartments are numbered in the order of `$CMT` (D = 1, Aad = 2, ...).

1: Jones H, Rowland-Yeo K. Basic concepts in physiologically based
pharmacokinetic modeling in drug discovery and development. CPT Pharmacometrics
Syst Pharmacol. 2013 Aug 14;2:e63. doi: 10.1038/psp.2013.41. PubMed PMID:
23945604; PubMed Central PMCID: PMC3828005.

$SET end = 24, delta = 0.25

$CMT 
D     //; dose
Aad   //; adipose
Abo   //; bone
Abr   //; brain
Agu   //; gut
Ahe   //; heart
Aki   //; kidney
Ali   //; liver
Alu   //; lung
Amu   //; muscle
Ask   //; skin
Asp   //; spleen
Ate   //; testes
Ave   //; venous blood
Aar   //; arterial blood
Are   //; rest of body


$PARAM 

BW = 70	//; BW (kg)

// {Fractional tissue volumes}

FVad = 0.213     //; adipose
FVbo = 0.085629  //; bone
FVbr = 0.02      //; brain
FVgu = 0.0171    //; gut
FVhe = 0.0047    //; heart
FVki = 0.0044    //; kidney
FVli = 0.021     //; liver 
FVlu = 0.0076    //; lung
FVmu = 0.4       //; muscle
FVsk = 0.0371    //; skin
FVsp = 0.0026    //; spleen 
FVte = 0.01      //; testes 
FVve = 0.0514    //; venous
FVar = 0.0257    //; arterial 
FVpl = 0.0424    //; plasma 
FVrb = 0.0347    //; erythrocytes
FVre = 0.099771  //; rest of body 

// {Fractional tissue blood flows}

FQad = 0.05      //; adipose 
FQbo = 0.05      //; bone
FQbr = 0.12      //; brain 
FQgu = 0.146462  //; gut
FQhe = 0.04      //; heart 
FQki = 0.19      //; kidney 
FQh  = 0.215385  //; hepatic (venous side) 
FQlu = 1         //; lung
FQmu = 0.17      //; muscle 
FQsk = 0.05      //; skin 
FQsp = 0.017231  //; spleen
FQte = 0.01076   //; testes
FQre = 0.103855  //; rest of body

// {COMPOUND SPECIFIC PARAMETERS}

// {Tissue to plasma partition coefficients}

Kpad = 0.191  //; adipose
Kpbo = 0.374  //; bone
Kpbr = 0.606  //; brain 
Kpgu = 0.578  //; gut
Kphe = 0.583  //; heart
Kpki = 0.597  //; kidney
Kpli = 0.570  //; liver
Kplu = 0.620  //; lung
Kpmu = 0.622  //; muscle
Kpsk = 0.600  //; skin
Kpsp = 0.591  //; spleen
Kpte = 0.600  //; testes
Kpre = 0.600  //; rest of body

// {In vitro binding data}

fup   = 0.681  //; fraction unbound in plasma
BP    = 0.98  //; blood to plasma ratio
fumic = 1  //; fraction unbound in microsomes

// {Clearances}

HLM_CLint =  8   //; HLM CLint apparent (ul/min/mg) 
CLrenal   =  0   //; CLint renal (L/hr)

// {Absorption}

Ka = 2.18     //; Ka (hr-1)
F  = 1.00     //; fraction absorbed
CO = 108.33   //; cardiac output (ml/s)

$MAIN
// {Total tissue volumes - L}
double Vad = BW*FVad;
double Vbo = BW*FVbo;
double Vbr = BW*FVbr;
double Vgu = BW*FVgu;
double Vhe = BW*FVhe;
double Vki = BW*FVki;
double Vli = BW*FVli;
double Vlu = BW*FVlu;
double Vmu = BW*FVmu;
double Vsk = BW*FVsk;
double Vsp = BW*FVsp;
double Vte = BW*FVte;
double Vve = BW*FVve;
double Var = BW*FVar;
double Vre = BW*FVre;

// {Total tissue blood flows - L/hr}
double QC  = CO/1000*60*60;
double Qad = QC*FQad;
double Qbo = QC*FQbo;
double Qbr = QC*FQbr;
double Qgu = QC*FQgu;
double Qhe = QC*FQhe;
double Qki = QC*FQki;
double Qh  = QC*FQh;
double Qlu = QC*FQlu;
double Qmu = QC*FQmu;
double Qsk = QC*FQsk;
double Qsp = QC*FQsp;
double Qte = QC*FQte;
double Qre = QC*FQre;
double Qha = Qh - Qgu - Qsp;   // hepatic artery

// {Clearances}
double MPPGL = 45;  // mg microsomal protein per g liver
double CLmet = (HLM_CLint/fumic)*MPPGL*Vli*60/1000;  // CLint scaled (L/hr)

// {Rate constants (1/hr): compartment numbers follow $CMT}
// absorption: dose -> gut
double K1T5 = Ka;

// arterial blood -> tissues (flow / arterial volume)
double K15T2  = Qad/Var;
double K15T3  = Qbo/Var;
double K15T4  = Qbr/Var;
double K15T5  = Qgu/Var;
double K15T6  = Qhe/Var;
double K15T7  = Qki/Var;
double K15T8  = Qha/Var;
double K15T10 = Qmu/Var;
double K15T11 = Qsk/Var;
double K15T12 = Qsp/Var;
double K15T13 = Qte/Var;
double K15T16 = Qre/Var;

// tissues -> venous blood (flow * BP / (volume * Kp))
double K2T14  = Qad*BP/(Vad*Kpad);
double K3T14  = Qbo*BP/(Vbo*Kpbo);
double K4T14  = Qbr*BP/(Vbr*Kpbr);
double K6T14  = Qhe*BP/(Vhe*Kphe);
double K7T14  = Qki*BP/(Vki*Kpki);
double K8T14  = Qh*BP/(Vli*Kpli);
double K10T14 = Qmu*BP/(Vmu*Kpmu);
double K11T14 = Qsk*BP/(Vsk*Kpsk);
double K13T14 = Qte*BP/(Vte*Kpte);
double K16T14 = Qre*BP/(Vre*Kpre);

// gut and spleen -> liver
double K5T8  = Qgu*BP/(Vgu*Kpgu);
double K12T8 = Qsp*BP/(Vsp*Kpsp);

// venous blood -> lung -> arterial blood
double K14T9 = Qlu/Vve;
double K9T15 = Qlu*BP/(Vlu*Kplu);

// elimination: hepatic metabolism and renal
double K8T0 = fup*CLmet/Vli;
double K7T0 = fup*CLrenal/Vki;

$LINCMT

$TABLE
double Cvenous = Ave/Vve;
capture Cp = Cvenous/BP;  // venous plasma

$CAPTURE Cvenous
