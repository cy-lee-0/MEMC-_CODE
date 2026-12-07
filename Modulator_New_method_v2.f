!==============================================================
! Modulator_New_method_v2   (PSCAD Modulator script, Fortran)
!
! Si/SiC HMMC: base NL-PWM + operating-state-based capacitor
! voltage balancing. Follows EPECS paper v2, Chapter 3,
! Eqs. (4)-(19).
!
! Step 1  State (1..12) -> P/Z/N of each phase, Table II.
! Step 2  Base NL-PWM -> S_base, Eqs. (4),(5).
!         Si-SM : NLM with voltage sorting by arm current.
!         SiC-SM: residual PWM with the carrier PWM (0..1).
! Step 3  Per-phase activation with hysteresis, Eq. (6).
!         e = (max Vc - min Vc)/Vc_ref over the 6 SMs.
!         ON  when e >  E_ON  (0.05)
!         OFF when e <= E_OFF (0.03)
!         While OFF the phase outputs S_base unchanged.
! Step 4  Candidate generation, Eqs. (7)-(13).
!         Each SM gets a role: 0 bypass, 1 insert, 2 PWM.
!         S_base gives the role pattern of each arm.
!         Candidates are the other role patterns that keep,
!         in every arm, the same number of inserted SMs and
!         the same number of PWM SMs as S_base.
!         A candidate enters S_f only if
!           abs(dV_diff) <= EPS_D and abs(dV_sum) <= EPS_S
!         with arm voltages from measured Vc, Eq. (8).
!         P-state: S_P1 changes only the upper arm,
!                  S_P2 also uses the lower (opposite) arm.
!         N-state: S_N1 changes only the lower arm,
!                  S_N2 also uses the upper (opposite) arm.
!         Z-state: S_Z. The arm with a negative reference
!                  stays fully bypassed, so only the active
!                  arm is re-arranged.
! Step 5  Evaluation and selection, Eqs. (14)-(19).
!         Prediction over one control period T_PRED with
!         the arm current of each SM (sign: + charges).
!         Selected: min J_total among candidates in S_f
!         with J_bal(S) < J_bal(S_base). None: S_base.
! Step 6  Gate generation. The selected role pattern is
!         held for one control period. The PWM role always
!         uses the live carrier comparison of its own arm.
!         The held pattern is dropped (back to S_base) at
!         once if the phase P/Z/N state, the base level of
!         an arm or the activation flag changes.
!
! Control period: one carrier period. A new selection is
! made at each carrier valley (local minimum of PWM).
! Set UPD_EVERY = 1 to select at every time step instead.
!
! NOTE: PSCAD substitutes dollar-sign keys even inside
! comments, so comments in this script never use them.
! No continuation lines, every line within 66 columns.
!
! Ports used (same as the existing Modulator block):
!   Inputs : State, PWM, Vap_ref, Van_ref, Vbp_ref,
!            Vbn_ref, Vcp_ref, Vcn_ref,
!            Vcapsa(1..6), Vcapsb(1..6), Vcapsc(1..6),
!            Icma(1..2), Icmb(1..2), Icmc(1..2)
!   Outputs: Sa(1..6), Sb(1..6), Sc(1..6),
!            SEL_MODE_WAV, SEL_PHASE_WAV
!
! SM numbering per phase: SM1 = upper SiC, SM2 SM3 = upper
! Si, SM4 SM5 = lower Si, SM6 = lower SiC. Icm(1) = upper
! arm current, Icm(2) = lower arm current.
!
! Diagnostic outputs
!   SEL_MODE_WAV  : phase MON_PH (default C)
!     0 balancing OFF (S_base)
!     6 balancing ON, no better candidate (S_base kept)
!     1 S_P1   2 S_P2   3 S_N1   4 S_N2   5 S_Z
!   SEL_PHASE_WAV : phases with a candidate applied now
!     bit value A = 1, B = 2, C = 4 (sum, 0..7)
!
! Persistent storage of this instance: STORI 43, STORF 4.
!
! Values marked (PH) are not given numerically in the
! paper. They are placeholders to be tuned in PSCAD.
!==============================================================

!------------------- Integer scalars --------------------------
#LOCAL INTEGER IPH
#LOCAL INTEGER JARM
#LOCAL INTEGER JPOS
#LOCAL INTEGER KSM
#LOCAL INTEGER ICOD
#LOCAL INTEGER IUP
#LOCAL INTEGER ILO
#LOCAL INTEGER NUPAT
#LOCAL INTEGER NLOPAT
#LOCAL INTEGER PCODU
#LOCAL INTEGER PCODL
#LOCAL INTEGER PCOD
#LOCAL INTEGER ROLE
#LOCAL INTEGER NON1
#LOCAL INTEGER NPW
#LOCAL INTEGER NON1B
#LOCAL INTEGER NPWB
#LOCAL INTEGER OKFLAG
#LOCAL INTEGER ST_INT
#LOCAL INTEGER UPD
#LOCAL INTEGER VALLEY
#LOCAL INTEGER NUPD
#LOCAL INTEGER NCAND
#LOCAL INTEGER IBASE
#LOCAL INTEGER IBEST
#LOCAL INTEGER FEASF
#LOCAL INTEGER FAMC
#LOCAL INTEGER CHG_U
#LOCAL INTEGER CHG_L
#LOCAL INTEGER NSI
#LOCAL INTEGER HASPW
#LOCAL INTEGER SICK
#LOCAL INTEGER SI1K
#LOCAL INTEGER SI2K
#LOCAL INTEGER BMASK
#LOCAL INTEGER MCODE
#LOCAL INTEGER ISTART
#LOCAL INTEGER RSTART
#LOCAL INTEGER UPD_EVERY
#LOCAL INTEGER EN_SAME
#LOCAL INTEGER EN_OPP
#LOCAL INTEGER EN_ZST
#LOCAL INTEGER ALLOW_SI_PWM
#LOCAL INTEGER MON_PH

!------------------- Integer arrays ---------------------------
#LOCAL INTEGER PZN 3
#LOCAL INTEGER BAL 3
#LOCAL INTEGER ACT 3
#LOCAL INTEGER PAT_U 3
#LOCAL INTEGER PAT_L 3
#LOCAL INTEGER FAMS 3
#LOCAL INTEGER PZN_S 3
#LOCAL INTEGER SIG_U 3
#LOCAL INTEGER SIG_L 3
#LOCAL INTEGER G_PREV 3 6
#LOCAL INTEGER G_BASE 3 6
#LOCAL INTEGER G_FIN 3 6
#LOCAL INTEGER PWMF 3 2
#LOCAL INTEGER BPAT 3 2
#LOCAL INTEGER BSIG 3 2
#LOCAL INTEGER LSTU 27
#LOCAL INTEGER LSTL 27
#LOCAL INTEGER KMAP 2 3
#LOCAL INTEGER ISSIC 6
#LOCAL INTEGER POW3 3
#LOCAL INTEGER C_PU 36
#LOCAL INTEGER C_PL 36
#LOCAL INTEGER C_FE 36
#LOCAL INTEGER C_FA 36
#LOCAL INTEGER Sa_local 6
#LOCAL INTEGER Sb_local 6
#LOCAL INTEGER Sc_local 6

!------------------- Real scalars -----------------------------
#LOCAL REAL LV1
#LOCAL REAL VSTAR
#LOCAL REAL VC2V
#LOCAL REAL I2A
#LOCAL REAL CSM
#LOCAL REAL SIGN_U
#LOCAL REAL SIGN_L
#LOCAL REAL E_ON
#LOCAL REAL E_OFF
#LOCAL REAL EPS_D_PN
#LOCAL REAL EPS_S_PN
#LOCAL REAL EPS_D_Z
#LOCAL REAL EPS_S_Z
#LOCAL REAL EPS_D
#LOCAL REAL EPS_S
#LOCAL REAL W_SPR
#LOCAL REAL W_REF
#LOCAL REAL W_SW
#LOCAL REAL LAM_SI
#LOCAL REAL LAM_SIC
#LOCAL REAL N_REF
#LOCAL REAL DJ_MIN
#LOCAL REAL T_PRED_DEF
#LOCAL REAL T_UPD_MAX
#LOCAL REAL PWM_IN
#LOCAL REAL PWM_P1
#LOCAL REAL PWM_P2
#LOCAL REAL T_LAST
#LOCAL REAL T_PRED
#LOCAL REAL VREF_A
#LOCAL REAL VMAXP
#LOCAL REAL VMINP
#LOCAL REAL VU_B
#LOCAL REAL VL_B
#LOCAL REAL VU_C
#LOCAL REAL VL_C
#LOCAL REAL DVP
#LOCAL REAL DVN
#LOCAL REAL DVDIFF
#LOCAL REAL DVSUM
#LOCAL REAL ALPK
#LOCAL REAL NKS
#LOCAL REAL SWS
#LOCAL REAL VHMAX
#LOCAL REAL VHMIN
#LOCAL REAL JSPRC
#LOCAL REAL JREFC
#LOCAL REAL JTOTC
#LOCAL REAL BEST_J
#LOCAL REAL TMPR

!------------------- Real arrays ------------------------------
#LOCAL REAL VCV 3 6
#LOCAL REAL VREF_U 3
#LOCAL REAL VREF_L 3
#LOCAL REAL IARM 3 2
#LOCAL REAL DARM 3 2
#LOCAL REAL EPH 3
#LOCAL REAL VHAT 6
#LOCAL REAL C_JB 36
#LOCAL REAL C_SW 36

!==============================================================
! Tunable constants
!==============================================================
! Units of the input signals (check in the PSCAD plots)
!   arm references Vap_ref .. Vcn_ref : V
!   capacitor voltages Vcapsa .. c    : kV (0.125 = 125 V)
!   arm currents Icma .. c            : kA (meter default)
! Everything inside this script is converted to V, A, s, F.
!   VC2V : capacitor voltage input -> V (1000.0 for kV)
!   I2A  : arm current input -> A (1000.0 for kA, 1.0 for A)
LV1      = 125.0
VSTAR    = 125.0
VC2V     = 1000.0
I2A      = 1000.0
CSM      = 1.801E-3

! Arm current sign. With +1.0 a positive measured arm current
! charges an inserted capacitor, the same rule as the
! existing NL-PWM sorting. Use -1.0 for a reversed sensor.
SIGN_U   = 1.0
SIGN_L   = 1.0

! Activation and release thresholds, Eq. (6), per unit
E_ON     = 0.05
E_OFF    = 0.03

! Feasibility tolerances of Eq. (13), per unit of VSTAR (PH)
! P/N-state and Z-state are set separately.
EPS_D_PN = 0.05
EPS_S_PN = 0.05
EPS_D_Z  = 0.05
EPS_S_Z  = 0.05

! Weights of Eqs. (15),(18),(19) (PH)
! LAM_SI > LAM_SIC: Si-SM switching costs more.
W_SPR    = 1.0
W_REF    = 1.0
W_SW     = 2.0E-4
LAM_SIC  = 1.0
LAM_SI   = 2.0
N_REF    = 2.0
! Minimum J_bal decrease against S_base (numerical guard)
DJ_MIN   = 1.0E-9

! Control period handling
!   UPD_EVERY = 0 : select once per carrier period (valley)
!   UPD_EVERY = 1 : select at every time step
!   T_PRED_DEF    : prediction length before the carrier
!                   period has been measured, or always
!                   when UPD_EVERY = 1 (s) (PH)
!   T_UPD_MAX     : forced selection if no valley is seen
UPD_EVERY  = 0
T_PRED_DEF = 1.0E-4
T_UPD_MAX  = 1.0E-3

! Candidate families (1 = enabled)
!   EN_SAME : S_P1 and S_N1
!   EN_OPP  : S_P2 and S_N2 (opposite arm used)
!   EN_ZST  : S_Z
!   ALLOW_SI_PWM = 0 keeps the PWM role on the SiC-SM only
EN_SAME  = 1
EN_OPP   = 1
EN_ZST   = 1
ALLOW_SI_PWM = 1

! Phase shown on SEL_MODE_WAV (1 = A, 2 = B, 3 = C)
MON_PH   = 3

!==============================================================
! Fixed tables
!==============================================================
POW3(1) = 1
POW3(2) = 3
POW3(3) = 9

! KMAP(arm, position) -> SM index of the phase
KMAP(1,1) = 1
KMAP(1,2) = 2
KMAP(1,3) = 3
KMAP(2,1) = 4
KMAP(2,2) = 5
KMAP(2,3) = 6

DO KSM = 1,6
  ISSIC(KSM) = 0
ENDDO
ISSIC(1) = 1
ISSIC(6) = 1

IF ((MON_PH < 1) .OR. (MON_PH > 3)) THEN
  MON_PH = 3
ENDIF

!==============================================================
! Inputs -> local arrays (V, A)
!==============================================================
VREF_U(1) = $Vap_ref
VREF_L(1) = $Van_ref
VREF_U(2) = $Vbp_ref
VREF_L(2) = $Vbn_ref
VREF_U(3) = $Vcp_ref
VREF_L(3) = $Vcn_ref

IARM(1,1) = SIGN_U*$Icma(1)*I2A
IARM(1,2) = SIGN_L*$Icma(2)*I2A
IARM(2,1) = SIGN_U*$Icmb(1)*I2A
IARM(2,2) = SIGN_L*$Icmb(2)*I2A
IARM(3,1) = SIGN_U*$Icmc(1)*I2A
IARM(3,2) = SIGN_L*$Icmc(2)*I2A

DO KSM = 1,6
  VCV(1,KSM) = $Vcapsa(KSM)*VC2V
  VCV(2,KSM) = $Vcapsb(KSM)*VC2V
  VCV(3,KSM) = $Vcapsc(KSM)*VC2V
ENDDO

PWM_IN = $PWM
ST_INT = INT($State+0.5)

!==============================================================
! Persistent storage
! STORI offsets
!   0..2   BAL     activation flag per phase
!   3..5   ACT     candidate applied per phase
!   6..8   PAT_U   held upper-arm role pattern
!   9..11  PAT_L   held lower-arm role pattern
!   12..14 FAMS    held candidate family
!   15..17 PZN_S   P/Z/N at selection
!   18..20 SIG_U   upper-arm base signature at selection
!   21..23 SIG_L   lower-arm base signature at selection
!   24..41 G_PREV  gates of the previous step (3 x 6)
!   42     NUPD    number of selection updates (max 1000)
! STORF offsets
!   0 PWM one step ago, 1 PWM two steps ago,
!   2 time of last selection, 3 measured control period
!==============================================================
ISTART = NSTORI
RSTART = NSTORF

IF (TIMEZERO) THEN
  DO ICOD = 0,42
    STORI(ISTART+ICOD) = 0
  ENDDO
  STORF(RSTART)   = PWM_IN
  STORF(RSTART+1) = PWM_IN
  STORF(RSTART+2) = TIME
  STORF(RSTART+3) = T_PRED_DEF
ENDIF

DO IPH = 1,3
  BAL(IPH)   = STORI(ISTART-1+IPH)
  ACT(IPH)   = STORI(ISTART+2+IPH)
  PAT_U(IPH) = STORI(ISTART+5+IPH)
  PAT_L(IPH) = STORI(ISTART+8+IPH)
  FAMS(IPH)  = STORI(ISTART+11+IPH)
  PZN_S(IPH) = STORI(ISTART+14+IPH)
  SIG_U(IPH) = STORI(ISTART+17+IPH)
  SIG_L(IPH) = STORI(ISTART+20+IPH)
  DO KSM = 1,6
    G_PREV(IPH,KSM) = STORI(ISTART+17+6*IPH+KSM)
  ENDDO
ENDDO
NUPD = STORI(ISTART+42)

PWM_P1 = STORF(RSTART)
PWM_P2 = STORF(RSTART+1)
T_LAST = STORF(RSTART+2)
T_PRED = STORF(RSTART+3)

!==============================================================
! Control period: selection event at the carrier valley
!==============================================================
UPD = 0
VALLEY = 0
IF (.NOT. TIMEZERO) THEN
  IF ((PWM_IN > PWM_P1) .AND. (PWM_P1 <= PWM_P2)) THEN
    IF (PWM_P1 < 0.5) THEN
      VALLEY = 1
    ENDIF
  ENDIF
  IF (VALLEY == 1) THEN
    UPD = 1
  ENDIF
  IF (UPD_EVERY == 1) THEN
    UPD = 1
  ENDIF
  IF ((TIME-T_LAST) >= T_UPD_MAX) THEN
    UPD = 1
  ENDIF
ENDIF

IF (UPD == 1) THEN
  IF (UPD_EVERY == 1) THEN
    T_PRED = T_PRED_DEF
  ELSEIF (NUPD >= 1) THEN
    T_PRED = TIME-T_LAST
  ENDIF
  IF (T_PRED < DELT) THEN
    T_PRED = DELT
  ENDIF
  IF (T_PRED > T_UPD_MAX) THEN
    T_PRED = T_UPD_MAX
  ENDIF
  T_LAST = TIME
  IF (NUPD < 1000) THEN
    NUPD = NUPD+1
  ENDIF
ENDIF

!==============================================================
! Step 1: 12 converter states -> P/Z/N of each phase
!   +1 = P-state, 0 = Z-state, -1 = N-state, 99 = invalid
!==============================================================
DO IPH = 1,3
  PZN(IPH) = 99
ENDDO

IF (ST_INT == 1) THEN
  PZN(1) = 1
  PZN(2) = 1
  PZN(3) = -1
ELSEIF (ST_INT == 2) THEN
  PZN(1) = -1
  PZN(2) = -1
  PZN(3) = 1
ELSEIF (ST_INT == 3) THEN
  PZN(1) = 1
  PZN(2) = -1
  PZN(3) = 1
ELSEIF (ST_INT == 4) THEN
  PZN(1) = -1
  PZN(2) = 1
  PZN(3) = -1
ELSEIF (ST_INT == 5) THEN
  PZN(1) = -1
  PZN(2) = 1
  PZN(3) = 1
ELSEIF (ST_INT == 6) THEN
  PZN(1) = 1
  PZN(2) = -1
  PZN(3) = -1
ELSEIF (ST_INT == 7) THEN
  PZN(1) = 0
  PZN(2) = 1
  PZN(3) = -1
ELSEIF (ST_INT == 8) THEN
  PZN(1) = 0
  PZN(2) = -1
  PZN(3) = 1
ELSEIF (ST_INT == 9) THEN
  PZN(1) = 1
  PZN(2) = 0
  PZN(3) = -1
ELSEIF (ST_INT == 10) THEN
  PZN(1) = -1
  PZN(2) = 0
  PZN(3) = 1
ELSEIF (ST_INT == 11) THEN
  PZN(1) = 1
  PZN(2) = -1
  PZN(3) = 0
ELSEIF (ST_INT == 12) THEN
  PZN(1) = -1
  PZN(2) = 1
  PZN(3) = 0
ENDIF

!==============================================================
! Step 2: base NL-PWM -> S_base (G_BASE)
!   Eq. (4): number of inserted Si-SMs, 0..2
!   Eq. (5): residual duty of the SiC-SM, 0..1
! The base role pattern of each arm is also built here:
!   role 0 bypass, 1 insert, 2 PWM (only if 0 < d < 1)
!   BPAT = role(pos1) + 3 role(pos2) + 9 role(pos3)
!   BSIG = 2 x (number of role-1 SMs) + (number of PWM SMs)
!==============================================================
DO IPH = 1,3

  DO KSM = 1,6
    G_BASE(IPH,KSM) = 0
  ENDDO

  DO JARM = 1,2

    IF (JARM == 1) THEN
      VREF_A = VREF_U(IPH)
      SICK = 1
      SI1K = 2
      SI2K = 3
    ELSE
      VREF_A = VREF_L(IPH)
      SICK = 6
      SI1K = 4
      SI2K = 5
    ENDIF

    NSI = 0
    IF (VREF_A >= 2.0*LV1) THEN
      NSI = 2
    ELSEIF (VREF_A >= LV1) THEN
      NSI = 1
    ENDIF

    DARM(IPH,JARM) = 0.0
    IF (VREF_A >= 0.0) THEN
      DARM(IPH,JARM) = (VREF_A-NSI*LV1)/LV1
    ENDIF
    IF (DARM(IPH,JARM) > 1.0) THEN
      DARM(IPH,JARM) = 1.0
    ENDIF
    IF (DARM(IPH,JARM) < 0.0) THEN
      DARM(IPH,JARM) = 0.0
    ENDIF

    ! Si-SM sorting: charging current inserts the lower
    ! voltage Si-SM, discharging current the higher one.
    IF (NSI == 1) THEN
      IF (IARM(IPH,JARM) > 0.0) THEN
        IF (VCV(IPH,SI1K) <= VCV(IPH,SI2K)) THEN
          G_BASE(IPH,SI1K) = 1
        ELSE
          G_BASE(IPH,SI2K) = 1
        ENDIF
      ELSE
        IF (VCV(IPH,SI1K) >= VCV(IPH,SI2K)) THEN
          G_BASE(IPH,SI1K) = 1
        ELSE
          G_BASE(IPH,SI2K) = 1
        ENDIF
      ENDIF
    ELSEIF (NSI == 2) THEN
      G_BASE(IPH,SI1K) = 1
      G_BASE(IPH,SI2K) = 1
    ENDIF

    ! SiC-SM residual PWM, carrier 0..1
    PWMF(IPH,JARM) = 0
    IF (VREF_A >= 0.0) THEN
      IF ((LV1*PWM_IN+NSI*LV1) < VREF_A) THEN
        PWMF(IPH,JARM) = 1
      ENDIF
    ENDIF
    G_BASE(IPH,SICK) = PWMF(IPH,JARM)

    ! Base role pattern and signature of this arm
    HASPW = 0
    IF (DARM(IPH,JARM) > 0.0) THEN
      IF (DARM(IPH,JARM) < 1.0) THEN
        HASPW = 1
      ENDIF
    ENDIF
    BPAT(IPH,JARM) = 0
    NON1B = 0
    DO JPOS = 1,3
      KSM = KMAP(JARM,JPOS)
      ROLE = G_BASE(IPH,KSM)
      IF ((KSM == SICK) .AND. (HASPW == 1)) THEN
        ROLE = 2
      ENDIF
      IF (ROLE == 1) THEN
        NON1B = NON1B+1
      ENDIF
      BPAT(IPH,JARM) = BPAT(IPH,JARM)+ROLE*POW3(JPOS)
    ENDDO
    BSIG(IPH,JARM) = 2*NON1B+HASPW

  ENDDO

ENDDO

!==============================================================
! Step 3: activation with hysteresis, Eq. (6), per phase
!==============================================================
DO IPH = 1,3
  VMAXP = VCV(IPH,1)
  VMINP = VCV(IPH,1)
  DO KSM = 2,6
    IF (VCV(IPH,KSM) > VMAXP) THEN
      VMAXP = VCV(IPH,KSM)
    ENDIF
    IF (VCV(IPH,KSM) < VMINP) THEN
      VMINP = VCV(IPH,KSM)
    ENDIF
  ENDDO
  EPH(IPH) = (VMAXP-VMINP)/VSTAR

  IF ((BAL(IPH) == 0) .AND. (EPH(IPH) > E_ON)) THEN
    BAL(IPH) = 1
  ELSEIF ((BAL(IPH) == 1) .AND. (EPH(IPH) <= E_OFF)) THEN
    BAL(IPH) = 0
  ENDIF
ENDDO

!==============================================================
! Validity of a held candidate at every time step
!==============================================================
DO IPH = 1,3
  IF (ACT(IPH) == 1) THEN
    OKFLAG = 1
    IF (BAL(IPH) == 0) THEN
      OKFLAG = 0
    ENDIF
    IF (PZN(IPH) /= PZN_S(IPH)) THEN
      OKFLAG = 0
    ENDIF
    IF (BSIG(IPH,1) /= SIG_U(IPH)) THEN
      OKFLAG = 0
    ENDIF
    IF (BSIG(IPH,2) /= SIG_L(IPH)) THEN
      OKFLAG = 0
    ENDIF
    IF (OKFLAG == 0) THEN
      ACT(IPH) = 0
    ENDIF
  ENDIF
ENDDO

!==============================================================
! Steps 4 and 5: candidate generation, evaluation and
! selection, once per control period, for every phase whose
! balancing is active and whose P/Z/N state is valid.
!==============================================================
IF (UPD == 1) THEN

  DO IPH = 1,3

    ACT(IPH) = 0

    IF ((BAL(IPH) == 1) .AND. (ABS(PZN(IPH)) <= 1)) THEN

      !--- state-dependent tolerances of Eq. (13) ---
      IF (PZN(IPH) == 0) THEN
        EPS_D = EPS_D_Z*VSTAR
        EPS_S = EPS_S_Z*VSTAR
      ELSE
        EPS_D = EPS_D_PN*VSTAR
        EPS_S = EPS_S_PN*VSTAR
      ENDIF

      !--- role patterns of each arm with the base counts ---
      NUPAT = 0
      NLOPAT = 0
      DO JARM = 1,2
        NON1B = BSIG(IPH,JARM)/2
        NPWB = MOD(BSIG(IPH,JARM),2)
        DO ICOD = 0,26
          NON1 = 0
          NPW = 0
          OKFLAG = 1
          DO JPOS = 1,3
            ROLE = MOD(ICOD/POW3(JPOS),3)
            IF (ROLE == 1) THEN
              NON1 = NON1+1
            ENDIF
            IF (ROLE == 2) THEN
              NPW = NPW+1
              KSM = KMAP(JARM,JPOS)
              IF (ALLOW_SI_PWM == 0) THEN
                IF (ISSIC(KSM) == 0) THEN
                  OKFLAG = 0
                ENDIF
              ENDIF
            ENDIF
          ENDDO
          IF ((NON1 /= NON1B) .OR. (NPW /= NPWB)) THEN
            OKFLAG = 0
          ENDIF
          IF (OKFLAG == 1) THEN
            IF (JARM == 1) THEN
              NUPAT = NUPAT+1
              LSTU(NUPAT) = ICOD
            ELSE
              NLOPAT = NLOPAT+1
              LSTL(NLOPAT) = ICOD
            ENDIF
          ENDIF
        ENDDO
      ENDDO

      !--- base average arm voltages, Eq. (8) ---
      VU_B = 0.0
      VL_B = 0.0
      DO JARM = 1,2
        DO JPOS = 1,3
          KSM = KMAP(JARM,JPOS)
          ROLE = MOD(BPAT(IPH,JARM)/POW3(JPOS),3)
          ALPK = REAL(ROLE)
          IF (ROLE == 2) THEN
            ALPK = DARM(IPH,JARM)
          ENDIF
          IF (JARM == 1) THEN
            VU_B = VU_B+ALPK*VCV(IPH,KSM)
          ELSE
            VL_B = VL_B+ALPK*VCV(IPH,KSM)
          ENDIF
        ENDDO
      ENDDO

      !--- every upper x lower pattern pair, base included ---
      NCAND = 0
      IBASE = 0
      DO IUP = 1,NUPAT
        DO ILO = 1,NLOPAT

          NCAND = NCAND+1
          PCODU = LSTU(IUP)
          PCODL = LSTL(ILO)
          C_PU(NCAND) = PCODU
          C_PL(NCAND) = PCODL
          CHG_U = 0
          CHG_L = 0
          IF (PCODU /= BPAT(IPH,1)) THEN
            CHG_U = 1
          ENDIF
          IF (PCODL /= BPAT(IPH,2)) THEN
            CHG_L = 1
          ENDIF
          IF ((CHG_U == 0) .AND. (CHG_L == 0)) THEN
            IBASE = NCAND
          ENDIF

          VU_C = 0.0
          VL_C = 0.0
          SWS = 0.0
          DO JARM = 1,2
            IF (JARM == 1) THEN
              PCOD = PCODU
            ELSE
              PCOD = PCODL
            ENDIF
            DO JPOS = 1,3
              KSM = KMAP(JARM,JPOS)
              ROLE = MOD(PCOD/POW3(JPOS),3)
              ! average insertion ratio, Eq. (8)
              ALPK = REAL(ROLE)
              IF (ROLE == 2) THEN
                ALPK = DARM(IPH,JARM)
              ENDIF
              IF (JARM == 1) THEN
                VU_C = VU_C+ALPK*VCV(IPH,KSM)
              ELSE
                VL_C = VL_C+ALPK*VCV(IPH,KSM)
              ENDIF
              ! predicted capacitor voltage, Eq. (14)
              TMPR = ALPK*IARM(IPH,JARM)*T_PRED/CSM
              VHAT(KSM) = VCV(IPH,KSM)+TMPR
              ! transitions in the control period, Eq. (15)
              IF (ROLE == 2) THEN
                NKS = 2.0
              ELSE
                NKS = REAL(ABS(ROLE-G_PREV(IPH,KSM)))
              ENDIF
              IF (ISSIC(KSM) == 1) THEN
                SWS = SWS+LAM_SIC*NKS
              ELSE
                SWS = SWS+LAM_SI*NKS
              ENDIF
            ENDDO
          ENDDO

          ! feasibility, Eqs. (11)-(13)
          DVP = VU_C-VU_B
          DVN = VL_C-VL_B
          DVDIFF = DVP-DVN
          DVSUM = DVP+DVN
          FEASF = 1
          IF (ABS(DVDIFF) > EPS_D) THEN
            FEASF = 0
          ENDIF
          IF (ABS(DVSUM) > EPS_S) THEN
            FEASF = 0
          ENDIF

          ! balancing cost, Eqs. (16)-(18)
          VHMAX = VHAT(1)
          VHMIN = VHAT(1)
          JREFC = 0.0
          DO KSM = 1,6
            IF (VHAT(KSM) > VHMAX) THEN
              VHMAX = VHAT(KSM)
            ENDIF
            IF (VHAT(KSM) < VHMIN) THEN
              VHMIN = VHAT(KSM)
            ENDIF
            TMPR = (VHAT(KSM)-VSTAR)/VSTAR
            JREFC = JREFC+TMPR*TMPR/6.0
          ENDDO
          JSPRC = (VHMAX-VHMIN)/VSTAR
          C_JB(NCAND) = W_SPR*JSPRC+W_REF*JREFC
          C_SW(NCAND) = SWS

          ! candidate family by operating state
          FAMC = 0
          IF (PZN(IPH) == 1) THEN
            FAMC = 1
            IF (CHG_L == 1) THEN
              FAMC = 2
            ENDIF
          ELSEIF (PZN(IPH) == -1) THEN
            FAMC = 3
            IF (CHG_U == 1) THEN
              FAMC = 4
            ENDIF
          ELSEIF (PZN(IPH) == 0) THEN
            FAMC = 5
          ENDIF
          IF ((FAMC == 1) .OR. (FAMC == 3)) THEN
            IF (EN_SAME == 0) THEN
              FEASF = 0
            ENDIF
          ENDIF
          IF ((FAMC == 2) .OR. (FAMC == 4)) THEN
            IF (EN_OPP == 0) THEN
              FEASF = 0
            ENDIF
          ENDIF
          IF (FAMC == 5) THEN
            IF (EN_ZST == 0) THEN
              FEASF = 0
            ENDIF
          ENDIF
          C_FE(NCAND) = FEASF
          C_FA(NCAND) = FAMC

        ENDDO
      ENDDO

      !--- selection, Eq. (19) ---
      ! J_sw(S) = sum of LAM x (n(S) - n(S_base)) / N_REF
      IBEST = 0
      BEST_J = 1.0E30
      IF (IBASE > 0) THEN
        DO ICOD = 1,NCAND
          IF ((ICOD /= IBASE) .AND. (C_FE(ICOD) == 1)) THEN
            IF (C_JB(ICOD) < (C_JB(IBASE)-DJ_MIN)) THEN
              TMPR = (C_SW(ICOD)-C_SW(IBASE))/N_REF
              JTOTC = C_JB(ICOD)+W_SW*TMPR
              IF (JTOTC < BEST_J) THEN
                BEST_J = JTOTC
                IBEST = ICOD
              ENDIF
            ENDIF
          ENDIF
        ENDDO
      ENDIF

      IF (IBEST > 0) THEN
        ACT(IPH) = 1
        PAT_U(IPH) = C_PU(IBEST)
        PAT_L(IPH) = C_PL(IBEST)
        FAMS(IPH) = C_FA(IBEST)
        PZN_S(IPH) = PZN(IPH)
        SIG_U(IPH) = BSIG(IPH,1)
        SIG_L(IPH) = BSIG(IPH,2)
      ENDIF

    ENDIF

  ENDDO

ENDIF

!==============================================================
! Step 6: gate signal generation
!==============================================================
DO IPH = 1,3
  IF (ACT(IPH) == 1) THEN
    DO JARM = 1,2
      IF (JARM == 1) THEN
        PCOD = PAT_U(IPH)
      ELSE
        PCOD = PAT_L(IPH)
      ENDIF
      DO JPOS = 1,3
        KSM = KMAP(JARM,JPOS)
        ROLE = MOD(PCOD/POW3(JPOS),3)
        IF (ROLE == 2) THEN
          G_FIN(IPH,KSM) = PWMF(IPH,JARM)
        ELSE
          G_FIN(IPH,KSM) = ROLE
        ENDIF
      ENDDO
    ENDDO
  ELSE
    DO KSM = 1,6
      G_FIN(IPH,KSM) = G_BASE(IPH,KSM)
    ENDDO
  ENDIF
ENDDO

!==============================================================
! Diagnostics
!==============================================================
BMASK = 0
IF (ACT(1) == 1) THEN
  BMASK = BMASK+1
ENDIF
IF (ACT(2) == 1) THEN
  BMASK = BMASK+2
ENDIF
IF (ACT(3) == 1) THEN
  BMASK = BMASK+4
ENDIF

MCODE = 0
IF (BAL(MON_PH) == 1) THEN
  MCODE = 6
  IF (ACT(MON_PH) == 1) THEN
    MCODE = FAMS(MON_PH)
  ENDIF
ENDIF

!==============================================================
! Outputs
!==============================================================
DO KSM = 1,6
  Sa_local(KSM) = G_FIN(1,KSM)
  Sb_local(KSM) = G_FIN(2,KSM)
  Sc_local(KSM) = G_FIN(3,KSM)
ENDDO

$Sa = Sa_local
$Sb = Sb_local
$Sc = Sc_local

$SEL_MODE_WAV  = MCODE
$SEL_PHASE_WAV = BMASK

!==============================================================
! Persistent-state write back
!==============================================================
DO IPH = 1,3
  STORI(ISTART-1+IPH) = BAL(IPH)
  STORI(ISTART+2+IPH) = ACT(IPH)
  STORI(ISTART+5+IPH) = PAT_U(IPH)
  STORI(ISTART+8+IPH) = PAT_L(IPH)
  STORI(ISTART+11+IPH) = FAMS(IPH)
  STORI(ISTART+14+IPH) = PZN_S(IPH)
  STORI(ISTART+17+IPH) = SIG_U(IPH)
  STORI(ISTART+20+IPH) = SIG_L(IPH)
  DO KSM = 1,6
    STORI(ISTART+17+6*IPH+KSM) = G_FIN(IPH,KSM)
  ENDDO
ENDDO
STORI(ISTART+42) = NUPD

STORF(RSTART)   = PWM_IN
STORF(RSTART+1) = PWM_P1
STORF(RSTART+2) = T_LAST
STORF(RSTART+3) = T_PRED

NSTORI = NSTORI+43
NSTORF = NSTORF+4
