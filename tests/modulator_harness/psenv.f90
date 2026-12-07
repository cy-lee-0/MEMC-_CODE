module psenv
  implicit none
  real*8 :: TIME, DELT
  logical :: TIMEZERO
  integer :: STORI(4000), NSTORI
  real :: STORF(4000)
  integer :: NSTORF
  real :: P_State, P_PWM
  real :: P_Vap_ref, P_Van_ref, P_Vbp_ref, P_Vbn_ref
  real :: P_Vcp_ref, P_Vcn_ref
  real :: P_Vcapsa(6), P_Vcapsb(6), P_Vcapsc(6)
  real :: P_Icma(2), P_Icmb(2), P_Icmc(2)
  integer :: P_Sa(6), P_Sb(6), P_Sc(6)
  real :: P_SEL_MODE_WAV, P_SEL_PHASE_WAV
end module psenv
