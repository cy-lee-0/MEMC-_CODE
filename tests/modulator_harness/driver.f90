! Offline test driver for the Modulator script.
! Simplified model (NOT an HMMC circuit model):
!  - 3-phase sinusoidal references, Vmid = 0, no circulating
!    or energy terms in the arm references.
!  - State from phase-voltage polarity with a Z band.
!  - Arm currents are prescribed current sources:
!      i_u = Iu_dc + 0.5 ia ,  i_l = Il_dc - 0.5 ia
!    Iu_dc, Il_dc come from a slow PI that holds each arm's
!    average capacitor voltage at 125 V (stand-in for the
!    outer energy controllers of the real converter).
!  - Capacitors: dVc = g * i_arm * dt / C   (charging +)
! args: tend  init_sic_offset_V  label
program drv
  use psenv
  implicit none
  real*8, parameter :: PI2 = 6.283185307179586d0
  real*8 :: tend, dt, f0, w, vpk, fc, vz, ipk, csm, vstar
  real*8 :: t, car, ia, v(3), vp(3), vn(3), off
  real*8 :: vc(3,6), iu(3), il(3), eu, el
  real*8 :: intu(3), intl(3), kp, ki, mu, ml
  integer :: pzn(3), st, stprev, ph, k, nstep, istep
  integer :: gb(3,6), g(3,6), gprev(3,6), arm, nsi
  integer :: bitc, mcode, mprev
  integer :: nmis_base, nmis_cnt, nhys, cntu, cntl
  integer :: ntr(6), nmode(0:6), nact
  real*8 :: vref, d, spr, sprmax, spravg, gsi, gsic, gdiff
  real*8 :: tmeas, ncyc, ephc, vmx, vmn, armavg
  real :: vsing(6)
  character(len=32) :: arg, label
  integer :: sick, si1, si2, nupdm
  real :: tl_prev, tpred_last

  call get_command_argument(1, arg); read(arg,*) tend
  call get_command_argument(2, arg); read(arg,*) off
  call get_command_argument(3, label)

  dt = 1.0d-6
  f0 = 60.0d0
  w = PI2*f0
  vpk = 310.0d0
  fc = 15000.0d0
  vz = 30.0d0
  ipk = 10.7d0
  csm = 1.801d-3
  vstar = 125.0d0
  kp = 0.02d0
  ki = 0.2d0

  vc = vstar
  vc(:,1) = vstar + off
  vc(:,6) = vstar + off
  intu = 0; intl = 0
  gprev = 0
  stprev = 1
  NSTORI = 1
  NSTORF = 1
  DELT = dt
  nstep = nint(tend/dt)
  tmeas = tend - 3.0d0/f0
  nmis_base = 0; nmis_cnt = 0; nhys = 0
  ntr = 0; nmode = 0; nact = 0
  sprmax = 0; spravg = 0; gsi = 0; gsic = 0
  mprev = 0
  armavg = 0
  nupdm = 0
  tl_prev = -1.0

  do istep = 0, nstep
    t = istep*dt
    TIME = t
    TIMEZERO = (istep == 0)
    car = 1.0d0 - 2.0d0*abs(mod(t*fc, 1.0d0) - 0.5d0)
    v(1) = vpk*sin(w*t)
    v(2) = vpk*sin(w*t - PI2/3.0d0)
    v(3) = vpk*sin(w*t + PI2/3.0d0)
    do ph = 1, 3
      if (v(ph) > vz) then
        pzn(ph) = 1
      else if (v(ph) < -vz) then
        pzn(ph) = -1
      else
        pzn(ph) = 0
      end if
    end do
    st = map_state(pzn(1), pzn(2), pzn(3))
    if (st == 0) st = stprev
    stprev = st
    ! decode back so refs follow the state actually used
    call decode(st, pzn)
    do ph = 1, 3
      if (pzn(ph) == 1) then
        vp(ph) = 375.0d0 - v(ph); vn(ph) = v(ph)
      else if (pzn(ph) == -1) then
        vp(ph) = -v(ph); vn(ph) = 375.0d0 + v(ph)
      else
        vp(ph) = -v(ph); vn(ph) = v(ph)
      end if
      ia = ipk*sin(w*t - (ph-1)*PI2/3.0d0)
      mu = sum(vc(ph,1:3))/3.0d0
      ml = sum(vc(ph,4:6))/3.0d0
      eu = vstar - mu
      el = vstar - ml
      intu(ph) = intu(ph) + ki*eu*dt
      intl(ph) = intl(ph) + ki*el*dt
      iu(ph) = kp*eu + intu(ph) + 0.5d0*ia
      il(ph) = kp*el + intl(ph) - 0.5d0*ia
    end do

    ! ---- ports ----
    P_State = real(st)
    P_PWM = real(car)
    P_Vap_ref = real(vp(1)); P_Van_ref = real(vn(1))
    P_Vbp_ref = real(vp(2)); P_Vbn_ref = real(vn(2))
    P_Vcp_ref = real(vp(3)); P_Vcn_ref = real(vn(3))
    P_Vcapsa = real(vc(1,:)/1000.0d0)
    P_Vcapsb = real(vc(2,:)/1000.0d0)
    P_Vcapsc = real(vc(3,:)/1000.0d0)
    P_Icma = real((/iu(1), il(1)/)/1000.0d0)
    P_Icmb = real((/iu(2), il(2)/)/1000.0d0)
    P_Icmc = real((/iu(3), il(3)/)/1000.0d0)

    NSTORI = 1
    NSTORF = 1
    call MODSTEP()
    if (t >= tmeas .and. STORF(3) /= tl_prev) nupdm = nupdm + 1
    tl_prev = STORF(3)
    tpred_last = STORF(4)
    g(1,:) = P_Sa; g(2,:) = P_Sb; g(3,:) = P_Sc
    bitc = nint(P_SEL_PHASE_WAV)
    mcode = nint(P_SEL_MODE_WAV)

    ! ---- independent base NL-PWM (Eqs. 4, 5) ----
    gb = 0
    do ph = 1, 3
      if (ph == 1) vsing = P_Vcapsa
      if (ph == 2) vsing = P_Vcapsb
      if (ph == 3) vsing = P_Vcapsc
      do arm = 1, 2
        if (arm == 1) then
          vref = dble(real(vp(ph))); sick = 1; si1 = 2; si2 = 3
          d = iu(ph)
        else
          vref = dble(real(vn(ph))); sick = 6; si1 = 4; si2 = 5
          d = il(ph)
        end if
        nsi = 0
        if (vref >= 250.0d0) then
          nsi = 2
        else if (vref >= 125.0d0) then
          nsi = 1
        end if
        if (nsi == 1) then
          if (real(d/1000.0d0)*1000.0 > 0.0) then
            if (vsing(si1)*1000.0 <= vsing(si2)*1000.0) then
              gb(ph,si1) = 1
            else
              gb(ph,si2) = 1
            end if
          else
            if (vsing(si1)*1000.0 >= vsing(si2)*1000.0) then
              gb(ph,si1) = 1
            else
              gb(ph,si2) = 1
            end if
          end if
        else if (nsi == 2) then
          gb(ph,si1) = 1; gb(ph,si2) = 1
        end if
        if (vref >= 0.0d0) then
          if (125.0*real(car) + nsi*125.0 < real(vref)) gb(ph,sick) = 1
        end if
      end do
      ! checks
      if (.not. btest(bitc, ph-1)) then
        if (any(g(ph,:) /= gb(ph,:))) nmis_base = nmis_base + 1
      end if
      cntu = sum(g(ph,1:3)) - sum(gb(ph,1:3))
      cntl = sum(g(ph,4:6)) - sum(gb(ph,4:6))
      if (cntu /= 0 .or. cntl /= 0) nmis_cnt = nmis_cnt + 1
    end do

    ! hysteresis check on monitored phase C
    vmx = maxval(dble(P_Vcapsc))*1000.0d0
    vmn = minval(dble(P_Vcapsc))*1000.0d0
    ephc = (vmx - vmn)/vstar
    if (mprev == 0 .and. mcode /= 0 .and. ephc <= 0.05d0) nhys = nhys + 1
    if (mprev /= 0 .and. mcode == 0 .and. ephc > 0.0300001d0) nhys = nhys + 1
    mprev = mcode

    ! ---- capacitor update ----
    do ph = 1, 3
      do k = 1, 6
        if (k <= 3) then
          vc(ph,k) = vc(ph,k) + g(ph,k)*iu(ph)*dt/csm
        else
          vc(ph,k) = vc(ph,k) + g(ph,k)*il(ph)*dt/csm
        end if
      end do
    end do

    ! ---- metrics over the last 3 cycles, phase C ----
    if (t >= tmeas) then
      spr = maxval(vc(3,:)) - minval(vc(3,:))
      sprmax = max(sprmax, spr)
      spravg = spravg + spr
      gsi = gsi + sum(vc(3,2:5))/4.0d0
      gsic = gsic + (vc(3,1) + vc(3,6))/2.0d0
      armavg = armavg + sum(vc(3,:))/6.0d0
      do k = 1, 6
        if (g(3,k) /= gprev(3,k)) ntr(k) = ntr(k) + 1
      end do
      if (mcode >= 0 .and. mcode <= 6) nmode(mcode) = nmode(mcode) + 1
      if (btest(bitc, 2)) nact = nact + 1
    end if
    gprev = g
  end do

  ncyc = 3.0d0
  k = count((/(istep, istep = 0, nstep)/)*dt >= tmeas)
  spravg = spravg/k
  gsi = gsi/k; gsic = gsic/k; armavg = armavg/k
  gdiff = abs(gsi - gsic)
  write(*,'(A)') '=== '//trim(label)
  write(*,'(A,I0,A,I0,A,I0)') ' check: base-mismatch steps (bit off)=', &
       nmis_base, '  arm-count mismatch=', nmis_cnt, '  hysteresis viol=', nhys
  write(*,'(A,F8.3,A,F8.3,A,F8.3)') ' C-phase last 3 cyc: spread avg [V]=', spravg, &
       '  spread max [V]=', sprmax, '  mean of 6 SMs [V]=', armavg
  write(*,'(A,F8.3,A,F8.3,A,F7.3,A,F6.2,A)') ' V_Si [V]=', gsi, '  V_SiC [V]=', gsic, &
       '  |dV_group| [V]=', gdiff, ' (', 100.0d0*gdiff/vstar, ' %)'
  write(*,'(A,6F8.1,A,F8.1)') ' transitions/cycle SM1..6:', ntr/ncyc, &
       '  total/3cyc:', dble(sum(ntr))
  write(*,'(A,7I8)') ' SEL_MODE_WAV time share (steps) 0..6:', nmode
  write(*,'(A,F6.1,A)') ' candidate applied on C: ', 100.0d0*nact/k, ' % of steps'
  write(*,'(A,6F9.3)') ' final Vc C [V]:', vc(3,:)
  write(*,'(A,I0,A,ES10.3)') ' selection updates in last 3 cyc: ', nupdm, '   T_PRED [s]=', tpred_last

contains

  integer function map_state(a, b, c)
    integer, intent(in) :: a, b, c
    map_state = 0
    if (a==1 .and. b==1 .and. c==-1) map_state = 1
    if (a==-1 .and. b==-1 .and. c==1) map_state = 2
    if (a==1 .and. b==-1 .and. c==1) map_state = 3
    if (a==-1 .and. b==1 .and. c==-1) map_state = 4
    if (a==-1 .and. b==1 .and. c==1) map_state = 5
    if (a==1 .and. b==-1 .and. c==-1) map_state = 6
    if (a==0 .and. b==1 .and. c==-1) map_state = 7
    if (a==0 .and. b==-1 .and. c==1) map_state = 8
    if (a==1 .and. b==0 .and. c==-1) map_state = 9
    if (a==-1 .and. b==0 .and. c==1) map_state = 10
    if (a==1 .and. b==-1 .and. c==0) map_state = 11
    if (a==-1 .and. b==1 .and. c==0) map_state = 12
  end function

  subroutine decode(s, p)
    integer, intent(in) :: s
    integer, intent(out) :: p(3)
    integer :: tab(3,12)
    tab = reshape((/ 1,1,-1, -1,-1,1, 1,-1,1, -1,1,-1, -1,1,1, &
         1,-1,-1, 0,1,-1, 0,-1,1, 1,0,-1, -1,0,1, 1,-1,0, -1,1,0 /), (/3,12/))
    p = tab(:,s)
  end subroutine

end program drv
