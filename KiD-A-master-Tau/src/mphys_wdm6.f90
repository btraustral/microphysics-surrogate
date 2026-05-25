module mphys_wdm6
  use, intrinsic :: iso_fortran_env, only : real32
  use typeKind,   only : wp
  use parameters, only : num_h_moments, num_h_bins, nspecies, nz, dt, &
                         h_names, mom_units, max_char_len, nx
  use column_variables
  use physconst,  only : p0, r_on_cp, CP, R, RATIO_MOL_WTS, G, &
                         RLVAP, RLSUB, RLFUS, tk0c, rhoW, Cwater, Cice
  use module_mp_wdm6, only : wdm6, wdm6init
  use diagnostics,      only : save_dg, i_dgtime
  use dataset_wdm6_extract, only : append_wdm6_sample

  implicit none
  private
  public :: mphys_wdm6_interface

  ! ======= CONFIG =======
  logical,   parameter :: WDM6_EXPECTS_THETA = .false.
  logical,   parameter :: DEBUG_WDM6        = .false.

  ! Tuning (all in N [#/kg])
  real(real32), parameter :: ccn0_kg    = 80.0_real32    ! CCN background [#/kg]
  real(real32), parameter :: nc_bg_kg   = 80.0_real32    ! Nc background [#/kg]
  real(real32), parameter :: qc_seed    = 1.0e-7_real32  ! activate Nr if qc > qc_seed [kg/kg]
  real(real32), parameter :: vterm_max  = 10.0_real32    ! [m/s] for sedimentation CFL
  real(real32), parameter :: nr_seed_kg = 1.0e5_real32   ! simple rain number seed [#/kg]

  real(wp),   parameter :: q_eps = 1.0e-16_wp

  logical :: micro_unset = .true.
  integer :: ih, imom
  character(max_char_len) :: name, units

contains

  subroutine mphys_wdm6_interface
    ! ===== precip =====
    real(wp) :: pptrain, pptsnow, pptgraul, pptice
    real(wp) :: pptrain_2d(nx), pptsnow_2d(nx), pptgraul_2d(nx), pptice_2d(nx)
    real(wp) :: pptrain_level(nz), pptrain_2d_prof(nz,nx)

    ! ===== 1D buffers =====
    real(wp) :: th1d(nz), t1d(nz), pi1d(nz), p1d(nz), rho1d(nz), dz1d(nz)
    real(wp) :: qv1d(nz), qc1d(nz), qr1d(nz), qi1d(nz), qs1d(nz), qg1d(nz)
    real(wp) :: nc1d(nz), nr1d(nz), ni1d(nz)

    ! ===== pre-state copies =====
    real(wp) :: theta0(nz), qv0(nz), qc0(nz), qr0(nz), qi0(nz), qs0(nz), qg0(nz)
    real(wp) :: nc0(nz), nr0(nz), ni0(nz)

    ! ===== exact WDM6 input state copies =====
    real(wp) :: th_in(nz), tabs_in(nz), qv_in(nz), qc_in(nz), qr_in(nz), qi_in(nz), qs_in(nz), qg_in(nz)
    real(wp) :: nn_in(nz), nc_in(nz), nr_in(nz), rho_in(nz), p_in(nz), exner_in(nz), dz_in(nz)

    ! ===== 3D (1×nz×1) REAL*4 for WDM6 =====
    real(real32) :: TH_3D(1,nz,1), TABS_3D(1,nz,1)
    real(real32) :: Q_3D(1,nz,1),  QC_3D(1,nz,1), QR_3D(1,nz,1), QI_3D(1,nz,1), QS_3D(1,nz,1), QG_3D(1,nz,1)
    real(real32) :: NN_3D(1,nz,1), NC_3D(1,nz,1), NR_3D(1,nz,1)
    real(real32) :: DEN_3D(1,nz,1), PII_3D(1,nz,1), P3D_3D(1,nz,1), DELZ_3D(1,nz,1)
    real(real32) :: RAIN_3D(1,1), RAINNCV_3D(1,1), SNOW_3D(1,1), SNOWNCV_3D(1,1), SR_3D(1,1)
    real(real32) :: REFL_10CM_3D(1,nz,1), GRAUPEL_3D(1,1), GRAUPELNCV_3D(1,1)

    ! Optional WDM6 outputs (need to be REAL*4, shape like primary fields)
    real(real32) :: DEN_OUT_3D(1,nz,1), DMP_OUT_3D(1,nz,1), N0P_OUT_3D(1,nz,1)
    real(real32) :: RE_CLOUD_3D(1,nz,1), RE_ICE_3D(1,nz,1), RE_SNOW_3D(1,nz,1)
    real(real32) :: XLAND_3D(1,1)

    integer :: kts, kte, i, k, nsub, isub
    real(real32) :: dt_s, dzmin32, dt_sub, dens_loc
    logical :: diagflag
    integer :: do_radar_ref
    integer :: has_reqc, has_reqi, has_reqs
    integer :: itimestep

    ! ===== constants REAL*4 =====
    real(real32), parameter :: g_loc    = real(G,               real32)
    real(real32), parameter :: cpd_loc  = real(CP,              real32)
    real(real32), parameter :: cpv_loc  = 1870.0_real32
    real(real32), parameter :: rd_loc   = real(R,               real32)
    real(real32), parameter :: rv_loc   = real(R/RATIO_MOL_WTS, real32)
    real(real32), parameter :: t0c_loc  = real(tk0c,            real32)
    real(real32), parameter :: xlv0_loc = real(RLVAP,           real32)
    real(real32), parameter :: xls_loc  = real(RLSUB,           real32)
    real(real32), parameter :: xlf_loc  = real(RLFUS,           real32)
    real(real32), parameter :: eps_loc  = real(RATIO_MOL_WTS,   real32)
    real(real32), parameter :: ep1_loc  = 1.0_real32/eps_loc - 1.0_real32
    real(real32), parameter :: ep2_loc  = 1.0_real32/eps_loc
    real(real32), parameter :: qmin_loc = 1.0e-12_real32
    real(real32), parameter :: denr_loc = real(rhoW,real32)
    real(real32), parameter :: cliq_loc = real(Cwater,real32)
    real(real32), parameter :: cice_loc = real(Cice,real32)
    real(real32), parameter :: psat_loc = 611.2_real32
    real(real32), parameter :: den0_loc = 1.225_real32

    ! Thompson-like diagnostic buffers
    real(wp) :: cloud_mass(nz),  rain_mass(nz),  ice_mass(nz),  snow_mass(nz),  graupel_mass(nz)
    real(wp) :: cloud_num (nz),  rain_num (nz),  ice_num (nz)
    real(wp) :: cloud_mass_mphys(nz), rain_mass_mphys(nz), ice_mass_mphys(nz), snow_mass_mphys(nz), graupel_mass_mphys(nz)
    real(wp) :: cloud_num_mphys (nz), rain_num_mphys (nz), ice_num_mphys (nz)
    real(wp) :: dqi_mphys_out(nz), dni_mphys_out(nz), dqs_mphys_out(nz), dqg_mphys_out(nz)
    character(16) :: units_num, units_num_s1

    ! RH diagnostics
    real(wp) :: rh_w(nz), rh_i(nz), Tloc, Ploc, esw, esi, eact

    ! ===== init =====
    kts = 1
    kte = nz
    dt_s        = real(dt, real32)
    diagflag    = .false.
    do_radar_ref = 0
    has_reqc    = 0
    has_reqi    = 0
    has_reqs    = 0
    itimestep   = 1
    XLAND_3D(1,1) = 1.0_real32   ! land

    pptrain_2d   = 0.0_wp
    pptsnow_2d   = 0.0_wp
    pptgraul_2d  = 0.0_wp
    pptice_2d    = 0.0_wp

    if (micro_unset) then
      ! WDM6 initialization:
      ! CORREGIDO: Orden correcto de argumentos según wdm6init
      ! wdm6init(den0, denr, dens, cl, cpv, ccn0, hail_opt, allowed_to_read)
      dens_loc = den0_loc  ! Usamos den0_loc para dens
      call wdm6init(den0_loc, denr_loc, dens_loc, cliq_loc, cpv_loc, ccn0_kg, 0, .false.)
      micro_unset = .false.
    end if

    ! KiD diagnostics in #/kg
    units_num    = '#/kg'
    units_num_s1 = '#/kg s-1'

    do i=1,nx
      pptrain  = 0.0_wp
      pptsnow  = 0.0_wp
      pptgraul = 0.0_wp
      pptice   = 0.0_wp
      dqi_mphys_out(:) = 0.0_wp
      dni_mphys_out(:) = 0.0_wp
      dqs_mphys_out(:) = 0.0_wp
      dqg_mphys_out(:) = 0.0_wp

      ! ---- build 1D state (including adv/div) ----
      do k=1,nz
        theta0(k) = theta(k,i)
        qv0(k)    = qv(k,i)

        qc0(k) = hydrometeors(k,i,1)%moments(1,1)
        nc0(k) = hydrometeors(k,i,1)%moments(1,2)
        qr0(k) = hydrometeors(k,i,2)%moments(1,1)
        nr0(k) = hydrometeors(k,i,2)%moments(1,2)

        if (nspecies>=3) then
          qi0(k) = hydrometeors(k,i,3)%moments(1,1)
          ni0(k) = hydrometeors(k,i,3)%moments(1,2)
        else
          qi0(k) = 0.0_wp
          ni0(k) = 0.0_wp
        end if
        if (nspecies>=4) then
          qs0(k) = hydrometeors(k,i,4)%moments(1,1)
        else
          qs0(k) = 0.0_wp
        end if
        if (nspecies>=5) then
          qg0(k) = hydrometeors(k,i,5)%moments(1,1)
        else
          qg0(k) = 0.0_wp
        end if

        th1d(k) = theta(k,i) + (dtheta_adv(k,i)+dtheta_div(k,i))*dt
        pi1d(k) = exner(k,i)
        t1d(k)  = th1d(k)*pi1d(k)
        p1d(k)  = p0*exner(k,i)**(1.0_wp/r_on_cp)
        rho1d(k)= max( p1d(k)/(R*max(t1d(k),150.0_wp)), 1.0e-3_wp )
        dz1d(k) = max( dz(k), 1.0e-2_wp )
        qv1d(k) = qv(k,i) + (dqv_adv(k,i)+dqv_div(k,i))*dt

        qc1d(k) = qc0(k) + (dhydrometeors_adv(k,i,1)%moments(1,1) + &
                            dhydrometeors_div(k,i,1)%moments(1,1))*dt
        nc1d(k) = nc0(k) + (dhydrometeors_adv(k,i,1)%moments(1,2) + &
                            dhydrometeors_div(k,i,1)%moments(1,2))*dt

        qr1d(k) = qr0(k) + (dhydrometeors_adv(k,i,2)%moments(1,1) + &
                            dhydrometeors_div(k,i,2)%moments(1,1))*dt
        nr1d(k) = nr0(k) + (dhydrometeors_adv(k,i,2)%moments(1,2) + &
                            dhydrometeors_div(k,i,2)%moments(1,2))*dt

        if (nspecies>=3) then
          qi1d(k) = qi0(k) + (dhydrometeors_adv(k,i,3)%moments(1,1) + &
                              dhydrometeors_div(k,i,3)%moments(1,1))*dt
          ni1d(k) = ni0(k) + (dhydrometeors_adv(k,i,3)%moments(1,2) + &
                              dhydrometeors_div(k,i,3)%moments(1,2))*dt
        else
          qi1d(k) = 0.0_wp
          ni1d(k) = 0.0_wp
        end if
        if (nspecies>=4) then
          qs1d(k) = qs0(k) + (dhydrometeors_adv(k,i,4)%moments(1,1) + &
                              dhydrometeors_div(k,i,4)%moments(1,1))*dt
        else
          qs1d(k) = 0.0_wp
        end if
        if (nspecies>=5) then
          qg1d(k) = qg0(k) + (dhydrometeors_adv(k,i,5)%moments(1,1) + &
                              dhydrometeors_div(k,i,5)%moments(1,1))*dt
        else
          qg1d(k) = 0.0_wp
        end if
      end do

      ! ---- pack 1D → 3D (REAL*4) ----
      do k=kts,kte
        TH_3D(1,k,1)   = real(th1d(k), real32)
        TABS_3D(1,k,1) = real(t1d(k) , real32)
        Q_3D (1,k,1)   = real(max(qv1d(k),0.0_wp), real32)
        QC_3D(1,k,1)   = real(max(qc1d(k),0.0_wp), real32)
        QR_3D(1,k,1)   = real(max(qr1d(k),0.0_wp), real32)
        QI_3D(1,k,1)   = real(max(qi1d(k),0.0_wp), real32)
        QS_3D(1,k,1)   = real(max(qs1d(k),0.0_wp), real32)
        QG_3D(1,k,1)   = real(max(qg1d(k),0.0_wp), real32)

        ! N in #/kg (no density conversion)
        NC_3D(1,k,1) = real( max(nc1d(k),0.0_wp), real32 )
        NR_3D(1,k,1) = real( max(nr1d(k),0.0_wp), real32 )

        ! Background Nc if needed [#/kg]
        if (NC_3D(1,k,1) <= 0.0_real32) then
          NC_3D(1,k,1) = nc_bg_kg
        end if

        ! Simple rain seed if qc>qc_seed and no Nr [#/kg]
        if (NR_3D(1,k,1) <= 0.0_real32 .and. QC_3D(1,k,1) > qc_seed) then
          NR_3D(1,k,1) = nr_seed_kg
        end if

        ! Clamp N in #/kg
        NC_3D(1,k,1) = min( max( NC_3D(1,k,1), 1.0e0_real32 ), 5.0e9_real32 )
        NR_3D(1,k,1) = min( max( NR_3D(1,k,1), 1.0e0_real32 ), 5.0e9_real32 )

        ! CCN in #/kg (constant with height)
        NN_3D(1,k,1) = ccn0_kg

        DEN_3D(1,k,1)       = real(rho1d(k), real32)
        PII_3D(1,k,1)       = real(max(pi1d(k),0.05_wp), real32)
        P3D_3D(1,k,1)       = real(p1d(k), real32)
        DELZ_3D(1,k,1)      = real(dz1d(k), real32)
        REFL_10CM_3D(1,k,1) = 0.0_real32

        ! Initialize optional outputs
        DEN_OUT_3D(1,k,1)  = 0.0_real32
        DMP_OUT_3D(1,k,1)  = 0.0_real32
        N0P_OUT_3D(1,k,1)  = 0.0_real32
        RE_CLOUD_3D(1,k,1) = 0.0_real32
        RE_ICE_3D(1,k,1)   = 0.0_real32
        RE_SNOW_3D(1,k,1)  = 0.0_real32
      end do

      if (DEBUG_WDM6 .and. nx==1) then
        call save_dg(qc1d, 'cloud_mass_pre', i_dgtime, trim(mom_units(1)), dim='z')
        call save_dg(real(NC_3D(1,:,1),wp), 'Nc_to_wdm6_kg', i_dgtime, '#/kg', dim='z')
        call save_dg(real(NR_3D(1,:,1),wp), 'Nr_to_wdm6_kg', i_dgtime, '#/kg', dim='z')
      end if

      RAIN_3D       = 0.0_real32
      RAINNCV_3D    = 0.0_real32
      SNOW_3D       = 0.0_real32
      SNOWNCV_3D    = 0.0_real32
      SR_3D         = 0.0_real32
      GRAUPEL_3D    = 0.0_real32
      GRAUPELNCV_3D = 0.0_real32

      ! ---- microphysics substepping (sedimentation CFL) ----
      dzmin32 = minval(DELZ_3D)
      if (dzmin32>0.0_real32 .and. vterm_max>0.0_real32) then
        nsub = max(1, ceiling( dt_s / (0.5_real32*dzmin32/vterm_max) ))
      else
        nsub = 1
      end if
      dt_sub = dt_s/real(nsub,real32)

      ! DATASET INPUT POINT:
      ! Insert dataset extraction here if you want the exact state that will
      ! be passed to WDM6, including the effective microphysics substep dt_sub.
      ! At this point the pre-microphysics state is fully prepared in:
      !   th1d/t1d, qv1d, qc1d, qr1d, qi1d, qs1d, qg1d,
      !   nc1d, nr1d, rho1d, p1d, pi1d, dz1d
      ! and also packed into:
      !   TH_3D or TABS_3D, Q_3D, QC_3D, QR_3D, QI_3D, QS_3D, QG_3D,
      !   NN_3D, NC_3D, NR_3D, DEN_3D, PII_3D, P3D_3D, DELZ_3D
      ! Recommended metadata to save here:
      !   i, nsub, dt_s, dt_sub
      th_in(:)    = th1d(:)
      tabs_in(:)  = t1d(:)
      qv_in(:)    = qv1d(:)
      qc_in(:)    = qc1d(:)
      qr_in(:)    = qr1d(:)
      qi_in(:)    = qi1d(:)
      qs_in(:)    = qs1d(:)
      qg_in(:)    = qg1d(:)
      nn_in(:)    = real(NN_3D(1,:,1), wp)
      nc_in(:)    = nc1d(:)
      nr_in(:)    = nr1d(:)
      rho_in(:)   = rho1d(:)
      p_in(:)     = p1d(:)
      exner_in(:) = pi1d(:)
      dz_in(:)    = dz1d(:)

      do isub=1,nsub
        if (WDM6_EXPECTS_THETA) then
          call wdm6( TH_3D, Q_3D, QC_3D, QR_3D, QI_3D, QS_3D, QG_3D,            &
                     NN_3D, NC_3D, NR_3D,                                        &
                     DEN_3D, PII_3D, P3D_3D, DELZ_3D, dt_sub,                    &
                     g_loc, cpd_loc, cpv_loc, ccn0_kg, rd_loc, rv_loc, t0c_loc,  &
                     ep1_loc, ep2_loc, qmin_loc,                                 &
                     xls_loc, xlv0_loc, xlf_loc, den0_loc, denr_loc,             &
                     cliq_loc, cice_loc, psat_loc,                               &
                     XLAND_3D,                                                   &
                     RAIN_3D, RAINNCV_3D,                                        &
                     SNOW_3D, SNOWNCV_3D, SR_3D,                                 &
                     DEN_OUT_3D, DMP_OUT_3D, N0P_OUT_3D,                         &
                     REFL_10CM_3D, diagflag, do_radar_ref,                       &
                     GRAUPEL_3D, GRAUPELNCV_3D, itimestep,                       &
                     has_reqc, has_reqi, has_reqs,                               &
                     RE_CLOUD_3D, RE_ICE_3D, RE_SNOW_3D,                         &
                     1, 1, 1, 1, kts, kte, &   ! ids, ide, jds, jde, kds, kde
                     1, 1, 1, 1, kts, kte, &   ! ims, ime, jms, jme, kms, kme
                     1, 1, 1, 1, kts, kte )    ! its, ite, jts, jte, kts, kte
        else
          call wdm6( TABS_3D, Q_3D, QC_3D, QR_3D, QI_3D, QS_3D, QG_3D,           &
                     NN_3D, NC_3D, NR_3D,                                        &
                     DEN_3D, PII_3D, P3D_3D, DELZ_3D, dt_sub,                    &
                     g_loc, cpd_loc, cpv_loc, ccn0_kg, rd_loc, rv_loc, t0c_loc,  &
                     ep1_loc, ep2_loc, qmin_loc,                                 &
                     xls_loc, xlv0_loc, xlf_loc, den0_loc, denr_loc,             &
                     cliq_loc, cice_loc, psat_loc,                               &
                     XLAND_3D,                                                   &
                     RAIN_3D, RAINNCV_3D,                                        &
                     SNOW_3D, SNOWNCV_3D, SR_3D,                                 &
                     DEN_OUT_3D, DMP_OUT_3D, N0P_OUT_3D,                         &
                     REFL_10CM_3D, diagflag, do_radar_ref,                       &
                     GRAUPEL_3D, GRAUPELNCV_3D, itimestep,                       &
                     has_reqc, has_reqi, has_reqs,                               &
                     RE_CLOUD_3D, RE_ICE_3D, RE_SNOW_3D,                         &
                     1, 1, 1, 1, kts, kte, &   ! ids, ide, jds, jde, kds, kde
                     1, 1, 1, 1, kts, kte, &   ! ims, ime, jms, jme, kms, kme
                     1, 1, 1, 1, kts, kte )    ! its, ite, jts, jte, kts, kte
        end if
      end do

      ! ---- unpack 3D → 1D ----
      do k=kts,kte
        qv1d(k) = max( real(Q_3D (1,k,1), wp), 0.0_wp )
        qc1d(k) = max( real(QC_3D(1,k,1), wp), 0.0_wp )
        qr1d(k) = max( real(QR_3D(1,k,1), wp), 0.0_wp )
        qi1d(k) = max( real(QI_3D(1,k,1), wp), 0.0_wp )
        qs1d(k) = max( real(QS_3D(1,k,1), wp), 0.0_wp )
        qg1d(k) = max( real(QG_3D(1,k,1), wp), 0.0_wp )

        ! N stays in #/kg (no density conversion)
        nc1d(k) = max( real(NC_3D(1,k,1), wp), 0.0_wp )
        nr1d(k) = max( real(NR_3D(1,k,1), wp), 0.0_wp )

        if (WDM6_EXPECTS_THETA) then
          th1d(k) = max( real(TH_3D(1,k,1), wp), 150.0_wp )
        else
          th1d(k) = max( real(TABS_3D(1,k,1), wp) / max(pi1d(k),1.0e-6_wp), 150.0_wp )
        end if
      end do

      ! DATASET OUTPUT POINT:
      ! Insert dataset extraction here if you want the post-WDM6 state
      ! immediately after unpacking the updated fields and before extra
      ! diagnostics are computed.
      ! At this point the post-microphysics state is available in:
      !   th1d, qv1d, qc1d, qr1d, qi1d, qs1d, qg1d, nc1d, nr1d
      ! and the corresponding packed arrays still contain the WDM6 outputs:
      !   TH_3D or TABS_3D, Q_3D, QC_3D, QR_3D, QI_3D, QS_3D, QG_3D,
      !   NC_3D, NR_3D, RAIN_3D, SNOW_3D, GRAUPEL_3D
      ! This is the cleanest point to build targets Y from updated states.

      ! ---- RH diagnostics ----
      if (nx == 1) then
        do k=1,nz
          Tloc = th1d(k)*pi1d(k)
          Ploc = p1d(k)
          esw  = sat_es_water(Tloc)
          esi  = sat_es_ice(Tloc)
          eact = Ploc * qv1d(k) / (real(eps_loc,wp) + qv1d(k))
          rh_w(k) = max(0.0_wp, min(120.0_wp, 100.0_wp*eact/max(esw,1.0_wp)))
          rh_i(k) = max(0.0_wp, min(120.0_wp, 100.0_wp*eact/max(esi,1.0_wp)))
        end do
        call save_dg(rh_w, 'RH',     i_dgtime, '%', dim='z')
        call save_dg(rh_i, 'RH_ice', i_dgtime, '%', dim='z')
      end if

      ! ---- precip ----
      pptrain  = real(RAIN_3D(1,1), wp)
      pptsnow  = real(SNOW_3D(1,1), wp)
      pptgraul = real(GRAUPEL_3D(1,1), wp)
      pptice   = pptsnow + pptgraul

      if (nx == 1) then
        imom=1
        ih=2; name='surface_ppt_for_'//trim(h_names(ih)); units=trim(mom_units(imom))//' m'
        call save_dg(pptrain, name, i_dgtime, units, dim='time')
        ih=3; name='surface_ppt_for_'//trim(h_names(ih)); units=trim(mom_units(imom))//' m'
        call save_dg(pptice , name, i_dgtime, units, dim='time')
        ih=4; name='surface_ppt_for_'//trim(h_names(ih)); units=trim(mom_units(imom))//' m'
        call save_dg(pptsnow, name, i_dgtime, units, dim='time')
        ih=5; name='surface_ppt_for_'//trim(h_names(ih)); units=trim(mom_units(imom))//' m'
        call save_dg(pptgraul,name, i_dgtime, units, dim='time')
        name='total_surface_ppt'; units=trim(mom_units(imom))//' m'
        call save_dg((pptice+pptrain+pptsnow+pptgraul), name, i_dgtime, units, dim='time')
      else
        pptrain_2d(i)  = pptrain
        pptsnow_2d(i)  = pptsnow
        pptgraul_2d(i) = pptgraul
        pptice_2d(i)   = pptice
      end if

      ! ---- Thompson-like state diagnostics ----
      cloud_mass(:) = qc1d(:)
      rain_mass (:) = qr1d(:)
      if (nspecies>=3) ice_mass(:)    = qi1d(:)
      if (nspecies>=4) snow_mass(:)   = qs1d(:)
      if (nspecies>=5) graupel_mass(:)= qg1d(:)

      cloud_num(:) = nc1d(:)
      rain_num (:) = nr1d(:)
      if (nspecies>=3) ice_num(:) = ni1d(:)

      if (nx == 1) then
        call save_dg(cloud_mass, 'cloud_mass', i_dgtime, trim(mom_units(1)), dim='z')
        call save_dg(rain_mass , 'rain_mass' , i_dgtime, trim(mom_units(1)), dim='z')
        if (nspecies>=3) call save_dg(ice_mass,    'ice_mass',    i_dgtime, trim(mom_units(1)), dim='z')
        if (nspecies>=4) call save_dg(snow_mass,   'snow_mass',   i_dgtime, trim(mom_units(1)), dim='z')
        if (nspecies>=5) call save_dg(graupel_mass,'graupel_mass',i_dgtime, trim(mom_units(1)), dim='z')

        call save_dg(cloud_num, 'cloud_number', i_dgtime, units_num, dim='z')
        call save_dg(rain_num , 'rain_number' , i_dgtime, units_num, dim='z')
        if (nspecies>=3) call save_dg(ice_num , 'ice_number'  , i_dgtime, units_num, dim='z')
      end if

      ! ---- Back-out microphysical tendencies ----
      do k=1,nz
        dtheta_mphys(k,i) = ( th1d(k) - theta0(k) )/dt - ( dtheta_adv(k,i)+dtheta_div(k,i) )
        dqv_mphys   (k,i) = ( qv1d(k) - qv0  (k) )/dt - ( dqv_adv   (k,i)+dqv_div   (k,i) )

        dhydrometeors_mphys(k,i,1)%moments(1,1) = ( qc1d(k)-qc0(k) )/dt - &
             ( dhydrometeors_adv(k,i,1)%moments(1,1) + dhydrometeors_div(k,i,1)%moments(1,1) )
        dhydrometeors_mphys(k,i,1)%moments(1,2) = ( nc1d(k)-nc0(k) )/dt - &
             ( dhydrometeors_adv(k,i,1)%moments(1,2) + dhydrometeors_div(k,i,1)%moments(1,2) )

        dhydrometeors_mphys(k,i,2)%moments(1,1) = ( qr1d(k)-qr0(k) )/dt - &
             ( dhydrometeors_adv(k,i,2)%moments(1,1) + dhydrometeors_div(k,i,2)%moments(1,1) )
        dhydrometeors_mphys(k,i,2)%moments(1,2) = ( nr1d(k)-nr0(k) )/dt - &
             ( dhydrometeors_adv(k,i,2)%moments(1,2) + dhydrometeors_div(k,i,2)%moments(1,2) )

        if (nspecies>=3) then
          dhydrometeors_mphys(k,i,3)%moments(1,1) = ( qi1d(k)-qi0(k) )/dt - &
               ( dhydrometeors_adv(k,i,3)%moments(1,1) + dhydrometeors_div(k,i,3)%moments(1,1) )
          dhydrometeors_mphys(k,i,3)%moments(1,2) = ( ni1d(k)-ni0(k) )/dt - &
               ( dhydrometeors_adv(k,i,3)%moments(1,2) + dhydrometeors_div(k,i,3)%moments(1,2) )
        end if
        if (nspecies>=4) then
          dhydrometeors_mphys(k,i,4)%moments(1,1) = ( qs1d(k)-qs0(k) )/dt - &
               ( dhydrometeors_adv(k,i,4)%moments(1,1) + dhydrometeors_div(k,i,4)%moments(1,1) )
        end if
        if (nspecies>=5) then
          dhydrometeors_mphys(k,i,5)%moments(1,1) = ( qg1d(k)-qg0(k) )/dt - &
               ( dhydrometeors_adv(k,i,5)%moments(1,1) + dhydrometeors_div(k,i,5)%moments(1,1) )
        end if
      end do

      ! Tendencies diagnostics
      do k=1,nz
        cloud_mass_mphys   (k) = dhydrometeors_mphys(k,i,1)%moments(1,1)
        rain_mass_mphys    (k) = dhydrometeors_mphys(k,i,2)%moments(1,1)
        if (nspecies>=3) ice_mass_mphys   (k) = dhydrometeors_mphys(k,i,3)%moments(1,1)
        if (nspecies>=4) snow_mass_mphys  (k) = dhydrometeors_mphys(k,i,4)%moments(1,1)
        if (nspecies>=5) graupel_mass_mphys(k) = dhydrometeors_mphys(k,i,5)%moments(1,1)

        cloud_num_mphys    (k) = dhydrometeors_mphys(k,i,1)%moments(1,2)
        rain_num_mphys     (k) = dhydrometeors_mphys(k,i,2)%moments(1,2)
        if (nspecies>=3) ice_num_mphys     (k) = dhydrometeors_mphys(k,i,3)%moments(1,2)
        if (nspecies>=3) dqi_mphys_out(k) = dhydrometeors_mphys(k,i,3)%moments(1,1)
        if (nspecies>=3) dni_mphys_out(k) = dhydrometeors_mphys(k,i,3)%moments(1,2)
        if (nspecies>=4) dqs_mphys_out(k) = dhydrometeors_mphys(k,i,4)%moments(1,1)
        if (nspecies>=5) dqg_mphys_out(k) = dhydrometeors_mphys(k,i,5)%moments(1,1)
      end do

      if (nx == 1) then
        call save_dg(dtheta_mphys(:,i), 'tendency_theta_mphys', i_dgtime, 'K s-1', dim='z')
        call save_dg(dqv_mphys(:,i),     'tendency_qv_mphys',   i_dgtime, trim(mom_units(1))//' s-1', dim='z')

        call save_dg(cloud_mass_mphys, 'cloud_mass_mphys', i_dgtime, trim(mom_units(1))//' s-1', dim='z')
        call save_dg(rain_mass_mphys , 'rain_mass_mphys' , i_dgtime, trim(mom_units(1))//' s-1', dim='z')
        if (nspecies>=3) call save_dg(ice_mass_mphys   , 'ice_mass_mphys'   , i_dgtime, trim(mom_units(1))//' s-1', dim='z')
        if (nspecies>=4) call save_dg(snow_mass_mphys  , 'snow_mass_mphys'  , i_dgtime, trim(mom_units(1))//' s-1', dim='z')
        if (nspecies>=5) call save_dg(graupel_mass_mphys,'graupel_mass_mphys',i_dgtime, trim(mom_units(1))//' s-1', dim='z')

        call save_dg(cloud_num_mphys, 'cloud_number_mphys', i_dgtime, units_num_s1, dim='z')
        call save_dg(rain_num_mphys , 'rain_number_mphys' , i_dgtime, units_num_s1, dim='z')
        if (nspecies>=3) call save_dg(ice_num_mphys , 'ice_number_mphys'  , i_dgtime, units_num_s1, dim='z')
      end if

      call append_wdm6_sample( i, nsub, real(dt_s,wp), real(dt_sub,wp), z,                &
                               tabs_in, th_in, qv_in, qc_in, qr_in, qi_in, qs_in, qg_in,  &
                               nn_in, nc_in, nr_in, rho_in, p_in, exner_in, dz_in,         &
                               th1d(:)*pi1d(:), th1d, qv1d, qc1d, qr1d, qi1d, qs1d, qg1d,  &
                               nc1d, nr1d, dtheta_mphys(:,i), dqv_mphys(:,i),               &
                               cloud_mass_mphys, cloud_num_mphys, rain_mass_mphys,          &
                               rain_num_mphys, dqi_mphys_out, dni_mphys_out,                &
                               dqs_mphys_out, dqg_mphys_out,                                 &
                               pptrain, pptsnow, pptgraul )

    end do  ! i

    ! ---- aggregates for nx>1 ----
    if (nx > 1) then
      imom=1
      ih=2; name='surface_ppt_for_'//trim(h_names(ih)); units=trim(mom_units(imom))//' m'
      call save_dg(pptrain_2d, name, i_dgtime, units, dim='time')
      ih=3; name='surface_ppt_for_'//trim(h_names(ih)); units=trim(mom_units(imom))//' m'
      call save_dg(pptice_2d,  name, i_dgtime,  units, dim='time')
      ih=4; name='surface_ppt_for_'//trim(h_names(ih)); units=trim(mom_units(imom))//' m'
      call save_dg(pptsnow_2d, name, i_dgtime,  units, dim='time')
      ih=5; name='surface_ppt_for_'//trim(h_names(ih)); units=trim(mom_units(imom))//' m'
      call save_dg(pptgraul_2d,name, i_dgtime,  units, dim='time')

      name='total_surface_ppt'; units=trim(mom_units(imom))//' m'
      call save_dg((pptice_2d+pptrain_2d+pptsnow_2d+pptgraul_2d), name, i_dgtime, units, dim='time')

      ! precip profile placeholder (like Thompson)
      pptrain_2d_prof(:,:) = 0.0_wp
      call save_dg(pptrain_2d_prof, 'precip_level', i_dgtime, trim(mom_units(1))//' m', dim='z,x')
    end if

  end subroutine mphys_wdm6_interface

  ! ===== helper functions: saturation vapor pressure (Pa) =====
  pure real(wp) function sat_es_water(T) result(es)
    real(wp), intent(in) :: T
    real(wp) :: Tc
    Tc = T - 273.15_wp
    es = 611.2_wp*exp(17.67_wp*Tc/(Tc+243.5_wp))
  end function sat_es_water

  pure real(wp) function sat_es_ice(T) result(es)
    real(wp), intent(in) :: T
    real(wp) :: Tc
    Tc = T - 273.15_wp
    es = 611.2_wp*exp(22.46_wp*Tc/(Tc+272.62_wp))
  end function sat_es_ice

end module mphys_wdm6
