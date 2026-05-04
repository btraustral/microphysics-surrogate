module dataset_wdm6_extract

  use typeKind, only : wp
  use runtime,  only : time, time_step
  use namelists, only : fileName

  implicit none
  private

  public :: append_wdm6_sample
  public :: close_wdm6_dataset

  logical :: writer_initialized = .false.
  integer :: writer_unit = -1
  integer :: sample_id = 0
  character(len=512) :: dataset_dir = ''
  character(len=512) :: csv_path = ''
  character(len=512) :: meta_path = ''
  character(len=256) :: case_name = ''

contains

  pure function basename_noext(path) result(name)
    character(len=*), intent(in) :: path
    character(len=256) :: name
    integer :: i_last_slash, i_last_dot

    name = adjustl(trim(path))
    i_last_slash = max(index(name, '/', back=.true.), index(name, '\', back=.true.))
    if (i_last_slash > 0) name = name(i_last_slash+1:)

    i_last_dot = index(name, '.', back=.true.)
    if (i_last_dot > 1) name = name(:i_last_dot-1)
  end function basename_noext

  subroutine init_wdm6_dataset
    integer :: meta_unit

    if (writer_initialized) return

    case_name = basename_noext(trim(fileName))
    if (trim(case_name) == '') case_name = 'unknown_case'

    dataset_dir = '../datasets/' // trim(case_name)
    csv_path    = trim(dataset_dir) // '/wdm6_samples.csv'
    meta_path   = trim(dataset_dir) // '/metadata.txt'

    call execute_command_line('mkdir -p ' // trim(dataset_dir))

    open(newunit=writer_unit, file=trim(csv_path), status='replace', action='write')
    write(writer_unit,'(A)') &
      'sample_id,time_step,time_s,column_index,level_index,z_m,dt_model_s,dt_sub_s,nsub,' // &
      'tabs_pre_K,theta_pre_K,qv_pre_kgkg,qc_pre_kgkg,qr_pre_kgkg,qi_pre_kgkg,qs_pre_kgkg,qg_pre_kgkg,' // &
      'nn_pre_numkg,nc_pre_numkg,nr_pre_numkg,rho_pre_kgm3,p_pre_Pa,exner_pre,dz_m,' // &
      'tabs_post_K,theta_post_K,qv_post_kgkg,qc_post_kgkg,qr_post_kgkg,qi_post_kgkg,qs_post_kgkg,qg_post_kgkg,' // &
      'nc_post_numkg,nr_post_numkg,' // &
      'dtheta_mphys_Ks,dqv_mphys_kgkgs,dqc_mphys_kgkgs,dnc_mphys_numkgs,dqr_mphys_kgkgs,dnr_mphys_numkgs,' // &
      'dqi_mphys_kgkgs,dni_mphys_numkgs,dqs_mphys_kgkgs,dqg_mphys_kgkgs,' // &
      'rain_surface_m,snow_surface_m,graupel_surface_m'

    open(newunit=meta_unit, file=trim(meta_path), status='replace', action='write')
    write(meta_unit,'(A)') 'WDM6 dataset extraction metadata'
    write(meta_unit,'(A)') 'case_name=' // trim(case_name)
    write(meta_unit,'(A)') 'format=csv'
    write(meta_unit,'(A)') 'row_unit=one row per sample and vertical level'
    write(meta_unit,'(A)') 'sample_definition=one sample per timestep and per column'
    write(meta_unit,'(A)') 'extraction_point=input after dt_sub is computed; output after post-state and tendencies are available'
    close(meta_unit)

    writer_initialized = .true.
  end subroutine init_wdm6_dataset

  subroutine append_wdm6_sample(i_col, nsub, dt_model, dt_sub, z,                     &
                                tabs_pre, theta_pre, qv_pre, qc_pre, qr_pre,          &
                                qi_pre, qs_pre, qg_pre, nn_pre, nc_pre, nr_pre,       &
                                rho_pre, p_pre, exner_pre, dz,                         &
                                tabs_post, theta_post, qv_post, qc_post, qr_post,      &
                                qi_post, qs_post, qg_post, nc_post, nr_post,           &
                                dtheta_mphys, dqv_mphys, dqc_mphys, dnc_mphys,         &
                                dqr_mphys, dnr_mphys, dqi_mphys, dni_mphys,            &
                                dqs_mphys, dqg_mphys,                                   &
                                rain_surface, snow_surface, graupel_surface)

    integer, intent(in) :: i_col, nsub
    real(wp), intent(in) :: dt_model, dt_sub
    real(wp), intent(in) :: z(:)
    real(wp), intent(in) :: tabs_pre(:), theta_pre(:), qv_pre(:), qc_pre(:), qr_pre(:)
    real(wp), intent(in) :: qi_pre(:), qs_pre(:), qg_pre(:), nn_pre(:), nc_pre(:), nr_pre(:)
    real(wp), intent(in) :: rho_pre(:), p_pre(:), exner_pre(:), dz(:)
    real(wp), intent(in) :: tabs_post(:), theta_post(:), qv_post(:), qc_post(:), qr_post(:)
    real(wp), intent(in) :: qi_post(:), qs_post(:), qg_post(:), nc_post(:), nr_post(:)
    real(wp), intent(in) :: dtheta_mphys(:), dqv_mphys(:), dqc_mphys(:), dnc_mphys(:)
    real(wp), intent(in) :: dqr_mphys(:), dnr_mphys(:), dqi_mphys(:), dni_mphys(:)
    real(wp), intent(in) :: dqs_mphys(:), dqg_mphys(:)
    real(wp), intent(in) :: rain_surface, snow_surface, graupel_surface

    integer :: k

    if (.not. writer_initialized) call init_wdm6_dataset

    sample_id = sample_id + 1

    do k = 1, size(z)
      write(writer_unit,'(*(g0,:,","))')                                       &
        sample_id, time_step, time, i_col, k, z(k), dt_model, dt_sub, nsub,   &
        tabs_pre(k), theta_pre(k), qv_pre(k), qc_pre(k), qr_pre(k),           &
        qi_pre(k), qs_pre(k), qg_pre(k), nn_pre(k), nc_pre(k), nr_pre(k),     &
        rho_pre(k), p_pre(k), exner_pre(k), dz(k),                            &
        tabs_post(k), theta_post(k), qv_post(k), qc_post(k), qr_post(k),      &
        qi_post(k), qs_post(k), qg_post(k), nc_post(k), nr_post(k),           &
        dtheta_mphys(k), dqv_mphys(k), dqc_mphys(k), dnc_mphys(k),            &
        dqr_mphys(k), dnr_mphys(k), dqi_mphys(k), dni_mphys(k),               &
        dqs_mphys(k), dqg_mphys(k),                                           &
        rain_surface, snow_surface, graupel_surface
    end do

    flush(writer_unit)
  end subroutine append_wdm6_sample

  subroutine close_wdm6_dataset
    if (writer_initialized .and. writer_unit > 0) then
      close(writer_unit)
      writer_initialized = .false.
      writer_unit = -1
    end if
  end subroutine close_wdm6_dataset

end module dataset_wdm6_extract
