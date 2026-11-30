module nocooling

!
! provides calculation of NO cooling (ref: Kockarts, GRL, vol. 7, pp 137-140, 1980)
!
  use ccpp_kinds,         only: kind_phys

  implicit none
  private

  ! Public interfaces
  public :: nocooling_init
  public :: nocooling_run

  ! Module-level variables
  real(kind_phys) :: anav
  real(kind_phys) :: ur
  real(kind_phys) :: o1_mw
  real(kind_phys) :: o2_mw
  real(kind_phys) :: n2_mw
  real(kind_phys) :: no_mw

!================================================================================================
contains
!================================================================================================

  subroutine nocooling_init(avogad, r_universal, o1_mw_in, o2_mw_in, n2_mw_in, no_mw_in, errmsg, errflg)
    real(kind_phys), intent(in) :: avogad
    real(kind_phys), intent(in) :: r_universal
    real(kind_phys), intent(in) :: o1_mw_in
    real(kind_phys), intent(in) :: o2_mw_in
    real(kind_phys), intent(in) :: n2_mw_in
    real(kind_phys), intent(in) :: no_mw_in
    integer, intent(out) :: errflg
    character(len=*), intent(out) :: errmsg

    errflg = 0
    errmsg = ''

    o1_mw = o1_mw_in
    o2_mw = o2_mw_in
    n2_mw = n2_mw_in
    no_mw = no_mw_in
    anav = avogad * 1e-3_kind_phys
    ur = r_universal * 1e4_kind_phys

  end subroutine nocooling_init

  subroutine nocooling_run(ncol, pver, t, pmid, nommr, o1mmr, o2mmr, &
                  o3mmr, n2mmr, nocool, errmsg, errflg)

    integer,         intent(in) :: ncol          ! number of columns
    integer,         intent(in) :: pver          ! number of vertical layers

    real(kind_phys), intent(in) :: t(:,:)        ! neutral gas temperature [K]
    real(kind_phys), intent(in) :: pmid(:,:)     ! model pressure at midpoints [Pa]
    real(kind_phys), intent(in) :: nommr(:,:)    ! NO (in mmr) [kg kg-1]
    real(kind_phys), intent(in) :: o1mmr(:,:)    ! O (in mmr)  [kg kg-1]
    real(kind_phys), intent(in) :: o2mmr(:,:)    ! O2 (in mmr) [kg kg-1]
    real(kind_phys), intent(in) :: o3mmr(:,:)    ! O3 (in mmr) [kg kg-1]
    real(kind_phys), intent(in) :: n2mmr(:,:)    ! N2 (in mmr) [kg kg-1]

    real(kind_phys), intent(out) :: nocool(:,:)  ! NO-cooling [J kg-1 s-1]
    integer, intent(out) :: errflg
    character(len=*), intent(out) :: errmsg

    ! Local variables
    real(kind_phys) :: mwair(ncol,pver)          ! mean molecular weight
    real(kind_phys) :: pres_cgs(ncol,pver)       ! pressure in cgs units
    real(kind_phys) :: nair(ncol,pver)           ! mean air number density (molecules/cm3)
    real(kind_phys) :: o1vmr(ncol,pver)          ! O (vmr)
    real(kind_phys) :: o2vmr(ncol,pver)          ! O2 (vmr)
    real(kind_phys) :: no_conc                   ! NO concentration divided by mean air density
    real(kind_phys) :: no_deact                  ! effective NO deactivation rate multiplied by air concentration

    ! Hwang et al., "Vibrational relaxation of NO(v=1) by oxygen atoms between 295 and 825 K"
    ! JGR, Vol. 108, No. A3, 1109, doi:10.1029/2002JA009688, 2003
    real(kind_phys), parameter :: o1_rate    = 4.2e-11_kind_phys    ! O1 reaction rate (cm3/sec)
    real(kind_phys), parameter :: o2_rate    = 2.4e-14_kind_phys    ! O2 reaction rate (cm3/sec)
    real(kind_phys), parameter :: phot_e     = 3.726e-13_kind_phys  ! photon energy at 5.3 mum (erg)
    real(kind_phys), parameter :: trans_prob = 13.3_kind_phys       ! Einstein transition probability

    integer :: idx, kdx
!---------------------------------------------------------------------------------

    errflg = 0
    errmsg = ''

    ! Calculate mean air molecular weight
    do kdx = 1, pver
       do idx = 1, ncol
          mwair(idx,kdx) = 1._kind_phys /                                                                 &
               (o2mmr(idx,kdx) / o2_mw + (o1mmr(idx,kdx) + o3mmr(idx,kdx)) / o1_mw + n2mmr(idx,kdx) / n2_mw)
       end do
    end do

    do kdx = 1, pver
       do idx = 1, ncol
          ! convert mmr to vmr
          o1vmr(idx,kdx) = o1mmr(idx,kdx) * mwair(idx,kdx) / o1_mw
          o2vmr(idx,kdx) = o2mmr(idx,kdx) * mwair(idx,kdx) / o2_mw
          ! Convert pressure to cgs units
          pres_cgs(idx,kdx) = pmid(idx,kdx) * 10._kind_phys
          ! calculate mean air number density
          nair(idx,kdx) = anav * pres_cgs(idx,kdx) / (ur * t(idx,kdx)) 
       end do
    end do

    !----------------------------------------------------------------------------------
    ! NO cooling
    !----------------------------------------------------------------------------------
    do kdx = 1, pver
       do idx = 1, ncol
          !----------------------------------------------------------------------------------
          ! calculate effective NO deactivation rate times mean air concentration
          !----------------------------------------------------------------------------------
          no_deact =  nair(idx,kdx) * (o1_rate * o1vmr(idx,kdx) + o2_rate * o2vmr(idx,kdx) )
          !----------------------------------------------------------------------------------
          ! calculate NO concentration:
          !
          !                                   Na
          !                n(NO) = mmr(NO) * ------ * rho(air)
          !                                   M(NO)
          !
          ! where M(NO) is NO molecular weight and rho(air) is mean air density.
          ! However, in order to produce a heating in energy per unit mass, we need
          ! to divide by rho(air) at the end. Therefore, rho(air) IS NOT INCLUDED IN
          ! THE CALCULATION OF n(NO).
          !----------------------------------------------------------------------------------
          no_conc = anav * nommr(idx,kdx) / no_mw 
          !----------------------------------------------------------------------------------
          ! Heating calculation. It produces a heating in erg/g/s.
          ! convert to J/kg/s
          !----------------------------------------------------------------------------------
          nocool(idx,kdx) = -1.e-4_kind_phys * phot_e * trans_prob * no_conc &
                                 * (no_deact / (no_deact + trans_prob)) * exp(-2700._kind_phys / t(idx,kdx))
       enddo
    enddo
    
  end subroutine nocooling_run

end module nocooling
