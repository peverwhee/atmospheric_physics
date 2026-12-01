module nlte_common
  use ccpp_kinds, only: kind_phys

  implicit none
  private

  integer,         public, parameter :: tgcmlevs = 29
  real(kind_phys), public, parameter :: p0       = 5.e-5_kind_phys  ! TIE-GCM reference pressure [Pa]

  real(kind_phys), public :: co2_mw
  real(kind_phys), public :: o1_mw
  real(kind_phys), public :: o2_mw
  real(kind_phys), public :: o3_mw
  real(kind_phys), public :: no_mw
  real(kind_phys), public :: n2_mw
  real(kind_phys), public :: anav
  real(kind_phys), public :: ur

  public :: nlte_common_init

  contains

  subroutine nlte_common_init(avogad, r_universal, co2_mw_in, o1_mw_in, o2_mw_in, o3_mw_in, &
                  n2_mw_in, no_mw_in, errmsg, errflg)

     real(kind_phys), intent(in) :: avogad
     real(kind_phys), intent(in) :: r_universal
     real(kind_phys), intent(in) :: co2_mw_in
     real(kind_phys), intent(in) :: o1_mw_in
     real(kind_phys), intent(in) :: o2_mw_in
     real(kind_phys), intent(in) :: o3_mw_in
     real(kind_phys), intent(in) :: n2_mw_in
     real(kind_phys), intent(in) :: no_mw_in
     integer, intent(out) :: errflg
     character(len=*), intent(out) :: errmsg

     errmsg = ''
     errflg = 0

     co2_mw = co2_mw_in
     o1_mw = o1_mw_in
     o2_mw = o2_mw_in
     o3_mw = o3_mw_in
     no_mw = no_mw_in
     n2_mw = n2_mw_in

     anav = avogad * 1e-3_kind_phys
     ur = r_universal * 1e4_kind_phys

  end subroutine nlte_common_init

end module nlte_common
