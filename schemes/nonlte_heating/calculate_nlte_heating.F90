module calculate_nlte_heating

!
! Calculate total non-LTE heating rate
!
  use ccpp_kinds,         only: kind_phys

  implicit none
  private

  ! Public interfaces
  public :: calculate_nlte_heating_run

!================================================================================================
contains
!================================================================================================

  !> \section arg_table_calculate_nlte_heating_run  Argument Table
  !! \htmlinclude calculate_nlte_heating_run.html
  subroutine calculate_nlte_heating_run(nocool, o3pcool, qrlf, errmsg, errflg)


    real(kind_phys), intent(in)    :: nocool(:,:)     ! NO cooling
    real(kind_phys), intent(in)    :: o3pcool(:,:)    ! O3P cooling
    real(kind_phys), intent(inout) :: qrlf(:,:)       ! Non-LTE longwave heating rate
    integer, intent(out) :: errflg
    character(len=*), intent(out) :: errmsg

    errflg = 0
    errmsg = ''

    qrlf = qrlf + nocool + o3pcool
    
  end subroutine calculate_nlte_heating_run

end module calculate_nlte_heating
