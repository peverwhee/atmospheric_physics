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
  subroutine calculate_nlte_heating_run(qrlfomichev, o3cool, nocool, o3pcool, co2cooling, cpairv, nlte_use_extco2, qrlf, errmsg, errflg)

    real(kind_phys), intent(in)    :: qrlfomichev(:,:) ! Fomichev heating rate
    real(kind_phys), intent(in)    :: o3cool(:,:)     ! O3 cooling
    real(kind_phys), intent(in)    :: nocool(:,:)     ! NO cooling
    real(kind_phys), intent(in)    :: o3pcool(:,:)    ! O3P cooling
    real(kind_phys), intent(in)    :: co2cooling(:,:) ! extended CO2 cooling (zero if not turned on)
    real(kind_phys), intent(in)    :: cpairv(:,:)     ! Composition-dependent specific heat of dry air at constant pressure
    logical,         intent(in)    :: nlte_use_extco2 ! Flag for whether we're using extended co2 cooling
    real(kind_phys),  intent(out)  :: qrlf(:,:)       ! Non-LTE longwave heating rate
    integer,          intent(out)  :: errflg
    character(len=*), intent(out)  :: errmsg

    errflg = 0
    errmsg = ''

    if (nlte_use_extco2) then
       qrlf = o3cool + (co2cooling * cpairv)
    else
       qrlf = qrlfomichev
    end if

    qrlf = qrlf + nocool + o3pcool

  end subroutine calculate_nlte_heating_run

end module calculate_nlte_heating
