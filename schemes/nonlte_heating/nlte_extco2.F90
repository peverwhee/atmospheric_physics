module nlte_extco2
  use ccpp_kinds, only: kind_phys
  implicit none
  private

  public :: nlte_extco2_init
  public :: nlte_extco2_run

  real(kind_phys) :: day_per_sec = -huge(1.0_kind_phys)      ! seconds per day (inverse)
  real(kind_phys) :: o1_mw_inv  = -huge(1.0_kind_phys)       ! O molecular weight (inverse)
  real(kind_phys) :: o2_mw_inv  = -huge(1.0_kind_phys)       ! O2 molecular weight (inverse)
  real(kind_phys) :: co2_mw_inv = -huge(1.0_kind_phys)       ! CO2 molecular weight (inverse)
  real(kind_phys) :: n2_mw_inv  = -huge(1.0_kind_phys)       ! N2 molecular weight (inverse)

  contains
    !> \section arg_table_nlte_extco2_init  Argument Table
    !! \htmlinclude nlte_extco2_init.html
    subroutine nlte_extco2_init(seconds_per_day, errmsg, errflg)
       use nlte_common, only: o1_mw, o2_mw, co2_mw, n2_mw
       real(kind_phys),   intent(in) :: seconds_per_day
       character(len=*), intent(out) :: errmsg
       integer,          intent(out) :: errflg

       ! Initialize error variables
       errmsg = ''
       errflg = 0

       day_per_sec = 1._kind_phys/seconds_per_day
       co2_mw_inv = 1._kind_phys/co2_mw
       o1_mw_inv  = 1._kind_phys/o1_mw
       o2_mw_inv  = 1._kind_phys/o2_mw
       n2_mw_inv  = 1._kind_phys/n2_mw

    end subroutine nlte_extco2_init

    !> \section arg_table_nlte_extco2_run  Argument Table
    !! \htmlinclude nlte_extco2_run.html
    subroutine nlte_extco2_run(ncol, pver, pverp, nlte_use_extco2, mbarv, temp, pres, co2mmr, n2mmr, ommr, o2mmr, &
                               co2cooling, tempout, presout, co2_out, o_out, o2_out, n2_out, errmsg, errflg)
       use co2cool, only: co2_nlte_cool
       integer,           intent(in) :: ncol
       integer,           intent(in) :: pver
       integer,           intent(in) :: pverp
       logical,           intent(in) :: nlte_use_extco2
       real(kind_phys),   intent(in) :: mbarv(:,:)
       real(kind_phys),   intent(in) :: temp(:,:)
       real(kind_phys),   intent(in) :: pres(:,:)
       real(kind_phys),   intent(in) :: co2mmr(:,:)
       real(kind_phys),   intent(in) :: n2mmr(:,:)
       real(kind_phys),   intent(in) :: ommr(:,:)
       real(kind_phys),   intent(in) :: o2mmr(:,:)
       real(kind_phys),  intent(out) :: co2cooling(:,:)
       real(kind_phys),  intent(out) :: tempout(:,:)
       real(kind_phys),  intent(out) :: presout(:,:)
       real(kind_phys),  intent(out) :: co2_out(:,:)
       real(kind_phys),  intent(out) :: o_out(:,:)
       real(kind_phys),  intent(out) :: o2_out(:,:)
       real(kind_phys),  intent(out) :: n2_out(:,:)
       character(len=*), intent(out) :: errmsg
       integer,          intent(out) :: errflg

       ! Local variables
       real(kind_phys) :: temp_col(pverp)
       real(kind_phys) :: hPa(pverp)
       real(kind_phys) :: surf_temp
       real(kind_phys) :: co2vmr(pverp), ovmr(pverp), n2vmr(pverp), o2vmr(pverp)
       real(kind_phys) :: heatrate(pverp)
       integer :: icol

       ! Initialize error variables
       errmsg = ''
       errflg = 0
       co2cooling = 0._kind_phys
       tempout = 0._kind_phys
       presout = 0._kind_phys
       co2_out = 0._kind_phys
       o_out = 0._kind_phys
       o2_out = 0._kind_phys
       n2_out = 0._kind_phys

       if (.not. nlte_use_extco2) then
          return
       end if

       do icol=1,ncol

          ! Convert to VMR from mmr
          co2vmr(:pver) = mbarv(icol,:pver) * co2mmr(icol,:pver) * co2_mw_inv
          ovmr(:pver)   = mbarv(icol,:pver) * ommr(icol,:pver) * o1_mw_inv
          n2vmr(:pver)  = mbarv(icol,:pver) * n2mmr(icol,:pver) * n2_mw_inv
          o2vmr(:pver)  = mbarv(icol,:pver) * o2mmr(icol,:pver) * o2_mw_inv
          temp_col(:pver) = temp(icol,:pver)
          hPa(:pver)    = pres(icol,:pver) * 1.e-2_kind_phys ! Pa --> hPa

          ! create extra level at 1e3 mbar to avoid extrapolation errors
          hPa(pverp) = 1.e3_kind_phys
          co2vmr(pverp) = co2vmr(pver)
          ovmr(pverp) = ovmr(pver)
          n2vmr(pverp) = n2vmr(pver)
          o2vmr(pverp) = o2vmr(pver)
          temp_col(pverp) = temp(icol,pver)

          surf_temp = temp(icol,pver)

          tempout(icol,:) = temp(icol,1:pver)
          presout(icol,:) = hPa(1:pver)
          co2_out(icol,:) = co2vmr(1:pver)
          o_out(icol,:)   = ovmr(1:pver)
          o2_out(icol,:)  = o2vmr(1:pver)
          n2_out(icol,:)  = n2vmr(1:pver)

          heatrate(:) = 0._kind_phys

          ! Units: Temperature in K, pressure in hPa, vmrs in mol/mol, heating rate in K/day
          call co2_nlte_cool(temp_col, hPa, co2vmr, ovmr, o2vmr, n2vmr, pverp, &
                             surf_temp, heatrate) !   (K day-1)
          co2cooling(icol,1:pver) = heatrate(1:pver) * day_per_sec ! K day-1 --> K sec-1

       end do

    end subroutine nlte_extco2_run


end module nlte_extco2
