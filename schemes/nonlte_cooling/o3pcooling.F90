module o3pcooling

!
! provides calculation of cooling due to ground-state atomic oxygen
!
  use ccpp_kinds,         only: kind_phys

  implicit none
  private

  ! Public interfaces
  public :: o3pcooling_init
  public :: o3pcooling_run

  ! Module-level variables
  real(kind_phys) :: anav
  real(kind_phys) :: o1_mw
  real(kind_phys), allocatable :: o3pxfac(:)

!================================================================================================
contains
!================================================================================================

   subroutine o3pcooling_init(avogad, o1_mw_in, o3pxfac_in, errmsg, errflg)
     real(kind_phys), intent(in) :: avogad
     real(kind_phys), intent(in) :: o1_mw_in
     real(kind_phys), intent(in) :: o3pxfac_in(:)
     integer, intent(out) :: errflg
     character(len=*), intent(out) :: errmsg

     errmsg = ''
     errflg = 0

     o1_mw = o1_mw_in
     anav = avogad * 1e-3_kind_phys

     if (allocated(o3pxfac)) then 
        deallocate(o3pxfac)
     end if
     allocate(o3pxfac(size(o3pxfac_in)), stat=errflg, errmsg=errmsg)
     if (errflg /= 0) then
        errmsg = 'o3pcooling_init: allocate of o3pxfac failed: '//trim(errmsg)
        return
     end if
     o3pxfac = o3pxfac_in

   end subroutine o3pcooling_init

   subroutine o3pcooling_run(ncol, pver, t, o1mmr, o3pcool, errmsg, errflg)
     !
     ! Adapted from TIE-GCM 
     ! Original equation is from Bates [1951]
     ! Masking factors are from Kockarts and Peetermans [1981]
     !
     
     integer,          intent(in) :: ncol          ! number of column
     integer,          intent(in) :: pver          ! number of vertical layers
     real(kind_phys),  intent(in) :: t(:,:)        ! neutral gas temperature [K]
     real(kind_phys),  intent(in) :: o1mmr(:,:)    ! O (in mmr) [kg kg-1]
     real(kind_phys), intent(out) :: o3pcool(:,:)  ! O(3p)-cooling [J kg-1 s-1]
     integer, intent(out) :: errflg
     character(len=*), intent(out) :: errmsg

     ! Local space

     integer  :: idx,kdx
     real(kind_phys) :: invtemp(ncol,pver)
     real(kind_phys) :: work1(ncol,pver)             
     real(kind_phys) :: work2(ncol,pver)            
     real(kind_phys) :: anavfac

     ! Coefficients in Bates equation
     real(kind_phys), parameter ::  an(3) = (/0.835E-18_kind_phys, 0.6_kind_phys, 0.2_kind_phys/)
     real(kind_phys), parameter ::  bn(3) = (/228._kind_phys,228._kind_phys,325._kind_phys/)

     errmsg = ''
     errflg = 0

     invtemp = 1.0_kind_phys / t
     anavfac = anav / o1_mw

     do kdx = 1, pver
        work1(:,kdx) = an(1)*o3pxfac(kdx)*anavfac
        do idx = 1, ncol
           work1(idx,kdx) = work1(idx,kdx) * o1mmr(idx,kdx) * exp(-bn(1)*invtemp(idx,kdx))
           work2(idx,kdx) = 1._kind_phys + an(2) * exp(-bn(2) * invtemp(idx,kdx)) &
                              + an(3) * exp(-bn(3) * invtemp(idx,kdx))
           o3pcool(idx,kdx) = -work1(idx,kdx) / work2(idx,kdx)   ! erg/g/s
           o3pcool(idx,kdx) = o3pcool(idx,kdx) * 1E-04_kind_phys  ! convert units from erg/g/s to J/kg/s
        enddo
     enddo

   end subroutine o3pcooling_run

end module o3pcooling
