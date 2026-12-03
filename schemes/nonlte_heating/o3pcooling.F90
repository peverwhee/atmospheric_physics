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
  real(kind_phys), allocatable :: o3pxfac(:) ! o3p cooling masking factors on WACCM vertical grids

!================================================================================================
contains
!================================================================================================

   !> \section arg_table_o3pcooling_init  Argument Table
   !! \htmlinclude o3pcooling_init.html
   subroutine o3pcooling_init(pver, pref_mid, errmsg, errflg)
     use nlte_common, only: tgcmlevs, p0
     use interpolate_data, only : lininterp
     integer,         intent(in) :: pver
     real(kind_phys), intent(in) :: pref_mid(:)
     integer, intent(out) :: errflg
     character(len=*), intent(out) :: errmsg

     ! Local variables
     real(kind_phys) :: pz(tgcmlevs)           ! TIE-GCM pressure grids (single resolution,pz=-7...7,dpz=0.5 ), dimensionless
     real(kind_phys) :: pp(tgcmlevs)           ! convert pz to Pascal
     real(kind_phys) :: xfac0(tgcmlevs)        ! masking factors on TIE-GCM pressure grids
     integer :: k

     errmsg = ''
     errflg = 0

     ! op3cooling masking factor  (from Kockarts and Peetermans [1981]
     if (allocated(o3pxfac)) then 
        deallocate(o3pxfac)
     end if
     allocate(o3pxfac(pver), stat=errflg, errmsg=errmsg)
     if (errflg /= 0) then
        errmsg = 'o3pcooling_init: allocate of o3pxfac failed: '//trim(errmsg)
        return
     end if

     xfac0(1:3) = 0.01_kind_phys
     xfac0(4:10) = [0.05_kind_phys, 0.1_kind_phys, 0.2_kind_phys, 0.4_kind_phys, 0.55_kind_phys, 0.7_kind_phys, 0.75_kind_phys]
     xfac0(11:tgcmlevs) = 0.8_kind_phys

     ! convert TIE-GCM pressure grid to Pascal

     pz(1)=-7.0_kind_phys
     do k=2,tgcmlevs
        pz(k)=pz(k-1)+0.5_kind_phys
     end do

     do k=1,tgcmlevs
        pp(k)=p0*exp(-pz(k))
     end do

     call lininterp(xfac0(tgcmlevs:1:-1), pp(tgcmlevs:1:-1), tgcmlevs, o3pxfac, pref_mid, pver)

     do k=1,pver
        if (pref_mid(k) > pp(1)) then
           o3pxfac(k)=0._kind_phys
        else if (pref_mid(k) <= pp(tgcmlevs)) then
           o3pxfac(k)=xfac0(tgcmlevs)
        end if
     end do

   end subroutine o3pcooling_init

   !> \section arg_table_o3pcooling_run  Argument Table
   !! \htmlinclude o3pcooling_run.html
   subroutine o3pcooling_run(ncol, pver, t, o1mmr, o3pcool, errmsg, errflg)
     use nlte_common, only: o1_mw, anav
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

     o3pcool = 0._kind_phys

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
