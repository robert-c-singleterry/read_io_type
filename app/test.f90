Program test
!
  Use kind_parameters_mod
  Use parameters_mod
  Use io_type_data_mod
  Use grid_data_mod
!
  Implicit None
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Integer(KIND=ikind)      :: i, j, LU
  Real(KIND=rkind)         :: dum
  Character(LEN=CLEN_SIZE) :: FILE, Component
!
! Energy variables
!
  Integer(KIND=ikind)                         :: ED_w, ED_r
  Integer(KIND=ikind)                         :: IIE_w, IE_w, IIE_r, IE_r
  Real(KIND=rkind), Allocatable, Dimension(:) :: energy_w, energy_r
!
! Range variables
!
  Integer(KIND=ikind)                         :: HD_w, HD_r
  Integer(KIND=ikind)                         :: IIH_w, IH_w, IIH_r, IH_r, DH_r
  Real(KIND=rkind), Allocatable, Dimension(:) :: hgrid_w, hgrid_r
!
! Spatial variables
!
  Integer(KIND=ikind)                              :: XN_w, XD_w, XN_r, XD_r
  Integer(KIND=ikind), Allocatable, Dimension(:)   :: IIXM_w, IXM_w, IIXM_r, IXM_r
  Integer(KIND=ikind), Allocatable, Dimension(:,:) :: IIX_w,  IX_w,  IIX_r,  IX_r
  Real(KIND=rkind),    Allocatable, Dimension(:)   :: XXN_r
  Real(KIND=rkind),    Allocatable, Dimension(:,:) :: XX_w, XX_r
!
! Isotope variables
!
  Integer(KIND=ikind)                              :: IsN_w, IsD_w, IsN_r, IsD_r
  Integer(KIND=ikind), Allocatable, Dimension(:)   :: IINM_w, INM_w, IINM_r, INM_r
  Integer(KIND=ikind), Allocatable, Dimension(:,:) :: IIN_w,  IN_w,  IIN_r,  IN_r
  Real(KIND=rkind),    Allocatable, Dimension(:)   :: isotopeN_r
  Real(KIND=rkind),    Allocatable, Dimension(:,:) :: isotope_w, isotope_r
!
! elecATF variables
!
  Integer(KIND=ikind)                         :: AD_w, AD_r
  Integer(KIND=ikind)                         :: IIA_w, IA_w, IIA_r, IA_r
  Real(KIND=rkind), Allocatable, Dimension(:) :: atf_w, atf_r
!
! Meson/EM (MEM) transport variable desinty profile (densprof)
!
  Integer(KIND=ikind)                                 :: DPDD_w, DPDD_r
  Integer(KIND=ikind)                                 :: IIDPD_w,  IDPD_w,  IIDPD_r,  IDPD_r
  Character(LEN=CLEN_SIZE), Allocatable, Dimension(:) :: densprof_w, densprof_r
!
! Neutron Energy variables
!
  Integer(KIND=ikind)                         :: NED_w, NED_r
  Integer(KIND=ikind)                         :: IINE_w, INE_w, IINE_r, INE_r
  Real(KIND=rkind), Allocatable, Dimension(:) :: neutrone_w, neutrone_r
!
! NucFrg Energy variables
!
  Integer(KIND=ikind)                         :: NFED_w, NFED_r
  Integer(KIND=ikind)                         :: IINFE_w, INFE_w, IINFE_r, INFE_r
  Real(KIND=rkind), Allocatable, Dimension(:) :: nucfrge_w, nucfrge_r
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set the routines and data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type ( IO_Type_Data ) :: IOTD
  Type ( Grid_Data )    :: GD
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get the type of test to run
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Call GET_COMMAND_ARGUMENT ( 1, Component )
  If ( trim(Component) .ne. 'grid'      .and.  &
       trim(Component) .ne. 'geometry'  .and.  &
       trim(Component) .ne. 'bc'        .and.  &
       trim(Component) .ne. 'control'   .and.  &
       trim(Component) .ne. 'material'  .and.  &
       trim(Component) .ne. 'phantom'           ) Then
     Write (*,'(3a)') 'Arguement must equal: grid, geometry, bc, control, material, or phantom - your input was -', trim(Component), '-'
     Error Stop "Failed Test!"
  End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set Energy data and debug information
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  ED_w  = 1
  IIE_w = 1
  IE_w  = 100
  Allocate ( energy_w(IIE_w:IE_w) )
  Do i = IIE_w, IE_w
     energy_w(i) = real(i)
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set HGrid data and debug information
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  HD_w  = 1
  IIH_w = 1
  IH_w  = 30
  Allocate ( hgrid_w(IIH_w:IH_w) )
  Do i = IIH_w, IH_w
     hgrid_w(i) = real(i)
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set Spatial (XX) data and debug information
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  XD_w = 1
  XN_w = 3
  Allocate ( IIX_w(XD_w,XN_w), IX_w(XD_w,XN_w) )
  IIX_w (XD_w,1) = 0
  IX_w  (XD_w,1) = 10
  IIX_w (XD_w,2) = 0
  IX_w  (XD_w,2) = 26
  IIX_w (XD_w,3) = 0
  IX_w  (XD_w,3) = 5
  Allocate ( IIXM_w(XD_w), IXM_w(XD_w) )
  IIXM_w(XD_w)   = minval(IIX_w(XD_w,:))
  IXM_w (XD_w)   = maxval(IX_w (XD_w,:))
  Allocate ( XX_w(IIXM_w(XD_w):IXM_w(XD_w),1:XN_w), source=0.0_rkind )
  Do j = 1, XN_w
     Do i = IIX_w(XD_w,j), IX_w(XD_w,j)
        XX_w(i,j) = real(i) * real(j)
     End Do
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set isotope data and debug information
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  IsD_w = 1
  IsN_w = 2
  Allocate ( IIN_w(IsD_w,IsN_w), IN_w(IsD_w,IsN_w) )
  Open ( newunit=LU, file='/data/raadtool_Static_Data/isotopes59.dat', status='old' )
  Read ( unit=LU, fmt=* ) IIN_w(IsD_w,1), IN_w(IsD_w,1)
  IIN_w(IsD_w,2) = IIN_w(IsD_w,1)
  IN_w (IsD_w,2) = IN_w (IsD_w,1)
  Allocate ( IINM_w(XD_w), INM_w(XD_w) )
  IINM_w(IsD_w)  = minval(IIN_w(IsD_w,:))
  INM_w (IsD_w)  = maxval(IN_w (IsD_w,:))
  Allocate ( isotope_w(IINM_w(IsD_w):INM_w(IsD_w),1:IsN_w), source=0.0_rkind )
  Do i = 1, IsN_w
     Read ( unit=LU, fmt=* ) isotope_w(IsD_w,i)
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set ATF data and debug information
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  AD_w = 1
  Open ( newunit=LU, file='/data/raadtool_Static_Data/elecATF.dat', status='old' )
  Read ( unit=LU, fmt=* ) IA_w
  IIA_w = 1_ikind
  Allocate ( atf_w(IIA_w:IA_w), source=0.0_rkind )
  Do i = IIA_w, IA_w
     Read ( unit=LU, fmt=* ) dum, atf_w(i)
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set MEM density profile data and debug information
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  DPDD_w  = 1
  IIDPD_w = 0
  IDPD_w  = 10
  Allocate ( densprof_w(IIDPD_w:IDPD_w) )
  densprof_w    = 'empty'
  densprof_w(3) = 'aluminum'
  densprof_w(2) = 'polyethylene'
  densprof_w(6) = 'tissue'
  densprof_w(8) = 'water'
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set Neutron Energy data and debug information
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  NED_w  = 1
  IINE_w = 1
  INE_w  = 50
  Allocate ( neutrone_w(IINE_w:INE_w) )
  Do i = IINE_w, INE_w
     neutrone_w(i) = real(i)
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set Neutron Energy data and debug information
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  NFED_w  = 1
  IINFE_w = 1
  INFE_w  = 30
  Allocate ( nucfrge_w(IINFE_w:INFE_w) )
  Do i = IINFE_w, INFE_w
     nucfrge_w(i) = real(i)
  End Do
!
!====================================================================================================
!====================================================================================================
!
!                                     Start of Test Code
!
!====================================================================================================
!====================================================================================================
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set Quite
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Call IOTD%set_Quite ( .false. )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! For Component = grid
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( trim(Component) .eq. 'grid' ) Then
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write/Read/Check Energy data using new methods for single executible/coarray OLTARIS
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     ED_r = 1
!
     Associate ( D => GD%ED )
!
! Write the file, then read the file - ASCII
       Call IOTD%set_Binary ( .false. )
       FILE = 'energy.dat'
       Call D%Write_Energy ( IOTD, FILE, energy_w )
       Call D%Read_Energy  ( IOTD, FILE )
!
! Check the array gets
       Call D%get_lower(IIE_r)
       Call D%get_upper(IE_r)
       Call D%get_data (energy_r)
       If (             IIE_r     .ne. IIE_w      ) Error Stop "Energy Lower ASCII Failed"
       If (             IE_r      .ne. IE_w       ) Error Stop "Energy Upper ASCII Failed"
       If ( .not. All ( energy_r  .eq. energy_w ) ) Error Stop "Energy Data  ASCII Failed"
!
! Check the element gets
       Call D%get_lower(ED_r,IIE_r)
       Call D%get_upper(ED_r,IE_r)
       If (             IIE_r .ne. IIE_w          ) Error Stop "Energy Lower by element ASCII Failed"
       If (             IE_r  .ne. IE_w           ) Error Stop "Energy Upper by element ASCII Failed"
       Do i = IIE_r, IE_r
          Call D%get_data(i,energy_r(i))
          If (    energy_r(i) .ne. energy_w(i)    ) Error Stop "Energy Data by element ASCII Failed"
       End Do
!
! Write the file, then read the file - BINARY
       Call IOTD%set_Binary ( .true. )
       FILE = 'energy.bin'
       Call D%Write_Energy ( IOTD, FILE, energy_w )
       Call D%Read_Energy  ( IOTD, FILE )
!
! Check the array gets
       Call D%get_lower(IIE_r)
       Call D%get_upper(IE_r)
       Call D%get_data (energy_r)
       If (             IIE_r     .ne. IIE_w      ) Error Stop "Energy Lower Binart Failed"
       If (             IE_r      .ne. IE_w       ) Error Stop "Energy Upper Binary Failed"
       If ( .not. All ( energy_r  .eq. energy_w ) ) Error Stop "Energy Data  Binary Failed"
!
! Check the element gets
       Call D%get_lower(ED_r,IIE_r)
       Call D%get_upper(ED_r,IE_r)
       If (             IIE_r .ne. IIE_w          ) Error Stop "Energy Lower by element Binary Failed"
       If (             IE_r  .ne. IE_w           ) Error Stop "Energy Upper by element Binary Failed"
       Do i = IIE_r, IE_r
          Call D%get_data(i,energy_r(i))
          If (    energy_r(i) .ne. energy_w(i)    ) Error Stop "Energy Data by element Binary Failed"
       End Do
!
     End Associate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write/Read/Check HGrid data using new methods for single executible/coarray OLTARIS
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     HD_r = 1
!
     Associate ( D => GD%HD )
!
! Write the file, then read the file - ASCII
       Call IOTD%set_Binary ( .false. )
       FILE = 'hgrid.dat'
       Call D%Write_HGrid ( IOTD, FILE, hgrid_w )
       Call D%Read_HGrid  ( IOTD, FILE )
!
! Check the array gets
       Call D%get_lower(IIH_r)
       Call D%get_upper(IH_r)
       Call D%get_data (hgrid_r)
       If (             IIH_r     .ne. IIH_w      ) Error Stop "HGrid Lower ASCII Failed"
       If (             IH_r      .ne. IH_w       ) Error Stop "HGrid Upper ASCII Failed"
       If ( .not. All ( hgrid_r   .eq. hgrid_w  ) ) Error Stop "HGrid Data  ASCII Failed"
!
! Check the element gets
       Call D%get_lower(HD_r,IIH_r)
       Call D%get_upper(HD_r,IH_r)
       If (             IIH_r .ne. IIH_w          ) Error Stop "HGrid Lower by element ASCII Failed"
       If (             IH_r  .ne. IH_w           ) Error Stop "HGrid Upper by element ASCII Failed"
       Do i = IIH_r, IH_r
          Call D%get_data(i,hgrid_r(i))
          If (     hgrid_r(i) .ne. hgrid_w(i)     ) Error Stop "HGrid Data by element ASCII Failed"
       End Do
!
! Write the file, then read the file - BINARY
       Call IOTD%set_Binary ( .true. )
       FILE = 'hgrid.bin'
       Call D%Write_HGrid ( IOTD, FILE, hgrid_w )
       Call D%Read_HGrid  ( IOTD, FILE )
!
! Check the array gets
       Call D%get_lower(IIH_r)
       Call D%get_upper(IH_r)
       Call D%get_data (hgrid_r)
       If (             IIH_r     .ne. IIH_w      ) Error Stop "HGrid Lower Binart Failed"
       If (             IH_r      .ne. IH_w       ) Error Stop "HGrid Upper Binary Failed"
       If ( .not. All ( hgrid_r   .eq. hgrid_w  ) ) Error Stop "HGrid Data  Binary Failed"
!
! Check the element gets
       Call D%get_lower(HD_r,IIH_r)
       Call D%get_upper(HD_r,IH_r)
       If (             IIH_r .ne. IIH_w          ) Error Stop "HGrid Lower by element Binary Failed"
       If (             IH_r  .ne. IH_w           ) Error Stop "HGrid Upper by element Binary Failed"
       Do i = IIH_r, IH_r
          Call D%get_data(i,hgrid_r(i))
          If (     hgrid_r(i) .ne. hgrid_w(i)     ) Error Stop "HGrid Data by element Binary Failed"
       End Do
!
     End Associate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write/Read/Check Spatial data using new methods for single executible/coarray OLTARIS N = 3
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     XD_r = 1
     XN_w = 3
!
     Associate ( D => GD%SD )
!
! Set N
       Call D%set_N ( XN_w )
!
! Write the file, then read the file - ASCII
       Call IOTD%set_Binary ( .false. )
       FILE = 'spatial3.dat'
       Call D%Write_Spatial ( IOTD, FILE, XN_w, IIX_w, IX_w, XX_w )
       Call D%Read_Spatial  ( IOTD, FILE, XN_w )
!
! Check the N gets
       XN_r = D%get_N()
       If (             XN_r  .ne. XN_w    ) Error Stop "Spatial 3 N ASCII Failed"
!
! Check the array gets
       Call D%get_lower(IIX_r)
       Call D%get_upper(IX_r)
       Call D%get_data (XX_r)
       If ( .not. All ( IIX_r(1:XD_r,1:XN_r) .eq. IIX_w(1:XD_w,1:XN_w) ) ) Error Stop "Spatial 3 Lower ASCII Failed"
       If ( .not. All ( IX_r (1:XD_r,1:XN_r) .eq. IX_w (1:XD_w,1:XN_w) ) ) Error Stop "Spatial 3 Upper ASCII Failed"
       If ( .not. All ( XX_r (1:XD_r,1:XN_r) .eq. XX_w (1:XD_w,1:XN_w) ) ) Error Stop "Spatial 3 Data ASCII Failed"
!
! Check the single N and element gets
       Do j = 1, XN_r
          Call D%get_lower(XD_r,j,IIX_r(XD_r,j))
          Call D%get_upper(XD_r,j,IX_r (XD_r,j))
          Call D%get_Data(j,XXN_r)
          If (             IIX_r(XD_r,j)                      .ne. IIX_w(XD_w,j)                        ) Error Stop "Spatial 3 Lower by element ASCII Failed"
          If (             IX_r (XD_r,j)                      .ne. IX_w (XD_w,j)                        ) Error Stop "Spatial 3 Upper by element ASCII Failed"
          If ( .not. All ( XXN_r(IIX_r (XD_r,j):IX_r(XD_r,j)) .eq. XX_w(IIX_w(XD_w,j):IX_w(XD_w,j),j) ) ) Error Stop "Spatial 3 Data by N ASCII Failed"
          Do i = IIX_r(XD_r,j), IX_r(XD_r,j)
             Call D%get_Data(i,j,XX_r(i,j))
             If (          XX_r(i,j)                          .ne. XX_w(i,j)                            ) Error Stop "Spatial 3 Data by element ASCII Failed"
          End Do
       End Do
!
! Write the file, then read the file - BINARY
       Call IOTD%set_Binary ( .true. )
       FILE = 'spatial3.bin'
       Call D%Write_Spatial ( IOTD, FILE, XN_w, IIX_w, IX_w, XX_w )
       Call D%Read_Spatial  ( IOTD, FILE, XN_w )
!
! Check the N gets
       XN_r = D%get_N()
       If (             XN_r  .ne. XN_w    ) Error Stop "Spatial 3 N Binary Failed"
!
! Check the array gets
       Call D%get_lower(IIX_r)
       Call D%get_upper(IX_r)
       Call D%get_data (XX_r)
       If ( .not. All ( IIX_r(1:XD_r,1:XN_r) .eq. IIX_w(1:XD_w,1:XN_w) ) ) Error Stop "Spatial 3 Lower Binary Failed"
       If ( .not. All ( IX_r (1:XD_r,1:XN_r) .eq. IX_w (1:XD_w,1:XN_w) ) ) Error Stop "Spatial 3 Upper Binary Failed"
       If ( .not. All ( XX_r (1:XD_r,1:XN_r) .eq. XX_w (1:XD_w,1:XN_w) ) ) Error Stop "Spatial 3 Data Binary Failed"
!
! Check the single N and element gets
       Do j = 1, XN_r
          Call D%get_lower(XD_r,j,IIX_r(XD_r,j))
          Call D%get_upper(XD_r,j,IX_r (XD_r,j))
          Call D%get_Data(j,XXN_r)
          If (             IIX_r(XD_r,j)                      .ne. IIX_w(XD_w,j)                        ) Error Stop "Spatial 3 Lower by element Binary Failed"
          If (             IX_r (XD_r,j)                      .ne. IX_w (XD_w,j)                        ) Error Stop "Spatial 3 Upper by element Binary Failed"
          If ( .not. All ( XXN_r(IIX_r (XD_r,j):IX_r(XD_r,j)) .eq. XX_w(IIX_w(XD_w,j):IX_w(XD_w,j),j) ) ) Error Stop "Spatial 3 Data by N Binary Failed"
          Do i = IIX_r(XD_r,j), IX_r(XD_r,j)
             Call D%get_Data(i,j,XX_r(i,j))
             If (          XX_r(i,j)                          .ne. XX_w(i,j)                            ) Error Stop "Spatial 3 Data by element Binary Failed"
          End Do
       End Do
!
     End Associate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write/Read/Check Spatial data using new methods for single executible/coarray OLTARIS N = 2
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     XD_r = 1
     XN_w = 2
!
     Associate ( D => GD%SD )
!
! Set N
       Call D%set_N ( XN_w )
!
! Write the file, then read the file - ASCII
       Call IOTD%set_Binary ( .false. )
       FILE = 'spatial2.dat'
       Call D%Write_Spatial ( IOTD, FILE, XN_w, IIX_w, IX_w, XX_w )
       Call D%Read_Spatial  ( IOTD, FILE, XN_w )
!
! Check the N gets
       XN_r = D%get_N()
       If (             XN_r  .ne. XN_w    ) Error Stop "Spatial 2 N ASCII Failed"
!
! Check the array gets
       Call D%get_lower(IIX_r)
       Call D%get_upper(IX_r)
       Call D%get_data (XX_r)
       If ( .not. All ( IIX_r(1:XD_r,1:XN_r) .eq. IIX_w(1:XD_w,1:XN_w) ) ) Error Stop "Spatial 2 Lower ASCII Failed"
       If ( .not. All ( IX_r (1:XD_r,1:XN_r) .eq. IX_w (1:XD_w,1:XN_w) ) ) Error Stop "Spatial 2 Upper ASCII Failed"
       If ( .not. All ( XX_r (1:XD_r,1:XN_r) .eq. XX_w (1:XD_w,1:XN_w) ) ) Error Stop "Spatial 2 Data ASCII Failed"
!
! Check the single N and element gets
       Do j = 1, XN_r
          Call D%get_lower(XD_r,j,IIX_r(XD_r,j))
          Call D%get_upper(XD_r,j,IX_r (XD_r,j))
          Call D%get_Data(j,XXN_r)
          If (             IIX_r(XD_r,j)                      .ne. IIX_w(XD_w,j)                        ) Error Stop "Spatial 2 Lower by element ASCII Failed"
          If (             IX_r (XD_r,j)                      .ne. IX_w (XD_w,j)                        ) Error Stop "Spatial 2 Upper by element ASCII Failed"
          If ( .not. All ( XXN_r(IIX_r (XD_r,j):IX_r(XD_r,j)) .eq. XX_w(IIX_w(XD_w,j):IX_w(XD_w,j),j) ) ) Error Stop "Spatial 2 Data by N ASCII Failed"
          Do i = IIX_r(XD_r,j), IX_r(XD_r,j)
             Call D%get_Data(i,j,XX_r(i,j))
             If (          XX_r(i,j)                          .ne. XX_w(i,j)                            ) Error Stop "Spatial 2 Data by element ASCII Failed"
          End Do
       End Do
!
! Write the file, then read the file - BINARY
       Call IOTD%set_Binary ( .true. )
       FILE = 'spatial2.bin'
       Call D%Write_Spatial ( IOTD, FILE, XN_w, IIX_w, IX_w, XX_w )
       Call D%Read_Spatial  ( IOTD, FILE, XN_w )
!
! Check the N gets
       XN_r = D%get_N()
       If (             XN_r  .ne. XN_w    ) Error Stop "Spatial 2 N Binary Failed"
!
! Check the array gets
       Call D%get_lower(IIX_r)
       Call D%get_upper(IX_r)
       Call D%get_data (XX_r)
       If ( .not. All ( IIX_r(1:XD_r,1:XN_r) .eq. IIX_w(1:XD_w,1:XN_w) ) ) Error Stop "Spatial 2 Lower Binary Failed"
       If ( .not. All ( IX_r (1:XD_r,1:XN_r) .eq. IX_w (1:XD_w,1:XN_w) ) ) Error Stop "Spatial 2 Upper Binary Failed"
       If ( .not. All ( XX_r (1:XD_r,1:XN_r) .eq. XX_w (1:XD_w,1:XN_w) ) ) Error Stop "Spatial 2 Data Binary Failed"
!
! Check the single N and element gets
       Do j = 1, XN_r
          Call D%get_lower(XD_r,j,IIX_r(XD_r,j))
          Call D%get_upper(XD_r,j,IX_r (XD_r,j))
          Call D%get_Data(j,XXN_r)
          If (             IIX_r(XD_r,j)                      .ne. IIX_w(XD_w,j)                        ) Error Stop "Spatial 2 Lower by element Binary Failed"
          If (             IX_r (XD_r,j)                      .ne. IX_w (XD_w,j)                        ) Error Stop "Spatial 2 Upper by element Binary Failed"
          If ( .not. All ( XXN_r(IIX_r (XD_r,j):IX_r(XD_r,j)) .eq. XX_w(IIX_w(XD_w,j):IX_w(XD_w,j),j) ) ) Error Stop "Spatial 2 Data by N Binary Failed"
          Do i = IIX_r(XD_r,j), IX_r(XD_r,j)
             Call D%get_Data(i,j,XX_r(i,j))
             If (          XX_r(i,j)                          .ne. XX_w(i,j)                            ) Error Stop "Spatial 2 Data by element Binary Failed"
          End Do
       End Do
!
     End Associate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write/Read/Check Spatial data using new methods for single executible/coarray OLTARIS N = 1
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     XD_r = 1
     XN_w = 1
!
     Associate ( D => GD%SD )
!
! Set N
       Call D%set_N ( XN_w )
!
! Write the file, then read the file - ASCII
       Call IOTD%set_Binary ( .false. )
       FILE = 'spatial1.dat'
       Call D%Write_Spatial ( IOTD, FILE, XN_w, IIX_w, IX_w, XX_w )
       Call D%Read_Spatial  ( IOTD, FILE, XN_w )
!
! Check the N gets
       XN_r = D%get_N()
       If (             XN_r  .ne. XN_w    ) Error Stop "Spatial 1 N ASCII Failed"
!
! Check the array gets
       Call D%get_lower(IIX_r)
       Call D%get_upper(IX_r)
       Call D%get_data (XX_r)
       If ( .not. All ( IIX_r(1:XD_r,1:XN_r) .eq. IIX_w(1:XD_w,1:XN_w) ) ) Error Stop "Spatial 1 Lower ASCII Failed"
       If ( .not. All ( IX_r (1:XD_r,1:XN_r) .eq. IX_w (1:XD_w,1:XN_w) ) ) Error Stop "Spatial 1 Upper ASCII Failed"
       If ( .not. All ( XX_r (1:XD_r,1:XN_r) .eq. XX_w (1:XD_w,1:XN_w) ) ) Error Stop "Spatial 1 Data ASCII Failed"
!
! Check the single N and element gets
       Do j = 1, XN_r
          Call D%get_lower(XD_r,j,IIX_r(XD_r,j))
          Call D%get_upper(XD_r,j,IX_r (XD_r,j))
          Call D%get_Data(j,XXN_r)
          If (             IIX_r(XD_r,j)                      .ne. IIX_w(XD_w,j)                        ) Error Stop "Spatial 1 Lower by element ASCII Failed"
          If (             IX_r (XD_r,j)                      .ne. IX_w (XD_w,j)                        ) Error Stop "Spatial 1 Upper by element ASCII Failed"
          If ( .not. All ( XXN_r(IIX_r (XD_r,j):IX_r(XD_r,j)) .eq. XX_w(IIX_w(XD_w,j):IX_w(XD_w,j),j) ) ) Error Stop "Spatial 1 Data by N ASCII Failed"
          Do i = IIX_r(XD_r,j), IX_r(XD_r,j)
             Call D%get_Data(i,j,XX_r(i,j))
             If (          XX_r(i,j)                          .ne. XX_w(i,j)                            ) Error Stop "Spatial 1 Data by element ASCII Failed"
          End Do
       End Do
!
! Write the file, then read the file - BINARY
       Call IOTD%set_Binary ( .true. )
       FILE = 'spatial1.bin'
       Call D%Write_Spatial ( IOTD, FILE, XN_w, IIX_w, IX_w, XX_w )
       Call D%Read_Spatial  ( IOTD, FILE, XN_w )
!
! Check the N gets
       XN_r = D%get_N()
       If (             XN_r  .ne. XN_w    ) Error Stop "Spatial 1 N Binary Failed"
!
! Check the array gets
       Call D%get_lower(IIX_r)
       Call D%get_upper(IX_r)
       Call D%get_data (XX_r)
       If ( .not. All ( IIX_r(1:XD_r,1:XN_r) .eq. IIX_w(1:XD_w,1:XN_w) ) ) Error Stop "Spatial 1 Lower Binary Failed"
       If ( .not. All ( IX_r (1:XD_r,1:XN_r) .eq. IX_w (1:XD_w,1:XN_w) ) ) Error Stop "Spatial 1 Upper Binary Failed"
       If ( .not. All ( XX_r (1:XD_r,1:XN_r) .eq. XX_w (1:XD_w,1:XN_w) ) ) Error Stop "Spatial 1 Data Binary Failed"
!
! Check the single N and element gets
       Do j = 1, XN_r
          Call D%get_lower(XD_r,j,IIX_r(XD_r,j))
          Call D%get_upper(XD_r,j,IX_r (XD_r,j))
          Call D%get_Data(j,XXN_r)
          If (             IIX_r(XD_r,j)                      .ne. IIX_w(XD_w,j)                        ) Error Stop "Spatial 1 Lower by element Binary Failed"
          If (             IX_r (XD_r,j)                      .ne. IX_w (XD_w,j)                        ) Error Stop "Spatial 1 Upper by element Binary Failed"
          If ( .not. All ( XXN_r(IIX_r (XD_r,j):IX_r(XD_r,j)) .eq. XX_w(IIX_w(XD_w,j):IX_w(XD_w,j),j) ) ) Error Stop "Spatial 1 Data by N Binary Failed"
          Do i = IIX_r(XD_r,j), IX_r(XD_r,j)
             Call D%get_Data(i,j,XX_r(i,j))
             If (          XX_r(i,j)                          .ne. XX_w(i,j)                            ) Error Stop "Spatial 1 Data by element Binary Failed"
          End Do
       End Do
!
     End Associate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write/Read/Check Isotope data using new methods for single executible/coarray OLTARIS
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     IsD_r = 1
     IsN_w = 2
!
     Associate ( D => GD%ID )
!
! Set N
       Call D%set_N ( IsN_w )
!
! Write the file, then read the file - ASCII
       Call IOTD%set_Binary ( .false. )
       FILE = 'isotope.dat'
       Call D%Write_Isotope ( IOTD, FILE, IsN_w, IIN_w, IN_w, isotope_w )
       Call D%Read_Isotope  ( IOTD, FILE, IsN_w )
!
! Check the N gets
       IsN_r = D%get_N()
       If (             IsN_r                    .ne. IsN_w    ) Error Stop "Isotope N ASCII Failed"
!
! Check the array gets
       Call D%get_lower(IIN_r)
       Call D%get_upper(IN_r)
       Call D%get_data (isotope_r)
       If ( .not. All ( IIN_r    (1:XD_r,1:XN_r) .eq. IIN_w    (1:XD_w,1:XN_w) ) ) Error Stop "Isotope Lower ASCII Failed"
       If ( .not. All ( IN_r     (1:XD_r,1:XN_r) .eq. IN_w     (1:XD_w,1:XN_w) ) ) Error Stop "Isotope Upper ASCII Failed"
       If ( .not. All ( isotope_r(1:XD_r,1:XN_r) .eq. isotope_w(1:XD_w,1:XN_w) ) ) Error Stop "Isotope Data ASCII Failed"
!
! Check the single N and element gets
       Do j = 1, IsN_r
          Call D%get_lower(IsD_r,j,IIN_r(IsD_r,j))
          Call D%get_upper(IsD_r,j,IN_r (IsD_r,j))
          Call D%get_Data(j,isotopeN_r)
          If (           IIN_r(IsD_r,j)                            .ne. IIN_w(IsD_w,j)                              ) Error Stop "Isotope Lower by element ASCII Failed"
          If (           IN_r (IsD_r,j)                            .ne. IN_w (IsD_w,j)                              ) Error Stop "Isotope Upper by element ASCII Failed"
          If ( .not. All ( isotopeN_r(IIN_r (IsD_r,j):IN_r(IsD_r,j)) .eq. isotope_w(IIN_w(IsD_w,j):IN_w(IsD_w,j),j) ) ) Error Stop "Isotope Data by N ASCII Failed"
          Do i = IIN_r(IsD_r,j), IN_r(IsD_r,j)
             Call D%get_Data(i,j,isotope_r(i,j))
             If (        isotope_r(i,j)                            .ne. isotope_w(i,j)                              ) Error Stop "Isotope Data by element ASCII Failed"
          End Do
       End Do
!
! Write the file, then read the file - BINARY
       Call IOTD%set_Binary ( .true. )
       FILE = 'isotope.bin'
       Call D%Write_Isotope ( IOTD, FILE, IsN_w, IIN_w, IN_w, isotope_w )
       Call D%Read_Isotope  ( IOTD, FILE, IsN_w )
!
! Check the N gets
       IsN_r = D%get_N()
       If (             IsN_r                    .ne. IsN_w    ) Error Stop "Isotope N ASCII Failed"
!
! Check the array gets
       Call D%get_lower(IIN_r)
       Call D%get_upper(IN_r)
       Call D%get_data (isotope_r)
       If ( .not. All ( IIN_r    (1:XD_r,1:XN_r) .eq. IIN_w    (1:XD_w,1:XN_w) ) ) Error Stop "Isotope Lower ASCII Failed"
       If ( .not. All ( IN_r     (1:XD_r,1:XN_r) .eq. IN_w     (1:XD_w,1:XN_w) ) ) Error Stop "Isotope Upper ASCII Failed"
       If ( .not. All ( isotope_r(1:XD_r,1:XN_r) .eq. isotope_w(1:XD_w,1:XN_w) ) ) Error Stop "Isotope Data ASCII Failed"
!
! Check the single N and element gets
       Do j = 1, IsN_r
          Call D%get_lower(IsD_r,j,IIN_r(IsD_r,j))
          Call D%get_upper(IsD_r,j,IN_r (IsD_r,j))
          Call D%get_Data(j,isotopeN_r)
          If (           IIN_r(IsD_r,j)                            .ne. IIN_w(IsD_w,j)                              ) Error Stop "Isotope Lower by element ASCII Failed"
          If (           IN_r (IsD_r,j)                            .ne. IN_w (IsD_w,j)                              ) Error Stop "Isotope Upper by element ASCII Failed"
          If ( .not. All ( isotopeN_r(IIN_r (IsD_r,j):IN_r(IsD_r,j)) .eq. isotope_w(IIN_w(IsD_w,j):IN_w(IsD_w,j),j) ) ) Error Stop "Isotope Data by N ASCII Failed"
          Do i = IIN_r(IsD_r,j), IN_r(IsD_r,j)
             Call D%get_Data(i,j,isotope_r(i,j))
             If (        isotope_r(i,j)                            .ne. isotope_w(i,j)                              ) Error Stop "Isotope Data by element ASCII Failed"
          End Do
       End Do
!
     End Associate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write/Read/Check Particle data (elecATF.dat) using new methods for single executible/coarray OLTARIS
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     AD_r = 1
!
     Associate ( D => GD%ATFD )
!
! Write the file, then read the file - ASCII
       Call IOTD%set_Binary ( .false. )
       FILE = 'elecATF.dat'
       Call D%Write_ATF ( IOTD, FILE, atf_w )
       Call D%Read_ATF  ( IOTD, FILE )
!
! Check the array gets
       Call D%get_lower(IIA_r)
       Call D%get_upper(IA_r)
       Call D%get_data (atf_r)
       If (             IIA_r  .ne. IIA_w   ) Error Stop "elecATF Lower ASCII Failed"
       If (             IA_r   .ne. IA_w    ) Error Stop "elecATF Upper ASCII Failed"
       If ( .not. All ( atf_r  .eq. atf_w ) ) Error Stop "elecATF Data  ASCII Failed"
!
! Check the element gets
       Call D%get_lower(AD_r,IIA_r)
       Call D%get_upper(AD_r,IA_r)
       If (             IIA_r .ne. IIA_w    ) Error Stop "elecATF Lower by element ASCII Failed"
       If (             IA_r  .ne. IA_w     ) Error Stop "elecATF Upper by element ASCII Failed"
       Do i = IIa_r, IA_r
          Call D%get_data(i,atf_r(i))
          If (       atf_r(i) .ne. atf_w(i) ) Error Stop "elecATF Data by element ASCII Failed"
       End Do
!
! Write the file, then read the file - BINARY
       Call IOTD%set_Binary ( .true. )
       FILE = 'elecATF.bin'
       Call D%Write_ATF ( IOTD, FILE, atf_w )
       Call D%Read_ATF  ( IOTD, FILE )
!
! Check the array gets
       Call D%get_lower(IIA_r)
       Call D%get_upper(IA_r)
       Call D%get_data (atf_r)
       If (             IIA_r  .ne. IIA_w   ) Error Stop "elecATF Lower Binart Failed"
       If (             IA_r   .ne. IA_w    ) Error Stop "elecATF Upper Binary Failed"
       If ( .not. All ( atf_r  .eq. atf_w ) ) Error Stop "elecATF Data  Binary Failed"
!
! Check the element gets
       Call D%get_lower(AD_r,IIA_r)
       Call D%get_upper(aD_r,Ia_r)
       If (             IIA_r .ne. IIA_w    ) Error Stop "elecATF Lower by element Binary Failed"
       If (             IA_r  .ne. IA_w     ) Error Stop "elecATF Upper by element Binary Failed"
       Do i = IIA_r, IA_r
          Call D%get_data(i,atf_r(i))
          If (       atf_r(i) .ne. atf_w(i) ) Error Stop "elecATF Data by element Binary Failed"
       End Do
!
     End Associate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write/Read/Check Density Profile data using new methods for single executible/coarray OLTARIS
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     DPDD_r = 1
!
     Associate ( D => GD%MEMDPD )
!
! Write the file, then read the file - ASCII
       Call IOTD%set_Binary ( .false. )
       FILE = 'densprof.dat'
       Call D%Write_MEM_Densprof ( IOTD, FILE, densprof_w )
       Call D%Read_MEM_Densprof  ( IOTD, FILE )
!
! Check the array gets
       Call D%get_lower(IIDPD_r)
       Call D%get_upper(IDPD_r)
       Call D%get_data (densprof_r)
       If (             IIDPD_r    .ne. IIDPD_w          ) Error Stop "Densprof Lower ASCII Failed"
       If (             IDPD_r     .ne. IDPD_w           ) Error Stop "Densprof Upper ASCII Failed"
       If ( .not. All ( densprof_r .eq. densprof_w )     ) Error Stop "Densprof Data ASCII Failed"
!
! Check the element gets
       Call D%get_lower(DPDD_r,IIDPD_r)
       Call D%get_upper(DPDD_r,IDPD_r)
       If (             IIDPD_r       .ne. IIDPD_w       ) Error Stop "Densprof Lower by element ASCII Failed"
       If (             IDPD_r        .ne. IDPD_w        ) Error Stop "Densprof Upper by element ASCII Failed"
       Do i = IIDPD_r, IDPD_r
          Call D%get_Data(i,densprof_r(i))
          If (          densprof_r(i) .ne. densprof_w(i) ) Error Stop "Densprof Data by element ASCII Failed"
       End Do
!
! Write the file, then read the file - BINARY
       Call IOTD%set_Binary ( .true. )
       FILE = 'densprof.bin'
       Call D%Write_MEM_Densprof ( IOTD, FILE, densprof_w )
       Call D%Read_MEM_Densprof  ( IOTD, FILE )
!
! Check the array gets
       Call D%get_lower(IIDPD_r)
       Call D%get_upper(IDPD_r)
       Call D%get_data (densprof_r)
       If (             IIDPD_r    .ne. IIDPD_w          ) Error Stop "Densprof Lower Binary Failed"
       If (             IDPD_r     .ne. IDPD_w           ) Error Stop "Densprof Upper Binary Failed"
       If ( .not. All ( densprof_r .eq. densprof_w )     ) Error Stop "Densprof Data Binary Failed"
!
! Check the element gets
       Call D%get_lower(DPDD_r,IIDPD_r)
       Call D%get_upper(DPDD_r,IDPD_r)
       If (             IIDPD_r       .ne. IIDPD_w       ) Error Stop "Densprof Lower by element Binary Failed"
       If (             IDPD_r        .ne. IDPD_w        ) Error Stop "Densprof Upper by element Binary Failed"
       Do i = IIDPD_r, IDPD_r
          Call D%get_Data(i,densprof_r(i))
          If (          densprof_r(i) .ne. densprof_w(i) ) Error Stop "Densprof Data by element Binary Failed"
       End Do
!
     End Associate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write/Read/Check Neutron Energy data using new methods for single executible/coarray OLTARIS
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     NED_r = 1
!
     Associate ( D => GD%NED )
!
! Write the file, then read the file - ASCII
       Call IOTD%set_Binary ( .false. )
       FILE = 'neutrone.dat'
       Call D%Write_NeutronE ( IOTD, FILE, neutrone_w )
       Call D%Read_NeutronE  ( IOTD, FILE )
!
! Check the array gets
       Call D%get_lower(IINE_r)
       Call D%get_upper(INE_r)
       Call D%get_data (neutrone_r)
       If (             IINE_r     .ne. IINE_w       ) Error Stop "Neutron Energy Lower ASCII Failed"
       If (             INE_r      .ne. INE_w        ) Error Stop "Neutron Energy Upper ASCII Failed"
       If ( .not. All ( neutrone_r .eq. neutrone_w ) ) Error Stop "Neutron Energy Data  ASCII Failed"
!
! Check the element gets
       Call D%get_lower(NED_r,IINE_r)
       Call D%get_upper(NED_r,INE_r)
       If (             IINE_r .ne. IINE_w           ) Error Stop "Neutron Energy Lower by element ASCII Failed"
       If (             INE_r  .ne. INE_w            ) Error Stop "Neutron Energy Upper by element ASCII Failed"
       Do i = IINE_r, INE_r
          Call D%get_data(i,neutrone_r(i))
          If (   neutrone_r(i) .ne. neutrone_w(i)    ) Error Stop "Neutron Energy Data by element ASCII Failed"
       End Do
!
! Write the file, then read the file - BINARY
       Call IOTD%set_Binary ( .true. )
       FILE = 'neutrone.bin'
       Call D%Write_NeutronE ( IOTD, FILE, neutrone_w )
       Call D%Read_NeutronE  ( IOTD, FILE )
!
! Check the array gets
       Call D%get_lower(IINE_r)
       Call D%get_upper(INE_r)
       Call D%get_data (neutrone_r)
       If (             IINE_r     .ne. IINE_w       ) Error Stop "Neutron Energy Lower Binart Failed"
       If (             INE_r      .ne. INE_w        ) Error Stop "Neutron Energy Upper Binary Failed"
       If ( .not. All ( neutrone_r .eq. neutrone_w ) ) Error Stop "Neutron Energy Data  Binary Failed"
!
! Check the element gets
       Call D%get_lower(NED_r,IINE_r)
       Call D%get_upper(NED_r,INE_r)
       If (             IINE_r .ne. IINE_w           ) Error Stop "Neutron Energy Lower by element Binary Failed"
       If (             INE_r  .ne. INE_w            ) Error Stop "Neutron Energy Upper by element Binary Failed"
       Do i = IINE_r, INE_r
          Call D%get_data(i,neutrone_r(i))
          If (   neutrone_r(i) .ne. neutrone_w(i)    ) Error Stop "Neutron Energy Data by element Binary Failed"
       End Do
!
     End Associate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write/Read/Check Energy data using new methods for single executible/coarray OLTARIS
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     NFED_r = 1
!
     Associate ( D => GD%NFED )
!
! Write the file, then read the file - ASCII
       Call IOTD%set_Binary ( .false. )
       FILE = 'nucfrge.dat'
       Call D%Write_NucFrgE ( IOTD, FILE, nucfrge_w )
       Call D%Read_NucFrgE  ( IOTD, FILE )
!
! Check the array gets
       Call D%get_lower(IINFE_r)
       Call D%get_upper(INFE_r)
       Call D%get_data (nucfrge_r)
       If (             IINFE_r    .ne. IINFE_w     ) Error Stop "NucFrg Energy Lower ASCII Failed"
       If (             INFE_r     .ne. INFE_w      ) Error Stop "NucFrg Energy Upper ASCII Failed"
       If ( .not. All ( nucfrge_r  .eq. nucfrge_w ) ) Error Stop "NucFrg Energy Data  ASCII Failed"
!
! Check the element gets
       Call D%get_lower(NFED_r,IINFE_r)
       Call D%get_upper(NFED_r,INFE_r)
       If (             IINFE_r .ne. IINFE_w        ) Error Stop "NucFrg Energy Lower by element ASCII Failed"
       If (             INFE_r  .ne. INFE_w         ) Error Stop "NucFrg Energy Upper by element ASCII Failed"
       Do i = IINFE_r, INFE_r
          Call D%get_data(i,nucfrge_r(i))
          If (     nucfrge_r(i) .ne. nucfrge_w(i)   ) Error Stop "NucFrg Energy Data by element ASCII Failed"
       End Do
!
! Write the file, then read the file - BINARY
       Call IOTD%set_Binary ( .true. )
       FILE = 'nucfrge.bin'
       Call D%Write_NucFrgE ( IOTD, FILE, nucfrge_w )
       Call D%Read_NucFrgE  ( IOTD, FILE )
!
! Check the array gets
       Call D%get_lower(IINFE_r)
       Call D%get_upper(INFE_r)
       Call D%get_data (nucfrge_r)
       If (             IINFE_r    .ne. IINFE_w     ) Error Stop "NucFrg Energy Lower Binart Failed"
       If (             INFE_r     .ne. INFE_w      ) Error Stop "NucFrg Energy Upper Binary Failed"
       If ( .not. All ( nucfrge_r  .eq. nucfrge_w ) ) Error Stop "NucFrg Energy Data  Binary Failed"
!
! Check the element gets
       Call D%get_lower(NFED_r,IINFE_r)
       Call D%get_upper(NFED_r,INFE_r)
       If (             IINFE_r .ne. IINFE_w        ) Error Stop "NucFrg Energy Lower by element Binary Failed"
       If (             INFE_r  .ne. INFE_w         ) Error Stop "NucFrg Energy Upper by element Binary Failed"
       Do i = IINFE_r, INFE_r
          Call D%get_data(i,nucfrge_r(i))
          If (     nucfrge_r(i) .ne. nucfrge_w(i)   ) Error Stop "NucFrg Energy Data by element Binary Failed"
       End Do
!
     End Associate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! For Component = geometry
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Else If ( trim(Component) .eq. 'geometry' ) Then
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! For Component = bc
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Else If ( trim(Component) .eq. 'bc' ) Then
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! For Component = control
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Else If ( trim(Component) .eq. 'control' ) Then
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! For Component = material
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Else If ( trim(Component) .eq. 'material' ) Then
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! For Component = phantom
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Else If ( trim(Component) .eq. 'phantom' ) Then
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Print *, "Test passed."
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Program test
