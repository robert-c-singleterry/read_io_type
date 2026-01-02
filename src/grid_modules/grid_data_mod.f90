Module grid_data_mod
!
  Use kind_parameters_mod
  Use parameters_mod
!
  Use atf_data_mod
  Use atomice_data_mod
  Use direction_cosine_data_mod
  Use energy_data_mod
  Use hgrid_data_mod
  Use isotope_data_mod
  Use mem_densprof_data_mod
  Use mem_density_data_mod
  Use neutrone_data_mod
  Use nucfrge_data_mod
  Use spatial_data_mod
!
  Implicit None
!
  Private
  Public :: Grid_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type Grid_Data
     Type ( ATF_Data )              :: ATFD
     Type ( AtomicE_Data )          :: AED
     Type ( Direction_Cosine_Data ) :: DCD
     Type ( Energy_Data )           :: ED
     Type ( HGrid_Data )            :: HD
     Type ( Isotope_Data )          :: ID
     Type ( MEM_Densprof_Data )     :: MEMDPD
     Type ( MEM_Density_Data )      :: MEMDD
     Type ( NeutronE_Data )         :: NED
     Type ( NucfrgE_Data )          :: NFED
     Type ( Spatial_Data )          :: SD
  End Type Grid_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module grid_data_mod
