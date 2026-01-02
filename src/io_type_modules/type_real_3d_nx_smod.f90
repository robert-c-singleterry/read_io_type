Submodule ( io_type_data_mod ) type_real_3d_nx_smod
!
  Use kind_parameters_mod
  Use parameters_mod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!  Called by Read_Write_Basic_Mod.f90
!
  Module Procedure Read_Real_3D_nX
    Include 'Variables_nX.inc'
    Character(LEN=CLEN_SIZE) :: SubProgram = 'Read_Real_3D_nX'
!
    Include 'Check_Allocated_Lower_Upper_Data.inc'
    Include 'Allocate_Lower_Upper_nX.inc'
    Include 'Read_Lower_Upper_nX.inc'
    Include 'Allocate_3D_Data_nX.inc'
    Include 'Read_Real_Data.inc'
!
  End Procedure Read_Real_3D_nX
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!  Called by Read_Write_Basic_Mod.f90
!
  Module Procedure Write_Real_3D_nX
    Include 'Variables_nX.inc'
    Character(LEN=CLEN_SIZE) :: SubProgram = 'Write_Real_3D_nX'
    Include 'Write_Lower_Upper_nX.inc'
    Include 'Write_Real_Data.inc'
  End Procedure Write_Real_3D_nX
!
End Submodule type_real_3d_nx_smod
