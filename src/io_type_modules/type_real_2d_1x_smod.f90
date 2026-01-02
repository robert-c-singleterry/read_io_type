Submodule ( io_type_data_mod ) type_real_2d_1x_smod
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
  Module Procedure Read_Real_2D_1X
    Include 'Variables.inc'
    Character(LEN=CLEN_SIZE) :: SubProgram = 'Read_Real_2D_1X'
    Include 'Check_Allocated_Lower_Upper_Data.inc'
    Include 'Allocate_Lower_Upper.inc'
    Include 'Read_Lower_Upper.inc'
    Include 'Allocate_2D_Data.inc'
    Include 'Read_Real_Data.inc'
  End Procedure Read_Real_2D_1X
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!  Called by Read_Write_Basic_Mod.f90
!
  Module Procedure Write_Real_2D_1X
    Include 'Variables.inc'
    Character(LEN=CLEN_SIZE) :: SubProgram = 'Write_Real_2D_1X'
    Include 'Write_Lower_Upper.inc'
    Include 'Write_Real_Data.inc'
!
  End Procedure Write_Real_2D_1X
!
End Submodule type_real_2d_1x_smod
