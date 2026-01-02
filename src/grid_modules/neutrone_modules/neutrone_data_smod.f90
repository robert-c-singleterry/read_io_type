Submodule ( neutrone_data_mod ) neutrone_data_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_lower_array
     l = NED%Data%lower(NED%Data%Dimen)
  End Procedure get_lower_array
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_lower_element
     If ( ind .ge. 1  .and.  ind .le. NED%Data%Dimen ) Then
        l = NED%Data%lower(ind)
     Else
        Write (*,'(3(a,i5))') 'get_lower_element: Passed index ', ind, ' is not between limits: ', 1, ' and ', NED%Data%Dimen
        Error Stop 'neutrone_data_mod%get_lower_element Abort'
     End if
  End Procedure get_lower_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_upper_array
     u = NED%Data%upper(NED%Data%Dimen)
  End Procedure get_upper_array
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_upper_element
     If ( ind .ge. 1  .and.  ind .le. NED%Data%Dimen ) Then
        u = NED%Data%upper(ind)
     Else
        Write (*,'(3(a,i5))') 'get_upper_element: Passed index ', ind, ' is not between limits: ', 1, ' and ', NED%Data%Dimen
        Error Stop 'neutrone_data_mod%get_upper_element Abort'
     End if
  End Procedure get_upper_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_data_array
     If ( Allocated ( data ) ) Deallocate ( data )
     Allocate ( data(NED%Data%lower(NED%Data%Dimen):NED%Data%upper(NED%Data%Dimen)), source = NED%Data%Data )
  End Procedure get_data_array
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_data_element
     If ( ind .ge. lbound(NED%Data%Data,Dim=NED%Data%Dimen)  .and.  ind .le. ubound(NED%Data%Data,Dim=NED%Data%Dimen) ) Then
        data = NED%Data%Data(ind)
     Else
        Write (*,'(3(a,i5))') 'get_upper_element: Passed index ', ind, ' is not between limits: ', lbound(NED%Data%Data,Dim=NED%Data%Dimen), &
                                                                                          ' and ', ubound(NED%Data%Data,Dim=NED%Data%Dimen)
        Error Stop 'neutrone_data_mod%get_data_element Abort'
     End If
  End Procedure get_data_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Read_NeutronE
!
    Include 'Read_NeutronE_Data.inc'
!
!****************************************************************************************************
! Take the data out of the target structure and put it into the calling parameters
!   Real_1D_1X_Data: lower(:), upper(:), Data(:)
!****************************************************************************************************
!
    Select Type ( Data_up )
       Type is ( Real_1D_1X_Data )
!
          Associate ( D => NED%Data )
!
            D%Dimen = A_t%Dimen
!
            If ( Allocated(D%lower) ) Deallocate ( D%lower )
            If ( Allocated(D%upper) ) Deallocate ( D%upper )
            Allocate ( D%lower, mold=A_t%lower )
            Allocate ( D%upper, mold=A_t%upper )
            D%lower = A_t%lower
            D%upper = A_t%upper
!
            If ( Allocated(D%Data) ) Deallocate ( D%Data )
            Allocate ( D%Data, mold=A_t%Data )
            D%Data = A_t%Data
!
          End Associate
!
    End Select
!
    Include 'Deallocate_NeutronE_Data.inc'
!
  End Procedure Read_NeutronE
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Write_NeutronE
!
    Include 'Write_NeutronE_Data_1.inc'
!
!****************************************************************************************************
! Allocate and fill the target structure
!   A_t(Real_1D_1X_Data): lower(:), upper(:), Data(:)
!****************************************************************************************************
!
    If ( Allocated ( A_t%lower ) ) Deallocate ( A_t%lower )
    If ( Allocated ( A_t%upper ) ) Deallocate ( A_t%upper )
    Allocate ( A_t%lower(A_t%Dimen) )
    Allocate ( A_t%upper(A_t%Dimen) )
    Do i = 1, A_t%Dimen
       A_t%lower(i) = lbound(Data,Dim=i)
       A_t%upper(i) = ubound(Data,Dim=i)
    End Do
!
    If ( Allocated ( A_t%Data ) ) Deallocate ( A_t%Data )
    Allocate ( A_t%Data, mold=Data )
    A_t%Data = Data
!
    Include 'Write_NeutronE_Data_2.inc'
    Include 'Deallocate_NeutronE_Data.inc'
!
  End Procedure Write_NeutronE
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule neutrone_data_smod
