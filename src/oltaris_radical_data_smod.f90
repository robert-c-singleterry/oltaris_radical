Submodule ( oltaris_radical_data_mod ) oltaris_radical_data_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Origin
     If ( Allocated ( ORD%origin ) ) Deallocate ( ORD%Origin )
     Allocate ( ORD%origin, mold=Origin )
     ORD%origin = Origin
  End Procedure set_Origin
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Ray_Directions
     If ( Allocated ( ORD%ray_directions ) ) Deallocate ( ORD%ray_directions )
     Allocate ( ORD%ray_directions, mold=Ray_Directions )
     ORD%ray_directions = Ray_Directions
     ORD%max_ray = Size(ORD%ray_directions,Dim=2)
  End Procedure set_Ray_Directions
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Number_Materials
     If ( Allocated ( ORD%number_materials ) ) Deallocate ( ORD%number_materials )
     Allocate ( ORD%number_materials, mold=Number_Materials )
     ORD%number_materials = Number_Materials
     ORD%max_matnum = Maxval(ORD%number_materials)
  End Procedure set_Number_Materials
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Matnum
     If ( Allocated ( ORD%matnum ) ) Deallocate ( ORD%matnum )
     Allocate ( ORD%matnum, mold=Matnum )
     ORD%matnum = Matnum
  End Procedure set_Matnum
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Thicknesses
     If ( Allocated ( ORD%thicknesses ) ) Deallocate ( ORD%thicknesses )
     Allocate ( ORD%thicknesses, mold=Thicknesses )
     ORD%thicknesses = Thicknesses
  End Procedure set_Thicknesses
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Target_Mat_ID
     ORD%target_mat_id = Target_Mat_ID
  End Procedure set_Target_Mat_ID
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Material_IDs
     If ( Allocated ( ORD%material_ids) ) Deallocate ( ORD%material_ids )
     Allocate ( ORD%material_ids, mold=Material_IDs )
     ORD%material_ids = Material_IDs
  End Procedure set_Material_IDs
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Densities
     If ( Allocated ( ORD%densities ) ) Deallocate ( ORD%densities )
     Allocate ( ORD%densities, mold=Densities )
     ORD%densities = Densities
  End Procedure set_Densities
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Part_Names
     If ( Allocated ( ORD%part_names ) ) Deallocate ( ORD%part_names )
     Allocate ( ORD%part_names, mold=Part_Names )
     ORD%part_names = Part_Names
     ORD%max_partnum = Size(ORD%part_names)
  End Procedure set_Part_Names
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_OLTARIS_IDs
     If ( Allocated ( ORD%oltaris_ids) ) Deallocate ( ORD%oltaris_ids )
     Allocate ( ORD%oltaris_ids, mold=OLTARIS_IDs )
     ORD%oltaris_ids = OLTARIS_IDs
  End Procedure set_OLTARIS_IDs
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_OLTARIS_Materials
     If ( Allocated ( ORD%oltaris_materials) ) Deallocate ( ORD%oltaris_materials )
     Allocate ( ORD%oltaris_materials, mold=OLTARIS_Materials )
     ORD%oltaris_materials = OLTARIS_Materials
     ORD%max_partnum = Size(ORD%oltaris_materials)
  End Procedure set_OLTARIS_Materials
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_RadICal_1D
!
     Call ORD%set_Origin            ( Origin            )
     Call ORD%set_Ray_Directions    ( Ray_Directions    )
     Call ORD%set_Number_Materials  ( Number_Materials  )
     Call ORD%set_Matnum            ( Matnum            )
     Call ORD%set_Thicknesses       ( Thicknesses       )
     Call ORD%set_Material_IDs      ( Material_IDs      )
     Call ORD%set_OLTARIS_Materials ( OLTARIS_Materials )
!
     If ( Size(ORD%origin                  ) .ne. ORD%dimen       ) Error Stop "set_RadICal_1D: origin size not equal to dimen"
     If ( Size(ORD%ray_directions,    Dim=1) .ne. ORD%dimen       ) Error Stop "set_RadICal_1D: ray_directions dim=1 size not equal to dimen"
     If ( Size(ORD%ray_directions,    Dim=2) .ne. ORD%max_ray     ) Error Stop "set_RadICal_1D: ray_directions dim=2 size not equal to max_ray"
     If ( Size(ORD%number_materials        ) .ne. ORD%max_ray     ) Error Stop "set_RadICal_1D: number_materials size not equal to max_ray"
     If ( Size(ORD%matnum,            Dim=1) .ne. ORD%max_matnum  ) Error Stop "set_RadICal_1D: matnum dim=1 size not equal to max_matnum"
     If ( Size(ORD%matnum,            Dim=2) .ne. ORD%max_ray     ) Error Stop "set_RadICal_1D: matnum dim=2 size not equal to max_ray"
     If ( Size(ORD%thicknesses,       Dim=1) .ne. ORD%max_matnum  ) Error Stop "set_RadICal_1D: thicknesses dim=1 size not equal to max_matnum"
     If ( Size(ORD%thicknesses,       Dim=2) .ne. ORD%max_ray     ) Error Stop "set_RadICal_1D: thicknesses dim=2 size not equal to max_ray"
     If ( Size(ORD%material_ids            ) .ne. ORD%max_partnum ) Error Stop "set_Material_Map_1D: material_ids size not equal to max_partnum"
     If ( Size(ORD%oltaris_materials       ) .ne. ORD%max_partnum ) Error Stop "set_Material_Map_1D: oltaris_ids size not equal to max_partnum"
!
  End Procedure set_RadICal_1D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_RadICal_3D
!
     Call ORD%set_Origin           ( Origin           )
     Call ORD%set_Ray_Directions   ( Ray_Directions   )
     Call ORD%set_Number_Materials ( Number_Materials )
     Call ORD%set_Matnum           ( Matnum           )
     Call ORD%set_Thicknesses      ( Thicknesses      )
     Call ORD%set_Target_Mat_ID    ( Target_Mat_ID    )
!
     If ( Size(ORD%origin                 ) .ne. ORD%dimen       ) Error Stop "set_RadICal_3D: origin size not equal to dimen"
     If ( Size(ORD%ray_directions,   Dim=1) .ne. ORD%dimen       ) Error Stop "set_RadICal_3D: ray_directions dim=1 size not equal to dimen"
     If ( Size(ORD%ray_directions,   Dim=2) .ne. ORD%max_ray     ) Error Stop "set_RadICal_3D: ray_directions dim=2 size not equal to max_ray"
     If ( Size(ORD%number_materials       ) .ne. ORD%max_ray     ) Error Stop "set_RadICal_3D: number_materials size not equal to max_ray"
     If ( Size(ORD%matnum,           Dim=1) .ne. ORD%max_matnum  ) Error Stop "set_RadICal_3D: matnum dim=1 size not equal to max_matnum"
     If ( Size(ORD%matnum,           Dim=2) .ne. ORD%max_ray     ) Error Stop "set_RadICal_3D: matnum dim=2 size not equal to max_ray"
     If ( Size(ORD%thicknesses,      Dim=1) .ne. ORD%max_matnum  ) Error Stop "set_RadICal_3D: thicknesses dim=1 size not equal to max_matnum"
     If ( Size(ORD%thicknesses,      Dim=2) .ne. ORD%max_ray     ) Error Stop "set_RadICal_3D: thicknesses dim=2 size not equal to max_ray"
!
  End Procedure set_RadICal_3D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Material_Map_1D
!
     Call ORD%set_Material_IDs ( Material_IDs )
     Call ORD%set_OLTARIS_IDs  ( OLTARIS_IDs  )
     Call ORD%set_Densities    ( Densities    )
     Call ORD%set_Part_Names   ( Part_Names   )
!
     If ( Size(ORD%material_ids ) .ne. ORD%max_partnum ) Error Stop "set_Material_Map_1D: material_ids size not equal to max_partnum"
     If ( Size(ORD%oltaris_ids  ) .ne. ORD%max_partnum ) Error Stop "set_Material_Map_1D: oltaris_ids size not equal to max_partnum"
     If ( Size(ORD%densities    ) .ne. ORD%max_partnum ) Error Stop "set_Material_Map_1D: densities size not equal to max_partnum"
     If ( Size(ORD%part_names   ) .ne. ORD%max_partnum ) Error Stop "set_Material_Map_1D: part_names size not equal to max_partnum"
!
  End Procedure set_Material_Map_1D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Material_Map_3D
!
     Call ORD%set_Material_IDs      ( Material_IDs  )
     Call ORD%set_Part_Names        ( Part_Names        )
     Call ORD%set_OLTARIS_Materials ( OLTARIS_Materials )
     Call ORD%set_Densities         ( Densities         )
!
     If ( Size(ORD%material_ids      ) .ne. ORD%max_partnum ) Error Stop "set_Material_Map_3D: material_ids size not equal to max_partnum"
     If ( Size(ORD%part_names        ) .ne. ORD%max_partnum ) Error Stop "set_Material_Map_3D: part_names size not equal to max_partnum"
     If ( Size(ORD%oltaris_materials ) .ne. ORD%max_partnum ) Error Stop "set_Material_Map_3D: oltaris_materials size not equal to max_partnum"
     If ( Size(ORD%densities         ) .ne. ORD%max_partnum ) Error Stop "set_Material_Map_3D: densities size not equal to max_partnum"
!
  End Procedure set_Material_Map_3D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Write_Radical_1D
!
! All data assumed inside_out as in a ray trace from the origin to the outside
!
     Integer(KIND=ikind) :: dimen, ray, matnum, partnum, LU, offset1, offset2, offset3, num
!
! Write thicknesses outside_in without voids and zero thicknesses
!
     Open ( newunit=LU, file=trim(FILE), status='replace' )
!
     Write ( unit=LU, fmt='(a)' ) 'RadICal Thickness File 1D'
     Write ( unit=LU, fmt='(a)' ) ' 0 0'
     Write ( unit=LU, fmt='(3(1pe21.14,1x))' ) ( ORD%Origin(dimen), dimen=1_ikind,ORD%dimen )
!
     Do ray = 1_ikind, ORD%max_ray
!
        offset1 = 0
        offset2 = 0
        offset3 = 0
        Do matnum = 1_ikind, ORD%number_materials(ray)
           If ( Void_Check(ORD%matnum(matnum,ray),ORD%Material_IDs,ORD%OLTARIS_Materials) ) offset1 = offset1 + 1
           If ( ORD%matnum(matnum,ray)      .eq. 0_ikind   ) offset2 = offset2 + 1
           If ( ORD%thicknesses(matnum,ray) .eq. 0.0_rkind ) offset3 = offset3 + 1
        End Do
!
        num = ORD%number_materials(ray)-offset1-offset2-offset3
        If ( num .lt. 0_ikind ) num = 0_ikind
        Write ( unit=LU, fmt='(3(1pe21.14,1x),1x,i5.5)' ) ( ORD%ray_directions(dimen,ray), dimen=1_ikind,ORD%dimen ), num
!
! Writing data outside_in
!
        Do matnum = ORD%number_materials(ray), 1_ikind, -1_ikind
           If ( ( .not. Void_Check(ORD%matnum(matnum,ray),ORD%Material_IDs,ORD%OLTARIS_Materials) )  .and.  ( ORD%matnum(matnum,ray) .ne. 0_ikind )  .and.  ( ORD%thicknesses(matnum,ray) .ne. 0.0_rkind )  ) Then
              Write ( unit=LU, fmt='(i5.5,1x,1pe21.14)' ) ORD%matnum(matnum,ray), ORD%thicknesses(matnum,ray)
           End If
        End Do
!
     End Do
!
     Close ( unit=LU )
!
  End Procedure Write_Radical_1D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Function Void_Check ( mat_id, mat_ids, mats ) Result ( void )
!
     Use string_data_mod
!
     Implicit None
!
     Integer(KIND=ikind),               Intent(in) :: mat_id
     Integer(KIND=ikind), Dimension(:), Intent(in) :: mat_ids
     Character(LEN=*),    Dimension(:), Intent(in) :: mats
     Logical                                       :: void
!
     Integer(KIND=ikind)                           :: partnum
     Type ( String_Data )                          :: SD
!
     void = .false.
     Do partnum = 1_ikind, Size(mat_ids)
        If ( mat_id .eq. mat_ids(partnum) ) Then
           If ( SD%String_Compare ( mats(partnum), 'void' ) ) Then
              void = .true.
              Exit
           End If
        End If
     End Do
!
  End Function Void_Check
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Write_Material_Map_1D
!
     Integer :: i, LU
!
     Open ( newunit=LU, file=FILE, status='replace' )
     Do i = 1, ORD%max_partnum
        Write ( unit=LU, fmt='(2(i7,1x),1pe21.14,1x,a)' ) ORD%material_ids(i), ORD%oltaris_ids(i), ORD%densities(i), trim(ORD%part_names(i))
     End Do
     Close ( unit=LU )
!
  End Procedure Write_Material_Map_1D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Write_Radical_3D
!
! All data assumed inside_out as in a ray trace from the origin to the outside
!
     Integer(KIND=ikind) :: dimen, ray, matnum, LU
!
! Check for same first material ID
!
     Do ray = 2, ORD%max_ray
        If ( ORD%matnum(1,ray) .ne. ORD%matnum(1,ray-1) ) Then
           Write (*,*) 'matnum(1,ray) <> matnum(1,ray-1): ', ray, ORD%matnum(1,ray), ray-1, ORD%matnum(1,ray-1)
           Error Stop "Check: The first material IDs are not the same"
        End If
     End Do
!
! Write thicknesses inside_out with all values
!
     Open ( newunit=LU, file=trim(FILE), status='replace' )
!
     Write ( unit=LU, fmt='(a)' ) 'RadICal Thickness File 3D'
     Write ( unit=LU, fmt='(a)' ) ' 0 0'
     Write ( unit=LU, fmt='(3(1pe21.14,1x),1x,i5.5)' ) ( ORD%Origin(dimen), dimen=1_ikind,ORD%dimen ), ORD%target_mat_id
!
     Do ray = 1_ikind, ORD%max_ray
!
        Write ( unit=LU, fmt='(3(1pe21.14,1x),1x,i5.5)' ) ( ORD%ray_directions(dimen,ray), dimen=1_ikind,ORD%dimen ), ORD%number_materials(ray)
!
! Writing data inside_out
!
        Do matnum = 1_ikind, ORD%number_materials(ray)
           Write ( unit=LU, fmt='(i5.5,1x,1pe21.14)' ) ORD%matnum(matnum,ray), ORD%thicknesses(matnum,ray)
        End Do
!
     End Do
!
     Close ( unit=LU )
!
  End Procedure Write_Radical_3D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Write_Material_Map_3D
!
     Integer :: i, LU
!
     Open ( newunit=LU, file=FILE, status='replace' )
     Do i = 1, ORD%max_partnum
        Write ( unit=LU, fmt='(i7,1x,a,1x,a,1pe21.14)' ) ORD%material_ids(i), trim(ORD%part_names(i)), trim(ORD%oltaris_materials(i)), ORD%densities(i)
     End Do
     Close ( unit=LU )
!
  End Procedure Write_Material_Map_3D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule oltaris_radical_data_smod
