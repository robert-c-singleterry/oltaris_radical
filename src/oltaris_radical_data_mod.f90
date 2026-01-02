Module oltaris_radical_data_mod
!
  Use kind_parameters_mod
!
  Implicit None
!
  Private
  Public :: OLTARIS_RadICal_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Not input:
!   dimen = 3
!   max_matnum = maxval(materials)
!   max_ray = number of direction cosines
!
! Input or set_ (all data is store as inside_out)
!   origin(dimen)
!   materials(max_ray)
!   matnum(max_matnum,max_ray)
!   rays(dimen,max_ray)
!   thick(max_matnum,max_ray)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type OLTARIS_RadICal_Data
!
     Private
!
     Integer(KIND=ikind)                              :: dimen=3
     Integer(KIND=ikind)                              :: max_matnum, max_ray, max_partnum
!
     Integer(KIND=ikind)                              :: target_mat_id
!
     Integer(KIND=ikind), Allocatable, Dimension(:)   :: number_materials, material_ids, oltaris_ids         ! (max_ray), (max_partnum), (max_partnum)
     Integer(KIND=ikind), Allocatable, Dimension(:,:) :: matnum                                              ! (max_matnum,max_ray)
!
     Real(KIND=rkind),    Allocatable, Dimension(:)   :: origin, densities                                   ! (dimen), (max_partnum)
     Real(KIND=rkind),    Allocatable, Dimension(:,:) :: ray_directions, thicknesses                         ! (dimen,max_ray), (max_matnum,max_ray)
!
     Character(LEN=1024), Allocatable, Dimension(:)   :: oltaris_materials, part_names                       ! (max_partnum), (max_partnum)
!
  Contains
!
! Set RadICal Data for 1D and 3D
!
     Procedure, Private :: set_Origin
     Procedure, Private :: set_Ray_Directions
     Procedure, Private :: set_Number_Materials
     Procedure, Private :: set_Matnum
     Procedure, Private :: set_Thicknesses
!
! Set RadICal Data for 3D
!
     Procedure, Private :: set_Target_Mat_ID
!
! Set Material_Map Data for 1D and 3D and set_Material_IDs for set_RadICal_1D
!
     Procedure, Private :: set_Material_IDs
     Procedure, Private :: set_Densities
     Procedure, Private :: set_Part_Names
!
! Set Material_Map Data for 1D
!
     Procedure, Private :: set_OLTARIS_IDs
!
! Set Material_Map Data for 3D and set_RadICal_1D
!
     Procedure, Private :: set_OLTARIS_Materials
!
! Set RadICal Data 1D and 3D
!
     Procedure, Private ::                set_RadICal_1D, set_RadICal_3D
     Generic,   Public  :: set_RadICal => set_RadICal_1D, set_RadICal_3D
!
! Set Material_Map Data 1D and 3D
!
     Procedure, Private ::                     set_Material_Map_1D, set_Material_Map_3D
     Generic,   Public  :: set_Material_Map => set_Material_Map_1D, set_Material_Map_3D
!
! Write RadICal Data 1D and 3D
!
     Procedure, Public  :: Write_RadICal_1D, Write_RadICal_3D
!
! Write Material_Map Data 1D and 3D
!
     Procedure, Public  :: Write_Material_Map_1D, Write_Material_Map_3D
!
  End Type OLTARIS_RadICal_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine set_Origin ( ORD, Origin )
       Implicit None
       Class ( OLTARIS_RadICal_Data ), Intent(inout) :: ORD
       Real(KIND=rkind), Dimension(3), Intent(in)    :: Origin
     End Subroutine set_Origin
!
     Module Subroutine set_Ray_Directions ( ORD, Ray_Directions )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),   Intent(inout) :: ORD
       Real(KIND=rkind), Dimension(:,:), Intent(in)    :: Ray_Directions
     End Subroutine set_Ray_Directions
!
     Module Subroutine set_Number_Materials ( ORD, Number_Materials )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),    Intent(inout) :: ORD
       Integer(KIND=ikind), Dimension(:), Intent(in)    :: Number_Materials
     End Subroutine set_Number_Materials
!
     Module Subroutine set_Matnum ( ORD, Matnum )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),      Intent(inout) :: ORD
       Integer(KIND=ikind), Dimension(:,:), Intent(in)    :: Matnum
     End Subroutine set_Matnum
!
     Module Subroutine set_Thicknesses ( ORD, Thicknesses )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),   Intent(inout) :: ORD
       Real(KIND=rkind), Dimension(:,:), Intent(in)    :: Thicknesses
     End Subroutine set_Thicknesses
!
!====================================================================================================
!
     Module Subroutine set_Target_Mat_ID ( ORD, Target_Mat_ID )
       Implicit None
       Class ( OLTARIS_RadICal_Data ), Intent(inout) :: ORD
       Integer(KIND=ikind),            Intent(in)    :: Target_Mat_ID
     End Subroutine set_Target_Mat_ID
!
!====================================================================================================
!
     Module Subroutine set_Material_IDs ( ORD, Material_IDs )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),    Intent(inout) :: ORD
       Integer(KIND=ikind), Dimension(:), Intent(in)    :: Material_IDs
     End Subroutine set_Material_IDs
!
     Module Subroutine set_Densities ( ORD, Densities )
       Implicit None
       Class ( OLTARIS_RadICal_Data ), Intent(inout) :: ORD
       Real(KIND=rkind), Dimension(:), Intent(in)    :: Densities
     End Subroutine set_Densities
!
     Module Subroutine set_Part_Names ( ORD, Part_Names )
       Implicit None
       Class ( OLTARIS_RadICal_Data ), Intent(inout) :: ORD
       Character(LEN=*), Dimension(:), Intent(in)    :: Part_Names
     End Subroutine set_Part_Names
!
!====================================================================================================
!
     Module Subroutine set_OLTARIS_IDs ( ORD, OLTARIS_IDs )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),    Intent(inout) :: ORD
       Integer(KIND=ikind), Dimension(:), Intent(in)    :: OLTARIS_IDs
     End Subroutine set_OLTARIS_IDs
!
!====================================================================================================
!
     Module Subroutine set_OLTARIS_Materials ( ORD, OLTARIS_Materials )
       Implicit None
       Class ( OLTARIS_RadICal_Data ), Intent(inout) :: ORD
       Character(LEN=*), Dimension(:), Intent(in)    :: OLTARIS_Materials
     End Subroutine set_OLTARIS_Materials
!
!====================================================================================================
!
     Module Subroutine set_RadICal_1D ( ORD, Origin, Ray_Directions, Number_Materials, Matnum, Thicknesses, Material_IDs, OLTARIS_Materials )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),      Intent(inout) :: ORD
       Real(KIND=rkind),    Dimension(3),   Intent(in)    :: Origin
       Real(KIND=rkind),    Dimension(:,:), Intent(in)    :: Ray_Directions
       Integer(KIND=ikind), Dimension(:),   Intent(in)    :: Number_Materials
       Integer(KIND=ikind), Dimension(:,:), Intent(in)    :: Matnum
       Real(KIND=rkind),    Dimension(:,:), Intent(in)    :: Thicknesses
       Integer(KIND=ikind), Dimension(:),   Intent(in)    :: Material_IDs
       Character(LEN=*),    Dimension(:),   Intent(in)    :: OLTARIS_Materials
     End Subroutine set_RadICal_1D
!
     Module Subroutine set_RadICal_3D ( ORD, Origin, Ray_Directions, Number_Materials, Matnum, Thicknesses, Target_Mat_ID )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),      Intent(inout) :: ORD
       Real(KIND=rkind),    Dimension(3),   Intent(in)    :: Origin
       Real(KIND=rkind),    Dimension(:,:), Intent(in)    :: Ray_Directions
       Integer(KIND=ikind), Dimension(:),   Intent(in)    :: Number_Materials
       Integer(KIND=ikind), Dimension(:,:), Intent(in)    :: Matnum
       Real(KIND=rkind),    Dimension(:,:), Intent(in)    :: Thicknesses
       Integer(KIND=ikind),                 Intent(in)    :: Target_Mat_ID
     End Subroutine set_RadICal_3D
!
!====================================================================================================
!
     Module Subroutine set_Material_Map_1D ( ORD, Material_IDs, OLTARIS_IDs, Densities, Part_Names )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),    Intent(inout) :: ORD
       Integer(KIND=ikind), Dimension(:), Intent(in)    :: Material_IDs
       Integer(KIND=ikind), Dimension(:), Intent(in)    :: OLTARIS_IDs
       Real(KIND=rkind),    Dimension(:), Intent(in)    :: Densities
       Character(LEN=*),    Dimension(:), Intent(in)    :: Part_Names
     End Subroutine set_Material_Map_1D
!
     Module Subroutine set_Material_Map_3D ( ORD, Material_IDs, Part_Names, OLTARIS_Materials, Densities )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),    Intent(inout) :: ORD
       Integer(KIND=ikind), Dimension(:), Intent(in)    :: Material_IDs
       Character(LEN=*),    Dimension(:), Intent(in)    :: Part_Names
       Character(LEN=*),    Dimension(:), Intent(in)    :: OLTARIS_Materials
       Real(KIND=rkind),    Dimension(:), Intent(in)    :: Densities
     End Subroutine set_Material_Map_3D
!
!====================================================================================================
!
     Module Subroutine Write_RadICal_1D ( ORD, FILE )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),       Intent(inout) :: ORD
       Character(LEN=*),                     Intent(in)    :: FILE
     End Subroutine Write_Radical_1D
!
     Module Subroutine Write_RadICal_3D ( ORD, FILE )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),       Intent(inout) :: ORD
       Character(LEN=*),                     Intent(in)    :: FILE
     End Subroutine Write_Radical_3D
!
!====================================================================================================
!
     Module Subroutine Write_Material_Map_1D ( ORD, FILE )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),       Intent(inout) :: ORD
       Character(LEN=*),                     Intent(in)    :: FILE
     End Subroutine Write_Material_Map_1D
!
     Module Subroutine Write_Material_Map_3D ( ORD, FILE )
       Implicit None
       Class ( OLTARIS_RadICal_Data ),       Intent(inout) :: ORD
       Character(LEN=*),                     Intent(in)    :: FILE
     End Subroutine Write_Material_Map_3D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module oltaris_radical_data_mod
