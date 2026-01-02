# Description

This project writes a RadICal file and a Material_Map file for 1D and 3D transport (HZETRN and HZETRN_3D).  The data is passed to these routines by ray and for each ray, thickness and material id from the inside-out: meaning from the ray trace origin to the outside of the ray traced vehicle/object.  For 1D RadICal files, the data in the file is wrtten outside-in.  For the 3D RadICal files, the data is written inside-out.  No void materials, Matnum's of 0, or thicknesses of 0.0 are allowed in the 1D RadICal file.  This information is usually gotten from a CREO ray trace and BOM (bill of materials) but can be hand generated if needed. If zones are needed, then multiple files can be written identified in the file name by which zone they model.

# Objects Created

Objectss created:
- OLTARIS_RadICal_DATA

Public functions:
- none

Public subroutines:
- set_RadICal ( Origin, Ray_Directions, Number_Materials, Matnum, Thicknesses, Material_IDs, OLTARIS_Materials )
   * Origin           - rkind, dimen(3): origin of ray trace
   * Ray_Directions   - rkind, dimen(:,:): ray distributions by direction cosine <l,m,n> for each ray: (3,Number of rays)
   * Number_Materials - ikind, dimen(:): the number of materials for each ray: (Number of rays)
   * Matnum           - ikind, dimen(:,:): a unique material number for each thickness in a ray: (Maximum number of materials in a ray,Number of rays)
   * Thickness        - rkind, dimen(:,:): the thickness of each material in cm: (Maximum number of materials in a ray,Number of rays)
   * Material_IDs     - ikind, dimen(:): the matetrial IDs for each material in the BOM (Number of part names)
   * OLTARIS_Materials  - Char(LEN=*), dimen(:): the material names for each material in the BOM (Number of part names)
- set_RadICal ( Origin, Ray_Directions, Number_Materials, Matnum, Thicknesses, Target_Mat_ID )
   * Origin - rkind, dimen(3): Origin of ray trace
   * Ray_Directions   - rkind, dimen(:,:): ray distributions by direction cosine <l,m,n> for each ray: (3,Number of rays)
   * Number_Materials - ikind, dimen(:): the number of materials for each ray: (Number of rays)
   * Matnum           - ikind, dimen(:,:): a unique material number for each thickness in a ray: (Maximum number of materials in a ray,Number of rays)
   * Thickness        - rkind, dimen(:,:): the thickness of each material in cm: (Maximum number of materials in a ray,Number of rays)
   * Target_Mat_ID    - rkind: the material number of where the ray trace originated - for a vehicle, it is usually void or material 0
- set_Material_Map ( Material_IDS, OLTARIS_IDs, Densities, Part_Names )
   * Material_IDs - ikind, dimen(:): the matetrial IDs for each material in the BOM (Number of part names)
   * OLTARIS_IDs  - ikind, dimen(:): the OLTARIS matetrial IDs for each material in the BOM usually 1, 2, or 3 (Number of part names)
   * Densities    - rkind, dimen(:): the density associated with each part name as it can be different for each part even if the same material (Number of part names)
   * Part_Names   - Char(LEN=*), dimen(:): the part names (Number of part names)
- set_Material_Map ( Material_IDS, Part_Names, OLTARIS_Materials, Densities )
   * Material_IDs      - ikind, dimen(:): the matetrial IDs for each material in the BOM (Number of part names)
   * Part_Names        - Char(LEN=*), dimen(:): the part names (Number of part names)
   * OLTARIS_Materials - Char(LEN=*), dimen(:): the material names for each material in the BOM (Number of part names)
   * Densities         - rkind, dimen(:): the density associated with each part name as it can be different for each part even if the same material (Number of part names)
- Write_RadICal_1D ( FILE )
   * FILE - Char(LEN=*): Ouput file name
- Write_RadICal_3D ( FILE)
   * FILE - Char(LEN=*): Ouput file name
- Write_Material_Map_1D ( FILE )
   * FILE - Char(LEN=*): Ouput file name
- Write_Material_Map_3D ( FILE )
   * FILE - Char(LEN=*): Ouput file name

Public data:
- none

# Use

```fortran
Use kind_parameters_mod
Use oltaris_radical_data_mod
!
Integer (KIND=ikind)                             :: Number_Dimens, Number_Parts, Number_Rays, Max_Number_Mats, Max_Number_Parts, Target_Mat_ID
Integer(KIND=ikind), Allocatable, Dimension(:  ) :: Number_Materials, OLTARIS_IDs, Material_IDs
Integer(KIND=ikind), Allocatable, Dimension(:,:) :: Matnum
Real(KIND=rkind),    Allocatable, Dimension(:  ) :: Origin, Densities
Real(KIND=rkind),    Allocatable, Dimension(:,:) :: Rays, Thick
Character(LEN=1024), Allocatable, Dimension(:  ) :: OLTARIS_Materials, Part_Name
!
Type ( OLTARIS_RadICal_Data ) :: ORD
!
Number_Dimens = ORD%dimen
Number_Parts = 6
Number_Rays = 4
Max_Number_Mats = 10
Max_Number_Parts = 20
!
Allocate ( Origin            ( Number_Dimens               ) )     ! cm
!
Allocate ( Rays              ( Number_Dimens,  Number_Rays ) )
Allocate ( Number_Materials  (                 Number_Rays ) )
Allocate ( Matnum            ( Max_Number_Mats,Number_Rays ) )
Allocate ( Thick             ( Max_Number_Mats,Number_Rays ) )     ! cm
!
Allocate ( Material_IDs      ( Max_Number_Parts            ) )
Allocate ( OLTARIS_Materials ( Max_Number_Parts            ) )
Allocate ( OLTARIS_IDs       ( Max_Number_Parts            ) )
Allocate ( Densities         ( Max_Number_Parts            ) )     ! g/cm^3
Allocate ( Part_Names        ( Max_Number_Parts            ) )
!
! Fill the 10 arrays and Target_Mat_ID with the proper values
!
Call ORD%set_RadICal ( Origin, Rays, Number_Materials, Matnum, Thick, Material_IDs, OLTARIS_Materials )
Call ORD%Write_RadICal_1D ( 'test.thk_1D' )
!
Call ORD%set_Material_Map ( Material_IDs, OLTARIS_IDs, Densities, Part_Name )
Call ORD%Write_Material_Map_1D ( 'test.mmp_1D' )
!
Call ORD%set_RadICal ( Origin, Rays, Number_Materials, Matnum, Thick, Target_Mat_ID )
Call ORD%Write_RadICal_3D ( 'test.thk_3D' )
!
Call ORD%set_Material_Map ( Material_IDs, Part_Name, OLTARIS_Materials, Density )
Call ORD%Write_Material_Map_3D ( 'test.mmp_3D' )
```

# Called Objects

- kind_parameters_mod
- string_data_mod

# Testing

No extra testing is needed.

# Left to do

- nothing
