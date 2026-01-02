Program test
!=======================================================================================
  Use kind_parameters_mod
  Use oltaris_radical_data_mod
!=======================================================================================
  Integer(KIND=ikind), Parameter                     :: zone=1, dimen=3, max_matnum=4, max_partnum=6, max_ray=4
!
  Integer(KIND=ikind)                                :: z, EXITSTAT, CMDSTAT
  Character(LEN=1024)                                :: FILE
!
  Integer(KIND=ikind), Allocatable, Dimension(:)     :: Target_Mat_ID
  Integer(KIND=ikind), Allocatable, Dimension(:,:)   :: Number_Materials, OLTARIS_IDs, Material_IDs
  Integer(KIND=ikind), Allocatable, Dimension(:,:,:) :: Matnum
!
  Real(KIND=rkind),    Allocatable, Dimension(:,:)   :: Origin, Density
  Real(KIND=rkind),    Allocatable, Dimension(:,:,:) :: Rays, Thick
!
  Character(LEN=1024), Allocatable, Dimension(:,:)   :: OLTARIS_Materials, Part_Name
!
  Type ( OLTARIS_RadICal_Data )                      :: ORD
!=======================================================================================
  Allocate ( Origin            (dimen                   ,zone) )   ! cm
  Allocate ( Rays              (dimen,           max_ray,zone) )   ! unitless
!
  Allocate ( Number_Materials  (                 max_ray,zone) )   ! unitless
  Allocate ( Matnum            (      max_matnum,max_ray,zone) )   ! unitless
  Allocate ( Thick             (      max_matnum,max_ray,zone) )   ! cm
!
  Allocate ( Target_Mat_ID     (                         zone) )   ! unitless
!
  Allocate ( Material_IDs      (      max_partnum       ,zone) )   ! unitless
  Allocate ( OLTARIS_Materials (      max_partnum       ,zone) )   ! unitless
  Allocate ( OLTARIS_IDs       (      max_partnum       ,zone) )   ! unirless
  Allocate ( Density           (      max_partnum       ,zone) )   ! g/cm^3
  Allocate ( Part_Name         (      max_partnum       ,zone) )   ! unitless
!=======================================================================================
  Do z = 1, zone
!=======================================================================================
     Origin(:,z) = [ 0.0_rkind, 1.0_rkind, 2.0_rkind ]
!=======================================================================================
     Rays  (:,1,z) = [ 1.0_rkind, 0.0_rkind, 0.0_rkind ]
     Rays  (:,2,z) = [ 0.0_rkind, 1.0_rkind, 0.0_rkind ]
     Rays  (:,3,z) = [ 0.0_rkind, 0.0_rkind, 1.0_rkind ]
     Rays  (:,4,z) = [-1.0_rkind, 0.0_rkind, 0.0_rkind ]
!=======================================================================================
! : => inside to outside to INCLUDE voids                      Number_Materials/Thick
! Matnum, OLTARIS_Name, OLTARIS_Number, Density,   Part_Name,     3    2    4    4
!    101,         VOID,              0,     0.0,     void_p1,    1.0, 1.0, 1.0, 1.0
!    102,       tissue,              3,     1.1,   tissue_p2,    2.0, 2.0, 2.0, 2.0
!    103,         VOID,              0,     0.0,     void_p3,    0.0, ---, 3.0, 0.0
!    104,     aluminum,              1,     2.6, aluminum_p4,    ---, ---, 0.0, 4.0
!    105,         VOID,              0,     0.0,     void_p5,    ---, ---, 5.0, 5.0
!    106,     aluminum,              1,     2.7, aluminum_p6,    ---, ---, 6.0, ---
!
!                         3D                                  Top                                                                         Bottom
!                                                1D           Bottom                                                                         Top
! Rays, Number_Materials (3D), Number_Materials (1D-derived), (Matnum, Thickness), (Matnum, Thickness), (Matnum, Thickness), (Matnum, Thickness)
!    1,                     3,                             2, (   101,       1.0), (   104,       2.0), (   102,       3.0), (   ---,       ---)
!    2,                     2,                             1, (   101,       1.0), (   106,       2.0), (   ---,       ---), (   ---,       ---)
!    3,                     1,                             0, (   101,       1.0), (   ---,       ---), (   ---,       ---), (   ---,       ---)
!    4,                     4                              1, (   101,       1.0), (   102,       0.0), (   105,       3.0), (   106,       4.0)
!
     Number_Materials(:,z)  = [ 3_ikind, 2_ikind, 1_ikind, 4_ikind ]
!
     Matnum(:,1,z)          = [ 101_ikind, 104_ikind, 102_ikind, -01_ikind ]
     Matnum(:,2,z)          = [ 101_ikind, 106_ikind, -01_ikind, -01_ikind ]
     Matnum(:,3,z)          = [ 101_ikind, -01_ikind, -01_ikind, -01_ikind ]
     Matnum(:,4,z)          = [ 101_ikind, 102_ikind, 105_ikind, 106_ikind ]
!
     Target_Mat_ID(z)       = Matnum(1,1,z)
!
     Thick (:,1,z)          = [ 1.0_rkind, 2.0_rkind, 3.0_rkind, 0.0_rkind ]
     Thick (:,2,z)          = [ 1.0_rkind, 2.0_rkind, 0.0_rkind, 0.0_rkind ]
     Thick (:,3,z)          = [ 1.0_rkind, 0.0_rkind, 0.0_rkind, 0.0_rkind ]
     Thick (:,4,z)          = [ 1.0_rkind, 0.0_rkind, 3.0_rkind, 4.0_rkind ]
!
     Material_IDs     (:,z) = [ 101_ikind, 102_ikind,   103_ikind, 104_ikind,     105_ikind, 106_ikind     ]
     OLTARIS_IDs      (:,z) = [ 0_ikind,   3_ikind,     0_ikind,   1_ikind,       0_ikind,   1_ikind       ]
     Density          (:,z) = [ 0.0_rkind, 1.1_rkind,   0.0_rkind, 2.5_rkind,     0.0_rkind, 2.7_rkind     ]
     OLTARIS_Materials(1,z) = 'VOID'
     OLTARIS_Materials(2,z) =              'tissue'
     OLTARIS_Materials(3,z) =                           'VOID'
     OLTARIS_Materials(4,z) =                                      'aluminum'
     OLTARIS_Materials(5,z) =                                                     'VOID'
     OLTARIS_Materials(6,z) =                                                                'aluminum'
     Part_Name        (1,z) = 'void_p1'
     Part_Name        (2,z) =              'tissue_p2'
     Part_Name        (3,z) =                           'void_p3'
     Part_Name        (4,z) =                                      'aluminum_p4'
     Part_Name        (5,z) =                                                     'void_p5'
     Part_Name        (6,z) =                                                                'aluminum_p6'
!=======================================================================================
     FILE = 'test.thk_1D'
     Call ORD%set_RadICal ( Origin            (:,  z), &
                            Rays              (:,:,z), &
                            Number_Materials  (:,  z), &
                            Matnum            (:,:,z), &
                            Thick             (:,:,z), &
                            Material_IDs      (:,  z), &
                            OLTARIS_Materials (:,  z)    )
     Call ORD%Write_RadICal_1D ( FILE )
!=======================================================================================
     FILE = 'test.mmp_1D'
     Call ORD%set_Material_Map ( Material_IDs (:,  z), &
                                 OLTARIS_IDs  (:,  z), &
                                 Density      (:,  z), &
                                 Part_Name    (:,  z)    )
     Call ORD%Write_Material_Map_1D ( FILE )
!=======================================================================================
     FILE = 'test.thk_3D'
     Call ORD%set_RadICal ( Origin            (:,  z), &
                            Rays              (:,:,z), &
                            Number_Materials  (:,  z), &
                            Matnum            (:,:,z), &
                            Thick             (:,:,z), &
                            Target_Mat_ID     (    z)    )
     Call ORD%Write_RadICal_3D ( FILE )
!=======================================================================================
     FILE = 'test.mmp_3D'
     Call ORD%set_Material_Map ( Material_IDs      (:,  z), &
                                 Part_Name         (:,  z), &
                                 OLTARIS_Materials (:,  z), &
                                 Density           (:,  z)    )
     Call ORD%Write_Material_Map_3D ( FILE )
!=======================================================================================
  End Do
!=======================================================================================
  Print *, "Test passed."
!=======================================================================================
End Program test
