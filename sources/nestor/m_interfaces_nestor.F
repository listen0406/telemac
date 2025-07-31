!*********************************************************************************************
!*********************************************************************************************
!***                                              ********************************************
!***                                              ********************************************
      MODULE  m_Interfaces_Nestor
!
      !> To benefit from the Fortran INTERFACE feature (parameter list checking)
      !  without the disadvantage of "double coding" we automatically
      !  generate interfaces to subroutines by using the preprocessor
      !
      !  0. start the INTERFACE block:  INTERFACE subroutine_name
      !  1. include the subroutine
      !  2. using the preprocessor we make
      !         all declarations of local variable and
      !         all instructions
      !     invisible to the compiler
      !  3. code that will be seen by the compiler is what belongs
      !     to a interface block
      !  4. end the INTERFACE block:  END INTERFACE
!
      USE m_typedefs_interface
      USE m_typedefs_nestor
      USE m_nestor
!
!
#define NESTOR_INTERFACES
!
      INTERFACE Backfill_to_level
#include "backfill_to_level.F"
      END INTERFACE
!
      INTERFACE CalcDigVolumeInRadius
#include "calcdigvolumeinradius.F"
      END INTERFACE
!
      INTERFACE Calculate_PlanarLevel
#include "calculate_planarlevel.F"
      END INTERFACE
!
      INTERFACE DateStringToSeconds
#include "datestringtoseconds.F"
      END INTERFACE
!
      INTERFACE Dealloc_Dump_Field
#include "dealloc_dump_field.F"
      END INTERFACE
!
      INTERFACE Diff_Time
#include "diff_time.F"
      END INTERFACE
!
      INTERFACE Dig_by_Criterion
#include "dig_by_criterion.F"
      END INTERFACE
!
      INTERFACE Dig_by_Time
#include "dig_by_time.F"
      END INTERFACE
!
      INTERFACE Dump_by_Rate
#include "dump_by_rate.F"
      END INTERFACE
!
      INTERFACE Dump_by_Rate_Planar
#include "dump_by_rate_planar.F"
      END INTERFACE
!
      INTERFACE Dump_by_Time
#include "dump_by_time.F"
      END INTERFACE
!
      INTERFACE Dump_by_Time_Planar
#include "dump_by_time_planar.F"
      END INTERFACE
!
      INTERFACE ErrMsgAndStop
#include "errmsgandstop.F"
      END INTERFACE
!
      INTERFACE InfoMessage
#include "infomessage.F"
      END INTERFACE
!
      INTERFACE InitialiseNestor
#include "initialisenestor.F"
      END INTERFACE
!
      INTERFACE inside_point_2d_d
#include "inside_point_2d_d.F"
      END INTERFACE
!
      INTERFACE InterFaceInitNestor
#include "interfaceinitnestor.F"
      END INTERFACE
!
      INTERFACE InterFaceRunNestor
#include "interfacerunnestor.F"
      END INTERFACE
!
      INTERFACE Intersection
#include "intersection.F"
      END INTERFACE
!
      INTERFACE Intpol_by_angular_Profils
#include "intpol_by_angular_profils.F"
      END INTERFACE
!
      INTERFACE Intpol_by_parallel_Profils
#include "intpol_by_parallel_profils.F"
      END INTERFACE
!
      INTERFACE IsActionCompletelyDefined
#include "isactioncompletelydefined.F"
      END INTERFACE
!
      INTERFACE MainNestor
#include "mainnestor.F"
      END INTERFACE
!
      INTERFACE my_FLUSH
#include "my_flush.F"
      END INTERFACE
!
      INTERFACE open_File
#include "open_file.F"
      END INTERFACE
!
      INTERFACE ParseSteerLine
#include "parsesteerline.F"
      END INTERFACE
!
      INTERFACE ReadActionToRestart
#include "readactiontorestart.F"
      END INTERFACE
!
      INTERFACE ReadDigActions
#include "readdigactions.F"
      END INTERFACE
!
      INTERFACE ReadFieldToRestart
#include "readfieldtorestart.F"
      END INTERFACE
!
      INTERFACE ReadPolygons
#include "readpolygons.F"
      END INTERFACE
!
      INTERFACE ReadWriteRestart
#include "readwriterestart.F"
      END INTERFACE
!
      INTERFACE Reset_Bottom
#include "reset_bottom.F"
      END INTERFACE
!
      INTERFACE Set_Action_Defaults
#include "set_action_defaults.F"
      END INTERFACE
!
      INTERFACE Set_by_Profiles_Values_for
#include "set_by_profiles_values_for.F"
      END INTERFACE
!
      INTERFACE Set_Reflevel_by_Waterlevel
#include "set_reflevel_by_waterlevel.F"
      END INTERFACE
!
      INTERFACE ThreeDigitsNumeral
#include "threedigitsnumeral.F"
      END INTERFACE
!
      INTERFACE Write_Action_Visualisation
#include "write_action_visualisation.F"
      END INTERFACE
!
      INTERFACE Write_Node_Info
#include "write_node_info.F"
      END INTERFACE
!
      INTERFACE WriteActionToRestart
#include "writeactiontorestart.F"
      END INTERFACE
!
      INTERFACE WriteDigAction
#include "writedigaction.F"
      END INTERFACE
!
      INTERFACE WriteField
#include "writefield.F"
      END INTERFACE
!
      INTERFACE WriteFieldToRestart
#include "writefieldtorestart.F"
      END INTERFACE
!
!
!
#undef NESTOR_INTERFACES
!
!***                                              ********************************************
!***                                              ********************************************
      END MODULE  m_Interfaces_Nestor            !********************************************
!***                                              ********************************************
!***                                              ********************************************
!*********************************************************************************************
!*********************************************************************************************
!
