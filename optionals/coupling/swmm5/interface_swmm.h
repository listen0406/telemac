//                   ***********************
//                   WRAPPING INTERFACE_SWMM
//                   ***********************
//
//**********************************************************************
//  SWMM V5P2 <=> TELEMAC V9P0
//**********************************************************************
//
//brief
//+      Principal interface with the open source software SWMM
//+        from the US-EPA (Storm Water Management Model), which
//+        predicts runoff quantity and quality from drainage systems
//+      SWMM is written in C++. This file has an equivalent
//+        'interface_swmm.f' within the 2D component of the TELEMAC
//+        system. This pair of C++ and Fortran interfaces provides
//+        a link between the TELEMAC Fortran subroutines and the
//+        principal C++ functions of SWMM.
//
//history  D.TINGYU, Z.YUE, Z.LU (YUANSUAN), S.E.BOURBAN (EDF)
//+        20/01/2024
//+        V8P5
//+    First implementation for a tight integration within TELEMAC.
//+    The coupling SWMM-TELEMAC is carried out at the time step level.
//
//history  D.TINGYU, Z.YUE, Z.LU (YUANSUAN), S.E.BOURBAN (EDF)
//+        21/08/2024
//+        V9P0
//+    Integration of the coupling mechanism within the newly
//+      developed framework of 'obstacles'.
//
//======================================================================
//
//     HEADER DEFINITION OF C-INTERFACES WITH SWMM,
//     CORRESPONDING TO THEIR FORTRAN EQUIVALENTS
//
//======================================================================
//
#ifndef _INTERFACE_SWMM_H_
#define _INTERFACE_SWMM_H_
//
#include <stdio.h>
//
//~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
//      USEFULL GET FUNCTIONS
//
float get_newdepth(int *i);
float get_fulldepth(int *i);
float get_overflow(int *i);
//
//~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
//      USEFULL SET FUNCTIONS
//
void set_timesteps(int *s);
void set_inflow(int *i, float Qtelemac);
//
//~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
//      USEFULL FUNCTIONS
//
int from_name_get_num(char* id);
//
//~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
//
#endif
//
//======================================================================
//
