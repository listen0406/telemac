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
//     C-CODE DEFINITION OF C-INTERFACES WITH SWMM,
//     CORRESPONDING TO THEIR FORTRAN EQUIVALENTS
//
//======================================================================
//
#include "interface_swmm.h"
//
#include "objects.h"
// #define EXTERN extern
#define EXTERN
#include "globals.h"
#include "math.h"
#include <stdio.h>
#include <string.h>
#include <stdbool.h>
//
//~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
//
//      USEFULL GET FUNCTIONS
//      TO CATCH VARIABLES AT NODE JUNCTIONS FROM SWMM
//
//__________________________________________________
//
//      return the current depth at the surfacing junction
//
float get_newdepth(int *i) {
  return Node[*i].newDepth;
}
//__________________________________________________
//
//      return the depth at the surfacing junction
//
float get_fulldepth(int *i) {
  return Node[*i].fullDepth;
}
//__________________________________________________
//
//      return the computed overflow at the surfacing junction
//
float get_overflow(int *i) {
  return Node[*i].overflow;
}
//
//~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
//
//      USEFULL SET FUNCTIONS
//      TO PASS ON VARIABLES FROM TELEMAC TO NODE JUNCTIONS WITHIN SWMM
//
//__________________________________________________
//
//      synchronise the SWMM time step to TELEMAC's
//
void set_timesteps(int *s) {
  RouteStep = *s;
  DryStep = *s;
  WetStep = *s;
}
//__________________________________________________
//
//      pass on the inflow value from TELEMAC to SWMM
//
void set_inflow(int *i, float Qtelemac) {
  static bool firstCall = true;  // static variable, use to mark whether it is the first call
  static float lastQtelemac = 0;  // to save the last Qtelemac
  float ori_flow = Node[*i].inflow;

  if (firstCall) {  // if first call
    firstCall = false;
    Node[*i].apiExtInflow = ori_flow + Qtelemac;
    lastQtelemac = Qtelemac;
  } else {  // if not first call
    float interpolation = (Qtelemac - lastQtelemac) / 2;  // calculate the difference between two Qtelemac
    Node[*i].apiExtInflow += interpolation;  // add difference
    lastQtelemac = Qtelemac;
  }
}
//
//~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
//
//      USEFULL FUNCTIONS
//      MATCHUP NAMES BETWEEN SWMM AND TELEMAC TO GET TO THE SWMM ID
//
//__________________________________________________
//
//      return the SWMM ID number for a given ID name
//
int from_name_get_num(char* id){
    int l = 0;
    while (Node[l].ID != NULL) {
        l++;
    }
    int i=0;
    while (i < l) {
        if (strstr(Node[i].ID, id) != NULL) {
            return i;
        }
        i++;
    }
    // TELEMAC should print this : ("No such id %s%s", id, "\n")
    return -1; //-1 if nothing found
}
//
//~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
//
//      OTHER FUNCTIONS THAT MIGHT BECOME HANDY LATER
//
//__________________________________________________
//
//      return the computed inflow at the surfacing junction
/*
float get_inflow(int *i) {
  return Node[*i].inflow;
}*/
//__________________________________________________
//
//      return the inflow at the previous time step
/*
float get_oldinflow(int *i) {
  return Node[*i].oldFlowInflow;
}*/
//__________________________________________________
//
//      return the net inflow at the previous time step
/*
float get_oldnetinflow(int *i) {
  return Node[*i].oldNetInflow;
}*/
//__________________________________________________
//
//      return the outflow
/*
float get_outflow(int *i) {
  return Node[*i].outflow;
}*/
//__________________________________________________
//
//      pass on the newdepth from telemac to swmm
/*
float set_newdepth(int *i,float Htelemac) {
  float Hjunc = Node[*i].fullDepth;
  float newH = Hjunc + Htelemac;
  Node[*i].newDepth = newH;
}*/

