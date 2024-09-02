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
#define EXTERN extern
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
//      initialization of variables
TNode* Node;
double RouteStep;
//int DryStep;
//int WetStep;
//__________________________________________________
//
//      return the current depth at the surfacing junction
//
double DLLEXPORT telemac_get_newdepth(int *index)
//
//  Input:   index = the index of junction node
//  Output:  returns current new depth value at that node
//  Purpose: shares the current new depth value at the node with TELEMAC
{
    return Node[*index].newDepth;
}
//__________________________________________________
//
//
double DLLEXPORT telemac_get_fulldepth(int *index)
//
//  Input:   index = the index of junction node
//  Output:  returns current full depth value at that node
//  Purpose: shares the current full depth value at the node with TELEMAC
{
    return Node[*index].fullDepth;
}
//__________________________________________________
//
double DLLEXPORT telemac_get_overflow(int *index)
//
//  Input:   index = the index of junction node
//  Output:  returns current overflow value at that node
//  Purpose: shares the current overflow value at the node with TELEMAC
{
    return Node[*index].overflow;
}
//
//~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
//
//      USEFULL SET FUNCTIONS
//      TO PASS ON VARIABLES FROM TELEMAC TO NODE JUNCTIONS WITHIN SWMM
//
//__________________________________________________
//
void DLLEXPORT telemac_set_timesteps(double *value)
//
//  Input:   value = the TELEMAC time step in order to synchronise SWMM to it
//  Output:  returns void
//  Purpose: share the TELEMAC time step with SWMM in order to synchronise both
{
//      RouteStep: timestep for routing flow and water quality 
//+     constituents through the conveyance system
    RouteStep = *value;
//      DryStep: runoff timestep for subcatchments 
//+     during no-rain & no ponded water periods
//  DryStep = *value; // integer
//      WetStep: runoff timestep for subcatchments
//+     during rainfall & ponded water periods
//  WetStep = *value; // integer
}
//__________________________________________________
//
void DLLEXPORT telemac_set_inflow(int *index, double *qtelemac)
//
//  Input:   index = the index of junction node
//           qtelemac = discharge from TELEMAC into SWMM
//  Output:  returns void
//  Purpose: exchange the discharge from TELEMAC to SWMM
{
    static bool firstCall = true;
    static float lastqtelemac = 0;
    float ori_flow = Node[*index].inflow;

    if (firstCall) {
        firstCall = false;
        Node[*index].apiExtInflow = ori_flow + *qtelemac;
        lastqtelemac = *qtelemac;
    } else {
        float interpolation = (*qtelemac - lastqtelemac) / 2;
        Node[*index].apiExtInflow += interpolation;
        lastqtelemac = *qtelemac;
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
int DLLEXPORT telemac_from_name_get_num(char *name)
//
//  Input:   name = name of the junction node
//  Output:  returns the corresponding index of the node named id
//  Purpose: match-up indices between TELEMAC and SWMM for exchanges
{
    int l = 0;
    while (Node[l].ID != NULL) {
        l++;
    }
    int i=0;
    while (i < l) {
        if (strstr(Node[i].ID, name) != NULL) {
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

