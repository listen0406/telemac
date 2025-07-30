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
//history  S.LAPILONNE (INSA-LYON)
//+        13/07/2025
//+        V9P1
//+    Changing the time step from an integer into a double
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
//      OUTSIDE-SWMM DECLARATIONS
//
//TNode* Node;
//double RouteStep;
//int DryStep;
//int WetStep;
//
//~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
//
//      USEFULL GET FUNCTIONS
//      TO CATCH VARIABLES AT NODE JUNCTIONS FROM SWMM
//
//__________________________________________________
//
double DLLEXPORT get_newdepth(int *index)
//
//  Input:   index = the index of junction node
//  Output:  returns current new depth at that surfacing junction node
//  Purpose: shares the current new depth at a given node from SWMM to TELEMAC
{
  return Node[*index].newDepth;
}
//__________________________________________________
//
double DLLEXPORT get_fulldepth(int *index)
//
//  Input:   index = the index of junction node
//  Output:  returns current full depth at that surfacing junction node
//  Purpose: shares the current full depth at a given node from SWMM to TELEMAC
{
  return Node[*index].fullDepth;
}
//__________________________________________________
//
double DLLEXPORT get_overflow(int *index)
//
//  Input:   index = the index of junction node
//  Output:  returns current overflow value at that surfacing junction node
//  Purpose: shares the current overflow at a given node from SWMM to TELEMAC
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
void DLLEXPORT set_timesteps(double *value)
//
//  Input:   value = the TELEMAC time step in order to synchronise SWMM to it
//  Output:  returns void
//  Purpose: share the TELEMAC time step with SWMM in order to synchronise both
{
//     RouteStep: timestep for routing flow and water quality
//       constituents through the conveyance system
       RouteStep = *value;
//     DryStep: runoff timestep for subcatchments
//       during no-rain & no ponded water periods
//       DryStep = *value;
//     WetStep: runoff timestep for subcatchments
//       during rainfall & ponded water periods
//       WetStep = *value;
}
//__________________________________________________
//
//      pass on the inflow value from TELEMAC to SWMM
//
void DLLEXPORT set_inflow(int *index, double qtelemac)
//
//  Input:   index = the index of junction node
//           qtelemac = discharge from TELEMAC into SWMM
//  Output:  returns void
//  Purpose: exchange the discharge from TELEMAC to SWMM
{
  static bool firstCall = true;   // static variable, used to mark whether it is the first call
  static double lastqtelemac = 0;  // to remember the previous qtelemac from time time step to the next
  double ori_flow = Node[*index].inflow;

  if (firstCall) {        // if first call
    firstCall = false;
    Node[*index].apiExtInflow = ori_flow + qtelemac;
    lastqtelemac = qtelemac;
  } else {                // if not first call
    float interpolation = (qtelemac - lastqtelemac) / 2.;  // calculate the difference between two qtelemac
    Node[*index].apiExtInflow += interpolation;            // add difference
    lastqtelemac = qtelemac;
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
int DLLEXPORT from_name_get_num(char* name)
//
//  Input:   name = name of the junction node
//  Output:  returns the corresponding index of the node named id
//  Purpose: match-up indices between TELEMAC and SWMM for exchanges
{
//    printf("---------------------( from_name_get_num )----\n");
//    printf("name:%s\n",name);
    int l = 0;
//    printf("   - %s\n",Node[l].ID);
    while (Node[l].ID != NULL) {
//        printf("   - %s\n",Node[l].ID);
        l++;
    }
//    printf("length:%i\n",l);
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
