/*******************************************************************************
*                                                                              *
*                      Windowc Library Support for Pascaline                   *
*                                                                              *
* The hand written half of the windowc binding: the event record translation,  *
* the callback layer, and the wrappers whose arguments are marshalled (menus,   *
* string lists, window files). The interface of windowc, terminalw.h, is the   *
* graphics interface less the graphical coordinates, so the support is the     *
* graphics support compiled without them.                                      *
*                                                                              *
*******************************************************************************/

#define WINDOWC
#include "graphics_support.c"
