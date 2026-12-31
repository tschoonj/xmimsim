/*
Copyright (C) 2010-2020 Tom Schoonjans and Laszlo Vincze

This program is free software: you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program.  If not, see <http://www.gnu.org/licenses/>.
*/

#ifndef XMI_SOLID_ANGLE_H
#define XMI_SOLID_ANGLE_H

#include "xmi_data_structs.h"

#ifdef __cplusplus
extern "C" {
#endif

typedef struct _xmi_solid_angle xmi_solid_angle;
struct _xmi_solid_angle {
	double *solid_angles;
	long int grid_dims_r_n;
	long int grid_dims_theta_n;
	double *grid_dims_r_vals;
	double *grid_dims_theta_vals;
};

// implemented in Fortran (xmi_solid_angle_f.F90)
void xmi_solid_angle_calculation(xmi_inputFPtr inputFPtr, xmi_solid_angle **solid_angle, xmi_main_options *options);

void xmi_free_solid_angle(xmi_solid_angle *solid_angle);


#ifdef __cplusplus
}
#endif

#endif
