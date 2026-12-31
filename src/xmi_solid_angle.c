/*
Copyright (C) 2010-2017 Tom Schoonjans and Laszlo Vincze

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

#include "config.h"
#include "xmi_solid_angle.h"
#include "xmi_private.h"
#include <glib.h>

void xmi_solid_angle_calculation(xmi_inputFPtr inputFPtr, xmi_solid_angle **solid_angle, xmi_main_options *xmo) {
	xmi_solid_angle_calculation_f(inputFPtr, solid_angle, xmo);
}

void xmi_free_solid_angle(xmi_solid_angle *solid_angle) {
	if (!solid_angle)
		return;
	g_free(solid_angle->solid_angles);
	g_free(solid_angle->grid_dims_r_vals);
	g_free(solid_angle->grid_dims_theta_vals);
	g_free(solid_angle);
}
