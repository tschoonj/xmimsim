/*
Copyright (C) 2010-2018 Tom Schoonjans and Laszlo Vincze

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


#ifndef XMI_PRIVATE_H
#define XMI_PRIVATE_H

#include <config.h>
#include <glib.h>
#include <stdint.h>
#ifndef __GI_SCANNER__
#ifdef HAVE_JSONGLIB
#include <libsoup/soup.h>
#endif
#endif
#include "xmi_solid_angle.h"
#include <libxml/parser.h>

/* Options for reading XMI-MSIM files. Since libxml2 2.14 the parser only
 * decompresses input when asked to, and XMSA archives are gzip-compressed.
 * The DTD comes from the local XML catalog: files must never make the parser
 * fetch anything from the network. */
#ifndef __GI_SCANNER__
#if LIBXML_VERSION >= 21400
#define XMI_XML_PARSE_OPTIONS (XML_PARSE_DTDVALID | XML_PARSE_NOBLANKS | XML_PARSE_DTDATTR | XML_PARSE_NONET | XML_PARSE_UNZIP)
#else
#define XMI_XML_PARSE_OPTIONS (XML_PARSE_DTDVALID | XML_PARSE_NOBLANKS | XML_PARSE_DTDATTR | XML_PARSE_NONET)
#endif
#endif

#ifdef __cplusplus
extern "C" {
#endif

typedef struct _xmi_history_element_line xmi_history_element_line;
/**
 * xmi_history_element_line:
 * @energy: line energy, expressed in keV.
 * @total_counts: total number of counts for this line, for all interactions.
 * @interactions: (element-type double): array containing counts per interaction for this line.
 */
struct _xmi_history_element_line {
	//char *line_type;
	double energy;
	double total_counts;
	//int n_interactions;
	//xmi_counts *interactions;
	GArray *interactions;
	gint ref_count;
};

typedef struct _xmi_history_element xmi_history_element;
/**
 * xmi_history_element:
 * @total_counts: total number of counts for this element, for all lines, for all interactions.
 * @lines: (element-type utf8 XmiMsim.HistoryElementLine): hash containing line specific information.
 */
struct _xmi_history_element {
	//int atomic_number;
	double total_counts;
	//int n_lines;
	GHashTable *lines;
	gint ref_count;
};

void xmi_history_element_line_free(xmi_history_element_line *line);
void xmi_history_element_free(xmi_history_element *element);

#ifndef __GI_SCANNER__

extern int64_t XMI_H5T_NATIVE_DOUBLE;
extern int64_t XMI_H5T_NATIVE_INT;

#endif

#if defined(HAVE_OPENCL_CL_H) || defined(HAVE_CL_CL_H)
int xmi_solid_angle_calculation_cl(xmi_inputFPtr inputFPtr, xmi_solid_angle **solid_angle, char *input_string, xmi_main_options *xmo);
#endif

#if defined(HAVE_METAL)
int xmi_solid_angle_calculation_metal(xmi_inputFPtr inputFPtr, xmi_solid_angle **solid_angle, char *input_string, xmi_main_options *xmo);
#endif

int xmi_solid_angle_calculation_f(xmi_inputFPtr inputFPtr, xmi_solid_angle **solid_angle, char *input_string, xmi_main_options *xmo);

#ifndef __GI_SCANNER__
// solid angle of the detector disk (radius a, optional conical collimator with aperture radius c < a at height H) at distance r and elevation theta from its centre
double xmi_solid_angle_exact(double a, double c, double H, int collimator_present, double r, double theta);
#endif

#ifndef __GI_SCANNER__
#ifdef HAVE_JSONGLIB
SoupSession* xmi_soup_session_new(const gchar *user_agent);
#endif
#endif

#ifdef __cplusplus
}
#endif

#endif
