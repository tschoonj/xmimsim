#include <config.h>
#include "libxmimsim-test.h"
#include "xmi_msim.h"
#include "xmi_private.h"
#include <math.h>
#include <stdio.h>

// solid angle of a disk of radius a, seen from a point on its axis at distance z:
// 2 pi (1 - z / sqrt(z^2 + a^2)), rearranged to avoid cancellation when z >> a
static double on_axis(double a, double z) {
	double d = sqrt(z * z + a * a);
	return 2.0 * M_PI * a * a / (d * (d + z));
}

static void check(double value, double expected, double tolerance) {
	fprintf(stdout, "%.16g vs %.16g\n", value, expected);
	if (expected == 0.0)
		g_assert(value == 0.0);
	else
		g_assert_cmpfloat(fabs(value / expected - 1.0), <, tolerance);
}

int main(int argc, char *argv[]) {
	const double a = sqrt(0.5 / M_PI), c = 0.1, H = 1.0;
	int i;

	// bare detector on axis, from very close to very far
	for (i = -6 ; i <= 3 ; i++) {
		double z = pow(10.0, i);
		check(xmi_solid_angle_exact(a, 0.0, 0.0, 0, z, M_PI / 2.0), on_axis(a, z), 1E-12);
	}

	// bare detector off axis: closed form with elliptic integrals (Paxton 1959)
	const double bare[][4] = {
		// a, r, theta (degrees), solid angle
		{0.30901936161855165, 0.5, 20.0, 0.5918856264621033},
		{0.30901936161855165, 2.0, 45.0, 0.05326029351547623},
		{0.3989422804014327, 0.4, 3.0, 2.8294022312529536},
	};
	for (i = 0 ; i < (int) G_N_ELEMENTS(bare) ; i++)
		check(xmi_solid_angle_exact(bare[i][0], 0.0, 0.0, 0, bare[i][1], bare[i][2] * M_PI / 180.0), bare[i][3], 1E-12);

	// collimator, on axis: inside it the detector is seen, above it the aperture or the detector, whichever is smaller
	check(xmi_solid_angle_exact(a, c, H, 1, 0.5, M_PI / 2.0), on_axis(a, 0.5), 1E-12);
	check(xmi_solid_angle_exact(a, c, H, 1, 2.1, M_PI / 2.0), on_axis(c, 2.1 - H), 1E-12);
	check(xmi_solid_angle_exact(a, c, H, 1, 1.05, M_PI / 2.0), on_axis(a, 1.05), 1E-12);

	// collimator, off axis: area integral over the visible part of the detector
	const double collimated[][6] = {
		// a, c, H, r, theta (degrees), solid angle
		{0.3989422804014327, 0.1, 1.0, 2.1, 80.0, 0.015165624127528636},
		{0.3989422804014327, 0.1, 1.0, 1.5, 85.0, 0.08185983444706788},
		{0.3989422804014327, 0.1, 1.0, 1.2, 89.0, 0.3208259073767466},
		{0.3989422804014327, 0.1, 1.0, 0.9, 85.0, 0.5381215137699402},
		{0.3989422804014327, 0.1, 1.0, 3.0, 75.0, 0.0029649298105812218},
		{0.30901936161855165, 0.1, 1.0, 1.05, 84.0, 0.05867006897793809},
		// below the aperture and outside the collimator: blocked by its wall
		{0.3989422804014327, 0.1, 1.0, 0.8, 60.0, 0.0},
		// above the aperture, but the detector is not visible through it
		{0.3989422804014327, 0.1, 1.0, 2.1, 60.0, 0.0},
	};
	for (i = 0 ; i < (int) G_N_ELEMENTS(collimated) ; i++)
		check(xmi_solid_angle_exact(collimated[i][0], collimated[i][1], collimated[i][2], 1, collimated[i][3], collimated[i][4] * M_PI / 180.0), collimated[i][5], 1E-10);

	// a grid filled for an input file holds the kernel's values at its nodes
	xmi_input *input = xmi_input_init_empty();
	int Z[] = {26};
	double weight[] = {1.0};
	input->composition->n_layers = 1;
	input->composition->layers = xmi_layer_new(1, Z, weight, 7.874, 0.01);
	input->composition->reference_layer = 1;
	input->geometry->area_detector = 0.5;
	input->geometry->collimator_height = H;
	input->geometry->collimator_diameter = 2.0 * c;
	xmi_inputFPtr inputFPtr;
	xmi_input_C2F(input, &inputFPtr);
	g_assert(xmi_init_input(&inputFPtr) == 1);

	xmi_main_options *options = xmi_main_options_new();
	options->omp_num_threads = xmi_omp_get_max_threads();
	xmi_solid_angle *solid_angle = NULL;
	xmi_solid_angle_calculation(inputFPtr, &solid_angle, NULL, options);
	g_assert(solid_angle != NULL);
	g_assert_cmpint(solid_angle->grid_dims_r_n, ==, 1024);
	g_assert_cmpint(solid_angle->grid_dims_theta_n, ==, 1024);

	long int nr = solid_angle->grid_dims_r_n, nt = solid_angle->grid_dims_theta_n;
	long int ir, it;
	for (it = 0 ; it < nt ; it += 73) {
		for (ir = 0 ; ir < nr ; ir += 61) {
			double expected = xmi_solid_angle_exact(a, c, H, 1, solid_angle->grid_dims_r_vals[ir], solid_angle->grid_dims_theta_vals[it]);
			g_assert_cmpfloat(fabs(solid_angle->solid_angles[it * nr + ir] - expected), <=, 1E-13 * expected);
		}
	}
	// last theta node is on the detector axis
	g_assert_cmpfloat(fabs(solid_angle->grid_dims_theta_vals[nt - 1] - M_PI / 2.0), <, 1E-15);
	for (ir = 0 ; ir < nr ; ir++)
		g_assert(solid_angle->solid_angles[(nt - 1) * nr + ir] >= 0.0 && solid_angle->solid_angles[(nt - 1) * nr + ir] < 2.0 * M_PI);

	xmi_free_solid_angle(solid_angle);
	// not xmi_free_input_F: it expects the HDF5 data to have been loaded
	xmi_input_free(input);
	xmi_main_options_free(options);

	return 0;
}
