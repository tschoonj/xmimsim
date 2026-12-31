#include <config.h>
#include <xraylib.h>
#include <math.h>
#include <glib/gstdio.h>
#include "libxmimsim-test.h"
#include "xmi_msim.h"
#include "xmi_data.h"

/* Fluorescence is unpolarized: its scattering in the sample must not depend
 * on the polarization of the beam. */

static double sum_channels(xmi_output *output, double energy_first, double energy_last) {
	xmi_detector *detector = output->input->detector;
	double *channels = output->channels_unconv[output->input->general->n_interactions_trajectory];
	int i;
	double sum = 0.0;

	for (i = (int) ((energy_first - detector->zero)/detector->gain) ; i <= (int) ((energy_last - detector->zero)/detector->gain) ; i++)
		sum += channels[i];

	return sum;
}

/* intensity between the K-alpha lines of Se and the maximum energy loss of two
 * Compton interactions, as a fraction of the K-alpha lines */
static double get_scattered_fraction(struct compoundData *cd, char *data_file, double horizontal_intensity, double vertical_intensity) {
	xmi_input *input = xmi_input_init_empty();

	input->general->n_photons_line = 100000;
	input->general->n_interactions_trajectory = 2;

	xmi_layer *layer = compoundData2xmi_layer(cd);
	layer->thickness = 0.1;
	layer->density = 1.0;
	input->composition->n_layers = 1;
	input->composition->layers = layer;
	input->composition->reference_layer = 1;

	/* the scattered beam and the K-beta lines stay above the K-alpha lines */
	input->excitation->discrete[0].energy = 14.0;
	input->excitation->discrete[0].horizontal_intensity = horizontal_intensity;
	input->excitation->discrete[0].vertical_intensity = vertical_intensity;

	xmi_output *output = run_main_input(input, data_file);
	double lines = sum_channels(output, 11.16, 11.24);
	double scattered = sum_channels(output, 10.70, 11.14);

	g_assert(lines > 0.0);

	xmi_output_free(output);
	xmi_input_free(input);

	return scattered/lines;
}

int main(int argc, char **argv) {
	struct compoundData *cd = CompoundParser("SeH100O50", NULL);
	g_assert(cd != NULL);

	/* a name of its own: tests can run in parallel */
	char data_file[] = "xmimsimdata-test-polarization.h5";
	g_assert(xmi_db(data_file, cd->Elements, cd->nElements));

	double horizontal = get_scattered_fraction(cd, data_file, 1E12, 0.0);
	double vertical = get_scattered_fraction(cd, data_file, 0.0, 1E12);

	g_unlink(data_file);
	FreeCompoundData(cd);

	fprintf(stdout, "horizontal: %g vertical: %g\n", horizontal, vertical);

	g_assert(horizontal > 0.0);
	g_assert(fabs(horizontal - vertical)/vertical < 0.03);

	return 0;
}
