/*
 * Regression tests for files and arguments that used to crash the library or
 * silently corrupt data: out-of-range values in XMSO and XMSA files, text with
 * markup characters in XMSI and XMSO files, DTDs that point to the network and
 * inconsistent arguments for xmi_composition_new() and
 * xmi_layer2compoundData().
 */
#include <config.h>
#include "libxmimsim-test.h"
#include "xmi_msim.h"
#include "xmi_aux.h"
#include "xmi_private.h"
#include <glib.h>
#include <gio/gio.h>
#include <string.h>
#include <unistd.h>

#define BAD_XMSO "test-bad.xmso"
#define BAD_XMSA "test-bad.xmsa"
#define BAD_XMSI "test-bad.xmsi"

static void assert_xmso_rejected(const char *file) {
	GError *error = NULL;
	xmi_output *output = xmi_output_read_from_xml_file(file, &error);
	g_assert_null(output);
	g_assert_true(g_error_matches(error, XMI_MSIM_ERROR, XMI_MSIM_ERROR_XML));
	g_clear_error(&error);
}

static void test_xmso_interaction_number_out_of_range(void) {
	const char *values[] = {"100000", "-1", "5", "2147483647", "-2147483648"};
	const char *spectra[] = {"spectrum_conv", "spectrum_unconv"};
	unsigned int i, j;

	g_assert_true(test_download_file(TEST_XMSO_URL) == 1);

	for (i = 0 ; i < G_N_ELEMENTS(spectra) ; i++) {
		for (j = 0 ; j < G_N_ELEMENTS(values) ; j++) {
			// test.xmso is a 4-interaction simulation: valid numbers are 0 to 4
			gchar *xpath = g_strdup_printf("/xmimsim-results/%s/channel[1]/counts[1]/@interaction_number", spectra[i]);
			g_assert_true(replace_xml_tag(TEST_XMSO, BAD_XMSO, xpath, values[j]) == 1);
			g_free(xpath);
			assert_xmso_rejected(BAD_XMSO);
		}
	}
	unlink(BAD_XMSO);
}

static void test_xmso_missing_channel(void) {
	const char *spectra[] = {"spectrum_conv", "spectrum_unconv"};
	unsigned int i;

	g_assert_true(test_download_file(TEST_XMSO_URL) == 1);

	// the detector has more channels than the spectrum
	for (i = 0 ; i < G_N_ELEMENTS(spectra) ; i++) {
		gchar *xpath = g_strdup_printf("/xmimsim-results/%s/channel[last()]", spectra[i]);
		g_assert_true(remove_xml_tags(TEST_XMSO, BAD_XMSO, xpath) == 1);
		g_free(xpath);
		assert_xmso_rejected(BAD_XMSO);
	}
	unlink(BAD_XMSO);
}

static void test_xmso_valid_interaction_numbers(void) {
	g_assert_true(test_download_file(TEST_XMSO_URL) == 1);

	// the check must not reject what the writer produces
	xmi_output *output = xmi_output_read_from_xml_file(TEST_XMSO, NULL);
	g_assert_nonnull(output);
	g_assert_true(xmi_output_write_to_xml_file(output, BAD_XMSO, NULL));
	xmi_output *copy = xmi_output_read_from_xml_file(BAD_XMSO, NULL);
	g_assert_nonnull(copy);
	g_assert_true(xmi_output_equals(output, copy));
	xmi_output_free(copy);
	xmi_output_free(output);
	unlink(BAD_XMSO);
}

static void assert_xmsa_rejected(const char *file) {
	GError *error = NULL;
	xmi_archive *archive = xmi_archive_read_from_xml_file(file, &error);
	g_assert_null(archive);
	g_assert_true(g_error_matches(error, XMI_MSIM_ERROR, XMI_MSIM_ERROR_XML));
	g_clear_error(&error);
}

static void test_xmsa_bad_steps(void) {
	// all 1D_new archives have step1 .. stepN attributes on each result
	const char *values[] = {"99999", "-1", "2147483647"};
	unsigned int i;

	g_assert_true(test_download_file(TEST_XMSA_URL_1_NEW) == 1);

	for (i = 0 ; i < G_N_ELEMENTS(values) ; i++) {
		g_assert_true(replace_xml_tag(TEST_XMSA_1_NEW, BAD_XMSA, "/xmimsim-archive/xmimsim-results[1]/@step1", values[i]) == 1);
		assert_xmsa_rejected(BAD_XMSA);
	}

	// two results for the same step: the last one would have been leaked and
	// another step left empty
	g_assert_true(replace_xml_tag(TEST_XMSA_1_NEW, BAD_XMSA, "/xmimsim-archive/xmimsim-results[2]/@step1", "0") == 1);
	assert_xmsa_rejected(BAD_XMSA);
	unlink(BAD_XMSA);
}

static void test_xmsa_bad_nsteps(void) {
	// negative and absurdly large step counts must not be turned into
	// allocations
	const char *values[] = {"-5", "2000000000", "4294967295"};
	unsigned int i;

	g_assert_true(test_download_file(TEST_XMSA_URL_1_NEW) == 1);

	for (i = 0 ; i < G_N_ELEMENTS(values) ; i++) {
		g_assert_true(replace_xml_tag(TEST_XMSA_1_NEW, BAD_XMSA, "/xmimsim-archive/nsteps1", values[i]) == 1);
		assert_xmsa_rejected(BAD_XMSA);
	}
	unlink(BAD_XMSA);
}

// text that is not valid as an XML entity reference or contains markup
static const char *special_texts[] = {
	"Fe & Cu",
	"a&b.xmso",
	"1 < 2 > 0 \"quoted\" 'single'",
	"&amp; is not an entity here, &unknown; neither, and neither is &#65;",
	"trailing &",
};

static void test_xmsi_text_round_trip(void) {
	unsigned int i;

	g_assert_true(test_download_file(TEST_XMSI_URL) == 1);

	for (i = 0 ; i < G_N_ELEMENTS(special_texts) ; i++) {
		xmi_input *input = xmi_input_read_from_xml_file(TEST_XMSI, NULL);
		g_assert_nonnull(input);

		g_free(input->general->comments);
		input->general->comments = g_strdup(special_texts[i]);
		g_free(input->general->outputfile);
		input->general->outputfile = g_strdup(special_texts[i]);

		// through a file
		GError *error = NULL;
		g_assert_true(xmi_input_write_to_xml_file(input, BAD_XMSI, &error));
		g_assert_no_error(error);
		xmi_input *copy = xmi_input_read_from_xml_file(BAD_XMSI, &error);
		g_assert_no_error(error);
		g_assert_nonnull(copy);
		g_assert_cmpstr(copy->general->comments, ==, special_texts[i]);
		g_assert_cmpstr(copy->general->outputfile, ==, special_texts[i]);
		xmi_input_free(copy);
		unlink(BAD_XMSI);

		// and through a string
		char *xml = NULL;
		g_assert_true(xmi_input_write_to_xml_string(input, &xml, &error));
		g_assert_no_error(error);
		copy = xmi_input_read_from_xml_string(xml, &error);
		g_assert_no_error(error);
		g_assert_nonnull(copy);
		g_assert_cmpstr(copy->general->comments, ==, special_texts[i]);
		g_assert_cmpstr(copy->general->outputfile, ==, special_texts[i]);
		xmi_input_free(copy);
		g_free(xml);

		xmi_input_free(input);
	}
}

static void test_xmso_text_round_trip(void) {
	unsigned int i;

	g_assert_true(test_download_file(TEST_XMSO_URL) == 1);

	for (i = 0 ; i < G_N_ELEMENTS(special_texts) ; i++) {
		xmi_output *output = xmi_output_read_from_xml_file(TEST_XMSO, NULL);
		g_assert_nonnull(output);

		g_free(output->inputfile);
		output->inputfile = g_strdup(special_texts[i]);
		g_free(output->input->general->comments);
		output->input->general->comments = g_strdup(special_texts[i]);

		GError *error = NULL;
		g_assert_true(xmi_output_write_to_xml_file(output, BAD_XMSO, &error));
		g_assert_no_error(error);
		xmi_output *copy = xmi_output_read_from_xml_file(BAD_XMSO, &error);
		g_assert_no_error(error);
		g_assert_nonnull(copy);
		g_assert_cmpstr(copy->inputfile, ==, special_texts[i]);
		g_assert_cmpstr(copy->input->general->comments, ==, special_texts[i]);
		xmi_output_free(copy);
		xmi_output_free(output);
		unlink(BAD_XMSO);
	}
}

static void test_xmsa_xpath_round_trip(void) {
	// the XPath expressions of an archive are free text too
	g_assert_true(test_download_file(TEST_XMSA_URL_1_NEW) == 1);

	xmi_archive *archive = xmi_archive_read_from_xml_file(TEST_XMSA_1_NEW, NULL);
	g_assert_nonnull(archive);

	xmi_batch_single_data *data = g_ptr_array_index(archive->single_data, 0);
	gchar *xpath = g_strdup(data->xpath);
	g_free(data->xpath);
	data->xpath = g_strdup("/xmimsim-input/general[outputfile='a&b' and n_photons_line > 1]");

	GError *error = NULL;
	g_assert_true(xmi_archive_write_to_xml_file(archive, BAD_XMSA, &error));
	g_assert_no_error(error);
	xmi_archive *copy = xmi_archive_read_from_xml_file(BAD_XMSA, &error);
	g_assert_no_error(error);
	g_assert_nonnull(copy);
	data = g_ptr_array_index(copy->single_data, 0);
	g_assert_cmpstr(data->xpath, ==, "/xmimsim-input/general[outputfile='a&b' and n_photons_line > 1]");

	xmi_archive_unref(copy);
	xmi_archive_unref(archive);
	g_free(xpath);
	unlink(BAD_XMSA);
}

/* A DTD that lives on the network must never be fetched: the files come from
 * anywhere. The "server" only has to notice that somebody connected. It runs
 * in its own thread because the parser blocks the main thread. */
typedef struct {
	GSocket *listener;
	GCancellable *cancellable;
	gint connected;
} FakeServer;

static gpointer fake_server_thread(gpointer data) {
	FakeServer *server = data;

	GSocket *client = g_socket_accept(server->listener, server->cancellable, NULL);
	if (client != NULL) {
		g_atomic_int_set(&server->connected, 1);
		// close right away: the client has nothing to wait for
		g_socket_close(client, NULL);
		g_object_unref(client);
	}
	return NULL;
}

static void test_no_network_access(void) {
	GError *error = NULL;
	FakeServer server = {NULL, g_cancellable_new(), 0};

	g_assert_true(test_download_file(TEST_XMSI_URL) == 1);

	server.listener = g_socket_new(G_SOCKET_FAMILY_IPV4, G_SOCKET_TYPE_STREAM, G_SOCKET_PROTOCOL_DEFAULT, &error);
	g_assert_no_error(error);
	GInetAddress *loopback = g_inet_address_new_loopback(G_SOCKET_FAMILY_IPV4);
	GSocketAddress *address = g_inet_socket_address_new(loopback, 0);
	g_assert_true(g_socket_bind(server.listener, address, FALSE, &error));
	g_assert_no_error(error);
	g_assert_true(g_socket_listen(server.listener, &error));
	g_assert_no_error(error);
	GSocketAddress *local_address = g_socket_get_local_address(server.listener, &error);
	g_assert_no_error(error);
	guint16 port = g_inet_socket_address_get_port(G_INET_SOCKET_ADDRESS(local_address));
	g_assert_cmpuint(port, >, 0);
	g_object_unref(local_address);
	g_object_unref(address);
	g_object_unref(loopback);

	GThread *thread = g_thread_new("fake-server", fake_server_thread, &server);

	gchar *contents = NULL;
	g_assert_true(g_file_get_contents(TEST_XMSI, &contents, NULL, NULL));
	gchar *url = g_strdup_printf("http://127.0.0.1:%u/evil.dtd", port);
	gchar **parts = g_strsplit(contents, "http://www.xmi.UGent.be/xml/xmimsim-1.0.dtd", 2);
	g_assert_cmpuint(g_strv_length(parts), ==, 2);
	gchar *evil = g_strjoin(url, parts[0], parts[1], NULL);
	g_assert_true(g_file_set_contents(BAD_XMSI, evil, -1, NULL));
	g_free(evil);
	g_strfreev(parts);
	g_free(url);
	g_free(contents);

	g_assert_null(xmi_input_read_from_xml_file(BAD_XMSI, &error));
	g_assert_true(g_error_matches(error, XMI_MSIM_ERROR, XMI_MSIM_ERROR_XML));
	g_clear_error(&error);

	// a parser that had connected would not have returned before the server closed the connection
	g_cancellable_cancel(server.cancellable);
	g_thread_join(thread);
	g_assert_cmpint(g_atomic_int_get(&server.connected), ==, 0);

	g_socket_close(server.listener, NULL);
	g_object_unref(server.listener);
	g_object_unref(server.cancellable);
	unlink(BAD_XMSI);
}

static void test_composition_new_inconsistent(void) {
	// n_layers without layers used to be dereferenced after the warning
	g_test_expect_message("XmiMsim", G_LOG_LEVEL_WARNING, "*inconsistency*");
	g_assert_null(xmi_composition_new(2, NULL, 1));
	g_test_assert_expected_messages();

	g_test_expect_message("XmiMsim", G_LOG_LEVEL_WARNING, "*reference_layer*");
	g_assert_null(xmi_composition_new(2, NULL, 0));
	g_test_assert_expected_messages();

	xmi_composition *composition = xmi_composition_new(0, NULL, 0);
	g_assert_nonnull(composition);
	g_assert_cmpint(composition->n_layers, ==, 0);
	xmi_composition_free(composition);
}

static void test_layer2compoundData(void) {
	int Z[] = {26, 28, 29};
	double weight[] = {0.5, 0.3, 0.2};
	xmi_layer layer = {G_N_ELEMENTS(Z), Z, weight, 7.8, 0.1};
	int i;

	struct compoundData *cd = xmi_layer2compoundData(&layer);
	g_assert_nonnull(cd);
	g_assert_cmpint(cd->nElements, ==, G_N_ELEMENTS(Z));
	// nAtoms is an array of doubles with an entry per element
	for (i = 0 ; i < cd->nElements ; i++) {
		g_assert_cmpint(cd->Elements[i], ==, Z[i]);
		g_assert_cmpfloat(cd->massFractions[i], ==, weight[i]);
		g_assert_cmpfloat(cd->nAtoms[i], ==, 0.0);
	}
	g_free(cd->Elements);
	g_free(cd->massFractions);
	g_free(cd->nAtoms);
	g_free(cd);

	cd = xmi_layer2compoundData(NULL);
	g_assert_nonnull(cd);
	g_assert_cmpint(cd->nElements, ==, 0);
	// the other members must not be left uninitialised
	g_assert_null(cd->Elements);
	g_assert_null(cd->massFractions);
	g_assert_null(cd->nAtoms);
	g_free(cd);
}

int main(int argc, char *argv[]) {
	g_test_init(&argc, &argv, NULL);

	g_assert_true(test_init() == 1);

	g_test_add_func("/malformed/xmso/interaction-number-out-of-range", test_xmso_interaction_number_out_of_range);
	g_test_add_func("/malformed/xmso/missing-channel", test_xmso_missing_channel);
	g_test_add_func("/malformed/xmso/valid-interaction-numbers", test_xmso_valid_interaction_numbers);
	g_test_add_func("/malformed/xmsa/bad-steps", test_xmsa_bad_steps);
	g_test_add_func("/malformed/xmsa/bad-nsteps", test_xmsa_bad_nsteps);
	g_test_add_func("/text/xmsi/round-trip", test_xmsi_text_round_trip);
	g_test_add_func("/text/xmso/round-trip", test_xmso_text_round_trip);
	g_test_add_func("/text/xmsa/xpath-round-trip", test_xmsa_xpath_round_trip);
	g_test_add_func("/malformed/no-network-access", test_no_network_access);
	g_test_add_func("/malformed/composition-new", test_composition_new_inconsistent);
	g_test_add_func("/malformed/layer2compoundData", test_layer2compoundData);

	return g_test_run();
}
