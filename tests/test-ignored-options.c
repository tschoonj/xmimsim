/*
 * Options that are accepted and ignored, so that command lines written for
 * earlier versions keep working: --enable-gpu and --disable-gpu (the GPU is not
 * used any more) and, for xmimsim, --with-solid-angles-data (the solid angle
 * grid is computed in memory).
 */
#include <config.h>
#include <glib.h>
#include <string.h>

static void test_option(gconstpointer data) {
	const gchar *const *spec = data; // {environment variable with the program, option}
	const gchar *exec = g_getenv(spec[0]);
	g_assert_nonnull(exec);

	gchar *argv[] = {(gchar *) exec, (gchar *) spec[1], (gchar *) "--version", NULL};
	gchar *standard_output = NULL, *standard_error = NULL;
	gint status = -1;
	GError *error = NULL;

	g_assert_true(g_spawn_sync(NULL, argv, NULL, G_SPAWN_DEFAULT, NULL, NULL, &standard_output, &standard_error, &status, &error));
	g_assert_no_error(error);
	g_assert_true(g_spawn_check_wait_status(status, &error));
	g_assert_no_error(error);
	g_assert_null(strstr(standard_error, "Unknown option"));
	g_assert_nonnull(strstr(standard_output, "XMI-MSIM"));

	g_free(standard_output);
	g_free(standard_error);
}

static const gchar *const cases[][2] = {
	{"XMIMSIM_EXEC", "--enable-gpu"},
	{"XMIMSIM_EXEC", "--disable-gpu"},
	{"XMIMSIM_EXEC", "--with-solid-angles-data=ignored.h5"},
	{"XMIMSIM_PYMCA_EXEC", "--enable-gpu"},
	{"XMIMSIM_PYMCA_EXEC", "--disable-gpu"},
};

int main(int argc, char *argv[]) {
	g_test_init(&argc, &argv, NULL);

	for (guint i = 0 ; i < G_N_ELEMENTS(cases) ; i++) {
		gchar *path = g_strdup_printf("/ignored-options/%s/%s", cases[i][0], cases[i][1]);
		g_test_add_data_func(path, cases[i], test_option);
		g_free(path);
	}

	return g_test_run();
}
