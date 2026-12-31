/*
 * HDF5 files with non-ASCII names, which Windows users have (their user name
 * is in the path of the per-user files, and so is the name of an input file):
 * the library must create and open them under the UTF-8 name that GLib uses,
 * not under a name that was converted through the ANSI code page. Older HDF5
 * releases (before 1.8.22 and 1.10.6) did that, and needed a patch.
 *
 * Whether the file exists under its UTF-8 name is checked with GLib, which
 * converts to UTF-16 itself, so a name that HDF5 got wrong cannot go unnoticed.
 */
#include <config.h>
#include <glib.h>
#include <glib/gstdio.h>
#include <hdf5.h>
#include <string.h>

/* alpha is not in the Western European code page, the Japanese name is in none of the common ones, e-acute is in the former but not as UTF-8 */
static const char *names[] = {
	"hdf5-name-α.h5",
	"hdf5-name-éèü.h5",
	"hdf5-name-日本語.h5",
	"hdf5-name-α-日本-é.h5"
};

static gboolean listed_in_directory(const gchar *name) {
	GDir *dir = g_dir_open(".", 0, NULL);
	g_assert_nonnull(dir);
	const gchar *entry;
	gboolean found = FALSE;
	while ((entry = g_dir_read_name(dir)) != NULL) {
		if (strcmp(entry, name) == 0)
			found = TRUE;
	}
	g_dir_close(dir);
	return found;
}

static void test_name(gconstpointer data) {
	const gchar *name = data;
	g_unlink(name);

	hid_t file_id = H5Fcreate(name, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
	g_assert_cmpint(file_id, >=, 0);
	hid_t space_id = H5Screate(H5S_SCALAR);
	hid_t attr_id = H5Acreate2(file_id, "answer", H5T_NATIVE_INT, space_id, H5P_DEFAULT, H5P_DEFAULT);
	int answer = 42;
	g_assert_cmpint(H5Awrite(attr_id, H5T_NATIVE_INT, &answer), >=, 0);
	H5Aclose(attr_id);
	H5Sclose(space_id);
	g_assert_cmpint(H5Fclose(file_id), >=, 0);

	// the file has the name that was asked for
	g_assert_true(g_file_test(name, G_FILE_TEST_IS_REGULAR));
	g_assert_true(listed_in_directory(name));

	// and the library finds it again under that name
	g_assert_cmpint(H5Fis_hdf5(name), >, 0);
	file_id = H5Fopen(name, H5F_ACC_RDONLY, H5P_DEFAULT);
	g_assert_cmpint(file_id, >=, 0);
	attr_id = H5Aopen(file_id, "answer", H5P_DEFAULT);
	g_assert_cmpint(attr_id, >=, 0);
	int value = 0;
	g_assert_cmpint(H5Aread(attr_id, H5T_NATIVE_INT, &value), >=, 0);
	g_assert_cmpint(value, ==, 42);
	H5Aclose(attr_id);
	g_assert_cmpint(H5Fclose(file_id), >=, 0);

	g_assert_cmpint(g_unlink(name), ==, 0);
	g_assert_false(g_file_test(name, G_FILE_TEST_EXISTS));
}

int main(int argc, char *argv[]) {
	g_test_init(&argc, &argv, NULL);

	for (guint i = 0 ; i < G_N_ELEMENTS(names) ; i++) {
		gchar *path = g_strdup_printf("/hdf5-filenames/%u", i);
		g_test_add_data_func(path, names[i], test_name);
		g_free(path);
	}

	return g_test_run();
}
