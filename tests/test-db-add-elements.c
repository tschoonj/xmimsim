#include <config.h>
#include "libxmimsim-test.h"
#include "xmi_msim.h"
#include <glib.h>
#include <glib/gstdio.h>
#include <hdf5.h>
#include <string.h>

/* A data file grown element by element with xmi_db_add_elements must hold
 * the same data as one generated in one go with xmi_db. */

typedef struct {
	hid_t other;
	int ndatasets;
	int ndifferent;
} Compare;

static herr_t compare_dataset(hid_t loc, const char *name, const H5O_info_t *info, void *data) {
	Compare *c = data;

	if (info->type != H5O_TYPE_DATASET)
		return 0;
	c->ndatasets++;

	hid_t a = H5Dopen(loc, name, H5P_DEFAULT);
	hid_t b = H5Dopen(c->other, name, H5P_DEFAULT);
	if (b < 0) {
		g_message("missing dataset %s", name);
		c->ndifferent++;
		H5Dclose(a);
		return 0;
	}
	hid_t type = H5Dget_type(a);
	hsize_t size = H5Dget_storage_size(a);
	if (size != H5Dget_storage_size(b)) {
		g_message("dataset %s differs in size", name);
		c->ndifferent++;
	}
	else {
		hid_t mem_type = H5Tget_native_type(type, H5T_DIR_ASCEND);
		gchar *buf_a = g_malloc(size), *buf_b = g_malloc(size);
		H5Dread(a, mem_type, H5S_ALL, H5S_ALL, H5P_DEFAULT, buf_a);
		H5Dread(b, mem_type, H5S_ALL, H5S_ALL, H5P_DEFAULT, buf_b);
		if (memcmp(buf_a, buf_b, size) != 0) {
			g_message("dataset %s differs", name);
			c->ndifferent++;
		}
		g_free(buf_a);
		g_free(buf_b);
		H5Tclose(mem_type);
	}
	H5Tclose(type);
	H5Dclose(a);
	H5Dclose(b);
	return 0;
}

static int compare_files(const char *reference, const char *other) {
	hid_t ref = H5Fopen(reference, H5F_ACC_RDONLY, H5P_DEFAULT);
	Compare c = {H5Fopen(other, H5F_ACC_RDONLY, H5P_DEFAULT), 0, 0};
	g_assert_cmpint(ref, >=, 0);
	g_assert_cmpint(c.other, >=, 0);
#if H5_VERSION_GE(1, 12, 0)
	H5Ovisit(ref, H5_INDEX_NAME, H5_ITER_INC, compare_dataset, &c, H5O_INFO_BASIC);
#else
	H5Ovisit(ref, H5_INDEX_NAME, H5_ITER_INC, compare_dataset, &c);
#endif
	H5Fclose(ref);
	H5Fclose(c.other);
	g_assert_cmpint(c.ndatasets, >, 0);
	return c.ndifferent;
}

int main(int argc, char *argv[]) {
	int all[] = {8, 26, 29};
	int first[] = {26};
	int second[] = {29, 8, 26}; /* unsorted, with an element already present */
	const char *reference = "xmimsimdata-test-db-reference.h5";
	const char *grown = "xmimsimdata-test-db-grown.h5";

	g_assert_true(test_init());

	g_unlink(reference);
	g_unlink(grown);
	g_assert_cmpint(xmi_db((char *) reference, all, G_N_ELEMENTS(all)), ==, 1);
	g_assert_cmpint(xmi_db_add_elements(grown, first, G_N_ELEMENTS(first)), ==, 1);
	g_assert_cmpint(xmi_db_add_elements(grown, second, G_N_ELEMENTS(second)), ==, 1);
	/* nothing to add: the file stays as it is */
	g_assert_cmpint(xmi_db_add_elements(grown, all, G_N_ELEMENTS(all)), ==, 1);

	g_assert_cmpint(compare_files(reference, grown), ==, 0);
	g_assert_cmpint(compare_files(grown, reference), ==, 0);

	g_unlink(reference);
	g_unlink(grown);
	return 0;
}
