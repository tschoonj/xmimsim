/*
 * The life cycle of jobs and batches: what happens to a job that is killed,
 * whether all its output arrives before it is declared finished, and how a
 * batch starts, ends and stops its jobs. The jobs run the helper
 * xmimsim-test-helper instead of xmimsim, so nothing has to be simulated.
 */
#include <config.h>
#include "libxmimsim-test.h"
#include "xmi_msim.h"
#include "xmi_batch.h"
#include "xmi_job.h"
#include <glib.h>
#include <string.h>

#define TIMEOUT_SECONDS 30

typedef gboolean (*DoneFunc)(gpointer data);

/* iterate the default main context until done() returns TRUE; FALSE on timeout */
static gboolean run_until(DoneFunc done, gpointer data) {
	gint64 end = g_get_monotonic_time() + TIMEOUT_SECONDS * G_USEC_PER_SEC;

	while (!done(data)) {
		if (g_get_monotonic_time() > end)
			return FALSE;
		if (!g_main_context_iteration(NULL, FALSE))
			g_usleep(1000);
	}
	return TRUE;
}

static const gchar *helper(void) {
	const gchar *rv = g_getenv("XMIMSIM_TEST_HELPER");
	g_assert_nonnull(rv);
	return rv;
}

static XmiMsimJob* new_job(const gchar *option1, const gchar *option2) {
	gchar *extra_options[3] = {(gchar *) option1, (gchar *) option2, NULL};
	xmi_main_options *options = xmi_main_options_new();

	g_assert_true(test_download_file(TEST_XMSI_URL) == 1);
	XmiMsimJob *job = xmi_msim_job_new(helper(), TEST_XMSI, options, NULL, NULL, NULL, extra_options);
	g_assert_nonnull(job);
	xmi_main_options_free(options);
	return job;
}

typedef struct {
	guint stdout_lines;
	guint stderr_lines;
	guint finished_events;
	gboolean successful;
	/* what had been seen when the finished event arrived */
	guint stdout_lines_at_finish;
	guint stderr_lines_at_finish;
} JobData;

static void job_stdout_cb(XmiMsimJob *job, const gchar *line, JobData *data) {
	data->stdout_lines++;
}

static void job_stderr_cb(XmiMsimJob *job, const gchar *line, JobData *data) {
	data->stderr_lines++;
}

static void job_finished_cb(XmiMsimJob *job, gboolean successful, const gchar *message, JobData *data) {
	data->finished_events++;
	data->successful = successful;
	data->stdout_lines_at_finish = data->stdout_lines;
	data->stderr_lines_at_finish = data->stderr_lines;
}

static void connect_job(XmiMsimJob *job, JobData *data) {
	xmi_msim_job_send_all_stdout_events(job, TRUE);
	g_signal_connect(job, "stdout-event", G_CALLBACK(job_stdout_cb), data);
	g_signal_connect(job, "stderr-event", G_CALLBACK(job_stderr_cb), data);
	g_signal_connect(job, "finished-event", G_CALLBACK(job_finished_cb), data);
}

static gboolean job_has_finished(gpointer job) {
	return xmi_msim_job_has_finished(job);
}

static void test_job_kill_frees_the_slot(void) {
	GError *error = NULL;
	JobData data1 = {0, }, data2 = {0, };

	XmiMsimJob *job1 = new_job("--sleep=60", NULL);
	connect_job(job1, &data1);
	g_assert_true(xmi_msim_job_start(job1, &error));
	g_assert_no_error(error);
	g_assert_true(xmi_msim_job_is_running(job1));

	g_assert_true(xmi_msim_job_kill(job1, &error));
	g_assert_no_error(error);
	// a kill is quiet, but the process is reaped and the job ends
	g_assert_true(run_until(job_has_finished, job1));
	g_assert_false(xmi_msim_job_is_running(job1));
	g_assert_false(xmi_msim_job_was_successful(job1));
	g_assert_cmpuint(data1.finished_events, ==, 0);

	// so the next one can start: there is no job left that is "running"
	XmiMsimJob *job2 = new_job("--sleep=60", NULL);
	connect_job(job2, &data2);
	g_assert_true(xmi_msim_job_start(job2, &error));
	g_assert_no_error(error);
	g_assert_true(xmi_msim_job_stop(job2, &error));
	g_assert_no_error(error);
	g_assert_true(run_until(job_has_finished, job2));
	g_assert_cmpuint(data2.finished_events, ==, 1);
	g_assert_false(data2.successful);

	g_object_unref(job1);
	g_object_unref(job2);
}

static void test_job_kill_all(void) {
	GError *error = NULL;
	JobData data = {0, };

	XmiMsimJob *job = new_job("--sleep=60", NULL);
	connect_job(job, &data);
	g_assert_true(xmi_msim_job_start(job, &error));
	g_assert_no_error(error);

	xmi_msim_job_kill_all();
	g_assert_true(run_until(job_has_finished, job));
	g_assert_cmpuint(data.finished_events, ==, 0);

	XmiMsimJob *job2 = new_job("--lines=1", NULL);
	JobData data2 = {0, };
	connect_job(job2, &data2);
	g_assert_true(xmi_msim_job_start(job2, &error));
	g_assert_no_error(error);
	g_assert_true(run_until(job_has_finished, job2));
	g_assert_cmpuint(data2.finished_events, ==, 1);
	g_assert_true(data2.successful);

	g_object_unref(job);
	g_object_unref(job2);
}

static void test_job_output_arrives_before_finished(void) {
	int i;

	for (i = 0 ; i < 10 ; i++) {
		GError *error = NULL;
		JobData data = {0, };

		XmiMsimJob *job = new_job("--lines=5000", "--errlines=5000");
		connect_job(job, &data);
		g_assert_true(xmi_msim_job_start(job, &error));
		g_assert_no_error(error);
		g_assert_true(run_until(job_has_finished, job));

		g_assert_cmpuint(data.finished_events, ==, 1);
		g_assert_true(data.successful);
		// the finished event is the last one
		g_assert_cmpuint(data.stdout_lines_at_finish, ==, 5000);
		g_assert_cmpuint(data.stderr_lines_at_finish, ==, 5000);
		g_assert_cmpuint(data.stdout_lines, ==, 5000);
		g_assert_cmpuint(data.stderr_lines, ==, 5000);
		g_object_unref(job);
	}
}

static void test_job_exit_code(void) {
	GError *error = NULL;
	JobData data = {0, };

	XmiMsimJob *job = new_job("--exit=3", NULL);
	connect_job(job, &data);
	g_assert_true(xmi_msim_job_start(job, &error));
	g_assert_no_error(error);
	g_assert_true(run_until(job_has_finished, job));
	g_assert_cmpuint(data.finished_events, ==, 1);
	g_assert_false(data.successful);
	g_assert_false(xmi_msim_job_was_successful(job));
	// the process has gone: its pid must not be signalled any more
	g_assert_false(xmi_msim_job_stop(job, NULL));
	g_object_unref(job);
}

typedef struct {
	guint active_job_changed;
	guint progress_events;
	guint running_true;
	guint running_false;
	guint finished_events;
	gboolean successful;
	gchar *message;
	gboolean stop_after_first_progress;
} BatchData;

static void batch_active_job_changed_cb(XmiMsimBatchAbstract *batch, XmiMsimJob *active_job, BatchData *data) {
	data->active_job_changed++;
}

static void batch_progress_cb(XmiMsimBatchAbstract *batch, gdouble progress, BatchData *data) {
	data->progress_events++;
	if (data->stop_after_first_progress && data->progress_events == 1) {
		// the job that just ended is still the active job
		g_assert_true(xmi_msim_batch_abstract_stop(batch, NULL));
	}
}

static void batch_running_cb(XmiMsimBatchAbstract *batch, GParamSpec *pspec, BatchData *data) {
	if (xmi_msim_batch_abstract_is_running(batch))
		data->running_true++;
	else
		data->running_false++;
}

static void batch_finished_cb(XmiMsimBatchAbstract *batch, gboolean successful, const gchar *message, BatchData *data) {
	data->finished_events++;
	data->successful = successful;
	g_free(data->message);
	data->message = g_strdup(message);
}

static gboolean batch_has_finished_and_reported(gpointer batch_and_data) {
	gpointer *pair = batch_and_data;
	return xmi_msim_batch_abstract_has_finished(pair[0]) && ((BatchData *) pair[1])->finished_events > 0;
}

static gboolean batch_has_finished(gpointer batch) {
	return xmi_msim_batch_abstract_has_finished(batch);
}

#define N_FILES 3

static XmiMsimBatchAbstract* new_batch(const gchar *option1, const gchar *option2, BatchData *data) {
	GPtrArray *xmsi_files = g_ptr_array_new_full(N_FILES, g_free);
	GPtrArray *options = g_ptr_array_new_full(1, (GDestroyNotify) xmi_main_options_free);
	gchar *extra_options[3] = {(gchar *) option1, (gchar *) option2, NULL};
	int i;

	g_assert_true(test_download_file(TEST_XMSI_URL) == 1);
	for (i = 0 ; i < N_FILES ; i++)
		g_ptr_array_add(xmsi_files, g_strdup(TEST_XMSI));
	g_ptr_array_add(options, xmi_main_options_new());

	XmiMsimBatchAbstract *batch = xmi_msim_batch_multi_new(xmsi_files, options);
	g_assert_nonnull(batch);
	g_ptr_array_unref(xmsi_files);
	g_ptr_array_unref(options);

	xmi_msim_batch_abstract_set_executable(batch, helper());
	xmi_msim_batch_abstract_set_extra_options(batch, extra_options);

	g_signal_connect(batch, "active-job-changed", G_CALLBACK(batch_active_job_changed_cb), data);
	g_signal_connect(batch, "progress-event", G_CALLBACK(batch_progress_cb), data);
	g_signal_connect(batch, "finished-event", G_CALLBACK(batch_finished_cb), data);
	g_signal_connect(batch, "notify::running", G_CALLBACK(batch_running_cb), data);
	return batch;
}

static void test_batch_fast_jobs(void) {
	// jobs that end at once: the end of a job must never be missed
	int i;

	for (i = 0 ; i < 20 ; i++) {
		GError *error = NULL;
		BatchData data = {0, };

		XmiMsimBatchAbstract *batch = new_batch("--lines=3", NULL, &data);
		gpointer pair[2] = {batch, &data};
		g_assert_true(xmi_msim_batch_abstract_start(batch, &error));
		g_assert_no_error(error);
		g_assert_true(run_until(batch_has_finished_and_reported, pair));

		g_assert_cmpuint(data.finished_events, ==, 1);
		g_assert_true(data.successful);
		g_assert_true(xmi_msim_batch_abstract_was_successful(batch));
		g_assert_cmpuint(data.active_job_changed, ==, N_FILES + 1);
		g_assert_cmpuint(data.progress_events, ==, N_FILES);
		g_assert_cmpuint(data.running_true, ==, 1);
		g_assert_cmpuint(data.running_false, ==, 1);
		g_assert_false(xmi_msim_batch_abstract_is_running(batch));
		g_assert_false(xmi_msim_batch_abstract_start(batch, NULL));

		g_free(data.message);
		g_object_unref(batch);
	}
}

static void test_batch_failing_job(void) {
	GError *error = NULL;
	BatchData data = {0, };

	XmiMsimBatchAbstract *batch = new_batch("--exit=1", NULL, &data);
	gpointer pair[2] = {batch, &data};
	g_assert_true(xmi_msim_batch_abstract_start(batch, &error));
	g_assert_no_error(error);
	g_assert_true(run_until(batch_has_finished_and_reported, pair));

	g_assert_cmpuint(data.finished_events, ==, 1);
	g_assert_false(data.successful);
	g_assert_nonnull(strstr(data.message, "Job finished with error"));
	// the first job, then no job
	g_assert_cmpuint(data.active_job_changed, ==, 2);
	g_assert_cmpuint(data.progress_events, ==, 0);
	g_assert_cmpuint(data.running_true, ==, 1);
	g_assert_cmpuint(data.running_false, ==, 1);

	g_free(data.message);
	g_object_unref(batch);
}

static void test_batch_stop_between_jobs(void) {
	GError *error = NULL;
	BatchData data = {0, };
	data.stop_after_first_progress = TRUE;

	XmiMsimBatchAbstract *batch = new_batch("--lines=3", NULL, &data);
	gpointer pair[2] = {batch, &data};
	g_assert_true(xmi_msim_batch_abstract_start(batch, &error));
	g_assert_no_error(error);
	g_assert_true(run_until(batch_has_finished_and_reported, pair));

	// the stop that came when no job was running is not lost
	g_assert_cmpuint(data.finished_events, ==, 1);
	g_assert_false(data.successful);
	g_assert_cmpstr(data.message, ==, "Batch was stopped");
	g_assert_cmpuint(data.progress_events, ==, 1);
	g_assert_cmpuint(data.active_job_changed, ==, 2);
	g_assert_cmpuint(data.running_false, ==, 1);

	g_free(data.message);
	g_object_unref(batch);
}

static void test_batch_stop_running_job(void) {
	GError *error = NULL;
	BatchData data = {0, };

	XmiMsimBatchAbstract *batch = new_batch("--sleep=60", NULL, &data);
	gpointer pair[2] = {batch, &data};
	g_assert_true(xmi_msim_batch_abstract_start(batch, &error));
	g_assert_no_error(error);
	g_assert_true(xmi_msim_batch_abstract_is_running(batch));
	g_assert_true(xmi_msim_batch_abstract_stop(batch, &error));
	g_assert_no_error(error);
	g_assert_true(xmi_msim_batch_abstract_stop(batch, NULL));
	g_assert_true(run_until(batch_has_finished_and_reported, pair));

	g_assert_cmpuint(data.finished_events, ==, 1);
	g_assert_false(data.successful);
	g_assert_cmpuint(data.active_job_changed, ==, 2);

	g_free(data.message);
	g_object_unref(batch);
}

static void test_batch_kill_frees_the_slot(void) {
	GError *error = NULL;
	BatchData data = {0, };

	XmiMsimBatchAbstract *batch = new_batch("--sleep=60", NULL, &data);
	g_assert_true(xmi_msim_batch_abstract_start(batch, &error));
	g_assert_no_error(error);
	g_assert_true(xmi_msim_batch_abstract_kill(batch, &error));
	g_assert_no_error(error);
	g_assert_true(run_until(batch_has_finished, batch));
	// a kill is quiet
	g_assert_cmpuint(data.finished_events, ==, 0);
	g_object_unref(batch);
	g_free(data.message);

	// and the next batch can run
	BatchData data2 = {0, };
	batch = new_batch("--lines=1", NULL, &data2);
	gpointer pair[2] = {batch, &data2};
	g_assert_true(xmi_msim_batch_abstract_start(batch, &error));
	g_assert_no_error(error);
	g_assert_true(run_until(batch_has_finished_and_reported, pair));
	g_assert_true(data2.successful);
	g_free(data2.message);
	g_object_unref(batch);
}

int main(int argc, char *argv[]) {
	g_test_init(&argc, &argv, NULL);

	g_assert_true(test_init() == 1);

	g_test_add_func("/job/kill-frees-the-slot", test_job_kill_frees_the_slot);
	g_test_add_func("/job/kill-all", test_job_kill_all);
	g_test_add_func("/job/output-arrives-before-finished", test_job_output_arrives_before_finished);
	g_test_add_func("/job/exit-code", test_job_exit_code);
	g_test_add_func("/batch/fast-jobs", test_batch_fast_jobs);
	g_test_add_func("/batch/failing-job", test_batch_failing_job);
	g_test_add_func("/batch/stop-between-jobs", test_batch_stop_between_jobs);
	g_test_add_func("/batch/stop-running-job", test_batch_stop_running_job);
	g_test_add_func("/batch/kill-frees-the-slot", test_batch_kill_frees_the_slot);

	return g_test_run();
}
