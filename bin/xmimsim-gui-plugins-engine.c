/*
Copyright (C) 2019 Tom Schoonjans and Laszlo Vincze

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

// This file is heavily influenced by GeditPluginsEngine

#include <config.h>
#include "xmimsim-gui-plugins-engine.h"
#include <libpeas.h>

#ifdef MAC_INTEGRATION
  #include "xmi_resources_mac.h"
#endif

#ifdef G_OS_WIN32
  #include <windows.h>
  #include "xmi_registry_win.h"
#endif

static PeasEngine *default_engine = NULL;

static void add_typelib_dir(const gchar *dir) {
	/* GI_TYPELIB_PATH is honoured by every version of libgirepository,
	 * whichever one libpeas and PyGObject were built with */
	const gchar *old = g_getenv("GI_TYPELIB_PATH");
	gchar *new_path = old && *old ? g_strjoin(G_SEARCHPATH_SEPARATOR_S, dir, old, NULL) : g_strdup(dir);
	g_setenv("GI_TYPELIB_PATH", new_path, TRUE);
	g_free(new_path);
}

#ifdef G_OS_WIN32
// inspired by gobject-introspection...

static HMODULE libxmimsimgui_dll = NULL;

#ifdef DLL_EXPORT

BOOL WINAPI DllMain(HINSTANCE hinstDLL, DWORD fdwReason, LPVOID lpvReserved);

BOOL WINAPI DllMain(HINSTANCE hinstDLL, DWORD fdwReason, LPVOID lpvReserved) {
	if (fdwReason == DLL_PROCESS_ATTACH)
		libxmimsimgui_dll = hinstDLL;
	return TRUE;
}
#endif
#endif

static PeasEngine* plugins_engine_new(void) {
	/* Python plug-ins import XMI-MSIM's typelibs */
#ifdef G_OS_WIN32
	gchar *installation_dir = g_win32_get_package_installation_directory_of_module(libxmimsimgui_dll);
	gchar *xmimsim_typelib_dir = g_build_filename(installation_dir, "lib", "girepository-1.0", NULL);
	g_free(installation_dir);
#elif defined(MAC_INTEGRATION)
	gchar *resource_path = xmi_application_get_resource_path();
	gchar *xmimsim_typelib_dir = g_build_filename(resource_path, "lib", "girepository-1.0", NULL);
	g_free(resource_path);
#else
	gchar *xmimsim_typelib_dir = g_strdup(XMIMSIM_TYPELIB_DEFAULT);
#endif
	if (g_file_test(xmimsim_typelib_dir, G_FILE_TEST_IS_DIR))
		add_typelib_dir(xmimsim_typelib_dir);
	g_free(xmimsim_typelib_dir);

	PeasEngine *engine = peas_engine_new();
	peas_engine_enable_loader(engine, "python");

	// embedded plugins
	peas_engine_add_search_path(engine, "resource:///com/github/tschoonj/xmimsim/gui/sources", NULL);

	// system-wide plugins
	gchar *sources_dir = NULL;
#ifdef G_OS_WIN32
	if (xmi_registry_win_query(XMI_REGISTRY_WIN_SOURCES, &sources_dir) == 0)
		g_critical("Could not get sources location in registry!");
#elif defined(MAC_INTEGRATION)
	if (xmi_resources_mac_query(XMI_RESOURCES_MAC_SOURCES, &sources_dir) == 0)
		g_critical("Could not get sources location in resources!");
#else
	sources_dir = g_strdup(XMIMSIM_SOURCES_DEFAULT);
#endif
	if (sources_dir != NULL)
		peas_engine_add_search_path(engine, sources_dir, NULL);
	g_free(sources_dir);

	// user plugins
	const gchar *docs_dir = g_get_user_special_dir(G_USER_DIRECTORY_DOCUMENTS);
	sources_dir = g_build_filename(docs_dir, "XMI-MSIM", "sources", NULL);
	peas_engine_add_search_path(engine, sources_dir, NULL);
	g_free(sources_dir);

	guint i, n = g_list_model_get_n_items(G_LIST_MODEL(engine));
	for (i = 0 ; i < n ; i++) {
		PeasPluginInfo *info = g_list_model_get_item(G_LIST_MODEL(engine), i);
		if (!peas_engine_load_plugin(engine, info))
			g_warning("Could not load plugin %s", peas_plugin_info_get_name(info));
		g_object_unref(info);
	}

	return engine;
}

/**
 * xmi_msim_gui_plugins_engine_get_default:
 *
 * Returns: (transfer none): the plug-in engine of the GUI, which loads the X-ray source plug-ins
 */
PeasEngine* xmi_msim_gui_plugins_engine_get_default(void) {
	if (default_engine == NULL) {
		default_engine = plugins_engine_new();
		g_object_add_weak_pointer(G_OBJECT(default_engine), (gpointer) &default_engine);
	}

	return default_engine;
}
