#import <config.h>
#import "xmimsim-gui-osx.h"
#import <ApplicationServices/ApplicationServices.h>
#import <AvailabilityMacros.h>
#import <gdk/gdkquartz.h>
#import "xmi_resources_mac.h"
#import <AppKit/AppKit.h>

NSWindow *gdk_quartz_window_get_nswindow(GdkWindow *window);

#if !defined(MAC_OS_X_VERSION_10_12) || MAC_OS_X_VERSION_MAX_ALLOWED < MAC_OS_X_VERSION_10_12

@interface NSWindow(AutomaticWindowTabbing)
+ (void)setAllowsAutomaticWindowTabbing:(BOOL)allow;
@end

#endif

#ifdef MAC_INTEGRATION

@interface _XmiMsimGuiOSXApplicationDelegate : NSObject <NSApplicationDelegate> {
}
@end

@implementation _XmiMsimGuiOSXApplicationDelegate
-(BOOL) application: (NSApplication*) sender openFile: (NSString *) file {
	gchar *utf8_path =  g_strdup([file UTF8String]);
	g_debug("Calling openFile for %s", utf8_path);
	GFile *gfile = g_file_new_for_path(utf8_path);
	g_application_open(g_application_get_default(), &gfile, 1, "");
	g_object_unref(gfile);
	g_free(utf8_path);

	return YES;
}

@end
XmiMsimGuiOSXApplicationDelegate* xmi_msim_gui_osx_app_delegate_new(void) {
	g_debug("Calling xmi_msim_gui_osx_app_delegate_new");
	[NSApp setDelegate: [_XmiMsimGuiOSXApplicationDelegate new]];
	return [NSApp delegate];
}

void xmi_msim_gui_osx_app_delegate_free(XmiMsimGuiOSXApplicationDelegate *delegate) {
	if (delegate)
		[(id) delegate release];
}

#else

XmiMsimGuiOSXApplicationDelegate* xmi_msim_gui_osx_app_delegate_new(void) {
	return NULL;
}

void xmi_msim_gui_osx_app_delegate_free(XmiMsimGuiOSXApplicationDelegate *delegate) {
}

#endif

void xmi_msim_gui_osx_app_disable_tabbing(void) {

	if ([NSWindow respondsToSelector:@selector(setAllowsAutomaticWindowTabbing:)]) {
		[NSWindow setAllowsAutomaticWindowTabbing:NO];
	}
	
}

void xmi_msim_gui_osx_window_set_file(GtkWidget *window, const gchar *filename) {
	g_return_if_fail(window != NULL);
	GdkWindow *dwindow = gtk_widget_get_window(window);
	g_return_if_fail(dwindow != NULL); // this happens sometimes for some reason...

	NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];

	NSWindow *qwindow = gdk_quartz_window_get_nswindow(dwindow);
	if (filename != NULL && g_path_is_absolute(filename)) {
		gchar *uri = g_filename_to_uri(filename, NULL, NULL);
		NSURL *nsurl = [NSURL URLWithString:[NSString stringWithUTF8String:uri]];
		[qwindow setRepresentedURL:nsurl];
		g_free(uri);
	}
	else {
		[qwindow setRepresentedURL:nil];
	}

	[pool drain];
}

void xmi_msim_gui_osx_window_bring_to_front(GtkWidget *window) {
	NSWindow *qwindow = gdk_quartz_window_get_nswindow(gtk_widget_get_window(window));

	//bring window to front if necessary
	if ([NSApp isHidden] == YES)
		[NSApp unhide: nil];
	else if ([qwindow isMiniaturized])
		[qwindow deminiaturize:nil];
}

void xmi_msim_gui_osx_window_enable_full_screen(GtkWidget *window) {
	//only works in Lion and newer
	NSWindow *qwindow = gdk_quartz_window_get_nswindow(gtk_widget_get_window(window));
	[qwindow setCollectionBehavior:NSWindowCollectionBehaviorFullScreenPrimary];
}

#ifdef MAC_INTEGRATION
/* only the app bundle has the resources this sets up (xmi_resources_mac.m) */
void xmi_msim_gui_osx_bundle_init(void) {
	gchar *bundle_res = xmi_application_get_resource_path();

	gchar *bundle_lib = g_build_filename(bundle_res, "lib", NULL);
	gchar *bundle_bin = g_build_filename(bundle_res, "bin", NULL);
	gchar *bundle_data = g_build_filename(bundle_res, "share", NULL);
	gchar *bundle_etc = g_build_filename(bundle_res, "etc", NULL);

	{
		gchar *env_value = g_build_filename(bundle_lib, "gio", "modules", NULL);
		g_setenv("GIO_MODULE_DIR", env_value, TRUE);
		g_free(env_value);
	}

	g_setenv("XDG_CONFIG_DIRS", bundle_etc, TRUE);
	g_setenv("XDG_DATA_DIRS", bundle_data, TRUE);
	g_setenv("GTK_DATA_PREFIX", bundle_res, TRUE);
	g_setenv("GTK_EXE_PREFIX", bundle_res, TRUE);
	g_setenv("GTK_PATH", bundle_res, TRUE);

	{
		gchar *env_value = g_build_filename(bundle_data, "plplot", NULL);
		g_setenv("PLPLOT_LIB", env_value, TRUE);
		g_free(env_value);
		env_value = g_build_filename(bundle_lib, "plplot", "drivers", NULL);
		g_setenv("PLPLOT_DRV_DIR", env_value, TRUE);
		g_free(env_value);
	}

	/* The loaders cache refers to the loaders with @RESOURCES@ in place of
	 * the bundle location, which is only known now: write a copy with the
	 * real paths to the user cache directory. */
	{
		gchar *cache_in = g_build_filename(bundle_lib, "gdk-pixbuf-2.0", "2.10.0", "loaders.cache", NULL);
		gchar *contents = NULL;
		if (g_file_get_contents(cache_in, &contents, NULL, NULL)) {
			gchar **parts = g_strsplit(contents, "@RESOURCES@", -1);
			gchar *fixed = g_strjoinv(bundle_res, parts);
			gchar *cache_dir = g_build_filename(g_get_user_cache_dir(), "xmimsim", NULL);
			gchar *cache_out = g_build_filename(cache_dir, "loaders.cache", NULL);
			g_mkdir_with_parents(cache_dir, 0755);
			if (g_file_set_contents(cache_out, fixed, -1, NULL))
				g_setenv("GDK_PIXBUF_MODULE_FILE", cache_out, TRUE);
			g_strfreev(parts);
			g_free(fixed);
			g_free(cache_dir);
			g_free(cache_out);
			g_free(contents);
		}
		g_free(cache_in);
	}

	g_free(bundle_lib);
	g_free(bundle_bin);
	g_free(bundle_data);
	g_free(bundle_etc);
	g_free(bundle_res);
}
#endif
