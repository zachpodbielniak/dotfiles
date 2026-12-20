/*
 * gsurf - personal C configuration ported from sensible-config.yaml
 *
 * Copyright (C) 2026 Zach Podbielniak
 * SPDX-License-Identifier: AGPL-3.0-or-later
 *
 * The C-config equivalent of data/sensible-config.yaml: a curated,
 * privacy-leaning daily-driver setup. Install as ~/.config/gsurf/config.c
 * (gsurf compiles it via crispy with content-hash caching) and it overrides
 * the YAML config.
 *
 * What is set where, and why:
 *   - Core scalar settings (browser, web engine, TLS, storage, network,
 *     window) are plain struct assignments — the natural C path.
 *   - Key/mouse bindings use gsurf_config_set_keybind()/_set_mousebind(),
 *     which normalize the binding string exactly like the YAML loader.
 *   - Module options (gsurf 0.8+) are typed structs too:
 *     config->modules.<name>.<key> assignments in configure_modules().
 *     For an older gsurf the same options come from the embedded YAML
 *     string under the version guard, which can go once the image ships
 *     gsurf 0.8.
 */

/* Installed headers need their root on the include path; the image's
 * compiled-in development path points at its former build directory. */
#define CRISPY_PARAMS "-I/usr/include/gsurf"

#include <gsurf/gsurf.h>

#if GSURF_CHECK_VERSION(0, 8, 0)
/*
 * Module options (gsurf 0.8, docs/c-config.org "Module options"): every
 * module's options are a typed struct in config->modules, one field per
 * YAML key. Strings and lists: GSURF_CONFIG_SET_STRING() / _STRV(); maps:
 * g_hash_table_replace(); list entries: the module's _new(). A module or
 * option not set here keeps the built-in default (default-config.yaml):
 * modules no longer turn off by being left out.
 */
#define SET GSURF_CONFIG_SET_STRING

/* A container (Firefox colour) and the hosts that open in it. */
static void
add_container(
	GsurfModuleConfigs	*m,
	const gchar		*name,
	const gchar		*color,
	const gchar *const	*hosts
){
	GsurfContainersConfigEntry *entry;

	entry = gsurf_containers_config_entry_new(name);
	SET(entry->color, color);
	GSURF_CONFIG_SET_STRV(entry->hosts, hosts);
	g_ptr_array_add(m->containers.containers, entry);
}

#if !GSURF_CHECK_VERSION(0, 11, 1)
/*
 * Workaround for gsurf before 0.11.1: the session module reopens the saved tabs
 * while it activates, before site_styles is active, so restored tabs never
 * got their per-site styles (reloading did not help, a new tab did). This
 * runs on the first turn of the main loop: every module is active by then
 * and no page has arrived yet. Each tab is styled once; site_styles skips
 * the ones it has done. gsurf 0.11.1 activates the session module last;
 * delete this and its g_idle_add_full() once the image ships it.
 */
static gboolean
style_restored_tabs(
	gpointer	user_data
){
	GsurfModuleManager *manager = gsurf_module_manager_get_default();
	GsurfApplication *app = gsurf_module_manager_get_application(manager);
	GsurfModule *module;
	GPtrArray *windows;
	GPtrArray *views;
	guint i;
	guint j;

	(void)user_data;
	module = gsurf_module_manager_get_module(manager, "site_styles");
	if (app == NULL || module == NULL || !gsurf_module_is_active(module))
		return G_SOURCE_REMOVE;
	windows = gsurf_application_get_windows(app);
	for (i = 0; windows != NULL && i < windows->len; i++) {
		views = gsurf_window_get_views((GsurfWindow *)g_ptr_array_index(windows, i));
		for (j = 0; views != NULL && j < views->len; j++)
			gsurf_script_injector_inject(GSURF_SCRIPT_INJECTOR(module),
				(GsurfView *)g_ptr_array_index(views, j), NULL);
	}
	return G_SOURCE_REMOVE;
}
#endif /* !GSURF_CHECK_VERSION(0, 11, 1) */

static void
configure_modules(
	GsurfModuleConfigs	*m
){
	static const gchar *const repeatable[] = { "H", "J", "K", "L", NULL };
	static const gchar *const adblock_hosts[] = { "~/.config/gsurf/adblock/hosts", NULL };
	static const gchar *const none[] = { NULL };
	static const gchar *const personal_hosts[] = {
		"(^|\\.)gmail\\.com$",
		"(^|\\.)claude\\.(ai|com)$",
		"(^|\\.)grok\\.com$",
		"(^|\\.)x\\.(com|ai)$",
		"(^|\\.)perplexity\\.ai$",
		"(^|\\.)proton\\.me$",
		"(^|\\.)protonmail\\.com$",
		NULL
	};
	static const gchar *const work_hosts[] = {
		"dynatrace",
		"dt-rnd",
		"dt-planning",
		"(^|\\.)office\\.com$",
		NULL
	};
	static const gchar *const banking_hosts[] = {
		"fidelity",
		"americanexpress",
		"(^|\\.)chase\\.com$",
		"(^|\\.)citi(bank|cards)?\\.com$",
		"schwab",
		"bankofamerica",
		NULL
	};
	static const gchar *const shopping_hosts[] = {
		"(^|\\.)amazon\\.com$",
		"(^|\\.)walmart\\.com$",
		"(^|\\.)midwayusa\\.com$",
		"(^|\\.)ebay\\.com$",
		"pipesandcigars",
		NULL
	};
	static const gchar *const media_hosts[] = {
		"(^|\\.)youtube\\.com$",
		"(^|\\.)youtu\\.be$",
		"(^|\\.)facebook\\.com$",
		NULL
	};

	/* --- modal: vim modes and link hints --- */
	m->modal.enabled = TRUE;
	SET(m->modal.start_mode, "normal");
	m->modal.scroll_step = 60;
	SET(m->modal.hint_key, "f");
	SET(m->modal.hint_key_newview, "F");
	SET(m->modal.hint_chars, "asdfghjkl");
	SET(m->modal.hint_bg, "#ffd700");
	SET(m->modal.hint_fg, "#000000");
	m->modal.hint_font_size = 24;                   /* 18pt = 24 CSS pixels */

	/* --- minibuffer: which-key echo area, find-file / M-x prompts --- */
	m->minibuffer.enabled = TRUE;
	m->minibuffer.max_rows = 12;

	/* --- chromebar: the address bar; wmux's status line shows the mode --- */
	m->chromebar.enabled = TRUE;
	SET(m->chromebar.key_focus, "Ctrl+l");
	m->chromebar.mode_indicator = FALSE;

	/* --- search_engines: libresearch first; replaces the built-in set --- */
	m->search_engines.enabled = TRUE;
	SET(m->search_engines.default_engine, "lr");
	m->search_engines.default_is_search = TRUE;
	g_ptr_array_set_size(m->search_engines.engines, 0);
	g_ptr_array_add(m->search_engines.engines,
		gsurf_search_engines_config_engine_new("lr", "l ", "http://127.0.0.1:9000/search?q=%s&category=web"));
	g_ptr_array_add(m->search_engines.engines,
		gsurf_search_engines_config_engine_new("ddg", "d ", "https://duckduckgo.com/?q=%s"));
	g_ptr_array_add(m->search_engines.engines,
		gsurf_search_engines_config_engine_new("google", "g ", "https://www.google.com/search?q=%s"));
	g_ptr_array_add(m->search_engines.engines,
		gsurf_search_engines_config_engine_new("wiki", "w ", "https://en.wikipedia.org/w/index.php?search=%s"));
	g_ptr_array_add(m->search_engines.engines,
		gsurf_search_engines_config_engine_new("gh", "gh ", "https://github.com/search?q=%s"));

	/* --- tabs: no top strip, tabs live in the Ctrl+Shift+. sidebar --- */
	m->tabs.enabled = TRUE;
	SET(m->tabs.key_new, "Ctrl+t");
	SET(m->tabs.key_close, "Ctrl+w");
	SET(m->tabs.key_next, "Ctrl+Tab");
	SET(m->tabs.key_prev, "Ctrl+Shift+Tab");
	m->tabs.strip = FALSE;

	/*
	 * Containers, mirroring the LibreWolf profile:
	 *   - Temporary Containers (automatic mode on new tabs, gray, removed
	 *     15 minutes after the last tab closes) -> new_tab "temporary",
	 *     temp_color, temp_cleanup_delay 900;
	 *   - Sidebery's per-container "reopen rules" (URL substrings) -> host
	 *     regexes. gsurf matches the bare host, so a word that would also
	 *     hit unrelated hosts ("chase" in "purchase", "citi" in "cities",
	 *     "amazon" in "amazonaws") is anchored to its domain; brand and
	 *     internal-host fragments stay substrings, as in Sidebery.
	 * Colours are Firefox's container colours.
	 */
	m->containers.enabled = TRUE;
	SET(m->containers.new_tab, "temporary");
	m->containers.inherit_opener = TRUE;
	m->containers.temp_cleanup_delay = 900;
	SET(m->containers.temp_color, "#7c7c7d");
	g_ptr_array_set_size(m->containers.containers, 0);
	add_container(m, "Personal", "#37adff", personal_hosts);
	add_container(m, "Work", "#ff9f00", work_hosts);
	add_container(m, "Banking", "#51cd00", banking_hosts);
	add_container(m, "Shopping", "#ff4bda", shopping_hosts);
	add_container(m, "Media", "#af51f5", media_hosts);

	/*
	 * wmux: tmux-style panes (docs/wmux.org). tmux defaults: prefix C-b,
	 * % / " split (C-% / C-" duplicate the page), C-h/j/k/l move between
	 * panes (so C-l no longer focuses the address bar; use o), q numbers,
	 * z zoom, c/n/p windows, : command prompt. Pane borders take the tab's
	 * container colour; the active pane is brighter and wider.
	 * Every option is listed at its default so it is easy to tweak. Extras
	 * on top of tmux: | and - split, H/J/K/L resize by 5 (repeatable), g
	 * opens GitHub in a split, M-d main-vertical layout. To keep C-l for
	 * the address bar: g_hash_table_replace(m->wmux.root_bindings,
	 * g_strdup("C-l"), g_strdup("")).
	 */
	m->wmux.enabled = TRUE;
	SET(m->wmux.new_tab, "solo");                   /* Ctrl+t shows the new tab alone */
	SET(m->wmux.prefix, "C-b");
	m->wmux.prefix_timeout = 0;
	m->wmux.repeat_time = 500;
	m->wmux.display_panes_time = 1000;
	m->wmux.split_ratio = 50;
	m->wmux.min_pane_pct = 10;
	SET(m->wmux.on_pane_kill, "close_tab");
	SET(m->wmux.on_tab_close, "close_pane");
	m->wmux.confirm_kill = TRUE;
	m->wmux.mouse = TRUE;
	m->wmux.remember_layout = TRUE;
	m->wmux.gap = 2;
	m->wmux.border_width = 1;
	m->wmux.active_border_width = 2;
	SET(m->wmux.border_color, "#45475a");
	SET(m->wmux.active_border_color, "#89b4fa");
	m->wmux.container_colors = TRUE;
	m->wmux.inactive_opacity = 0.55;
	m->wmux.active_brighten = 0.25;
	m->wmux.status = TRUE;
	SET(m->wmux.status_position, "bottom");
	SET(m->wmux.status_bg, "#181825");
	SET(m->wmux.status_fg, "#cdd6f4");
	SET(m->wmux.status_current_fg, "#89b4fa");
	m->wmux.window_name_max = 20;
	g_hash_table_remove_all(m->wmux.bindings);
	g_hash_table_replace(m->wmux.bindings, g_strdup("|"), g_strdup("split-window -h"));
	g_hash_table_replace(m->wmux.bindings, g_strdup("-"), g_strdup("split-window -v"));
	g_hash_table_replace(m->wmux.bindings, g_strdup("H"), g_strdup("resize-pane -L 5"));
	g_hash_table_replace(m->wmux.bindings, g_strdup("J"), g_strdup("resize-pane -D 5"));
	g_hash_table_replace(m->wmux.bindings, g_strdup("K"), g_strdup("resize-pane -U 5"));
	g_hash_table_replace(m->wmux.bindings, g_strdup("L"), g_strdup("resize-pane -R 5"));
	g_hash_table_replace(m->wmux.bindings, g_strdup("g"), g_strdup("split-window -h https://github.com"));
	g_hash_table_replace(m->wmux.bindings, g_strdup("M-d"), g_strdup("select-layout main-vertical"));
	GSURF_CONFIG_SET_STRV(m->wmux.repeatable, repeatable);
	g_hash_table_remove_all(m->wmux.root_bindings);

	/*
	 * session: reopen the tabs (with their containers and the wmux windows /
	 * panes above) at the next start. Each running gsurf gets its own slot
	 * file (session-0.yaml for the first, session-1.yaml for a second one
	 * open alongside, ...); a crashed gsurf frees its slot for the next
	 * start. Saves on every navigation, tab switch, tab close/move and wmux
	 * change, plus every 30 s for in-page URL changes (unchanged sessions are
	 * not rewritten). Kiosk/PWA windows never touch it. Ctrl+Shift+s is the
	 * javascript toggle below, so the save key is Ctrl+Alt+s.
	 */
	m->session.enabled = TRUE;
	m->session.auto_restore = TRUE;
	SET(m->session.file, "~/.local/share/gsurf/session.yaml");
	m->session.slots = TRUE;
	m->session.autosave_interval = 30;
	SET(m->session.key_save, "Ctrl+Alt+s");

	/* --- history, homepage --- */
	m->history.enabled = TRUE;
	SET(m->history.file, "~/.local/share/gsurf/history");
	m->history.log_titles = TRUE;
	m->homepage.enabled = TRUE;
	SET(m->homepage.uri, "http://127.0.0.1:9000/");
	SET(m->homepage.key_home, "Ctrl+Home");

	/* --- toggles: setting -> key; replaces the built-in set --- */
	m->toggles.enabled = TRUE;
	m->toggles.notify_on_toggle = TRUE;
	g_hash_table_remove_all(m->toggles.keys);
	g_hash_table_replace(m->toggles.keys, g_strdup("javascript"), g_strdup("Ctrl+Shift+s"));
	g_hash_table_replace(m->toggles.keys, g_strdup("images"), g_strdup("Ctrl+Shift+m"));
	g_hash_table_replace(m->toggles.keys, g_strdup("webgl"), g_strdup("Ctrl+Shift+w"));
	g_hash_table_replace(m->toggles.keys, g_strdup("caret_browsing"), g_strdup("Ctrl+i"));
	g_hash_table_replace(m->toggles.keys, g_strdup("developer_extras"), g_strdup("Ctrl+Shift+d"));

	/* --- find_bar, cookie_policy, adblock --- */
	m->find_bar.enabled = TRUE;
	SET(m->find_bar.key_next, "n");
	SET(m->find_bar.key_prev, "N");
	m->cookie_policy.enabled = TRUE;
	SET(m->cookie_policy.policy, "no-third-party");
	SET(m->cookie_policy.key_toggle, "Ctrl+Shift+at");
	m->adblock.enabled = TRUE;
	g_ptr_array_set_size(m->adblock.filter_lists, 0);   /* hosts files only, as before */
	SET(m->adblock.filters, "");
	GSURF_CONFIG_SET_STRV(m->adblock.host_files, adblock_hosts);
	GSURF_CONFIG_SET_STRV(m->adblock.whitelist, none);

	/* --- downloads, bookmarks, playexternal, inspector --- */
	m->downloads.enabled = TRUE;
	SET(m->downloads.dir, "~/Downloads");
	m->bookmarks.enabled = TRUE;
	SET(m->bookmarks.file, "~/.local/share/gsurf/bookmarks");
	SET(m->bookmarks.dmenu_cmd, "dmenu -l 20 -i");
	SET(m->bookmarks.key_add, "Ctrl+d");
	SET(m->bookmarks.key_open, "Ctrl+Shift+b");     /* Ctrl+Shift+d is the dev-extras toggle */
	m->playexternal.enabled = TRUE;
	SET(m->playexternal.command, "mpv --");
	SET(m->playexternal.key, "Ctrl+m");
	m->inspector.enabled = TRUE;
	SET(m->inspector.key, "Ctrl+Shift+i");

#if GSURF_CHECK_VERSION(0, 9, 0)
	/* --- reader (gsurf 0.9, docs/reader.org): Readability article view,
	 * themed Catppuccin Mocha like the rest of the chrome. SPC t r / C-x x r
	 * toggle it, SPC t R cycles themes for the session. --- */
	m->reader.enabled = TRUE;
	SET(m->reader.theme, "catppuccin-mocha");
#endif

	/* --- dark_mode, status_bar, permissions --- */
	m->dark_mode.enabled = TRUE;
	SET(m->dark_mode.mode, "auto");
	m->dark_mode.force_dark_css = FALSE;
	m->status_bar.enabled = TRUE;
	m->geolocation.enabled = TRUE;
	SET(m->geolocation.default_policy, "deny");
	m->notifications.enabled = TRUE;
	SET(m->notifications.allow_web_notifications, "ask");

	/* The built-in defaults turn these on too; this config never used
	 * them (before 0.8 leaving a module out turned it off). */
	m->frames.enabled = FALSE;

	/* --- site_styles (docs/modules.org): per-site user stylesheets. A
	 * rule's file is read once when the module loads, so CSS edits need a
	 * gsurf restart; *.x.com also matches the bare host. --- */
	m->site_styles.enabled = TRUE;
	{
		GsurfSiteStylesConfigRule *rule;

		rule = gsurf_site_styles_config_rule_new("https://*.x.com/*");
		SET(rule->file, "~/.config/gsurf/styles/x.com.css");
		g_ptr_array_add(m->site_styles.rules, rule);

		/* Catppuccin Mocha; every language and the mobile site */
		rule = gsurf_site_styles_config_rule_new("https://*.wikipedia.org/*");
		SET(rule->file, "~/.config/gsurf/styles/wikipedia.css");
		g_ptr_array_add(m->site_styles.rules, rule);
	}
}
#undef SET
#else /* gsurf < 0.8: module options as embedded YAML. Delete this branch
       * (down to its #endif) once the image ships gsurf 0.8. */
/* The module section, identical to the `modules:` block of
 * data/sensible-config.yaml. Layered over the active config below. */
static const char *SENSIBLE_MODULES_YAML =
"modules:\n"
"  modal:\n"
"    enabled: true\n"
"    start_mode: normal\n"
"    scroll_step: 60\n"
"    hint_key: \"f\"\n"
"    hint_key_newview: \"F\"\n"
"    hint_chars: \"asdfghjkl\"\n"
"    hint_bg: \"#ffd700\"\n"
"    hint_fg: \"#000000\"\n"
"    hint_font_size: 24\n" /* 18pt = 24 CSS pixels. */
/*
 * The minibuffer (gsurf 0.7, docs/minibuffer.org): the which-key echo
 * area of a half-typed key sequence and the find-file / switch-buffer /
 * M-x prompts, as GTK widgets at the bottom of the window. A gsurf older
 * than 0.7 has no such module and skips this block.
 */
"  minibuffer:\n"
"    enabled: true\n"
"    max_rows: 12\n"
"    columns: 4\n"
"  chromebar:\n"
"    enabled: true\n"
"    key_focus: \"Ctrl+l\"\n"
"    mode_indicator: false\n" /* the wmux status line shows the mode */
"  search_engines:\n"
"    enabled: true\n"
"    default: lr\n"
"    default_is_search: true\n"
"    engines:\n"
"      lr:     { prefix: \"l \",  url: \"http://127.0.0.1:9000/search?q=%s&category=web\" }\n"
"      ddg:    { prefix: \"d \",  url: \"https://duckduckgo.com/?q=%s\" }\n"
"      google: { prefix: \"g \",  url: \"https://www.google.com/search?q=%s\" }\n"
"      wiki:   { prefix: \"w \",  url: \"https://en.wikipedia.org/w/index.php?search=%s\" }\n"
"      gh:     { prefix: \"gh \", url: \"https://github.com/search?q=%s\" }\n"
"  tabs:\n"
"    enabled: true\n"
"    key_new: \"Ctrl+t\"\n"
"    key_close: \"Ctrl+w\"\n"
"    key_next: \"Ctrl+Tab\"\n"
"    key_prev: \"Ctrl+Shift+Tab\"\n"
"    strip: false\n" /* No top strip: tabs live in the Ctrl+Shift+. sidebar. */
/*
 * Containers, mirroring the LibreWolf profile:
 *   - Temporary Containers (automatic mode on new tabs, gray, removed
 *     15 minutes after the last tab closes) -> new_tab: temporary,
 *     temp_color, temp_cleanup_delay: 900;
 *   - Sidebery's per-container "reopen rules" (URL substrings) -> hosts
 *     regexes. gsurf matches the bare host, so a word that would also
 *     hit unrelated hosts ("chase" in "purchase", "citi" in "cities",
 *     "amazon" in "amazonaws") is anchored to its domain; brand and
 *     internal-host fragments stay substrings, as in Sidebery.
 * Colours are Firefox's container colours.
 */
"  containers:\n"
"    enabled: true\n"
"    new_tab: temporary\n"
"    inherit_opener: true\n"
"    temp_cleanup_delay: 900\n"
"    temp_color: \"#7c7c7d\"\n"
"    containers:\n"
"      - name: Personal\n"
"        color: \"#37adff\"\n"
"        hosts:\n"
"          - '(^|\\.)gmail\\.com$'\n"
"          - '(^|\\.)claude\\.(ai|com)$'\n"
"          - '(^|\\.)grok\\.com$'\n"
"          - '(^|\\.)perplexity\\.ai$'\n"
"          - '(^|\\.)proton\\.me$'\n"
"          - '(^|\\.)protonmail\\.com$'\n"
"      - name: Work\n"
"        color: \"#ff9f00\"\n"
"        hosts:\n"
"          - 'dynatrace'\n"
"          - 'dt-rnd'\n"
"          - 'dt-planning'\n"
"          - '(^|\\.)office\\.com$'\n"
"      - name: Banking\n"
"        color: \"#51cd00\"\n"
"        hosts:\n"
"          - 'fidelity'\n"
"          - 'americanexpress'\n"
"          - '(^|\\.)chase\\.com$'\n"
"          - '(^|\\.)citi(bank|cards)?\\.com$'\n"
"          - 'schwab'\n"
"          - 'bankofamerica'\n"
"      - name: Shopping\n"
"        color: \"#ff4bda\"\n"
"        hosts:\n"
"          - '(^|\\.)amazon\\.com$'\n"
"          - '(^|\\.)walmart\\.com$'\n"
"          - '(^|\\.)midwayusa\\.com$'\n"
"          - '(^|\\.)ebay\\.com$'\n"
"          - 'pipesandcigars'\n"
"      - name: Media\n"
"        color: \"#af51f5\"\n"
"        hosts:\n"
"          - '(^|\\.)youtube\\.com$'\n"
"          - '(^|\\.)youtu\\.be$'\n"
"          - '(^|\\.)facebook\\.com$'\n"
/*
 * wmux: tmux-style panes (docs/wmux.org). tmux defaults: prefix C-b,
 * % / " split (C-% / C-" duplicate the page), C-h/j/k/l move between
 * panes (so C-l no longer focuses the address bar; use o), q numbers,
 * z zoom, c/n/p windows, : command prompt. Pane borders take the tab's
 * container colour; the active pane is brighter and wider.
 * Every key is listed at its default so it is easy to tweak. Extras on
 * top of tmux: | and - split, H/J/K/L resize by 5 (repeatable), g opens
 * GitHub in a split, M-d main-vertical layout. To keep C-l for the
 * address bar, set root_bindings: {C-l: ""} (see the docs cookbook).
 */
"  wmux:\n"
"    enabled: true\n"
"    new_tab: solo\n" /* Ctrl+t shows the new tab alone; panes stay */
"    prefix: \"C-b\"\n"
"    prefix_timeout: 0\n"
"    repeat_time: 500\n"
"    display_panes_time: 1000\n"
"    split_ratio: 50\n"
"    min_pane_pct: 10\n"
"    on_pane_kill: close_tab\n"
"    on_tab_close: close_pane\n"
"    confirm_kill: true\n"
"    mouse: true\n"
"    remember_layout: true\n"
"    gap: 2\n"
"    border_width: 1\n"
"    active_border_width: 2\n"
"    border_color: \"#45475a\"\n"
"    active_border_color: \"#89b4fa\"\n"
"    container_colors: true\n"
"    inactive_opacity: 0.55\n"
"    active_brighten: 0.25\n"
"    status: true\n"
"    status_position: bottom\n"
"    status_bg: \"#181825\"\n"
"    status_fg: \"#cdd6f4\"\n"
"    status_current_fg: \"#89b4fa\"\n"
"    window_name_max: 20\n"
"    bindings:\n"
"      '|': split-window -h\n"
"      '-': split-window -v\n"
"      H: resize-pane -L 5\n"
"      J: resize-pane -D 5\n"
"      K: resize-pane -U 5\n"
"      L: resize-pane -R 5\n"
"      g: split-window -h https://github.com\n"
"      M-d: select-layout main-vertical\n"
"    repeatable: [H, J, K, L]\n"
"    root_bindings: {}\n"
/*
 * session: reopen the tabs (with their containers and the wmux windows /
 * panes above) at the next start. Each running gsurf gets its own slot
 * file (session-0.yaml for the first, session-1.yaml for a second one
 * open alongside, ...); a crashed gsurf frees its slot for the next
 * start. Saves on every navigation, tab switch, tab close/move and wmux
 * change, plus every 30 s for in-page URL changes (unchanged sessions are
 * not rewritten). Kiosk/PWA windows never touch it. Ctrl+Shift+s is the
 * javascript toggle below, so the save key is Ctrl+Alt+s.
 */
"  session:\n"
"    enabled: true\n"
"    auto_restore: true\n"
"    file: \"~/.local/share/gsurf/session.yaml\"\n"
"    slots: true\n"
"    autosave_interval: 30\n"
"    key_save: \"Ctrl+Alt+s\"\n"
"  history:\n"
"    enabled: true\n"
"    file: \"~/.local/share/gsurf/history\"\n"
"    log_titles: true\n"
"  homepage:\n"
"    enabled: true\n"
"    uri: \"http://127.0.0.1:9000/\"\n"
"    key_home: \"Ctrl+Home\"\n"
"  toggles:\n"
"    enabled: true\n"
"    notify_on_toggle: true\n"
"    keys:\n"
"      javascript: \"Ctrl+Shift+s\"\n"
"      images: \"Ctrl+Shift+m\"\n"
"      webgl: \"Ctrl+Shift+w\"\n"
"      caret_browsing: \"Ctrl+i\"\n"
"      developer_extras: \"Ctrl+Shift+d\"\n"
"  find_bar:\n"
"    enabled: true\n"
"    key_next: \"n\"\n"
"    key_prev: \"N\"\n"
"  cookie_policy:\n"
"    enabled: true\n"
"    policy: no-third-party\n"
"    key_toggle: \"Ctrl+Shift+at\"\n"
"  adblock:\n"
"    enabled: true\n"
"    host_files:\n"
"      - \"~/.config/gsurf/adblock/hosts\"\n"
"    whitelist: []\n"
"  downloads:\n"
"    enabled: true\n"
"    dir: \"~/Downloads\"\n"
"  bookmarks:\n"
"    enabled: true\n"
"    file: \"~/.local/share/gsurf/bookmarks\"\n"
"    dmenu_cmd: \"dmenu -l 20 -i\"\n"
"    key_add: \"Ctrl+d\"\n"
"    key_open: \"Ctrl+Shift+b\"\n" /* Ctrl+Shift+d is the dev-extras toggle */
"  playexternal:\n"
"    enabled: true\n"
"    command: \"mpv --\"\n"
"    key: \"Ctrl+m\"\n"
"  inspector:\n"
"    enabled: true\n"
"    key: \"Ctrl+Shift+i\"\n"
"  dark_mode:\n"
"    enabled: true\n"
"    mode: auto\n"
"    force_dark_css: false\n"
"  status_bar:\n"
"    enabled: true\n"
"  geolocation:\n"
"    enabled: true\n"
"    default: deny\n"
"  notifications:\n"
"    enabled: true\n"
"    allow_web_notifications: ask\n";
#endif /* GSURF_CHECK_VERSION(0, 8, 0) */

G_MODULE_EXPORT gboolean
gsurf_config_init(void)
{
	GsurfConfig *config = gsurf_config_get_default();
	GsurfSettings *s;

	if (config == NULL)
		return FALSE;
	s = config->settings;

	/* ===== Browser / general ===== */
	g_free(config->homepage);
	config->homepage = g_strdup("http://127.0.0.1:9000/");
	g_free(config->new_view_uri);
	config->new_view_uri = g_strdup("http://127.0.0.1:9000/");
	config->default_zoom = 1.0;
	config->smooth_scroll = TRUE;
	config->fullscreen_on_start = FALSE;

	/* Empty UA = engine default (the useragent module can override per-site). */
	g_free(config->user_agent);
	config->user_agent = g_strdup("");
	gsurf_settings_set_user_agent(s, "");

	/* ===== Web engine defaults (privacy-leaning) ===== */
	s->javascript = TRUE;
	s->images = TRUE;
	s->webgl = FALSE;                 /* fingerprinting / GPU surface */
	s->webaudio = TRUE;
	s->media = TRUE;
	s->media_stream = FALSE;          /* camera/mic off until trusted */
	s->webrtc = FALSE;                /* avoid local-IP leakage */
	s->plugins = FALSE;
	s->smooth_scrolling = TRUE;
	s->caret_browsing = FALSE;
	s->dns_prefetch = FALSE;
	s->hyperlink_auditing = FALSE;    /* drop <a ping> beacons */
	s->site_quirks = TRUE;
	s->developer_extras = FALSE;      /* inspector module flips on demand */
	s->js_can_open_windows = FALSE;
	s->js_can_access_clipboard = FALSE;
	s->default_font_size = 16;
	s->default_monospace_font_size = 13;
	gsurf_settings_set_default_charset(s, "UTF-8");

	/* ===== TLS / storage / network ===== */
	config->tls_strict = TRUE;

	g_free(config->cache_dir);
	config->cache_dir = g_build_filename(g_get_user_cache_dir(), "gsurf", NULL);
	g_free(config->data_dir);
	config->data_dir = g_build_filename(g_get_user_data_dir(), "gsurf", NULL);
	g_free(config->cookie_jar);
	config->cookie_jar = g_build_filename(g_get_user_data_dir(), "gsurf", "cookies.sqlite", NULL);
	config->enable_disk_cache = TRUE;

	g_free(config->proxy_mode);
	config->proxy_mode = g_strdup("default");      /* default | none | custom */
	g_free(config->proxy_uri);
	config->proxy_uri = g_strdup("");
	config->do_not_track = TRUE;

	/* ===== Window ===== */
	g_free(config->window_title);
	config->window_title = g_strdup("gsurf");
	config->window_width = 1280;
	config->window_height = 800;

	/* ===== Core keybinds (vim letters come from the `modal` module) ===== */
	gsurf_config_set_keybind(config, "Ctrl+r",       GSURF_ACTION_RELOAD);
	gsurf_config_set_keybind(config, "Ctrl+Shift+r", GSURF_ACTION_RELOAD_NOCACHE);
	gsurf_config_set_keybind(config, "Escape",       GSURF_ACTION_STOP);
	gsurf_config_set_keybind(config, "Alt+Left",     GSURF_ACTION_BACK);
	gsurf_config_set_keybind(config, "Alt+Right",    GSURF_ACTION_FORWARD);
	gsurf_config_set_keybind(config, "Ctrl+plus",    GSURF_ACTION_ZOOM_IN);
	gsurf_config_set_keybind(config, "Ctrl+minus",   GSURF_ACTION_ZOOM_OUT);
	gsurf_config_set_keybind(config, "Ctrl+0",       GSURF_ACTION_ZOOM_RESET);
	gsurf_config_set_keybind(config, "F11",          GSURF_ACTION_TOGGLE_FULLSCREEN);
	gsurf_config_set_keybind(config, "Ctrl+q",       GSURF_ACTION_QUIT);

	/* ===== Keymap profile (gsurf 0.7, docs/keymap.org) =====
	 * doom: evil navigation from `modal`, Emacs chords everywhere (C-x C-f
	 * find-file, C-x b switch-buffer, C-x C-s save-page, C-x C-p print to
	 * PDF, C-x C-P print, M-x), SPC leader and SPC m local leader (M-SPC
	 * and M-SPC m while typing). wmux keeps C-b and C-h/j/k/l. Switch at
	 * run time with `gsurfctl keymap NAME` or SPC t k. */
#if GSURF_CHECK_VERSION(0, 7, 0)
	gsurf_config_set_keymap_profile(config, "doom");
	config->which_key_delay = 0;      /* list the next keys at once */
	/* A SPC m binding for one site only (local leader), e.g.:
	 * gsurf_keymap_manager_bind_site(gsurf_keymap_manager_get_default(), "doom",
	 *     "(^|\\.)github\\.com$", "p", "open https://github.com/pulls", NULL);
	 * and a leader binding everywhere:
	 * gsurf_keymap_manager_bind(gsurf_keymap_manager_get_default(), "doom",
	 *     "leader", "o g", "open https://gitlab.com", NULL); */

	/* The homepage (the `home` action): C-x h everywhere (global, so it
	 * works while typing too), g h in normal state as in evil. */
	gsurf_keymap_manager_bind(gsurf_keymap_manager_get_default(), "doom",
		"global", "C-x h", "home", NULL);
#if GSURF_CHECK_VERSION(0, 8, 1)
	/* gsurf 0.8.1 made modal's g g / g t keymap bindings too, so g h
	 * joins them under one g prefix; on 0.8.0 and older a profile's g
	 * prefix would swallow modal's gg/gt, hence the guard. */
	gsurf_keymap_manager_bind(gsurf_keymap_manager_get_default(), "doom",
		"normal", "g h", "home", NULL);
#endif
#endif

	/* ===== Mousebinds ===== */
	gsurf_config_set_mousebind(config, "Button8",      GSURF_ACTION_BACK);
	gsurf_config_set_mousebind(config, "Button9",      GSURF_ACTION_FORWARD);
	gsurf_config_set_mousebind(config, "Button2",      GSURF_ACTION_OPEN_NEW_VIEW_BACKGROUND);
	gsurf_config_set_mousebind(config, "Ctrl+Button1", GSURF_ACTION_OPEN_NEW_VIEW_BACKGROUND);

	/* ===== Modules ===== */
#if GSURF_CHECK_VERSION(0, 8, 0)
	configure_modules(&config->modules);
#if !GSURF_CHECK_VERSION(0, 11, 1)
	g_idle_add_full(G_PRIORITY_HIGH, style_restored_tabs, NULL, NULL);
#endif
	return TRUE;
#else
	/* Propagate module-config failures instead of accepting a partial config. */
	return gsurf_config_load_from_data(config, SENSIBLE_MODULES_YAML, -1, NULL);
#endif
}
