/******************************************************************************
* MODULE     : kbd_wl_inject.c
* DESCRIPTION: Wayland key injector for the keyboard shortcut test
*              (tests/keyboard/kbd_test.py, driven by injectors/wayland.py)
* COPYRIGHT  : (C) 2026  TeXmacs developers
*******************************************************************************
* A virtual keyboard (protocol zwp_virtual_keyboard_v1, provided by the
* compositors based on wlroots, such as sway) with a real XKB keymap, compiled
* from $TMKBD_XKB_LAYOUT, $TMKBD_XKB_VARIANT and $TMKBD_XKB_OPTIONS (default:
* "us").  The compositor sends the keymap and the key events of the virtual
* keyboard to the window with the keyboard focus, like for a physical
* keyboard, so that TeXmacs gets them through the usual path (wl_keyboard ->
* Qt Wayland -> xkbcommon -> QKeyEvent -> QTMWidget -> QTMKeyboardEvent).
*
* Like the X11 injector, characters are typed with the keys of the layout
* (levels: none, Shift, AltGr, Shift+AltGr) and the characters which the
* layout only provides as dead keys are typed as "dead key, space".  With
* $TMKBD_DEAD_KEYS=prefer, the characters which need AltGr are rather typed
* with a dead key of the layout (without AltGr) when there is one, like most
* users type ^ on a French keyboard or ' and " with the U.S. International
* layout: "dead key, space" without Control, Alt or Super, and the modifiers
* with the dead key alone otherwise (C-^ is Control and the ^ dead key).
*
* The compositor does not compute the modifiers of virtual keyboards: this
* program tracks them with xkbcommon and sends them after each key, like the
* compositor does for a physical keyboard.
*
* Commands (standard input, one per line), each answered by one line
* "ok INFO" or "error MESSAGE" on the standard output:
*   stroke MODS KEYSYM DEAD     MODS: letters among C, A, S, M (Control, Alt,
*                               Shift, Super) or "-"; KEYSYM, DEAD: XKB keysym
*                               names or hexadecimal values; DEAD is the dead
*                               key to use if KEYSYM is not on the layout
*                               ("-": none)
*   layout LAYOUT VARIANT OPTS  load another keymap ("-" for an empty field)
*   reset                       release all keys
*   quit
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#define _GNU_SOURCE
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#include <sys/mman.h>
#include <wayland-client.h>
#include <xkbcommon/xkbcommon.h>
#include "virtual-keyboard-unstable-v1-client-protocol.h"

static struct wl_display *display;
static struct wl_seat *seat;
static struct zwp_virtual_keyboard_manager_v1 *manager;
static struct zwp_virtual_keyboard_v1 *keyboard;
static struct xkb_context *context;
static struct xkb_keymap *keymap;
static struct xkb_state *state;
static char keymap_name[256];
static uint32_t sent_mods[4];
static int pressed[256];
static int prefer_dead_keys;

/******************************************************************************
* Wayland globals
******************************************************************************/

static void
global_added (void *data, struct wl_registry *registry, uint32_t name,
              const char *interface, uint32_t version) {
  (void) data; (void) version;
  if (strcmp (interface, wl_seat_interface.name) == 0 && seat == NULL)
    seat= wl_registry_bind (registry, name, &wl_seat_interface, 1);
  else if (strcmp (interface,
                   zwp_virtual_keyboard_manager_v1_interface.name) == 0)
    manager= wl_registry_bind (registry, name,
                               &zwp_virtual_keyboard_manager_v1_interface, 1);
}

static void
global_removed (void *data, struct wl_registry *registry, uint32_t name) {
  (void) data; (void) registry; (void) name;
}

static const struct wl_registry_listener registry_listener= {
  global_added, global_removed
};

static void
sync_with_compositor (void) {
  if (wl_display_roundtrip (display) < 0) {
    printf ("error lost the connection to the Wayland compositor\n");
    exit (1);
  }
}

/******************************************************************************
* Keys and modifiers
******************************************************************************/

static uint32_t
now_ms (void) {
  struct timespec ts;
  clock_gettime (CLOCK_MONOTONIC, &ts);
  return (uint32_t) (ts.tv_sec * 1000 + ts.tv_nsec / 1000000);
}

static void
send_modifiers (int force) {
  uint32_t m[4];
  m[0]= xkb_state_serialize_mods (state, XKB_STATE_MODS_DEPRESSED);
  m[1]= xkb_state_serialize_mods (state, XKB_STATE_MODS_LATCHED);
  m[2]= xkb_state_serialize_mods (state, XKB_STATE_MODS_LOCKED);
  m[3]= xkb_state_serialize_layout (state, XKB_STATE_LAYOUT_EFFECTIVE);
  if (force || memcmp (m, sent_mods, sizeof (m)) != 0) {
    zwp_virtual_keyboard_v1_modifiers (keyboard, m[0], m[1], m[2], m[3]);
    memcpy (sent_mods, m, sizeof (m));
  }
}

static void
send_key (xkb_keycode_t kc, int down) {
  // Wayland key codes are evdev codes; XKB key codes are evdev codes + 8
  zwp_virtual_keyboard_v1_key (keyboard, now_ms (), kc - 8,
                               down? WL_KEYBOARD_KEY_STATE_PRESSED:
                                     WL_KEYBOARD_KEY_STATE_RELEASED);
  xkb_state_update_key (state, kc, down? XKB_KEY_DOWN: XKB_KEY_UP);
  if (kc < 256) pressed[kc]= down;
  send_modifiers (0);
  wl_display_flush (display);
}

static void
release_all (void) {
  for (xkb_keycode_t kc= 0; kc < 256; kc++)
    if (pressed[kc]) send_key (kc, 0);
}

static int
find_keysym (xkb_keysym_t ks, xkb_keycode_t *kc, xkb_level_index_t *level) {
  // the key and the level (none, Shift, AltGr, Shift+AltGr) which give ks
  xkb_keycode_t lo= xkb_keymap_min_keycode (keymap);
  xkb_keycode_t hi= xkb_keymap_max_keycode (keymap);
  for (xkb_level_index_t l= 0; l < 4; l++)
    for (xkb_keycode_t k= lo; k <= hi; k++) {
      const xkb_keysym_t *syms;
      int n= xkb_keymap_key_get_syms_by_level (keymap, k, 0, l, &syms);
      for (int i= 0; i < n; i++)
        if (syms[i] == ks) {
          *kc= k;
          *level= l;
          return 1;
        }
    }
  return 0;
}

static xkb_keycode_t
key_of (const char *name) {
  // the key which gives the keysym name without modifiers, or 0
  xkb_keycode_t kc;
  xkb_level_index_t level;
  xkb_keysym_t ks= xkb_keysym_from_name (name, XKB_KEYSYM_NO_FLAGS);
  if (ks != XKB_KEY_NoSymbol && find_keysym (ks, &kc, &level) && level == 0)
    return kc;
  return 0;
}

static xkb_keysym_t
parse_keysym (const char *s) {
  if (s == NULL || strcmp (s, "-") == 0) return XKB_KEY_NoSymbol;
  if (s[0] == '0' && (s[1] == 'x' || s[1] == 'X'))
    return (xkb_keysym_t) strtoul (s, NULL, 16);
  return xkb_keysym_from_name (s, XKB_KEYSYM_NO_FLAGS);
}

/******************************************************************************
* Commands
******************************************************************************/

static int
load_layout (const char *layout, const char *variant, const char *options) {
  struct xkb_rule_names names= { "evdev", "pc105", layout, variant, options };
  struct xkb_keymap *km=
    xkb_keymap_new_from_names (context, &names, XKB_KEYMAP_COMPILE_NO_FLAGS);
  if (km == NULL) return 0;
  char *text= xkb_keymap_get_as_string (km, XKB_KEYMAP_FORMAT_TEXT_V1);
  size_t size= strlen (text) + 1;
  int fd= memfd_create ("tmkbd-keymap", MFD_CLOEXEC);
  if (fd < 0 || write (fd, text, size) != (ssize_t) size) {
    free (text);
    if (fd >= 0) close (fd);
    xkb_keymap_unref (km);
    return 0;
  }
  free (text);
  if (state != NULL) {
    release_all ();
    xkb_state_unref (state);
  }
  if (keymap != NULL) xkb_keymap_unref (keymap);
  keymap= km;
  state= xkb_state_new (km);
  zwp_virtual_keyboard_v1_keymap (keyboard, WL_KEYBOARD_KEYMAP_FORMAT_XKB_V1,
                                  fd, (uint32_t) size);
  close (fd);
  send_modifiers (1);
  snprintf (keymap_name, sizeof (keymap_name), "%s%s%s%s%s",
            layout, *variant? "(": "", variant, *variant? ")": "",
            *options? " +options": "");
  sync_with_compositor ();
  return 1;
}

static void
stroke (const char *mods, xkb_keysym_t ks, xkb_keysym_t dead) {
  static const char *modifier_keys[]= {
    "C", "Control_L", "A", "Alt_L", "S", "Shift_L", "M", "Super_L" };
  xkb_keycode_t kc, codes[8], dead_kc;
  xkb_level_index_t level, dead_level;
  int n= 0, dead_key= 0;  // 1: dead key then space, 2: dead key alone
  int cam= strpbrk (mods, "CAM") != NULL;
  int found= find_keysym (ks, &kc, &level);
  int has_dead= dead != XKB_KEY_NoSymbol &&
                find_keysym (dead, &dead_kc, &dead_level);
  char name[64];
  if (prefer_dead_keys && has_dead && dead_level <= 1 &&
      (!found || level >= 2)) {
    kc= dead_kc;
    level= dead_level;
    dead_key= cam? 2: 1;
  }
  else if (!found) {
    if (!has_dead || cam) {
      xkb_keysym_get_name (ks, name, sizeof (name));
      printf ("error keysym %s (0x%x) is not on the keyboard layout %s\n",
              name, ks, keymap_name);
      return;
    }
    kc= dead_kc;
    level= dead_level;
    dead_key= 1;
  }
  for (int i= 0; i < 8; i += 2)
    if (strchr (mods, modifier_keys[i][0]) != NULL) {
      xkb_keycode_t m= key_of (modifier_keys[i+1]);
      if (m == 0) {
        printf ("error no %s key on the keyboard layout %s\n",
                modifier_keys[i+1], keymap_name);
        return;
      }
      codes[n++]= m;
    }
  if ((level == 1 || level == 3) && strchr (mods, 'S') == NULL)
    codes[n++]= key_of ("Shift_L");
  if (level == 2 || level == 3) {
    xkb_keycode_t l3= key_of ("ISO_Level3_Shift");
    if (l3 == 0) {
      printf ("error AltGr (ISO_Level3_Shift) is not on the layout %s\n",
              keymap_name);
      return;
    }
    codes[n++]= l3;
  }
  for (int i= 0; i < n; i++) send_key (codes[i], 1);
  xkb_keysym_t sym= xkb_state_key_get_one_sym (state, kc);
  send_key (kc, 1);
  send_key (kc, 0);
  for (int i= n-1; i >= 0; i--) send_key (codes[i], 0);
  if (dead_key == 1) {
    xkb_keycode_t space= key_of ("space");
    send_key (space, 1);
    send_key (space, 0);
  }
  sync_with_compositor ();
  xkb_keysym_get_name (sym, name, sizeof (name));
  printf ("ok keycode=%u level=%u mods=", kc, level);
  for (int i= 0; i < n; i++) printf ("%s%u", i? ",": "", codes[i]);
  printf ("%s sym=%s%s\n", n? "": "-", name,
          dead_key == 1? " (dead key) + space":
          dead_key == 2? " (dead key)": "");
}

static const char *
field (char **args, int argc, int i) {
  if (i >= argc || strcmp (args[i], "-") == 0) return "";
  return args[i];
}

int
main (void) {
  setvbuf (stdout, NULL, _IOLBF, 0);
  display= wl_display_connect (NULL);
  if (display == NULL) {
    printf ("error cannot connect to the Wayland display (WAYLAND_DISPLAY=%s)\n",
            getenv ("WAYLAND_DISPLAY")? getenv ("WAYLAND_DISPLAY"): "");
    return 1;
  }
  struct wl_registry *registry= wl_display_get_registry (display);
  wl_registry_add_listener (registry, &registry_listener, NULL);
  sync_with_compositor ();
  if (seat == NULL || manager == NULL) {
    printf ("error the compositor does not provide %s\n", seat == NULL?
            "a seat": "zwp_virtual_keyboard_manager_v1 (use a compositor "
            "based on wlroots, such as sway)");
    return 1;
  }
  keyboard= zwp_virtual_keyboard_manager_v1_create_virtual_keyboard (manager,
                                                                     seat);
  context= xkb_context_new (XKB_CONTEXT_NO_FLAGS);
  const char *dead_keys= getenv ("TMKBD_DEAD_KEYS");
  prefer_dead_keys= dead_keys != NULL && strcmp (dead_keys, "prefer") == 0;
  const char *layout = getenv ("TMKBD_XKB_LAYOUT");
  const char *variant= getenv ("TMKBD_XKB_VARIANT");
  const char *options= getenv ("TMKBD_XKB_OPTIONS");
  if (context == NULL ||
      !load_layout (layout && *layout? layout: "us",
                    variant? variant: "", options? options: "")) {
    printf ("error cannot compile the keymap %s(%s)\n",
            layout? layout: "us", variant? variant: "");
    return 1;
  }
  printf ("ready keymap %s\n", keymap_name);

  char line[1024];
  while (fgets (line, sizeof (line), stdin) != NULL) {
    char *args[8];
    int argc= 0;
    for (char *t= strtok (line, " \t\r\n"); t != NULL && argc < 8;
         t= strtok (NULL, " \t\r\n"))
      args[argc++]= t;
    if (argc == 0) continue;
    if (strcmp (args[0], "stroke") == 0 && argc >= 3)
      stroke (args[1], parse_keysym (args[2]),
              parse_keysym (argc >= 4? args[3]: NULL));
    else if (strcmp (args[0], "reset") == 0) {
      release_all ();
      sync_with_compositor ();
      printf ("ok reset, keymap %s\n", keymap_name);
    }
    else if (strcmp (args[0], "layout") == 0 && argc >= 2) {
      if (load_layout (field (args, argc, 1), field (args, argc, 2),
                       field (args, argc, 3)))
        printf ("ok keymap %s\n", keymap_name);
      else printf ("error cannot compile the keymap %s\n", args[1]);
    }
    else if (strcmp (args[0], "quit") == 0) break;
    else printf ("error bad command: %s\n", args[0]);
  }
  release_all ();
  zwp_virtual_keyboard_v1_destroy (keyboard);
  wl_display_roundtrip (display);
  wl_display_disconnect (display);
  return 0;
}
