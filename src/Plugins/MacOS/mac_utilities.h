/******************************************************************************
 * MODULE     : mac_utilities.h
 * DESCRIPTION: Cocoa related utilites (also for TeXmacs/Qt)
 * COPYRIGHT  : (C) 2010  Massimiliano Gubinelli
 *******************************************************************************
 * This software falls under the GNU general public license version 3 or later.
 * It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
 * in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
 ******************************************************************************/

#ifndef MAC_UTILITIES_H
#define MAC_UTILITIES_H

#include "string.hpp"

bool mac_alternate_startup();

void mac_begin_remote();
void mac_end_remote();
void mac_remote_button (string button, bool pressed);
#if QT_VERSION < 0x060000
double mac_screen_scale_factor();
#endif
void mac_fix_yosemite_bug();

void mac_begin_server ();
void mac_end_server ();

#ifdef QTTEXMACS
class QWidget;
// Title bar integration for the tabbed main window (QTMMainTabWindow)
void mac_setup_tab_window_title_bar (QWidget* widget);
bool mac_title_bar_metrics (QWidget* widget, int& height, int& buttons_right);
void mac_title_bar_double_click (QWidget* widget);
// Placement of Qt tool tips (in points)
double mac_tooltip_cursor_height ();
double mac_tooltip_raise ();
// Character (UTF-8) typed by the key with the given native key code in the
// current keyboard layout, when only the given modifiers are pressed.  If
// complete_dead_keys holds, dead keys give the character typed when they are
// followed by a space.  Returns "" if the key does not give any character.
string mac_key_character (int keycode, bool shift, bool option, bool command,
                          bool complete_dead_keys);
#endif

#endif // MAC_UTILITIES_H
