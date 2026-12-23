/******************************************************************************
* MODULE     : QTMKeyboardEvent.cpp
* DESCRIPTION: Qt TeXmacs keyboard event handling class, that converts
*              Qt key events into TeXmacs key combinations.
* COPYRIGHT  : (C) 2024 Massimiliano Gubinelli, Grégoire Lecerf, Liza Belos
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "QTMKeyboardEvent.hpp"

#include <QApplication>
#include <QLocale>
#include "analyze.hpp"
#include "basic.hpp"
#include "boot.hpp"
#include "converter.hpp"
#ifdef Q_OS_MAC
#include "MacOS/mac_utilities.h"
#endif
#ifdef Q_OS_WIN
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>
#endif

#if QT_VERSION < 0x050000
inline bool inputMethodIsNotAnyTerritory() {
  return QLocale::system().country() != QLocale::AnyCountry;
}
#elif QT_VERSION < 0x060000
inline bool inputMethodIsNotAnyTerritory() {
  return QApplication::inputMethod()->locale().country() 
         != QLocale::AnyCountry;
}
#else
inline bool inputMethodIsNotAnyTerritory() {
  return QApplication::inputMethod()->locale().territory()
         != QLocale::AnyTerritory;
}
#endif

void QTMKeyboardEvent::printDebugInformations() const {
  debug_qt << "keypressed" << LF;
  int key = mEvent.key();
  debug_qt << "key  : " << key << LF;
  debug_qt << "text : " << mEvent.text().toUtf8().data() << LF;
#if QT_VERSION >= 0x060000      
  debug_qt << "count: " << mEvent.text().size() << LF;
#else
  debug_qt << "count: " << mEvent.text().count() << LF;
#endif
  debug_qt << "unic : " << (mEvent.text().isEmpty() ? 0 : mEvent.text().data()[0].unicode()) << LF;

#ifdef OS_MINGW
  debug_qt << "nativeScanCode: " << mEvent.nativeScanCode() << LF; 
  debug_qt << "nativeVirtualKey: " << mEvent.nativeVirtualKey() << LF;
  debug_qt << "nativeModifiers: " << mEvent.nativeModifiers() << LF;
#endif
  if (isShift()) debug_qt << "shift" << LF;
  if (isMeta()) debug_qt << "meta" << LF;
  if (isControl()) debug_qt << "control" << LF;
  if (isKeyPad()) debug_qt << "keypad" << LF;
  if (isAlt()) debug_qt << "alt" << LF;
}

void QTMKeyboardEvent::patchForMingw() {
#ifdef OS_MINGW
  /* "Qt::Key_AltGr On Windows, when the KeyDown event for this key is sent,
  * the Ctrl+Alt modifiers are also set." (excerpt from Qt doc)
  * However the AltGr key is used to obtain many symbols 
  * which should not be regarded as C-A- shortcuts.
  * (e.g. \ or @ on a French keyboard) 
  * 
  * Hence, when "native modifiers" are (ControlLeft | AltRight) 
  * we clear Qt's Ctrl+Alt modifiers
  */
  quint32 controlAlt = ControlLeft | AltRight;
  if ((mEvent.nativeModifiers() & controlAlt) == controlAlt) {
    if (DEBUG_QT && DEBUG_KEYBOARD) {
      debug_qt << "assuming it's an AltGr key code" << LF;
    }
#ifdef Q_OS_WIN
    if (QTM_QT6_KEYBOARD) {
      if ((mEvent.nativeModifiers() & AltLeft) == 0) removeAlt();
      if ((mEvent.nativeModifiers() & ControlRight) == 0) removeControl();
      return;
    }
#endif
    removeAlt();
    removeControl();
  }
#endif
}

bool QTMKeyboardEvent::patchForShift() {
  bool shifted = unic < 32 && isAscii();
#ifdef Q_OS_WIN
  shifted = (shifted && unic > 0) 
          || (unic > 0 && unic < 255 && mKey > 32 && isShift() && isControl());
#endif
#ifdef Q_OS_MAC
  if (QTM_QT6_KEYBOARD) {
    shifted = (shifted && unic > 0) 
            || (unic > 0 && unic < 255 && mKey > 32 && isShift() && isMeta());
  }
#endif

  if (!shifted) {
    return false;
  }
  // NOTE: For some reason, the 'shift' modifier key is not applied
  // to 'key' when 'control' is pressed as well.  We perform some
  // dirty hacking to figure out the right shifted variant of a key
  // by ourselves...
  bool upcase = is_upcase((char) mKey);

  if (upcase && !isShift()) {
      mKey= (int) locase ((char) mKey);
  }

  if (!upcase && mKeyboard.hasShiftPreference (kc) && isShift() && isControl()) {
    string pref= mKeyboard.getShiftPreference (kc);
    if (N(pref) > 0) mKey= (int) (unsigned char) pref [0];
    if (DEBUG_QT && DEBUG_KEYBOARD) {
      debug_qt << "Control+Shift " << kc << " -> " << mKey << LF;
    }
  }
  removeShift();
  mTexmacsKeyCombination= string ((char) mKey);
  return true;
  
}

void QTMKeyboardEvent::computeUnicodeToCork() {
  switch (unic) {
    case 96:   mTexmacsKeyCombination= "`"; 
    // unicode to cork conversion not appropriate for this case...
#ifdef Q_OS_MAC
    // CHECKME: are these two MAC exceptions really needed?
      if (isAlt()) mTexmacsKeyCombination= "grave";
#endif
      break;
    case 168:  mTexmacsKeyCombination= "umlaut"; break;
    case 180:  mTexmacsKeyCombination= "acute"; break;
      // the following combining characters should be caught by qtdeadmap
    case 0x300: mTexmacsKeyCombination= "grave"; break;
    case 0x301: mTexmacsKeyCombination= "acute"; break;
    case 0x302: mTexmacsKeyCombination= "hat"; break;
    case 0x308: mTexmacsKeyCombination= "umlaut"; break;
    case 0x33e: mTexmacsKeyCombination= "tilde"; break;
    default:
      QByteArray buf= nss.toUtf8();
      string rr (buf.constData(), buf.size());
      string tstr= utf8_to_cork (rr);
      // HACK! The encodings defined in langs/encoding and which
      // utf8_to_cork uses (via the converters loaded in
      // converter_rep::load()), enclose the texmacs symbols in "< >", 
      // but this format is not used for keypresses, so we must remove
      // them.
      int len= N (tstr);
      if (len >= 2 && tstr[0] == '<' && tstr[1] != '#' && tstr[len-1] == '>') {
        mTexmacsKeyCombination= tstr (1, len-1);
      }
      else {
        mTexmacsKeyCombination= tstr;
      }
      if (mTexmacsKeyCombination == "less") {
        mTexmacsKeyCombination= "<";
      }
      else if (mTexmacsKeyCombination == "gtr") {
        mTexmacsKeyCombination= ">";
      }
  }
}

void QTMKeyboardEvent::patchForMac() {
  bool modifiersAlt = isAlt();
#if QT_VERSION >= 0x060000
  modifiersAlt = modifiersAlt && inputMethodIsNotAnyTerritory();
#endif
  if (!modifiersAlt) {
    return;
  }

  bool mustAlter = mKey >= 32 && mKey < 128 && (
                      N(mTexmacsKeyCombination) != 1 
                      || ((int) (unsigned char) mTexmacsKeyCombination[0]) < 32 
                      || ((int) (unsigned char) mTexmacsKeyCombination[0]) >= 128
                   );
  // todo : check commit 14560
#if QT_VERSION < 0x060000
  mustAlter = mustAlter 
            && ((mModifiers & (Qt::MetaModifier + Qt::ControlModifier)) == 0);
#endif
  if (mustAlter) {
    if (!isShift() && isUpcase()) {
      toLower();
    }
    mKeyboard.composemap()(mKey) = mTexmacsKeyCombination;
    mTexmacsKeyCombination= string ((char) mKey);
  }
  else {
    removeAlt();
  }
}

void
QTMKeyboardEvent::handleKeyboardByTexmacs() {
    // We need to use text(): Alt-{5,6,7,8,9} are []|{} under MacOS, etc.
  nss = mEvent.text();
  kc  = mEvent.nativeVirtualKey();
  if (nss.size() == 0) {
    unic = 0;
  } else {
    unic= nss.data()[0].unicode();
  }

  if (unic > 32 && unic < 255 && 
      isShift() && !isControl() && !isAlt() && !isMeta()) {
    mKeyboard.setShiftPreference (kc, (char) unic);
  }

  if (patchForShift()) {
    return;
  }

  computeUnicodeToCork();

#ifdef Q_OS_MAC
  patchForMac();
#endif

  removeShift();
      
}

void QTMKeyboardEvent::computeModifiers() {
  if (isShift()) {
    mTexmacsKeyCombination= "S-" * mTexmacsKeyCombination;
  }
#if defined(Q_OS_MAC) && QT_VERSION >= 0x060000
  if (inputMethodIsNotAnyTerritory()) {
    if (isAlt()) {
      mTexmacsKeyCombination= "A-" * mTexmacsKeyCombination;
    }
  }
#else
  if (isAlt()) {
    mTexmacsKeyCombination= "A-" * mTexmacsKeyCombination;
  }
#endif
  //if (isKeyPad()) mTexmacsKeyCombination= "K-" * mTexmacsKeyCombination;
#ifdef Q_OS_MAC
  if (isMeta()) {
    // The "Control" key
    mTexmacsKeyCombination= "C-" * mTexmacsKeyCombination;
  }
  if (isControl()) {
    // The "Command" key
    mTexmacsKeyCombination= "M-" * mTexmacsKeyCombination;
  }
#else
  if (isControl()) {
    mTexmacsKeyCombination= "C-" * mTexmacsKeyCombination;
  }
  if (isMeta()) {
    // The "Windows" key
    mTexmacsKeyCombination= "M-" * mTexmacsKeyCombination;
  }
#endif
}
    

#ifdef Q_OS_MAC
/******************************************************************************
* Command and Control combinations under MacOS (Qt 6)
*******************************************************************************
* The text of the Qt key events does not tell which character was typed in
* combination with Command or Control: some layouts ignore Shift when Command
* is pressed (Command+Shift+1 gives "1" with the "U.S. International - PC"
* layout), dead keys give no text or a spacing accent as key (U+02C6 for
* Control+Shift+6), and Control+Option+key gives the text of Control+key.
* The character is therefore computed from the native key code, with the
* current keyboard layout:
*   - Shift is applied ("M-!" for Command+Shift+1, "M-Z" for Command+Shift+z),
*     unless the key gives the same character with and without Shift;
*   - dead keys give the character typed with "dead key, space" ("C-^");
*   - like in patchForMac, Option is dropped when it gives an ASCII character
*     (like "[" with some European layouts); otherwise "A-" is kept and the
*     character is the one typed without Option ("M-A-]").
******************************************************************************/

static bool
mac_is_printable_ascii (string s) {
  return N(s) == 1 && s[0] > ' ' && s[0] < '\177';
}

static string
mac_key_name (string s) {
  if (mac_is_printable_ascii (s)) return s;
  string t= utf8_to_cork (s);
  int n= N(t);
  if (n >= 2 && t[0] == '<' && t[1] != '#' && t[n-1] == '>') t= t (1, n-1);
  return t;
}

bool
QTMKeyboardEvent::handleMacCommandKey () {
  if (!isControl () && !isMeta ()) return false;
  // events without native information (e.g. sent by the native menus)
  if (mEvent.nativeModifiers () == 0) return false;
  int code= (int) mEvent.nativeVirtualKey ();
  bool command= isControl ();
  if (isAlt ()) {
    string opt= mac_key_character (code, isShift (), true, false, false);
    if (mac_is_printable_ascii (opt)) {
      removeAlt ();
      removeShift ();
      mTexmacsKeyCombination= opt;
      return true;
    }
  }
  string plain= mac_key_character (code, false, false, command, true);
  if (!mac_is_printable_ascii (plain)) {
    // non latin layouts usually type latin letters when Command is pressed
    string latin= mac_key_character (code, false, false, true, true);
    if (mac_is_printable_ascii (latin)) {
      plain= latin;
      command= true;
    }
  }
  if (plain == "") return false;
  string c= plain;
  if (isShift ()) {
    string shifted;
    if (N(plain) == 1 && is_locase (plain[0]))
      shifted= string (upcase (plain[0]));
    else {
      if (command) shifted= mac_key_character (code, true, false, true, true);
      if (shifted == "" || shifted == plain)
        shifted= mac_key_character (code, true, false, false, true);
    }
    if (shifted != "" && shifted != plain) {
      c= shifted;
      removeShift ();
    }
  }
  mTexmacsKeyCombination= mac_key_name (c);
  if (DEBUG_QT && DEBUG_KEYBOARD)
    debug_qt << "mac key " << code << " -> " << mTexmacsKeyCombination << LF;
  return mTexmacsKeyCombination != "";
}
#endif

#ifdef Q_OS_WIN
/******************************************************************************
* Ctrl, Alt and Meta combinations under Windows (Qt 6)
*******************************************************************************
* The text of Qt key events does not reliably give the character typed with
* Ctrl, Alt or Meta: Ctrl+Alt+M gives "M", Ctrl+Alt+= gives "times"/"}" on
* US-International/AZERTY, Ctrl+* on AZERTY gives U+001C ("\"), and dead keys
* leave a pending accent in the Windows keyboard state buffer that leaks into
* the next keystroke.  Translate the native virtual key using ToUnicodeEx
* with flag 0x4 (do not alter keyboard state); dead keys combined with
* Ctrl/Alt/Meta are intercepted in QTMWidget.cpp's native event filter before
* QWindowsKeyMapper can pollute the thread dead-key buffer.
******************************************************************************/

static QString
win_translate_vk (UINT vk, UINT scan, bool shift, bool altgr) {
  BYTE state[256]= { 0 };
  if (shift) state[VK_SHIFT]= 0x80;
  if (altgr) {
    state[VK_CONTROL]= 0x80;
    state[VK_MENU]= 0x80;
  }
  WCHAR buf[8]= { 0 };
  HKL hkl= GetKeyboardLayout (0);
  int n= ToUnicodeEx (vk, scan, state, buf, 8, 0x4, hkl);
  if (n < 0)
    return QString::fromWCharArray (buf, -n);
  if (n > 0)
    return QString::fromWCharArray (buf, n);
  return QString ();
}

static string
win_key_name (const QString& q) {
  if (q.size () == 1) {
    unsigned short u= q[0].unicode ();
    if (u > ' ' && u < 127)
      return string ((char) u);
    if (u == 168) return "umlaut";
    if (u == 180) return "acute";
    if (u == 0x300) return "grave";
    if (u == 0x301) return "acute";
    if (u == 0x302) return "hat";
    if (u == 0x308) return "umlaut";
    if (u == 0x33e) return "tilde";
  }
  QByteArray buf= q.toUtf8 ();
  string rr (buf.constData (), buf.size ());
  string tstr= utf8_to_cork (rr);
  int len= N (tstr);
  if (len >= 2 && tstr[0] == '<' && tstr[1] != '#' && tstr[len - 1] == '>')
    tstr= tstr (1, len - 1);
  if (tstr == "less") return "<";
  if (tstr == "gtr") return ">";
  return tstr;
}

bool
QTMKeyboardEvent::handleWinCommandKey () {
  if (!isControl () && !isAlt () && !isMeta ()) return false;
  UINT vk= (UINT) mEvent.nativeVirtualKey ();
  if (vk == 0) return false;
  UINT scan= (UINT) mEvent.nativeScanCode ();
  bool altgr= false;
#ifdef OS_MINGW
  const quint32 controlAlt= ControlLeft | AltRight;
  altgr= (mEvent.nativeModifiers () & controlAlt) == controlAlt;
#endif
  QString plain= win_translate_vk (vk, scan, false, altgr);
  if (plain.isEmpty ()) return false;
  QString c= plain;
  if (isShift ()) {
    QString shifted= win_translate_vk (vk, scan, true, altgr);
    if (!shifted.isEmpty () && shifted != plain) {
      c= shifted;
      removeShift ();
    }
  }
  mTexmacsKeyCombination= win_key_name (c);
  if (DEBUG_QT && DEBUG_KEYBOARD)
    debug_qt << "win key " << (int) vk << " -> " << mTexmacsKeyCombination << LF;
  return mTexmacsKeyCombination != "";
}
#endif

#ifdef QTM_XKB_KEYBOARD
/******************************************************************************
* Dead keys with Control, Alt or Meta under X11 and Wayland (Qt 6)
*******************************************************************************
* Qt gives the dead keys of the keyboard layout as Qt::Key_Dead_* keys
* without text, which the dead map turns into accent prefixes ("hat",
* "umlaut", ...).  Combined with Control, Alt or Meta (the Windows key), they
* rather give the character typed with "dead key, space", like under MacOS
* and Windows: "A-^" for Alt and the ^ dead key of a French keyboard, "M-\""
* for Meta, Shift and the ' dead key of the U.S. International layout.  The
* input method usually takes the presses of these keys: see QTMWidget.cpp.
******************************************************************************/

bool
QTMKeyboardEvent::handleXkbDeadKey () {
  switch (mKey) {
  case Qt::Key_Dead_Grave: mTexmacsKeyCombination= "`"; break;
  case Qt::Key_Dead_Acute: mTexmacsKeyCombination= "'"; break;
  case Qt::Key_Dead_Circumflex: mTexmacsKeyCombination= "^"; break;
  case Qt::Key_Dead_Tilde: mTexmacsKeyCombination= "~"; break;
  case Qt::Key_Dead_Diaeresis: mTexmacsKeyCombination= "\""; break;
  default: return false;
  }
  removeShift ();
  return true;
}
#endif

void QTMKeyboardEvent::handleKeyboardEvent() {
  if (DEBUG_QT && DEBUG_KEYBOARD) {
    printDebugInformations();
  }

  patchForMingw();

#ifdef Q_OS_WIN
  if (QTM_QT6_KEYBOARD &&
      (isControl () || isAlt () || isMeta ()) &&
      !mKeyboard.keymap ()->contains (mKey) &&
      handleWinCommandKey ()) {
    if (mTexmacsKeyCombination == "") return;
    computeModifiers ();
    return;
  }
#endif

#ifdef QTM_XKB_KEYBOARD
  if (QTM_QT6_KEYBOARD &&
      (isControl () || isAlt () || isMeta ()) &&
      handleXkbDeadKey ()) {
    computeModifiers ();
    return;
  }
#endif

  if (!handleQtKeyAny()) {
#ifdef Q_OS_MAC
    if (!QTM_QT6_KEYBOARD ||
        !handleMacCommandKey ())
#endif
    handleKeyboardByTexmacs();
  }

  if (mTexmacsKeyCombination == "") return;

  computeModifiers();
}


bool QTMKeyboardEvent::handleQtKeyAny () {
    if (handleQtKeyMap ()) {
        return true;
    }
    return handleQtDeadMap ();
}

bool QTMKeyboardEvent::handleQtKeyMap () {
  if (!mKeyboard.keymap()->contains (mKey)) {
    return false;
  }
  mTexmacsKeyCombination = mKeyboard.keymap()[mKey];
#if defined(OS_MINGW) && QT_VERSION >= 0x060000
  // e.g. azerty keyboard: AltGr tilde followed by Space
  if (mKey == 32 && mEvent.text() != " ") {
    QByteArray buf = mEvent.text().toUtf8();
    mTexmacsKeyCombination = string (buf.data(), buf.size());
  }
#endif
  return true;
}

bool QTMKeyboardEvent::handleQtDeadMap () {
  if (!mKeyboard.deadmap()->contains(mKey)) {
    return false;
  }
  removeShift();
  mTexmacsKeyCombination = mKeyboard.deadmap()[mKey];
  return true;
}
