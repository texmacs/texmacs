
/******************************************************************************
* MODULE     : QTMWidget.cpp
* DESCRIPTION: QT Texmacs widget class
* COPYRIGHT  : (C) 2008 Massimiliano Gubinelli and Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "QTMWidget.hpp"
#include "qt_gui.hpp"
#include "tm_window.hpp"
#include "qt_utilities.hpp"
#include "qt_simple_widget.hpp"
#if QT_VERSION >= 0x060000
#include "QTMMainTabWindow.hpp"
#endif
#include "converter.hpp"
#include "boot.hpp"
#include "scheme.hpp"
#include "new_view.hpp"
#include "editor.hpp"
#include "Interface/edit_graphics.hpp"
#include "qt_renderer.hpp"
#include "QTMApplication.hpp"
#include "QTMKeyboardEvent.hpp"

#include "config.h"

#include <QDebug>
#include <QEvent>
#include <QResizeEvent>
#include <QKeyEvent>
#include <QPaintEvent>
#include <QMouseEvent>
#include <QFocusEvent>
#include <QPainter>
#include <QApplication>

#ifdef OS_ANDROID
#include <QScrollBar>
#include <QScroller>
#endif

#include <QBuffer>
#include <QMimeData>
#include <QByteArray>
#include <QImage>
#include <QUrl>
#include <QFileInfo>

static long int QTMWcounter = 0; // debugging hack

/*! Constructor.
 
  \param _parent The parent QWidget.
  \param _tmwid the TeXmacs widget who owns this object.
 */
QTMWidget::QTMWidget (QWidget* _parent, qt_widget _tmwid)
: QTMScrollView (_parent), tmwid (_tmwid),  imwidget (NULL),
  preediting (false), hasMousePress (false), haveFirstTouchPoint (false),
  ignoreNextTouchEvents (false)
{
  setObjectName (to_qstring ("QTMWidget" * as_string (QTMWcounter++)));// What is this for? (maybe only debugging?)
  if (is_nil (tmwid) || tm_widget()->is_editor_widget ()) {
    setFocusPolicy (Qt::StrongFocus);
    setAttribute (Qt::WA_InputMethodEnabled);
  } else {
    setFocusPolicy (Qt::NoFocus);
  }
#ifdef OS_ANDROID
  setAttribute(Qt::WA_AcceptTouchEvents);
  setAttribute(Qt::WA_TouchPadAcceptSingleTouchEvents);
#endif
  surface ()->setMouseTracking (true);
  surface ()->setAcceptDrops (true);

#ifdef OS_ANDROID
  QScroller::grabGesture(this, QScroller::TouchGesture);
#endif
  grabGesture (Qt::PanGesture);
  grabGesture (Qt::PinchGesture);
  grabGesture (Qt::SwipeGesture);

#if (QT_VERSION >= QT_VERSION_CHECK(5,9,0))
  surface ()->setTabletTracking (true);
  for (QWidget *parent = surface()->parentWidget();
       parent != nullptr; parent = parent->parentWidget())
    parent->setTabletTracking(true);
#endif

  if (DEBUG_QT)
    debug_qt << "Creating " << from_qstring(objectName()) << " of widget "
             << (tm_widget() ? tm_widget()->type_as_string() : "NULL") << LF;
  //part 1/2 of the fix for 43373
  if (!isEmbedded ())
    QApplication::postEvent(this, new QFocusEvent(QEvent::FocusIn, Qt::OtherFocusReason));
}

QTMWidget::~QTMWidget () {
  if (DEBUG_QT)
    debug_qt << "Destroying " << from_qstring(objectName()) << " of widget "
             << (tm_widget() ? tm_widget()->type_as_string() : "NULL") << LF;
  detachSurface ();
}

bool
QTMWidget::isEmbedded () const {
  return !is_nil (tmwid) && tm_widget() -> is_embedded_widget ();
}

qt_simple_widget_rep*
QTMWidget::tm_widget () const { 
  return concrete_simple_widget (tmwid); 
}

void 
QTMWidget::scrollContentsBy (int dx, int dy) {
  QTMScrollView::scrollContentsBy (dx,dy);
  the_gui->force_update();
  // we force an update of the internal state to be in sync with the moving
  // scrollbars
}

void 
QTMWidget::resizeEvent (QResizeEvent* event) {
  (void) event;
#if QT_VERSION >= 0x060000
  checkDprChange();
#endif
  // Is this ok?
  //coord2 s = from_qsize (event->size());
  //the_gui -> process_resize (tm_widget(), s.x1, s.x2);

  // the_gui->force_update();

  //FIXME: I would like to have a force_update here but this causes a failed
  //assertion in TeXmacs since the at the boot not every internal structure is
  //initialized at this point. It seems not too difficult to fix but I
  //postpone this to discuss with Joris. 
  //
  //Not having a force_update results in some lack of sync of the surface
  //while the user is actively resizing with the mouse.
}

void
QTMWidget::resizeEventBis () {
  if (is_nil (tmwid) || !surface()) return;
  coord2 s = from_qsize (surface()->size());
  the_gui -> process_resize (tm_widget(), s.x1, s.x2);
  if (!tm_widget()->is_editor_widget ()) {
    tm_widget()->invalidate_all ();
  }
}

/*!
 In the current implementation repainting takes place during the call to
 the widget's repaint_invalid_regions() method in the_gui::update. All
 we have to do is to take the backing store and put it on screen according
 to the QRegion marked invalid. 
 CHECK: Maybe just putting onscreen all the region bounding rectangles might 
 be less expensive.
*/
#if QT_VERSION >= 0x060000
void
QTMWidget::surfacePaintEvent (QPaintEvent *event, QWidget *surfaceWidget) {
  (void) surfaceWidget;
  if (is_nil (tmwid) || !surface() || !tm_widget()->backingPixmap) return;
  if (checkDprChange()) return;
  QPainter p (surface());
  qreal pixel_ratio= lastPixelRatio;
  QRegion reg= event->region();
  QRegion::const_iterator it;
  QRectF qr;
  for (it= reg.begin (); it != reg.end (); ++it) {
    qr= *it;
    p.drawPixmap (qr, *(tm_widget()->backingPixmap),
		  QRectF (pixel_ratio * qr.x(),
			  pixel_ratio * qr.y(),
			  pixel_ratio * qr.width(),
			  pixel_ratio * qr.height()));
  }
}

bool
QTMWidget::checkDprChange() {
  if (!surface()) return false;
  double currentPixelRatio= surface()->devicePixelRatio();
  if (lastPixelRatio == 0.0) {
    lastPixelRatio = currentPixelRatio;;
    return false;
  }
  if (lastPixelRatio == currentPixelRatio) {
    return false;
  }
  lastPixelRatio = currentPixelRatio;
  //cout << "QTMWidget " << (long) this
  //     << ", device pixel ratio changed to " << lastPixelRatio << LF;
  devicePixelRatioChanged();
  return true;
}

void
QTMWidget::devicePixelRatioChanged () {
  array<url> v= get_all_views ();
  for (int i= 0; i < N(v); i++) {
    editor ed= view_to_editor (v[i]);
    if (!is_nil (ed) &&
	(qt_simple_widget_rep*) (ed.operator->()) == tm_widget()) {
      ed->suspend ();
      tm_widget()->invalidate_all();
      ed->resume ();
      needs_update();
      break;
    }
  }
}

#else

#define REDRAW_EVERYTHING 1

#if REDRAW_EVERYTHING
void
QTMWidget::paintEvent (QPaintEvent* event) {
  (void) event;
  if (is_nil (tmwid) || !surface() || !tm_widget()->backingPixmap) return;
  QPainter p (surface());
  p.drawPixmap (QRect (0, 0, surface()->width(), surface()->height()),
                *(tm_widget()->backingPixmap),
                QRect (0, 0, surface()->width()  * retina_factor,
                             surface()->height() * retina_factor));
}
#else
void
QTMWidget::paintEvent (QPaintEvent* event) {
  if (is_nil (tmwid) || !surface() || !tm_widget()->backingPixmap) return;
  QPainter p (surface());
  QVector<QRect> rects = event->region().rects();
  for (int i = 0; i < rects.count(); ++i) {
    QRect qr = rects.at (i);
    p.drawPixmap (QRect (qr.x(), qr.y(), qr.width(), qr.height()),
                  *(tm_widget()->backingPixmap),
                  QRect (retina_factor * qr.x(),
                         retina_factor * qr.y(),
                         retina_factor * qr.width(),
                         retina_factor * qr.height()));
  }
}
#endif

#endif

void
setShiftPreference (int key_code, char shifted) {
  set_user_preference ("shift-" * as_string (key_code), string (shifted));
}

bool
hasShiftPreference (int key_code) {
  return has_user_preference ("shift-" * as_string (key_code));
}

string
getShiftPreference (char key_code) {
  return get_user_preference ("shift-" * as_string (key_code));
}

void
QTMWidget::keyPressEvent (QKeyEvent* event) {
  QTMKeyboardEvent ke (tmapp()->keyboard(), *event);
  string r = ke.texmacsKeyCombination();
  if (r == "") {
    if (DEBUG_QT && DEBUG_KEYBOARD) debug_qt << "key press: unhandled key" << LF;
    return;
  }
  if (DEBUG_QT && DEBUG_KEYBOARD) debug_qt << "key press: " << r << LF;
  the_gui->process_keypress (tm_widget(), r, texmacs_time());

}

static unsigned int
mouse_state (QMouseEvent* event, bool flag) {
  unsigned int i= 0;
  Qt::MouseButtons bstate= event->buttons ();
  Qt::MouseButton  tstate= event->button ();
  Qt::KeyboardModifiers kstate= event->modifiers ();
  if (flag) bstate= bstate | tstate;
  if ((bstate & Qt::LeftButton     ) != 0) i += 1;
#if QT_VERSION < 0x060000
    if ((bstate & Qt::MidButton      ) != 0) i += 2;
#else
    if ((bstate & Qt::MiddleButton   ) != 0) i += 2;
#endif
  if ((bstate & Qt::RightButton    ) != 0) i += 4;
  if ((bstate & Qt::XButton1       ) != 0) i += 8;
  if ((bstate & Qt::XButton2       ) != 0) i += 16;
#ifdef Q_OS_MAC
    // We emulate right and middle clicks with ctrl and option, but we pass the
    // modifiers anyway: old code continues to work and new one can use them.
  if ((kstate & Qt::MetaModifier   ) != 0) i = 1024+4; // control key
  if ((kstate & Qt::AltModifier    ) != 0) i = 2048+2; // option key
  if ((kstate & Qt::ShiftModifier  ) != 0) i += 256;
  if ((kstate & Qt::ControlModifier) != 0) i += 4096;   // cmd key
#else
  if ((kstate & Qt::ShiftModifier  ) != 0) i += 256;
  if ((kstate & Qt::ControlModifier) != 0) i += 1024;
  if ((kstate & Qt::AltModifier    ) != 0) i += 2048;
  if ((kstate & Qt::MetaModifier   ) != 0) i += 4096;
#endif
  return i;
}

static string
mouse_decode (unsigned int mstate) {
  if (mstate & 2) return "middle";
  else if (mstate & 4) return "right";
    // we check for left clicks after the others for macos (see ifdef in mouse_state)
  else if (mstate & 1) return "left";
  else if (mstate & 8) return "up";
  else if (mstate & 16) return "down";
  return "unknown";
}

void
QTMWidget::kbdEvent (int key, Qt::KeyboardModifiers mods, const QString& s) {
  QKeyEvent ev (QEvent::KeyPress, key, mods, s);
  keyPressEvent (&ev);
}

#ifdef QTM_XKB_KEYBOARD
static void xkb_filter_commit (QString& commit, QString const & preedit);
#endif

void
QTMWidget::inputMethodEvent (QInputMethodEvent* event) {
  QString const & preedit_string = event->preeditString();
  QString commit_string = event->commitString();
#ifdef QTM_XKB_KEYBOARD
  xkb_filter_commit (commit_string, preedit_string);
#endif

  if (!commit_string.isEmpty()) {
    bool done= false;
#ifdef OS_MACOS
#if (QT_VERSION < 0x050000)
    // NOTE: this hack is only needed for Qt4 under MacOS,
    // but it only works for standard US keyboards
    done= true;
    string s= from_qstring (commit_string);
    Qt::KeyboardModifiers SA= Qt::ShiftModifier | Qt::AltModifier;
    if (s == "\17") kbdEvent (36, Qt::AltModifier, commit_string);
    else if (s == "<ddagger>") kbdEvent (38, Qt::AltModifier, commit_string);
    else if (s == "<leq>") kbdEvent (44, Qt::AltModifier, commit_string);
    else if (s == "<geq>") kbdEvent (46, Qt::AltModifier, commit_string);
    else if (s == "<trademark>") kbdEvent (50, Qt::AltModifier, commit_string);
    else if (s == "<infty>") kbdEvent (53, Qt::AltModifier, commit_string);
    else if (s == "<ldots>") kbdEvent (59, Qt::AltModifier, commit_string);
    else if (s == "<#20AC>") kbdEvent (64, Qt::AltModifier, commit_string);
    else if (s == "<partial>") kbdEvent (68, Qt::AltModifier, commit_string);
    else if (s == "<#192>") kbdEvent (70, Qt::AltModifier, commit_string);
    else if (s == "<dagger>") kbdEvent (84, Qt::AltModifier, commit_string);
    else if (s == "<sqrt>") kbdEvent (86, Qt::AltModifier, commit_string);
    else if (s == "\35") kbdEvent (94, Qt::AltModifier, commit_string);
    else if (s == "\31") kbdEvent (66, SA, commit_string);
    else if (s == "<lozenge>") kbdEvent (89, SA, commit_string);
    else done= false;
#endif
#endif
    
    if (!done) {
      if (DEBUG_QT)
        debug_qt << "IM committing: " << commit_string.toUtf8().data() << LF;
      if (preediting || get_preference ("speech", "off") == "off")
        for (int i = 0; i < commit_string.size(); ++i)
          kbdEvent (0, Qt::NoModifier, commit_string[i]);
      else {
        string s= "speech:" * from_qstring (commit_string);
        kbdEvent (0, Qt::NoModifier, to_qstring (s));
      }
    }
  }
  
  if (DEBUG_QT)
    debug_qt << "IM preediting :" << preedit_string.toUtf8().data() << LF;
  
  string r = "pre-edit:";
  if (!preedit_string.isEmpty())
  {
    
    // find cursor position in the preedit string
    QList<QInputMethodEvent::Attribute>  const & attrs = event->attributes();
    //    int pos = preedit_string.count();
    int pos = 0;
    bool visible_cur = false;
    for (int i=0; i< attrs.count(); i++) 
      if (attrs[i].type == QInputMethodEvent::Cursor) {
        pos = attrs[i].start;
        visible_cur = (attrs[i].length != 0);
      }
    
    // find selection in the preedit string
    int sel_start = 0;
    int sel_length = 0;
#if QT_VERSION >= 0x060000
    if (pos <  preedit_string.size()) {
#else	
    if (pos <  preedit_string.count()) {
#endif
      for (int i=0; i< attrs.count(); i++)
        if ((attrs[i].type == QInputMethodEvent::TextFormat) &&
            (attrs[i].start <= pos) &&
            (pos < attrs[i].start + attrs[i].length)) {
          sel_start = attrs[i].start;
          sel_length =  attrs[i].length;
          if (!visible_cur) pos += attrs[i].length;
        }
    } else {
      sel_start = pos;
      sel_length = 0;
    }
    (void) sel_start; (void) sel_length;
    
    r = r * as_string (pos) * ":" * from_qstring (preedit_string);
  }

  if (!is_nil (tmwid)) {
    preediting = !preedit_string.isEmpty();
    the_gui->process_keypress (tm_widget(), r, texmacs_time());
  }

  event->accept();
}  

#ifdef Q_OS_MAC
/******************************************************************************
* Keyboard handling under MacOS (Qt 6)
*******************************************************************************
* Qt asks the focus widget whether it overrides a key (ShortcutOverride)
* before passing the key to the input method, which composes text (dead keys,
* input methods for Asian languages) and then sends the key (KeyPress).  We
* handle shortcuts (combinations with Command or Control, special keys such
* as arrows, Tab or Return) as soon as their ShortcutOverride arrives, so
* that neither Qt nor Cocoa can take them, and the input method is bypassed
* for these keys.  Keys which give text are handled after the input method
* (KeyPress or InputMethod events): "dead key, e" gives "é", and the keys
* typed during a composition only reach us through the input method.
* Key presses whose ShortcutOverride was handled are ignored.  Native menus
* send ShortcutOverride events without native information before sending
* the key again to the window: these events are not handled.
******************************************************************************/

static bool    mac_handled= false;
static ulong   mac_handled_time= 0;
static quint32 mac_handled_code= 0;
static quint32 mac_handled_modifiers= 0;
static bool    mac_bypass_input_method= false;

static bool
mac_is_shortcut_key (QKeyEvent* ke) {
  if ((ke->modifiers () & (Qt::ControlModifier | Qt::MetaModifier)) != 0)
    return true;
  return ke->key () != Qt::Key_Space &&
         tmapp()->keyboard().keymap()->contains (ke->key ());
}

static void
mac_remember_handled_key (QKeyEvent* ke) {
  mac_handled= true;
  mac_handled_time= ke->timestamp ();
  mac_handled_code= ke->nativeVirtualKey ();
  mac_handled_modifiers= ke->nativeModifiers ();
  mac_bypass_input_method= true;
}

static void
mac_forget_handled_key () {
  mac_handled= false;
  mac_bypass_input_method= false;
}

static bool
mac_take_handled_key (QKeyEvent* ke) {
  bool r= mac_handled &&
          ke->timestamp () == mac_handled_time &&
          ke->nativeVirtualKey () == mac_handled_code &&
          ke->nativeModifiers () == mac_handled_modifiers;
  mac_forget_handled_key ();
  return r;
}
#endif

#ifdef Q_OS_WIN
/******************************************************************************
* Keyboard handling under Windows (Qt 6)
*******************************************************************************
* Mirror the macOS ShortcutOverride/KeyPress split so shortcuts (Ctrl, Alt,
* Meta, and special keys such as arrows, Tab or Return) are handled at
* ShortcutOverride and bypass the input method, while plain/dead-key text
* goes through the input method and KeyPress.  AltGr (ControlLeft | AltRight)
* is stripped only for the modifiers that are not also pressed on the other
* side (AltLeft / ControlRight), so C-<AltGr>, A-<AltGr> and A-C-<AltGr>
* remain shortcuts.
*
* A QAbstractNativeEventFilter on windows_dispatcher_MSG intercepts two cases
* before TranslateMessage / QWindowsKeyMapper run:
*   1. dead keys combined with Ctrl, Alt or Meta (otherwise Qt6 swallows M-`
*      and M-~ completely and leaves a pending dead key in the thread buffer
*      that leaks into the next keystroke);
*   2. Shift+F10 (otherwise Windows/Qt turns it into a context menu event
*      instead of delivering S-F10 to the editor).
******************************************************************************/

#include <QAbstractNativeEventFilter>
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>

static bool    win_handled= false;
static ulong   win_handled_time= 0;
static quint32 win_handled_code= 0;
static quint32 win_handled_modifiers= 0;
static bool    win_bypass_input_method= false;

static bool
win_is_altgr (QKeyEvent* ke) {
#ifdef OS_MINGW
  const quint32 controlAlt= ControlLeft | AltRight;
  return (ke->nativeModifiers () & controlAlt) == controlAlt;
#else
  (void) ke;
  return false;
#endif
}

static bool
win_is_shortcut_key (QKeyEvent* ke) {
  int k= ke->key ();
  if (k == Qt::Key_Shift || k == Qt::Key_Control || k == Qt::Key_Alt ||
      k == Qt::Key_Meta || k == Qt::Key_AltGr)
    return false;
  Qt::KeyboardModifiers m=
      ke->modifiers () & (Qt::ControlModifier | Qt::AltModifier | Qt::MetaModifier);
#ifdef OS_MINGW
  if (win_is_altgr (ke)) {
    if ((ke->nativeModifiers () & ControlRight) == 0)
      m &= ~Qt::ControlModifier;
    if ((ke->nativeModifiers () & AltLeft) == 0)
      m &= ~Qt::AltModifier;
  }
#endif
  if (m != 0)
    return true;
  return k != Qt::Key_Space &&
         tmapp()->keyboard().keymap()->contains (k);
}

static void
win_remember_handled_key (QKeyEvent* ke) {
  win_handled= true;
  win_handled_time= ke->timestamp ();
  win_handled_code= ke->nativeVirtualKey ();
  win_handled_modifiers= ke->nativeModifiers ();
  win_bypass_input_method= true;
}

static void
win_forget_handled_key () {
  win_handled= false;
  win_bypass_input_method= false;
}

static bool
win_take_handled_key (QKeyEvent* ke) {
  bool r= win_handled &&
          ke->timestamp () == win_handled_time &&
          ke->nativeVirtualKey () == win_handled_code &&
          ke->nativeModifiers () == win_handled_modifiers;
  win_forget_handled_key ();
  return r;
}

class QTMWinKeyboardFilter : public QAbstractNativeEventFilter {
public:
  bool swallow_f10_up= false;

  bool nativeEventFilter (const QByteArray& eventType, void* message,
#if QT_VERSION >= 0x060000
                          qintptr* result
#else
                          long* result
#endif
                          ) override {
    if (eventType != "windows_dispatcher_MSG" &&
        eventType != "windows_generic_MSG")
      return false;
    if (!QTM_QT6_KEYBOARD)
      return false;
    MSG* msg= static_cast<MSG*> (message);
    if (!msg) return false;
    if ((msg->message == WM_SYSKEYUP || msg->message == WM_KEYUP) &&
        msg->wParam == VK_F10 && swallow_f10_up) {
      swallow_f10_up= false;
      if (result) *result= 0;
      return true;
    }
    if (msg->message != WM_KEYDOWN && msg->message != WM_SYSKEYDOWN)
      return false;
    QTMWidget* w= qobject_cast<QTMWidget*> (QApplication::focusWidget ());
    if (!w) return false;

    UINT vk= (UINT) msg->wParam;
    UINT scan= (UINT) ((msg->lParam >> 16) & 0xFF);
    bool lctrl= (GetKeyState (VK_LCONTROL) & 0x8000) != 0;
    bool rctrl= (GetKeyState (VK_RCONTROL) & 0x8000) != 0;
    bool lalt = (GetKeyState (VK_LMENU)    & 0x8000) != 0;
    bool ralt = (GetKeyState (VK_RMENU)    & 0x8000) != 0;
    bool lwin = (GetKeyState (VK_LWIN)     & 0x8000) != 0;
    bool rwin = (GetKeyState (VK_RWIN)     & 0x8000) != 0;
    bool shift= (GetKeyState (VK_SHIFT)    & 0x8000) != 0;
    bool altgr= lctrl && ralt;
    bool has_ctrl= altgr ? rctrl : (lctrl || rctrl);
    bool has_alt = altgr ? lalt  : (lalt  || ralt);
    bool has_meta= lwin || rwin;

    if (DEBUG_QT && DEBUG_KEYBOARD)
      debug_qt << "win filter " << eventType.constData ()
               << " msg=" << (int) msg->message
               << " vk=" << (int) vk
               << " s=" << (int) shift
               << " c=" << (int) has_ctrl
               << " a=" << (int) has_alt
               << " m=" << (int) has_meta
               << " ag=" << (int) altgr << LF;

    quint32 nativeMods= 0;
#ifdef OS_MINGW
    if (shift) nativeMods |= ShiftLeft;
    if (lctrl) nativeMods |= ControlLeft;
    if (rctrl) nativeMods |= ControlRight;
    if (lalt)  nativeMods |= AltLeft;
    if (ralt)  nativeMods |= AltRight;
    if (lwin)  nativeMods |= MetaLeft;
    if (rwin)  nativeMods |= MetaRight;
#endif

    // Case 1: Shift+F10 would otherwise trigger the context menu
    if (vk == VK_F10 && shift && !has_ctrl && !has_alt && !has_meta) {
      swallow_f10_up= true;
      win_forget_handled_key ();
      QKeyEvent ev (QEvent::KeyPress, Qt::Key_F10, Qt::ShiftModifier,
                    scan, vk, nativeMods);
      QCoreApplication::sendEvent (w, &ev);
      if (result) *result= 0;
      return true;
    }

    // Case 2: dead key combined with Ctrl, Alt or Meta
    if (has_ctrl || has_alt || has_meta) {
      if (vk == VK_SHIFT || vk == VK_LSHIFT || vk == VK_RSHIFT ||
          vk == VK_CONTROL || vk == VK_LCONTROL || vk == VK_RCONTROL ||
          vk == VK_MENU || vk == VK_LMENU || vk == VK_RMENU ||
          vk == VK_LWIN || vk == VK_RWIN ||
          vk == VK_CAPITAL || vk == VK_NUMLOCK || vk == VK_SCROLL)
        return false;
      BYTE st[256]= { 0 };
      if (shift) st[VK_SHIFT]= 0x80;
      if (altgr) {
        st[VK_CONTROL]= 0x80;
        st[VK_MENU]= 0x80;
      }
      WCHAR buf[8]= { 0 };
      // Flush any dead key left by an earlier message before probing/sending.
      auto flush_dead= [] () {
        BYTE empty[256]= { 0 };
        WCHAR tmp[8]= { 0 };
        HKL hkl= GetKeyboardLayout (0);
        int fn= ToUnicodeEx (VK_SPACE, MapVirtualKeyExW (VK_SPACE, 0, hkl),
                             empty, tmp, 8, 0, hkl);
        if (DEBUG_QT && DEBUG_KEYBOARD && (fn != 1 || tmp[0] != ' '))
          debug_qt << "win filter cleared dead key fn=" << fn
                   << " tmp0=" << (int) tmp[0] << LF;
        MSG deadMsg;
        while (PeekMessageW (&deadMsg, NULL, WM_DEADCHAR, WM_DEADCHAR, PM_REMOVE)) {}
        while (PeekMessageW (&deadMsg, NULL, WM_SYSDEADCHAR, WM_SYSDEADCHAR, PM_REMOVE)) {}
      };
      flush_dead ();
      int n= ToUnicodeEx (vk, scan, st, buf, 8, 0x4, GetKeyboardLayout (0));
      if (DEBUG_QT && DEBUG_KEYBOARD)
        debug_qt << "win filter ToUnicodeEx vk=" << (int) vk
                 << " n=" << n << " buf0=" << (int) buf[0] << LF;
      if (n < 0) {
        Qt::KeyboardModifiers mods= Qt::NoModifier;
        if (lctrl || rctrl) mods |= Qt::ControlModifier;
        if (lalt  || ralt)  mods |= Qt::AltModifier;
        if (has_meta)       mods |= Qt::MetaModifier;
        if (shift)          mods |= Qt::ShiftModifier;
        win_forget_handled_key ();
        QKeyEvent ev (QEvent::KeyPress, 0, mods, scan, vk, nativeMods);
        QCoreApplication::sendEvent (w, &ev);
        flush_dead ();
        if (result) *result= 0;
        return true;
      }
    }
    return false;
  }
};

static void
win_ensure_native_filter () {
  static bool installed= false;
  if (!installed && qApp) {
    static QTMWinKeyboardFilter filter;
    qApp->installNativeEventFilter (&filter);
    installed= true;
  }
}
#endif

#ifdef QTM_XKB_KEYBOARD
/******************************************************************************
* Keyboard handling under X11 and Wayland (Qt 6)
*******************************************************************************
* The keys are handled when Qt sends ShortcutOverride (the KeyPress events
* which follow are ignored), except the keys which the input method takes
* before: Qt gives each key press to the input method first.  The input
* method which composes dead keys when no other one is configured (Qt's
* "compose" input context, also used by the Wayland plug-in of Qt >= 6.7)
* also takes the dead keys combined with Control, Alt or Meta: "A-^" (Alt
* and the ^ dead key of a French keyboard) never reaches us, and the pending
* dead key changes the next key (Alt+^ then e gives "ê").  Only the release
* of such a key reaches us: when we did not get its press, we reset the input
* method, which forgets the pending dead key, and handle the key.  Fcitx 5
* also takes Alt with a dead key, shows the dead key in its pre-edit ("^")
* and commits its pre-edit when it is reset: we drop the text which the dead
* key added to the pre-edit, and keep the text before it.
******************************************************************************/

#include <QInputMethod>
#include <QSet>

static QSet<quint32> xkb_pressed_codes;
static bool xkb_resetting_input_method= false;
static QString xkb_preedit, xkb_previous_preedit;

static void
xkb_filter_commit (QString& commit, QString const & preedit) {
  if (xkb_resetting_input_method && commit == xkb_preedit &&
      commit.startsWith (xkb_previous_preedit))
    commit= xkb_previous_preedit;
  if (preedit != xkb_preedit) {
    xkb_previous_preedit= xkb_preedit;
    xkb_preedit= preedit;
  }
}

static void
xkb_remember_pressed_key (QKeyEvent* ke) {
  xkb_pressed_codes.insert (ke->nativeScanCode ());
}

static bool
xkb_is_swallowed_dead_key (QKeyEvent* ke) {
  if (!ke->spontaneous () || ke->isAutoRepeat ()) return false;
  if (xkb_pressed_codes.remove (ke->nativeScanCode ())) return false;
  return ke->key () >= Qt::Key_Dead_Grave && ke->key () <= Qt::Key_Dead_Horn &&
         (ke->modifiers () & (Qt::ControlModifier | Qt::AltModifier |
                              Qt::MetaModifier)) != 0;
}
#endif

QVariant 
QTMWidget::inputMethodQuery (Qt::InputMethodQuery query) const {
  if (is_nil (tmwid) || !surface()) return QWidget::inputMethodQuery (query);
  switch (query) {
#if QT_VERSION < 0x060000
    case Qt::ImMicroFocus : {
      const QPoint &topleft= cursor_pos - tm_widget()->backing_pos + surface()->geometry().topLeft();
      return QVariant (QRect (topleft, QSize (5, 5)));
    }
#else
    case Qt::ImEnabled : {
#ifdef Q_OS_MAC
      // the current key was handled as a shortcut
      if (mac_bypass_input_method &&
          QTM_QT6_KEYBOARD)
        return QVariant (false);
#endif
#ifdef Q_OS_WIN
      // the current key was handled as a shortcut
      if (win_bypass_input_method &&
          QTM_QT6_KEYBOARD)
        return QVariant (false);
#endif
      return QVariant (true);
    }
    case Qt::ImCursorRectangle : {
      const QPoint &topleft= cursor_pos - tm_widget()->backing_pos + surface()->geometry().topLeft();
      return QVariant (QRect (topleft, QSize (5, 5)));
    }
#endif // TODO : Correctly implement input methods
    default:
      return QWidget::inputMethodQuery (query);
  }
}

void
QTMWidget::mousePressEvent (QMouseEvent* event) {
  if (is_nil (tmwid) || !surface()) return;
  QPoint point = event->pos() + origin();
  coord2 pt = from_qpoint(point);
  unsigned int mstate= mouse_state (event, false);
  string s= "press-" * mouse_decode (mstate);
  the_gui -> process_mouse (tm_widget(), s, pt.x1, pt.x2,  
                            mstate, texmacs_time ());
  event->accept();
}

void
QTMWidget::mouseReleaseEvent (QMouseEvent* event) {
  if (is_nil (tmwid) || !surface()) return;
  QPoint point = event->pos() + origin();
  coord2 pt = from_qpoint(point);
  unsigned int mstate = mouse_state (event, true);
  string s = "release-" * mouse_decode (mstate);
  the_gui->process_mouse (tm_widget(), s, pt.x1, pt.x2,
                            mstate, texmacs_time());
  event->accept();
}

void
QTMWidget::mouseMoveEvent (QMouseEvent* event) {
  if (is_nil (tmwid) || !surface()) return;
  QPoint point = event->pos() + origin();
  coord2 pt = from_qpoint(point);
  unsigned int mstate = mouse_state (event, false);
  string s = "move";
  the_gui->process_mouse (tm_widget(), s, pt.x1, pt.x2, 
                          mstate, texmacs_time ());
  event->accept();
}

#if (QT_VERSION >= 0x050000)
static unsigned int
tablet_state (QTabletEvent* event, bool flag) {
  unsigned int i= 0;
  Qt::MouseButtons bstate= event->buttons ();
  Qt::MouseButton  tstate= event->button ();
  if (flag) bstate= bstate | tstate;
  if ((bstate & Qt::LeftButton     ) != 0) i += 1;
#if QT_VERSION < 0x060000
  if ((bstate & Qt::MidButton      ) != 0) i += 2;
#else
  if ((bstate & Qt::MiddleButton   ) != 0) i += 2;
#endif
  if ((bstate & Qt::RightButton    ) != 0) i += 4;
  if ((bstate & Qt::XButton1       ) != 0) i += 8;
  if ((bstate & Qt::XButton2       ) != 0) i += 16;
  return i;
}

void
QTMWidget::tabletEvent (QTabletEvent* event) {
#if QT_VERSION >= 0x060000
  // for testing purposes
  // cout << "tablet name= " << from_qstring(event->pointingDevice ()->name ()) << "\n";
#endif
  if (is_nil (tmwid) || !surface()) return;
  unsigned int mstate = tablet_state (event, true);
  string s= "move";
  if (event->button() != 0) {
    if (event->pressure () == 0) s= "release-" * mouse_decode (mstate);
    else s= "press-" * mouse_decode (mstate);
  }
  if ((mstate & 4) == 0 || s == "press-right") {
#if QT_VERSION >= 0x060000
    QPoint point = event->position().toPoint() + origin() - surface()->pos();
    double x= point.x();
    double y= point.y();
#elif QT_VERSION >= QT_VERSION_CHECK(5, 15, 0)
    QPoint point = event->pos() + origin() - surface()->pos();
    double x= point.x() + event->globalPosF().x() - event->globalX();
    double y= point.y() + event->globalPosF().y() - event->globalY();
#else
    QPoint point = event->pos() + origin() - surface()->pos();
    double x= point.x() + event->hiResGlobalX() - event->globalX();
    double y= point.y() + event->hiResGlobalY() - event->globalY();
#endif
    coord2 pt= coord2 ((SI) (x * PIXEL), (SI) (-y * PIXEL));
    array<double> data;
    data << ((double) event->pressure())
         << ((double) event->rotation())
         << ((double) event->xTilt())
         << ((double) event->yTilt())
         << ((double) event->z())
         << ((double) event->tangentialPressure());
    the_gui->process_mouse (tm_widget(), s, pt.x1, pt.x2, 
                            mstate, texmacs_time (), data);
  }
  /*
  cout << HRULE << LF;
  cout << "button= " << event->button() << LF;
  cout << "globalX= " << event->globalX() << LF;
  cout << "globalY= " << event->globalY() << LF;
  cout << "hiResGlobalX= " << event->hiResGlobalX() << LF;
  cout << "hiResGlobalY= " << event->hiResGlobalY() << LF;
  cout << "globalX= " << event->globalX() << LF;
  cout << "globalY= " << event->globalY() << LF;
  cout << "x= " << event->x() << LF;
  cout << "y= " << event->y() << LF;
  cout << "z= " << event->z() << LF;
  cout << "xTilt= " << event->xTilt() << LF;
  cout << "yTilt= " << event->yTilt() << LF;
  cout << "pressure= " << event->pressure() << LF;
  cout << "rotation= " << event->rotation() << LF;
  cout << "tangentialPressure= " << event->tangentialPressure() << LF;
  cout << "pointerType= " << event->pointerType() << LF;
  cout << "uniqueId= " << event->uniqueId() << LF;
  */
  event->accept();
}
#endif

void
QTMWidget::gestureEvent (QGestureEvent* event) {
  if (is_nil (tmwid) || !surface()) return;

#ifdef OS_ANDROID
  static QTime lastPinchTime = QTime::currentTime();
  static float totalScaleFactor = 1.0;
  if (!get_current_editor()->inside_graphics ()) {
    if (QGesture *pinch_gesture = event->gesture(Qt::PinchGesture)) {
      
      QPinchGesture *pinch= static_cast<QPinchGesture *> (pinch_gesture);
      totalScaleFactor *= pinch->scaleFactor();

      if (pinch->state() == Qt::GestureStarted) {
        lastPinchTime = QTime::currentTime();
        return;
      }
      
      // Qt send too many pinch event, and do not let the scheme code the time
      // to process the zoom-in event. This causes to freeze the interface temporarily.
      // We accumulate the pinch event in a short time window to empty the event queue.
      if (lastPinchTime.msecsTo(QTime::currentTime()) > 10
          || pinch->state() == Qt::GestureFinished) {
        call ("zoom-in", object(totalScaleFactor));
        lastPinchTime = QTime::currentTime();
        totalScaleFactor = 1.0;
      }
    
      return;
    }
  }
#endif

  string s= "gesture";
  array<double> data;
  QPointF hotspot;
  if (QGesture *swipe_gesture = event->gesture(Qt::SwipeGesture)) {
    QSwipeGesture *swipe= static_cast<QSwipeGesture *> (swipe_gesture);
    s= "swipe";
    hotspot = swipe->hotSpot ();
    if (swipe->state() == Qt::GestureFinished) {
      if (swipe->horizontalDirection() == QSwipeGesture::Left)
        s= "swipe-left";
      else if (swipe->horizontalDirection() == QSwipeGesture::Right)
        s= "swipe-right";
      else if (swipe->verticalDirection() == QSwipeGesture::Up)
        s= "swipe-up";
      else if (swipe->verticalDirection() == QSwipeGesture::Down)
        s= "swipe-down";
    }
    else {
      event->accept ();
      return;
    }
  }
  else if (QGesture *pan_gesture = event->gesture(Qt::PanGesture)) {
    QPanGesture *pan= static_cast<QPanGesture *> (pan_gesture);
    string s= "pan";
    hotspot = pan->hotSpot ();
    //QPointF delta = pan->delta();
    //cout << "Pan " << delta.x() << ", " << delta.y() << LF;
  }
  else if (QGesture *pinch_gesture = event->gesture(Qt::PinchGesture)) {
    QPinchGesture *pinch= static_cast<QPinchGesture *> (pinch_gesture);
    s= "pinch";
    hotspot = pinch->hotSpot ();
    QPinchGesture::ChangeFlags changeFlags = pinch->changeFlags();
#if (QT_VERSION >= 0x050000)
    if (pinch->state() == Qt::GestureStarted) {
      pinch->setRotationAngle (0.0);
      pinch->setScaleFactor (1.0);
      s= "pinch-start";
    }
    else if (pinch->state() == Qt::GestureFinished) {
      pinch->setRotationAngle (0.0);
      pinch->setScaleFactor (1.0);
      s= "pinch-end";
    }
    else if (changeFlags & QPinchGesture::RotationAngleChanged) {
      qreal angle = pinch->rotationAngle();
      s= "rotate";
      data << ((double) angle);
    }
    else if (changeFlags & QPinchGesture::ScaleFactorChanged) {
      qreal scale = pinch->totalScaleFactor();
      s= "scale";
      data << ((double) scale);
    }
#else
    if (pinch->state() == Qt::GestureStarted) {
      QPoint point (hotspot.x(), hotspot.y());
      coord2 pt = from_qpoint (point);
      the_gui->process_mouse (tm_widget(), "pinch-start", pt.x1, pt.x2, 
                              0, texmacs_time ());
    }
    if (changeFlags & QPinchGesture::RotationAngleChanged) {
      qreal a1 = pinch->lastRotationAngle();
      qreal a2 = pinch->rotationAngle();
      if (a2 != a1) {
        s= "rotate";
        data << ((double) a2);
      }
    }
    else if (changeFlags & QPinchGesture::ScaleFactorChanged) {
      qreal s1 = pinch->lastScaleFactor();
      qreal s2 = pinch->scaleFactor();
      if (s1 != s2) {
        s= "scale";
        data << ((double) s2);
      }
      else {
        pinch->setScaleFactor (1.0);
        s= "pinch-end";
      }
    }
    else if (pinch->state() == Qt::GestureFinished) {
      pinch->setRotationAngle (0.0);
      pinch->setScaleFactor (1.0);
      s= "pinch-end";
    }
#endif
  }
  else return;
  QPoint point (hotspot.x(), hotspot.y());
  coord2 pt = from_qpoint (point);
  //cout << s << ", " << pt.x1 << ", " << pt.x2 << LF;
  the_gui->process_mouse (tm_widget(), s, pt.x1, pt.x2, 
                          0, texmacs_time (), data);
  event->accept();
}

 
bool
QTMWidget::event (QEvent* event) {
#ifdef OS_ANDROID
  if ((event->type() == QEvent::TouchBegin 
      || event->type() == QEvent::TouchUpdate 
      || event->type() == QEvent::TouchEnd)) {
    cout << "Detected touch event" << LF;
    QTouchEvent *touchEvent = static_cast<QTouchEvent *>(event);
    if (ignoreNextTouchEvents) {
      if (event->type() == QEvent::TouchEnd) {
        cout << "The touch event has been ignored" << LF;
        ignoreNextTouchEvents = false;
      }
      event->ignore();
      return false;
    }
    if (touchEvent->touchPoints().size() > 1) {
      cout << "More than one touch points, ignore the touch event" << LF;
      event->ignore();
      ignoreNextTouchEvents = true;
      return false;
    }
  }

  if (event->type() == QEvent::TouchBegin) {
    cout << "Begin of the touch event" << LF;
    hasMousePress = false;
    QTouchEvent *touchEvent = static_cast<QTouchEvent *>(event);
    if (touchEvent->touchPoints().size() > 0) {
      firstTouchPoint = touchEvent->touchPoints().first();
      haveFirstTouchPoint = true;
    } else {
      haveFirstTouchPoint = false;
    }
    firstTouchTime = QTime::currentTime();
    return true;
  }

  if (event->type() == QEvent::TouchUpdate 
      && firstTouchTime.msecsTo(QTime::currentTime()) < 200) {
    cout << "Within 200ms of the touch event" << LF;
    if (QScroller::scroller (this)->state() == QScroller::Dragging) {
      cout << "QScroller::State is Dragging, ignore the touch event" << LF;
      ignoreNextTouchEvents = true;
    }
    event->ignore();
    return false;
  }

  if ((event->type() == QEvent::TouchUpdate || event->type() == QEvent::TouchEnd)
      && !hasMousePress) {
    cout << "Simulate mouse press event" << LF;
    QTouchEvent *touchEvent = static_cast<QTouchEvent *>(event);
    if (haveFirstTouchPoint) {
      if (firstTouchPoint.state() == Qt::TouchPointPressed) {
        QPoint point = firstTouchPoint.pos().toPoint() + origin();
        coord2 pt = from_qpoint(point);
        unsigned int mstate = 1;
        string s = "press-left";
        the_gui->process_mouse(tm_widget(), s, pt.x1, pt.x2, mstate, texmacs_time());
        hasMousePress = true;
      }
    }
  }

  if (event->type() == QEvent::TouchUpdate) {
    QTouchEvent *touchEvent = static_cast<QTouchEvent *>(event);
    QList<QTouchEvent::TouchPoint> touchPoints = touchEvent->touchPoints();
    if (touchPoints.size() > 0) {
      QTouchEvent::TouchPoint touchPoint = touchPoints.first();
      QPoint point = touchPoint.pos().toPoint() + origin();
      coord2 pt = from_qpoint(point);
      unsigned int mstate = 1;
      string s = "move";
      the_gui->process_mouse(tm_widget(), s, pt.x1, pt.x2, mstate, texmacs_time());
    }
    QScroller::scroller (this)->stop ();
    event->accept();
    return true;
  }

  if (event->type() == QEvent::TouchEnd) {
    cout << "Touch end event" << LF;
    QTouchEvent *touchEvent = static_cast<QTouchEvent *>(event);
    QList<QTouchEvent::TouchPoint> touchPoints = touchEvent->touchPoints();
    if (touchPoints.size() > 0) {
      QTouchEvent::TouchPoint touchPoint = touchPoints.first();
      QPoint point = touchPoint.pos().toPoint() + origin();
      coord2 pt = from_qpoint(point);
      unsigned int mstate = 1;
      string s = "release-left";
      the_gui->process_mouse(tm_widget(), s, pt.x1, pt.x2, mstate, texmacs_time());
    }
    showKeyboard();
    event->accept();
    return true;
  }
#endif

  if (QTM_QT6_KEYBOARD) {
#ifdef Q_OS_WIN
    win_ensure_native_filter ();
#endif
    if (event->type() == QEvent::KeyPress) {
#ifdef Q_OS_MAC
      QKeyEvent *ke = static_cast<QKeyEvent*> (event);
      if (!mac_take_handled_key (ke)) keyPressEvent (ke);
#endif
#ifdef Q_OS_WIN
      QKeyEvent *ke = static_cast<QKeyEvent*> (event);
      if (!win_take_handled_key (ke)) keyPressEvent (ke);
#endif
#ifdef QTM_XKB_KEYBOARD
      xkb_remember_pressed_key (static_cast<QKeyEvent*> (event));
#endif
      return true;
    }
#ifdef Q_OS_MAC
    if (event->type() == QEvent::KeyRelease) mac_forget_handled_key ();
#endif
#ifdef Q_OS_WIN
    if (event->type() == QEvent::KeyRelease) win_forget_handled_key ();
#endif
#ifdef QTM_XKB_KEYBOARD
    if (event->type() == QEvent::KeyRelease) {
      QKeyEvent *ke = static_cast<QKeyEvent*> (event);
      if (xkb_is_swallowed_dead_key (ke)) {
        xkb_resetting_input_method= true;
        QGuiApplication::inputMethod ()->reset ();
        xkb_resetting_input_method= false;
        QKeyEvent press (QEvent::KeyPress, ke->key (), ke->modifiers (),
                         ke->nativeScanCode (), ke->nativeVirtualKey (),
                         ke->nativeModifiers ());
        keyPressEvent (&press);
        event->accept ();
        return true;
      }
    }
#endif
    if (event->type() == QEvent::ShortcutOverride) {
      QKeyEvent *ke = static_cast<QKeyEvent*> (event);
      if (DEBUG_QT && DEBUG_KEYBOARD)
        debug_qt << "shortcut override: "
                 << from_qstring (QKeySequence (ke->modifiers () | ke->key ()).toString ())
                 << LF;
#ifdef Q_OS_MAC
      mac_forget_handled_key ();
      if (!ke->spontaneous () || !mac_is_shortcut_key (ke)) {
        event->accept();
        return true;
      }
      mac_remember_handled_key (ke);
#endif
#ifdef Q_OS_WIN
      win_forget_handled_key ();
      if (!ke->spontaneous () || !win_is_shortcut_key (ke)) {
        event->accept();
        return true;
      }
      win_remember_handled_key (ke);
#endif
#ifdef QTM_XKB_KEYBOARD
      xkb_remember_pressed_key (ke);
#endif
      keyPressEvent (ke);
      event->accept();
      return true;
    }
  } else {
    // Catch Keypresses to avoid default handling of (Shift+)Tab keys
    if (event->type() == QEvent::KeyPress) {
      QKeyEvent *ke = static_cast<QKeyEvent*> (event);
      keyPressEvent (ke);
      return true;
    } 
    /* NOTE: we catch ShortcutOverride in order to disable the QKeySequences we
    assigned to QActions while building menus, etc. In doing this, we keep the
    shortcut text in the menus while relaying all keypresses through the editor*/
    if (event->type() == QEvent::ShortcutOverride) {
      //cout << "Ignoring ShortcutOverride event" << LF;
      event->accept();
      return true;
    }
  }
  if (event->type() == QEvent::Gesture) {
    gestureEvent(static_cast<QGestureEvent*>(event));
    return true;
  }
  return QTMScrollView::event (event);
}

#if QT_VERSION >= 0x050000
QPointer<QTMWidget> last_focused_widget = nullptr;

QTMWidget *QTMWidget::getLastFocusedWidget() {
  return last_focused_widget.data();
}

void QTMWidget::setFocusToLast() {
  if (!last_focused_widget ||
      last_focused_widget->isHidden () ||
      (last_focused_widget->window () &&
       last_focused_widget->window ()->isHidden ()))
    return;
#if QT_VERSION >= 0x060000
  if (QTMMainTabWindow::isInBackgroundTab (last_focused_widget))
    return;
#endif

  last_focused_widget->setFocus();
  
  if (!last_focused_widget || is_nil (last_focused_widget->tmwid)) return;

  if (DEBUG_QT)
    debug_qt << "FOCUSIN: " 
             << last_focused_widget->tm_widget()->type_as_string() 
             << LF;

  the_gui->process_keyboard_focus (last_focused_widget->tm_widget(),
                                   true, texmacs_time());
}
#endif

void
QTMWidget::focusInEvent (QFocusEvent * event) {
#if QT_VERSION >= 0x050000
  if (!is_nil (tmwid) && tm_widget()->is_editor_widget ()) {
    last_focused_widget = this;
  }
#endif
  if (!is_nil (tmwid)) {
    if (DEBUG_QT) debug_qt << "FOCUSIN: " << tm_widget()->type_as_string() << LF;
    the_gui->process_keyboard_focus (tm_widget(), true, texmacs_time());
  }
  QTMScrollView::focusInEvent (event);
  // part 2/2 of the fix for bug 43373.
  if (!isEmbedded ()) {
    if (!isActiveWindow()) activateWindow();
    if (isActiveWindow() && !hasFocus()) setFocus (Qt::OtherFocusReason);
    //=> this will send us back here...
    //This redundancy is weird but definitely needed to properly get focus with Qt >= 5.15. Qt bug?
  }
}

void
QTMWidget::focusOutEvent (QFocusEvent * event) {
  if (is_nil (tmwid) || !surface()) return;
  
  if (DEBUG_QT)
    debug_qt << "FOCUSOUT: " << tm_widget()->type_as_string() << LF;
#ifdef QTM_XKB_KEYBOARD
  xkb_pressed_codes.clear ();
  xkb_preedit= xkb_previous_preedit= QString ();
#endif

  the_gui -> process_keyboard_focus (tm_widget(), false, texmacs_time());
  
  QTMScrollView::focusOutEvent (event);
}

QSize
QTMWidget::sizeHint () const {
  SI w = 0, h = 0;
  if (!is_nil (tmwid)) tm_widget()->handle_get_size_hint (w, h);
  return to_qsize (w, h);
}

QSize
QTMWidget::minimumSizeHint () const {
  if (!is_nil (tmwid) && !tm_widget()->is_editor_widget ())
    return sizeHint ();
  return QTMScrollView::minimumSizeHint ();
}

void 
QTMWidget::dragEnterEvent (QDragEnterEvent *event)
{
  if (is_nil (tmwid) || !surface()) return;
  const QMimeData *md = event->mimeData();

  if (md->hasText() ||
      md->hasUrls() ||
      md->hasImage() ||
      md->hasFormat("application/pdf") ||
      md->hasFormat("application/postscript"))
      event->acceptProposedAction();
}


// cache to transfer drop data to the editor
// via standard mouse events, see dropEvent below

int drop_payload_serial  =0;
hashmap<int, tree> payloads;
 
void
QTMWidget::dropEvent (QDropEvent *event) {
  if (is_nil (tmwid) || !surface()) return;

#if QT_VERSION >= 0x060000
  QPoint point = event->position ().toPoint () + origin ();
#else
  QPoint point = event->pos () + origin ();
#endif
  coord2 pt= from_qpoint (point);

  tree doc (CONCAT);
  const QMimeData *md= event->mimeData ();
  QByteArray buf;

  if (DEBUG_QT) debug_qt << "DropEvent formats :" << from_qstring(md->formats().join(",")) << LF;

  if (md->hasUrls ()) {
    QList<QUrl> l= md->urls ();
    for (int i=0; i<l.size (); i++) {

      string url = from_qstring(l[i].toString ());
      if (DEBUG_QT) debug_qt << "DropEvent URL [" << i << "] : " << url << LF;

      if (l[i].isLocalFile()) {
        string name;
#ifdef OS_MACOS
        name= from_qstring (fromNSUrl (l[i]));
#else
        name= from_qstring (l[i].toLocalFile ());
#endif
        string orig_name= name;
#ifdef OS_MINGW
        if (N(name) >=2 && is_alpha (name[0]) && name[1] == ':')
          name= "/" * locase_all (name (0, 1)) * name (2, N(name));
#endif
        string extension = suffix (name);
        if ((extension == "eps") || (extension == "ps")   ||
#if (QT_VERSION >= 0x050000)
            (extension == "svg") ||
#endif
            (extension == "pdf") || (extension == "png")  ||
            (extension == "jpg") || (extension == "jpeg")) {
          string w, h;
          qt_pretty_image_size (url_system (orig_name), w, h);
          tree im (IMAGE, name, w, h, "", "");
          doc << im;
        } else {
          doc << name;
        }
      } else {
        // not a local file, drop an slink to the document
        string label= url;
        if (md->hasText ()) {
          // retrieve a meaningful string for the label if available
          // and only the first line as it can be multiline
          buf= md->text ().toUtf8 ().split('\n')[0];
          label= string (buf.constData (), buf.size ());
        }
        tree ln (HLINK, label, url);
        doc << ln;
        //FIXME: this is still not very nice as clicking on HLINK only works for a limited group
        //of schemas (http, https, ftp). For unrecognized schemas one would like to use the default OS behaviour
        //(e.g. the "message:" schema identify local email messages)
      }
    }
  } else if (md->hasImage ()) {
    QBuffer qbuf (&buf);
    QImage image= qvariant_cast<QImage> (md->imageData());
    QSize size= image.size ();
    qbuf.open (QIODevice::WriteOnly);
    image.save (&qbuf, "PNG");
    int ww= size.width (), hh= size.height ();
    string w, h;
    qt_pretty_image_size (ww, hh, w, h);
    tree t (IMAGE, tree (RAW_DATA, string (buf.constData (), buf.size()), "png"),
            w, h, "", "");
    doc << t;
  } else if (md->hasFormat("application/postscript")) {
    buf= md->data("application/postscript");
    tree t (IMAGE, tree (RAW_DATA, string (buf.constData (), buf.size ()), "ps"),
                   "", "", "", "");
    doc << t;
  } else if (md->hasFormat("application/pdf")) {
    buf= md->data("application/pdf");
    tree t (IMAGE, tree (RAW_DATA, string (buf.constData (), buf.size ()), "pdf"),
                   "", "", "", "");
    doc << t;
  } else if (md->hasText ()) {
    buf= md->text ().toUtf8 ();
    doc << string (buf.constData (), buf.size ());
  }

  if (N(doc)>0) {
    if (N(doc) == 1)
      doc= doc[0];
    else {
      tree sec (CONCAT, doc[0]);
      for (int i=1; i<N(doc); i++)
        sec << " " << doc[i];
      doc= sec;
    }
    int ticket= drop_payload_serial++;
    payloads (ticket)= doc;
    the_gui->process_mouse (tm_widget(), "drop", pt.x1, pt.x2,
                            ticket, texmacs_time ());
    event->acceptProposedAction();
  }
}

static unsigned int
wheel_state (QWheelEvent* event) {
  // TODO: factor mouse_state, tablet_state, wheel_state
  // This should be easier on modern versions of Qt
  unsigned int i= 0;
  Qt::MouseButtons bstate= event->buttons ();
  Qt::KeyboardModifiers kstate= event->modifiers ();
  if ((bstate & Qt::LeftButton     ) != 0) i += 1;
#if QT_VERSION < 0x060000
  if ((bstate & Qt::MidButton      ) != 0) i += 2;
#else
  if ((bstate & Qt::MiddleButton   ) != 0) i += 2;
#endif
  if ((bstate & Qt::RightButton    ) != 0) i += 4;
  if ((bstate & Qt::XButton1       ) != 0) i += 8;
  if ((bstate & Qt::XButton2       ) != 0) i += 16;
#ifdef Q_OS_MAC
    // We emulate right and middle clicks with ctrl and option, but we pass the
    // modifiers anyway: old code continues to work and new one can use them.
  if ((kstate & Qt::MetaModifier   ) != 0) i = 1024+4; // control key
  if ((kstate & Qt::AltModifier    ) != 0) i = 2048+2; // option key
  if ((kstate & Qt::ShiftModifier  ) != 0) i += 256;
  if ((kstate & Qt::ControlModifier) != 0) i += 4096;   // cmd key
#else
  if ((kstate & Qt::ShiftModifier  ) != 0) i += 256;
  if ((kstate & Qt::ControlModifier) != 0) i += 1024;
  if ((kstate & Qt::AltModifier    ) != 0) i += 2048;
  if ((kstate & Qt::MetaModifier   ) != 0) i += 4096;
#endif
  return i;
}

void
QTMWidget::wheelEvent(QWheelEvent *event) {
  if (is_nil (tmwid) || !surface()) return; 
  if (as_bool (call ("wheel-capture?"))) {
#if QT_VERSION >= QT_VERSION_CHECK(5, 15, 0)
    QPointF pos  = event->position();
    QPoint  point= QPointF (pos.x(), pos.y()).toPoint () + origin();
#else
    QPoint  point= event->pos() + origin();
#endif
#if (QT_VERSION >= 0x050000)
    QPoint  wheel= event->pixelDelta();
#else
    double delta= event->delta();
    bool   hor  = event->orientation() == Qt::Horizontal;
    QPoint wheel (hor? delta: 0.0, hor? 0.0: delta);
#endif
    coord2 pt = from_qpoint (point);
    coord2 wh = from_qpoint (wheel);
    unsigned int mstate= wheel_state (event);
    array<double> data; data << ((double) wh.x1) << ((double) wh.x2);
    the_gui -> process_mouse (tm_widget(), "wheel", pt.x1, pt.x2,
                              mstate, texmacs_time (), data);
  }
  else if (QApplication::keyboardModifiers() == Qt::ControlModifier) {
#if QT_VERSION >= 0x060000
    QPoint numPixels = event->pixelDelta();
    QPoint numDegrees = event->angleDelta() / 8;
    
    // compute the zoom factor from numPixels or numDegrees
    double zoomFactor = 0.0; (void) zoomFactor;
    if (!numPixels.isNull()) {
      if (numPixels.y() > 0) {
        call ("zoom-in", object (sqrt (sqrt (sqrt (sqrt (numPixels.y()))))));
      } else {
        call ("zoom-out", object (sqrt (sqrt (sqrt (sqrt (-numPixels.y()))))));
      }
    } else if (!numDegrees.isNull()) {
      if (numDegrees.y() > 0) {
        call ("zoom-in", object (sqrt (sqrt (sqrt (sqrt (numDegrees.y()))))));
      } else {
        call ("zoom-out", object (sqrt (sqrt (sqrt (sqrt (-numDegrees.y()))))));
      }
    }
#else
    if (event->delta() > 0) {
      //double x= exp (((double) event->delta ()) / 500.0);
      //call ("zoom-in", object (x));
      call ("zoom-in", object (sqrt (sqrt (sqrt (sqrt (2.0))))));
    }
    else {
      //double x= exp (-((double) event->delta ()) / 500.0);
      //call ("zoom-out", object (x));
      call ("zoom-out", object (sqrt (sqrt (sqrt (sqrt (2.0))))));
    }
#endif
  }
  else QAbstractScrollArea::wheelEvent (event);
}

void QTMWidget::showEvent (QShowEvent *event) {
  the_gui->force_update();
  QTMScrollView::showEvent (event);
}

#if defined(OS_ANDROID) && QT_VERSION >= 0x060000
void QTMWidget::showKeyboard() {
  // qApp->inputMethod()->show();
}
#endif
