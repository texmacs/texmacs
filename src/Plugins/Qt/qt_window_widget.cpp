
/******************************************************************************
 * MODULE     : qt_window_widget.hpp
 * DESCRIPTION: QT window widget.
 * COPYRIGHT  : (C) 2008  Massimiliano Gubinelli
 *******************************************************************************
 * This software falls under the GNU general public license version 3 or later.
 * It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
 * in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
 ******************************************************************************/

#include "qt_window_widget.hpp"
#include "qt_tm_widget.hpp"
#include "qt_utilities.hpp"
#include "qt_gui.hpp"
#include "QTMWindow.hpp"
#include "QTMGuiHelper.hpp"
#include "QTMMenuHelper.hpp"
#include "QTMApplication.hpp"

// Global flag: the next qt_window_widget_rep will be shown as a floating popup
// instead of being added to the tab bar. Reset to false after each use.
static bool g_next_window_as_popup = false;

void gui_set_next_window_as_popup () {
  g_next_window_as_popup = true;
}

#include "message.hpp"
#include "analyze.hpp"
#include "window.hpp"

#include <QApplication>
#include <QGuiApplication>
#include <QMainWindow>
#include <QWidget>
#include <QWindow>
#include <QVariant>
#include <QDockWidget>

/* Windows are created at their previous position, which is saved in
   user preferences.
   When this position no longer exists (e.g. after disconnecting an
   auxiliary screen) the window is not visible for some plateforms.
   So we force widgets to be created on the same screen as the main
   TeXmacs window. */

#if QT_VERSION >= 0x060000
static QPoint
ensure_visible_position (const QPoint& p,
			 const QScreen* screen, const QSize& s) {
  if (screen == NULL) return p;
  QRect r (p, s);
  QRect g= screen->availableGeometry();
  if (r.left () > g.right ()) r.translate (g.right () - r.right (), 0);
  if (r.left () < g.left ()) r.translate (g.left () - r.left (), 0);
  if (r.top () > g.bottom ()) r.translate (0, g.bottom () - r.bottom ());
  if (r.top () < g.top ()) r.translate (0, g.top () - r.top ());
  //qDebug () << "ensure_visible_position of" << p << "and" << s
  //	    << "within" << g << "returns" << r;
  return r.topLeft ();
}
#endif

/*! Construct a qt_window_widget_rep around an already compiled widget.
 
 This means that the QWidget passed as an argument already represents a fully 
 parsed and compiled scheme widget. We use this fact to decide whether we must
 be resizable or not, for instance.
 
 The parameter "fake" means this qt_window_widget_rep is not part of the window
 list, so the nr_windows global variable must not be updated.
 */
qt_window_widget_rep::qt_window_widget_rep (QWidget* _wid, string name,
                                            command _quit, bool _fake)
: qt_widget_rep (window_widget, _wid), win_id (0), orig_name(name), quit(_quit), fake(_fake)
{
  qwid->setProperty ("texmacs_window_widget",
                     QVariant::fromValue ((void*) this));

  if (g_next_window_as_popup) {
    qwid->setProperty ("tmWindowMode", QString ("popup"));
    g_next_window_as_popup = false;
  }
  
#if QT_VERSION >= 0x060000
  QPointer<QTMMainTab> mainTab = qobject_cast<QTMMainTab *>(qwid);
  if (mainTab) {
    QTMCommand* qtmcmd = new QTMCommand (mainTab, quit);
    QObject::connect(mainTab, SIGNAL (requestClose()), qtmcmd, SLOT (apply()), Qt::UniqueConnection);
  } else if (qwid->metaObject() -> 
      indexOfSignal (QMetaObject::normalizedSignature ("closed()").constData ()) != -1) {
    QTMCommand* qtmcmd = new QTMCommand (qwid, quit);
    QObject::connect(qwid, SIGNAL (closed()), qtmcmd, SLOT (apply()));
  }
#else
  if (qwid->metaObject() -> 
      indexOfSignal (QMetaObject::normalizedSignature ("closed()").constData ()) != -1) {
    QTMCommand* qtmcmd = new QTMCommand (qwid, quit);
    QObject::connect(qwid, SIGNAL (closed()), qtmcmd, SLOT (apply()));
  }
#endif

  if (!has_resizable_children (_wid))
    qwid->setFixedSize (qwid->sizeHint());
  
    // HACK: don't increment window count for side tools or any other fake windows
  if (!fake) win_id = ++nr_windows;
  
  if (DEBUG_QT)
    debug_qt << "Creating qt_window_widget " << id << "\n";

  if (tm_style_sheet == "") {
    QPalette pal;
#if QT_VERSION >= 0x060000
    QColor winbg = pal.color (QPalette::Window);
    if (winbg.red() + winbg.green() + winbg.blue () < 255)
      pal.setColor (QPalette::Window, QColor (240, 240, 240));
#else
    QColor winbg = pal.color (QPalette::Background);
    if (winbg.red() + winbg.green() + winbg.blue () < 255)
      pal.setColor (QPalette::Background, QColor (240, 240, 240));
#endif
    _wid->setPalette (pal);
  }
}

/*!
 WARNING! This should be the only place were QWidgets are destroyed!
 */
qt_window_widget_rep::~qt_window_widget_rep ()
{
  if (qwid) qwid->setProperty ("texmacs_window_widget", QVariant());
  if (!fake) nr_windows--;
  if (DEBUG_QT)
    debug_qt << "Deleting qt_window_widget " << id << "\n";
  if (qwid) {
#if QT_VERSION >= 0x060000
    QTMMainTab* mainTab = qobject_cast<QTMMainTab*> (qwid);
    if (mainTab && mainTab->parentTabWindow () != nullptr) {
      mainTab->closeWindowOrTab ();
    } else {
      qwid->hide ();
    }
#else
    qwid->hide ();
#endif
    qwid->deleteLater(); // this caused bug 61884
  }
}

widget
qt_window_widget_rep::popup_window_widget (string s)
{
  if (!qwid) return this;
#if QT_VERSION >= 0x060000
  QPointer<QTMMainTab> mainTab = qobject_cast<QTMMainTab *>(qwid);
  if (mainTab) {
    mainTab->setWindowOrTabTitle (to_qstring (s));
  } else {
    qwid->setWindowTitle (to_qstring (s));
  }
#else
  qwid->setWindowTitle (to_qstring (s));
#endif
  qwid->setWindowModality (Qt::NonModal);
  qwid->setWindowFlags (Qt::Popup);
  return this;
}

/*! Looks among the widget's parents for the containing texmacs window
 */
widget_rep* 
qt_window_widget_rep::widget_from_qwidget (QWidget* q)
{
  while (q != NULL) {
    QVariant v = q->property ("texmacs_window_widget");
    if (v.canConvert<void*> ())
      return static_cast<widget_rep*> (v.value<void*> ());
    else
      q = q->parentWidget();
  }
  return NULL;
}

/*! Returns true if any of the child QWidgets has different minimum and maximum
 sizes, as set by qt_ui_element_rep::as_qwidget() for resize_widgets.
 */
bool
qt_window_widget_rep::has_resizable_children (QWidget* w, bool ret) {
    // Ignore any non QWidgets
  if (!w) return false;
  
    // Hack: these must always be resizable
  if (qobject_cast<QMainWindow*> (w) || qobject_cast<QDockWidget*> (w) || qobject_cast<QScrollArea*> (w))
    return true;

  ret = (w->minimumSize() != QSize (0,0) &&
         w->maximumSize() != QSize (QWIDGETSIZE_MAX, QWIDGETSIZE_MAX) &&
         w->minimumSize() != w->maximumSize());
  
  QObjectList ch = w->children();
  for (int i=0; i<ch.size(); ++i)
    ret = ret || has_resizable_children (qobject_cast<QWidget*> (ch[i]), ret);
  
  return ret;
}

void
qt_window_widget_rep::send (slot s, blackbox val) {
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_window_widget_rep::send " << slot_name (s) << LF;
  
  switch (s) {
    case SLOT_SIZE:
    {
      check_type<coord2>(val, s);
      coord2 p = open_box<coord2> (val);
      if (qwid) {
#if QT_VERSION >= 0x060000
        QPointer<QTMMainTab> mainTab = qobject_cast<QTMMainTab *>(qwid);
        QSize size = to_qsize (p);
        QTMApplication* app = headless_mode ? nullptr : tmapp ();
        if (!app || !app->useTabWindow () || !mainTab) {
          qwid->resize (size);
        } else {
          mainTab->resizeWindowOrTab (size);
        }
#else
        qwid->resize (to_qsize (p));
#endif
      }
    }
      break; 
    case SLOT_POSITION:
    {
      check_type<coord2>(val, s);
      if (get_user_preference("disable texmacs window positioning") == "on") {
        break;
      }
      coord2 p = open_box<coord2> (val);
#if QT_VERSION >= 0x060000
      // A window displayed as a tab is positioned by its tab window
      if (qwid && !qwid->isWindow () && qobject_cast<QTMMainTab *> (qwid))
        break;
#endif
      if (qwid) {
        QPoint pt = to_qpoint (p);
#if defined(OS_MACOS) && QT_VERSION < 0x060000
	// to avoid window under menu bar on MAC when moving at (0,0)
        pt.ry() = (pt.y() <= 40) ? 40 : pt.y();
#endif
#if QT_VERSION >= 0x060000
	pt= ensure_visible_position (pt, qwid->screen (), qwid->size ());
#endif
        qwid->move (pt);
      }
    }
      break;
    case SLOT_VISIBILITY:
    {
      check_type<bool> (val, s);
      bool flag = open_box<bool> (val);
#if QT_VERSION >= 0x060000
      QTMMainTab *mainTab = qobject_cast<QTMMainTab *>(qwid);
      if (qwid) {
        QTMApplication* app = headless_mode ? nullptr : tmapp ();
        bool showAsPopup = qwid->property ("tmWindowMode").toString () == "popup";
        if (!flag) {
          if (mainTab && mainTab->parentTabWindow () != nullptr) {
            mainTab->closeWindowOrTab ();
          } else {
            qwid->hide ();
          }
        } else if (!app || !app->useTabWindow () || showAsPopup || !mainTab) {
          qwid->show ();
          qwid->raise ();
        } else if (QPointer<QTMMainTabWindow> tabWindow =
                     mainTab->parentTabWindow ()) {
          // Already a tab: bring it to front in its own tab window
          // (do not move it into the most recently activated one)
          tabWindow->showWidget (mainTab);
        } else {
          app->mainTabWindow ().showWidget (mainTab);
        }
      }
#else
      if (qwid) {
        if (flag) {
          qwid->show();
          qwid->raise();
        }
        else qwid->hide();
      }
#endif
    }
      break;
    case SLOT_MOUSE_GRAB:
    {   
      check_type<bool> (val, s);
      bool flag = open_box<bool> (val);  // true= get grab, false= release grab
      if (flag && qwid) {
        qwid->setWindowFlags (Qt::Window);  // ok?
        qwid->setWindowModality (Qt::WindowModal); //ok?
        qwid->show();
      }
    }   
      break;
    case SLOT_NAME:   // sets window *title* not the name
    {   
      check_type<string> (val, s);
      string name = open_box<string> (val);
      if (qwid) qwid->setWindowTitle (to_qstring (name * "[*]"));
    }
      break;
    case SLOT_MODIFIED:
    {
      check_type<bool> (val, s);
      bool flag = open_box<bool> (val);
      if (qwid) qwid->setWindowModified (flag);
    }
      break;
    case SLOT_REFRESH:
    {
      check_type<string> (val, s);
      string kind = open_box<string> (val);
      the_gui->gui_helper->emitTmSlotRefresh (kind);
    }
      break;
    default:
      qt_widget_rep::send(s, val);
  }
}

blackbox
qt_window_widget_rep::query (slot s, int type_id) {
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_window_widget_rep::query " << slot_name(s) << LF;
  switch (s) {
    case SLOT_IDENTIFIER:
    {
      check_type_id<int> (type_id, s);
      return close_box<int> (win_id);
    }

    case SLOT_POSITION:
    {
      check_type_id<coord2> (type_id, s);
      if (!qwid) return close_box<coord2> (coord2 (0, 0));
      QRect g;
        // FIXME: dock widgets are embedded into qt_window_widget_reps as a temporary hack
        // because of this the underlying widget is not always a top level window
      if (qwid->isWindow()) g = qwid->frameGeometry();
      else                  g = qwid->window()->frameGeometry();
        //cout << "wpos: " << pt.x() << ", " << pt.y() << LF;
      return close_box<coord2> (from_qpoint (QPoint (g.x(), g.y())));
    }

    case SLOT_SIZE:
    {
      check_type_id<coord2> (type_id, s);
      if (!qwid) return close_box<coord2> (coord2 (640, 400));
      QSize sz = qwid->frameSize();
      return close_box<coord2> (from_qsize (sz));
    }

    default:
      return qt_widget_rep::query (s, type_id);
  }
}

widget
qt_window_widget_rep::read (slot s, blackbox index) {
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_window_widget_rep::read " << slot_name(s)
                  << "\tWidget id: " << id << LF;
  
  switch (s) {
    case SLOT_WINDOW:  // We use this in qt_gui_rep::show_help_balloon()
      check_type_void (index, s);
      return this;

    default:
      return qt_widget_rep::read (s, index);
  }
}

void
qt_window_widget_rep::notify (slot s, blackbox new_val) {
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_window_widget_rep::notify " << slot_name(s) << LF;
  widget_rep::notify (s, new_val);
}


/******************************************************************************
 * popup widget
 ******************************************************************************/


#if QT_VERSION >= 0x060000
static QWidget*
active_popup_parent () {
  if (headless_mode) return nullptr;
  QWidget* w = QApplication::activeWindow ();
  if (w && w->isVisible () && !qobject_cast<QTMPopupWidget*> (w))
    return w->window ();
  if (QWidget* fw = QApplication::focusWidget ()) {
    w = fw->window ();
    if (w && w->isVisible () && !qobject_cast<QTMPopupWidget*> (w))
      return w;
  }
  const QWidgetList tops = QApplication::topLevelWidgets ();
  for (QWidget* top : tops) {
    if (top && top->isVisible () && qobject_cast<QMainWindow*> (top))
      return top;
  }
  return nullptr;
}
#endif

qt_popup_widget_rep::qt_popup_widget_rep (widget wid, command _quit)
: qt_widget_rep(qt_widget_rep::popup_widget, 0), quit(_quit) {
  
  QWidget* content = is_nil (wid) ? nullptr : concrete(wid)->as_qwidget(nullptr);
  QWidget* parent = nullptr;
#if QT_VERSION >= 0x060000
  if (QGuiApplication::platformName ().startsWith (QStringLiteral ("wayland")))
    parent = active_popup_parent ();
#endif
  qwid = new QTMPopupWidget(content, parent);

  if (qwid && qwid->metaObject() ->
      indexOfSignal (QMetaObject::normalizedSignature ("closed()").constData ()) != -1) {
    QTMCommand* qtmcmd = new QTMCommand(qwid, quit);
    QObject::connect(qobject_cast<QTMPopupWidget*>(qwid), SIGNAL (closed()), qtmcmd, SLOT (apply()));
  }
}

/*!
 WARNING! This should be the only place were QWidgets are destroyed!
 */
qt_popup_widget_rep::~qt_popup_widget_rep () {
  if (qwid) qwid->deleteLater();
}

widget
qt_popup_widget_rep::popup_window_widget(string s) {
  if (!qwid) return this;
#if QT_VERSION >= 0x060000
  QPointer<QTMMainTab> mainTab = qobject_cast<QTMMainTab *>(qwid);
  if (mainTab) {
    mainTab->setWindowOrTabTitle (to_qstring (s));
  } else {
    qwid->setWindowTitle (to_qstring (s));
  }
#else
  qwid->setWindowTitle (to_qstring (s));
#endif
  return this;
}

widget
qt_popup_widget_rep::tooltip_window_widget (string s) {
  if (!qwid) return this;
#if QT_VERSION >= 0x060000
  QPointer<QTMMainTab> mainTab = qobject_cast<QTMMainTab *>(qwid);
  if (mainTab) {
    mainTab->setWindowOrTabTitle (to_qstring (s));
  } else {
    qwid->setWindowTitle (to_qstring (s));
  }
#else
  qwid->setWindowTitle (to_qstring (s));
#endif
  qwid->setWindowModality (Qt::NonModal);
  qwid->setAttribute (Qt::WA_ShowWithoutActivating);
  qwid->setAttribute (Qt::WA_TransparentForMouseEvents);
  qwid->setWindowFlags (Qt::ToolTip | Qt::WindowDoesNotAcceptFocus | Qt::WindowTransparentForInput);
  QSize sh = qwid->sizeHint ();
  if (sh.isValid () && sh.width () > 0 && sh.height () > 0) {
    qwid->resize (sh);
  }
  return this;
}



void
qt_popup_widget_rep::send (slot s, blackbox val) {

  switch (s) {
    case SLOT_SIZE:
    {
      check_type<coord2>(val, s);
      if (!qwid) break;
#if QT_VERSION >= 0x060000
      QPointer<QTMMainTab> mainTab = qobject_cast<QTMMainTab *>(qwid);
      QTMApplication* app = headless_mode ? nullptr : tmapp ();
      if (!app || !app->useTabWindow () || !mainTab) {
        qwid->resize (to_qsize (open_box<coord2> (val)));
      } else {
        mainTab->resizeWindowOrTab (to_qsize (open_box<coord2> (val)));
      }
#else
      qwid->resize (to_qsize (open_box<coord2> (val)));
#endif
    }
      break;
      
    case SLOT_POSITION:
    {
      check_type<coord2>(val, s);
      if (qwid) qwid->move (to_qpoint (open_box<coord2> (val)));
    }
      break;
      
    case SLOT_VISIBILITY:
    {
      check_type<bool> (val, s);
      bool visible = open_box<bool> (val);
      if (qwid) {
#if QT_VERSION >= 0x060000
        if (visible && QGuiApplication::platformName ().startsWith (QStringLiteral ("wayland"))) {
          QWidget* pwid = qwid->parentWidget ();
          if (!pwid || !pwid->isVisible ()) pwid = active_popup_parent ();
          QWindow* pwin = (pwid && pwid->window ()) ? pwid->window ()->windowHandle () : nullptr;
          if (pwin) {
            if (!qwid->windowHandle ()) qwid->createWinId ();
            if (QWindow* w = qwid->windowHandle ())
              w->setTransientParent (pwin);
          }
        }
#endif
        qwid->setVisible (visible);
      }
    }
      break;
      
      //FIXME: what's this?
    case SLOT_MOUSE_GRAB:
    {   
      check_type<bool> (val, s);
      if (!qwid) break;
      bool flag = open_box<bool> (val);  // true= get grab, false= release grab
      
      qwid->hide();
      if (flag) qwid->setWindowModality(Qt::WindowModal); //ok?
      else      qwid->setWindowModality(Qt::NonModal);    //ok?
      qwid->show();
    }   
      break;

    default:
      qt_widget_rep::send(s, val);
  }
  
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_popup_widget_rep: sent " << slot_name (s) 
                  << "\t\tto widget\t"         << type_as_string() << LF;
}

blackbox
qt_popup_widget_rep::query (slot s, int type_id) {
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_popup_widget_rep::query " << slot_name(s) << LF;
  switch (s) {
    case SLOT_POSITION:
    {
      check_type_id<coord2> (type_id, s);
      if (!qwid) return close_box<coord2> (coord2 (0, 0));
      return close_box<coord2> (from_qpoint (qwid->pos()));
    }
    case SLOT_SIZE:
    {
      check_type_id<coord2> (type_id, s);
      if (!qwid) return close_box<coord2> (coord2 (640, 400));
      return close_box<coord2> (from_qsize (qwid->size()));
    }
    default:
      return qt_widget_rep::query (s, type_id);
  }
}
