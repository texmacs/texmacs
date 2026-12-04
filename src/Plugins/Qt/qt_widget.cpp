
/******************************************************************************
* MODULE     : qt_widget.cpp
* DESCRIPTION: QT widget class
* COPYRIGHT  : (C) 2008  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "qt_utilities.hpp"
#include "qt_renderer.hpp"

#include "qt_widget.hpp"
#include "qt_ui_element.hpp"
#include "qt_simple_widget.hpp"
#include "qt_tm_widget.hpp"
#include "qt_window_widget.hpp"
#include "qt_chooser_widget.hpp"
#include "qt_color_picker_widget.hpp"
#include "qt_printer_widget.hpp"

#include "boot.hpp"
#include "window.hpp"
#include <QWidget>
#include <QWidgetItem>
#include <QVBoxLayout>
#include <QScrollArea>
#include <QScrollBar>
#include <QScroller>
#include <QTimer>
#include <QResizeEvent>
#include <QShowEvent>
#include <QDebug>
#include <algorithm>
#include "QTMMenuHelper.hpp"
#include "QTMWindow.hpp"
#include "QTMApplication.hpp"


/******************************************************************************
 * qt_widget_rep: the base widget for the Qt port.
 ******************************************************************************/

#ifdef NO_FAST_ALLOC
template<> void
tm_delete<qt_widget_rep> (qt_widget_rep* ptr) {
  if (ptr == NULL) return;
  delete ptr;
}
#else
template<> void
tm_delete<qt_widget_rep> (qt_widget_rep* ptr) {
  if (ptr == NULL) return;
  void *mem= ptr->derived_this ();
  ptr -> ~qt_widget_rep ();
  fast_delete (mem);
}
#endif

static long widget_counter = 0;

qt_widget_rep::qt_widget_rep(types _type, QWidget* _qwid)
  : widget_rep (), id (widget_counter++), qwid (_qwid), type (_type)
{
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_widget_rep: created a " << type_as_string() << LF;
}

qt_widget_rep::~qt_widget_rep() { 
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "~qt_widget_rep: deleted a " << type_as_string() << LF;

  // DON'T DO THIS! (several qt_widget_rep may have the same underlying QWidget)
  // UPD: really? when? And it wouldn't matter since we are using a guarded
  // pointer
//  delete qwid;
}

void
qt_widget_rep::add_child (widget w) {
  children << w;
}

void
qt_widget_rep::remove_child (widget w) {
  if (is_nil (w) || N(children) == 0) return;
  array<widget> kept;
  for (int i = 0; i < N(children); ++i)
    if (is_nil(children[i]) || children[i] != w)
      kept << children[i];
  children = kept;
}

void
qt_widget_rep::add_children (array<widget> a) {
  children << a;
}

void
qt_widget_rep::send (slot s, blackbox val) {
  switch (s) {
    case SLOT_KEYBOARD_FOCUS:
    {
      check_type<bool> (val, s);
      bool focus = open_box<bool> (val);
#if QT_VERSION >= 0x060000
      // A widget in a background tab must not steal the keyboard focus
      // from the visible tab (all tabs share the same top level window)
      if (focus && qwid && QTMMainTabWindow::isInBackgroundTab (qwid))
        break;
#endif
      if (focus && qwid && !qwid->hasFocus()) {
        qwid->activateWindow ();
        qwid->setFocus (Qt::OtherFocusReason);
      }
    }
      break;
    case SLOT_KEYBOARD_FOCUS_ON:
    {
      string field = open_box<string>(val);
      if (qwid) {
        QWidget* target = qwid->findChild<QWidget*> (to_qstring (field));
        if (target == NULL)
          target = qwid->findChild<QWidget*> ("default focus target");
        if (target) target->setFocus(Qt::OtherFocusReason);
      }
      /* FIXME: This would be better than using QObject::findChild but it won't
       work because the array of children is only sloppily used at best
       (meaning some objects are not assigned as children of others...)
       If this is ever made to work, we'll want to handle SLOT_KEYBOARD_FOCUS_ON
       inside qt_input_text_widget_rep and possibly others

      for (int i = 0; i < N(children); ++i)
        if (!is_nil(children[i])) children[i]->send (s, val);
       */
    }
      break;
    case SLOT_NAME:
    {
        // CHECK ME!
      widget_rep* win = qt_window_widget_rep::widget_from_qwidget (qwid);
      if (win != NULL) win->send (SLOT_NAME, val);
    }
      break;
    case SLOT_DESTROY:
    {
      if (DEBUG_QT_WIDGETS)
        debug_widgets << "Resending to " << N(children) << " children" << LF;
      for (int i = 0; i < N(children); ++i)
        if (!is_nil(children[i])) children[i]->send (s, val);
    }
      break;
    default:
      if (DEBUG_QT_WIDGETS)
        debug_widgets << "qt_widget_rep::send(), unhandled " << slot_name (s)
                      << " for widget of type: " << type_as_string() << ".\n";
  }
}

/*! Returns the actual QWidget underlying this qt_widget_rep.
 
 Implementations of this method must comply with the following:
 
  * The policy is to give ownership of the object to the caller.
  * The pointer qt_widget_rep::qwid must be set to the returned object.
  * A new QWidget is built on each call.

 */
QWidget*
qt_widget_rep::as_qwidget (QWidget* parent_widget) {
  (void) parent_widget;
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_widget_rep::as_qwidget() for "
                  << type_as_string() << LF;
  // throw an error?
  FAILED ("qt_widget_rep::as_qwidget() called on base class");
  return qwid;
}

/*! Returns the QAction associated to this qt_widget_rep.
 
 The default action is of type QTMAction, does nothing and is disabled.
 See the remarks about memory management and menu instantiation and insertion
 in the comments to class qt_menu_rep.
 */
QAction*
qt_widget_rep::as_qaction() {
  QAction* a = new QTMAction (NULL); 
  a->setEnabled (false);
  return a;
}

/*! Wraps the underlying QWidget into a QWidgetItem and returns it.

 The policy is to give ownership of the object to the caller.
*/
QLayoutItem*
qt_widget_rep::as_qlayoutitem (QWidget* parent_widget) {
  return new QWidgetItem (as_qwidget (parent_widget)); 
}


QList<QAction*>*
qt_widget_rep::get_qactionlist() {
  return NULL;
}

/*! Returns the widget as a window.
 
 Each TeXmacs widget can at some point be asked to present itself into a window.
 The scheme-originating function window_create () expects this method in every
 widget. 

 This default implementation constructs a wrapper qt_window_widget for the 
 widget and returns it. This wrapper will hold a new QTMPlainWindow object
 which will manage close events and take ownership of the original QWidget.
 qt_window_widget owns the QTMPlainWindow and is responsible for its deletion.
 
 The default implementation should suffice in most cases.

 \param name A unique identifier for the window. This is *not* the window title.
 \param quit A command to be executed when the window closes.
 \return The new qt_window_widget.
*/
class QTMContentHost : public QWidget {
public:
  using QWidget::QWidget;

  QSize sizeHint () const override {
    if (layout ()) {
      layout ()->activate ();
      return layout ()->sizeHint ();
    }
    return QWidget::sizeHint ();
  }

  QSize minimumSizeHint () const override {
    return sizeHint ();
  }
};

/*! A QScrollArea for plain windows (dialogs, preferences) that propagates
    the content's preferred size so dialogs don't shrink to a default 256x192 box,
    while still providing scrollbars whenever the window is smaller than the content. */
class QTMPlainScrollArea : public QScrollArea {
public:
  QTMPlainScrollArea (QWidget* parent = nullptr) : QScrollArea (parent) {
    setSizeAdjustPolicy (QAbstractScrollArea::AdjustToContents);
  }

  QSize sizeHint () const override {
    if (widget ()) {
      if (widget ()->layout ()) {
        widget ()->layout ()->activate ();
      }
      QSize s = widget ()->sizeHint ();
      if (s.isValid () && s.width () > 0 && s.height () > 0) {
        return QSize (s.width () + 4, s.height () + 4);
      }
    }
    return QScrollArea::sizeHint ();
  }

  QSize minimumSizeHint () const override {
    return QSize (200, 150);
  }

  void updateContentGeometry () {
    if (widget ()) {
      if (widget ()->layout ()) {
        widget ()->layout ()->activate ();
      }
      QSize vs = viewport ()->size ();
      if (vs.isValid () && vs.width () > 0 && vs.height () > 0) {
        if (widgetResizable ()) {
          QSize min = widget ()->minimumSizeHint ();
          QSize max = widget ()->maximumSize ();
          QSize target = vs.boundedTo (max).expandedTo (min);
          widget ()->setGeometry (QRect (QPoint (0, 0), target));
        }
      }
    }
  }

protected:
  bool eventFilter (QObject* o, QEvent* e) override {
    if (o == widget () && e->type () == QEvent::LayoutRequest) {
      updateContentGeometry ();
    }
    return QScrollArea::eventFilter (o, e);
  }

  void showEvent (QShowEvent* ev) override {
    QScrollArea::showEvent (ev);
    updateContentGeometry ();
  }

  void resizeEvent (QResizeEvent* ev) override {
    QScrollArea::resizeEvent (ev);
    updateContentGeometry ();
  }
};

widget
qt_widget_rep::plain_window_widget (string name, command quit, int border) {
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_widget_rep::plain_window_widget() around a "
                  << type_as_string() << LF;

  QTMPlainWindow* win = new QTMPlainWindow (nullptr);
  QTMContentHost* contentHost = new QTMContentHost(win);
  QLayoutItem*     li = as_qlayoutitem(contentHost);
  if (li) {
    QLayout* l = li->layout();
    if (! l) {
      l = new QVBoxLayout (contentHost);
      l->addItem (li); // Layout owns the QLayoutItem
    }
    contentHost->setLayout (l); // Transfers ownership of QWidgets in QLayoutItems to contentHost
  } else {
    QWidget* qw = as_qwidget(contentHost);
    if (qw) {
      QLayout* l = new QVBoxLayout (contentHost);
      contentHost->setLayout (l); // And the QLayout to the content host.
      l->addWidget (qw);  // qw now belongs to the QWidget with the layout
    } else {
      FAILED ("attempt to create a window around a nil QWidget");
    }
  }

  if (QLayout* hostLayout = contentHost->layout()) {
    int l,t,r,b;
    hostLayout->getContentsMargins (&l, &t, &r, &b);
    hostLayout->setContentsMargins (l+border, t+border, r+border, b+border);
  }

  QTMPlainScrollArea *scrollArea = new QTMPlainScrollArea(win);
  scrollArea->setWidget(contentHost);
  scrollArea->setWidgetResizable(true);
  scrollArea->setFrameShape(QFrame::NoFrame);
  scrollArea->setHorizontalScrollBarPolicy(Qt::ScrollBarAsNeeded);
  scrollArea->setVerticalScrollBarPolicy(Qt::ScrollBarAsNeeded);
#if QT_VERSION >= 0x060000
  win->setCentralWidget(scrollArea);
#else
  QVBoxLayout* windowLayout = new QVBoxLayout (win);
  windowLayout->setContentsMargins (0, 0, 0, 0);
  windowLayout->addWidget (scrollArea);
#endif

  scrollArea->setAttribute(Qt::WA_AcceptTouchEvents);
  scrollArea->setAttribute(Qt::WA_TouchPadAcceptSingleTouchEvents);
  QScroller::grabGesture(scrollArea, QScroller::TouchGesture);
  
#if QT_VERSION >= 0x060000
  win->setWindowOrTabTitle (to_qstring (name));  // HACK: remove me (see bug#40837)
#else
  win->setWindowTitle (to_qstring (name));
#endif
  
  qt_window_widget_rep* wid = tm_new<qt_window_widget_rep> (win, name, quit);
  wid->add_child (this);

  return widget (wid);
}

/*! Instantiates and returns a new widget which will act as a popup widget.

 This is used by popup_window_widget: subclasses reimplement this method and
 return the appropriate widget, and qt_widget_rep::popup_window_widget()
 is the "interface".
 */
widget
qt_widget_rep::make_popup_widget () {
  return tm_new<qt_popup_widget_rep> ((widget_rep*)this, command());
}

/*! Interface for the creation of popups.
 FIXME: the check below should be unnecessary, but current design is ugly.
 */
widget
qt_widget_rep::popup_window_widget (string s) {
  widget wid= make_popup_widget();
  ASSERT(concrete(wid) != this, "Loop in call to popup_window_widget()");
  return concrete(wid)->popup_window_widget(s);
}

widget
qt_widget_rep::tooltip_window_widget (string s) {
  widget wid= make_popup_widget();
  ASSERT(concrete(wid) != this, "Loop in call to tooltip_window_widget()");
  return concrete(wid)->tooltip_window_widget(s);
}

tm_ostream& operator << (tm_ostream& out, qt_widget w) {
  if (is_nil (w)) return out << "nil";
  return out << "qt_widget of type: " << w.rep->type_as_string();
}
 
/******************************************************************************
* Global functions we export for the creation of windowed widgets by TeXmacs
******************************************************************************/

/*! Creates a decorated window using the given widget.

 Each widget type may choose how to present itself as a window, by 
 reimplementing qt_widget_rep::plain_window_widget(), although the base class
 qt_widget_rep provides a default implementation which suffices in most cases.
 See its documentation.

 \param w    The contents of the window.
 \param name A unique identifier for the window. This is *not* the window title.
 \param q    A command to be executed when the window closes.
*/
widget
plain_window_widget (widget w, string name, command q) {
  if (headless_mode) return headless_widget ();
  if (is_nil (w)) return widget ();
  widget win= concrete(w)->plain_window_widget (name, q);
  if (name != "popup") {
    SI xx, yy, ww, hh;
    xx = yy = ww = hh = -1;
    get_preferred_position (name, xx, yy);
    get_preferred_size (name, ww, hh);
    if (xx != -1)
      set_position (win, xx, yy);
    if (ww != -1)
      set_size (win, ww, hh);
  }
  return win;
}

/*! Creates an undecorated window with name s and contents w.
 */
widget
popup_window_widget (widget w, string s) {
  if (headless_mode) return headless_widget ();
  if (is_nil (w)) return widget ();
  return concrete(w)->popup_window_widget (s);
}

widget
tooltip_window_widget (widget w, string s) {
  if (headless_mode) return headless_widget ();
  if (is_nil (w)) return widget ();
  return concrete(w)->tooltip_window_widget (s);
}

/*! A factory for a popup widget container whose contents are to be unmapped as 
 soon as the mouse exits the widget. 
 
 There are currently two kinds of popup widgets: those whose underlying QWidget
 is a QMenu, and those that hold any sort of QWidget. The former are used in
 edit_mouse.cpp to implement a contextual menu in the canvas and are implemented
 using qt_menu_rep; the latter are used for help-balloons and are implemented
 using qt_popup_widget_rep.
 
 \param w The widget to be placed in the popup. It will be deleted after the
 mouse leaves the popup.
 \return The popup widget.
 */
widget
popup_widget (widget w) {
  if (headless_mode) return headless_widget ();
  if (is_nil (w)) return widget ();
  return concrete(w)->make_popup_widget();
}

/*! Destroys a window as created via qt_window_widget.

 In the QT implementation explicitly destroying window widgets should
 not be necessary since the widget itself destroys the QWidget as soon as
 its destructor is called. No memory leak should be caused by this trivial
 implementation.
 */
void
destroy_window_widget (widget w) {
  if (headless_mode || is_nil (w)) return;
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "destroy_window_widget() on "
                  << static_cast<qt_widget_rep*>(w.rep)->type_as_string() << LF;
}


/******************************************************************************
 * TeXmacs interface for the creation of widgets. 
 * See Graphics/Gui/widget.hpp for comments. 
 ******************************************************************************/

widget horizontal_menu (array<widget> a) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::horizontal_menu, a);
  wid->add_children (a);
  return abstract (wid);
}
widget vertical_menu (array<widget> a)  {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::vertical_menu, a);
  wid->add_children (a);
  return abstract (wid);
}
widget horizontal_list (array<widget> a) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::horizontal_list, a);
  wid->add_children (a);
  return abstract (wid);
}
widget vertical_list (array<widget> a) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::vertical_list, a);
  wid->add_children (a);
  return abstract (wid);
}
widget division_widget (string name, widget w) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::division_widget,
                                             name, w);
  wid->add_child (w);
  return abstract (wid);
}
widget aligned_widget (array<widget> lhs, array<widget> rhs, SI hsep, SI vsep,
                       SI lpad, SI rpad) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::aligned_widget,
                                    lhs, rhs, coord4 (hsep, vsep, lpad, rpad));
  wid->add_children (lhs);
  wid->add_children (rhs);
  return abstract (wid);
}
widget tabs_widget (array<widget> tabs, array<widget> bodies) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::tabs_widget,
                                             tabs, bodies);
  wid->add_children (tabs);
  wid->add_children (bodies);
  return abstract (wid);
}
widget icon_tabs_widget (array<url> us, array<widget> ts, array<widget> bs) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::icon_tabs_widget,
                                    us, ts, bs);
  wid->add_children (ts);
  wid->add_children (bs);
  return abstract (wid);
}
widget responsive_tabs_widget (array<widget> tabs, array<widget> bodies) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::responsive_tabs_widget,
                                             tabs, bodies);
  wid->add_children (tabs);
  wid->add_children (bodies);
  return abstract (wid);
}
widget responsive_icon_tabs_widget (array<url> us, array<widget> ts, array<widget> bs) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::responsive_icon_tabs_widget,
                                    us, ts, bs);
  wid->add_children (ts);
  wid->add_children (bs);
  return abstract (wid);
}
widget wrapped_widget (widget w, command cmd) {
  if (headless_mode) return headless_widget ();
  return tm_new<qt_wrapped_widget_rep> (w, cmd);
}
widget tile_menu (array<widget> a, int cols) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::tile_menu, a, cols);
  wid->add_children (a);
  return abstract (wid);
}
widget minibar_menu (array<widget> a) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::minibar_menu, a);
  wid->add_children (a);
  return abstract (wid);
}
widget menu_separator (bool vertical) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::menu_separator,
                                             vertical);
  return abstract (wid);
}
widget menu_group (string name, int style) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::menu_group,
                                             name, style);
  return abstract (wid);
}
widget pulldown_button (widget w, promise<widget> pw) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::pulldown_button,
                                             w, pw);
    // FIXME: the promise widget isn't added to the children when it's evaluated
    //  wid->add_child (??);
  return abstract(wid);
}
widget pullright_button (widget w, promise<widget> pw) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::pullright_button,
                                             w, pw);
    // FIXME: the promise widget isn't added to the children when it's evaluated
    //  wid->add_child (??);
  return abstract(wid);
}
widget menu_button (widget w, command cmd, string pre, string ks, int style) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::menu_button,
                                             w, cmd, pre, ks, style);
  wid->add_child (w);
  return abstract (wid);
}
widget balloon_widget (widget w, widget help) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::balloon_widget,
                                             w, help);
  wid->add_child (w);
  return abstract (wid);
}
widget text_widget (string s, int style, color col, bool tsp) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::text_widget,
                                             s, style, col, tsp);
  return abstract (wid);
}
widget xpm_widget (url file_name) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::xpm_widget,
                                             file_name);
  return abstract (wid);
}
widget toggle_widget (command cmd, bool on, int style) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::toggle_widget,
                                             cmd, on, style);
  return abstract (wid);
}
widget enum_widget (command cmd, array<string> vals, string val, int style,
                    string width) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::enum_widget,
                                             cmd, vals, val, style, width);
  return abstract (wid);
}
widget setting_toggle_widget (command cmd, string setting, bool on, int style) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::setting_toggle_widget,
                                             cmd, setting, on, style);
  return abstract (wid);
}
widget setting_enum_widget (command cmd, string setting, array<string> vals,
                          string val, int style, string width) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::setting_enum_widget,
                                             cmd, setting, vals, val, style, width);
  return abstract (wid);
}
widget setting_group_widget (string text, array<widget> vals, int style) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::setting_group_widget,
                                             text, vals, style);
  wid->add_children (vals);
  return abstract (wid);
}
widget choice_widget (command cmd, array<string> vals, array<string> chosen,
		      int style) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::choice_widget,
                                             cmd, vals, chosen, true, style);
  return abstract (wid);
}
widget choice_widget (command cmd, array<string> vals, string cur,
		      int style) {
  if (headless_mode) return headless_widget ();
  array<string> chosen (1);
  chosen[0]= cur;
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::choice_widget,
                                             cmd, vals, chosen, false, style);
  return abstract (wid);
}
widget choice_widget (command cmd, array<string> vals, string cur, string filter) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::filtered_choice_widget,
                                             cmd, vals, cur, filter);
  return abstract (wid);
}
widget user_canvas_widget (widget w, int style) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::scrollable_widget,
                                             w, style);
  wid->add_child (w);
  return abstract (wid);
}
widget resize_widget (widget w, int style, string w1, string h1,
                      string w2, string h2, string w3, string h3,
                      string hpos, string vpos) {
  typedef triple<string, string, string> T1;
  if (headless_mode) return headless_widget ();
  (void) hpos; (void) vpos;
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::resize_widget,
                                             w, style, T1(w1, w2, w3),
                                                       T1(h1, h2, h3));
  wid->add_child (w);
  return abstract (wid);
}
widget hsplit_widget (widget l, widget r) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::hsplit_widget, l, r);
  wid->add_children (array<widget> (l, r));
  return abstract (wid);
}
widget vsplit_widget (widget t, widget b) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::vsplit_widget, t, b);
  wid->add_children (array<widget> (t, b));
  return abstract (wid);
}
widget refresh_widget (string tmwid, string kind) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::refresh_widget,
                                             tmwid, kind);
    // FIXME: decide what to do with children in QTMRefresh::recompute()
  return abstract (wid);
}
widget refreshable_widget (object promise, string kind) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::refreshable_widget,
                                             promise, kind);
    // FIXME: decide what to do with children in QTMRefreshable::recompute()
  return abstract (wid);
}
widget glue_widget (bool hx, bool vx, SI w, SI h) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_ui_element_rep::glue_widget,
                                             hx, vx, w/PIXEL, h/PIXEL);
  return abstract (wid);
}
widget glue_widget (tree col, bool hx, bool vx, SI w, SI h) {
  if (headless_mode) return headless_widget ();
  return tm_new<qt_glue_widget_rep> (col, hx, vx, w, h);
}
widget inputs_list_widget (command call_back, array<string> prompts) {
  if (headless_mode) return headless_widget ();
  return tm_new<qt_inputs_list_widget_rep> (call_back, prompts);
}
widget input_text_widget (command call_back, string type, array<string> def,
                          int style, string width) {
  if (headless_mode) return headless_widget ();
  return tm_new<qt_input_text_widget_rep> (call_back, type, def, style, width);
}
widget color_picker_widget (command call_back, bool bg, array<tree> proposals) {
  if (headless_mode) return headless_widget ();
  return tm_new<qt_color_picker_widget_rep> (call_back, bg, proposals);
}
widget file_chooser_widget (command cmd, string type, string prompt) {
  if (headless_mode) return headless_widget ();
  return tm_new<qt_chooser_widget_rep> (cmd, type, prompt);
}
widget printer_widget (command cmd, url ps_pdf_file) {
  if (headless_mode) return headless_widget ();
  return tm_new<qt_printer_widget_rep> (cmd, ps_pdf_file);
}
widget texmacs_widget (int mask, command quit) {
  if (headless_mode) return headless_widget ();
  if (mask) return tm_new<qt_tm_widget_rep> (mask, quit);
  else      return tm_new<qt_tm_embedded_widget_rep> (quit);
}
widget ink_widget (command cb) {
  NOT_IMPLEMENTED("Ink widget");
  (void) cb; return widget();
}
widget tree_view_widget (command cmd, tree data, tree actions) {
  if (headless_mode) return headless_widget ();
  qt_widget wid = qt_ui_element_rep::create (qt_widget_rep::tree_view_widget,
                                             cmd, data, actions);
  return abstract (wid);

}
  //// Widgets which are not strictly required by TeXmacs have void implementations

widget empty_widget () { NOT_IMPLEMENTED("empty_widget"); return widget(); }
widget extend_widget (widget w, array<widget> a) { (void) a; return w; }
widget wait_widget (SI width, SI height, string message) {
  (void) width; (void) height; (void) message; return widget();
}
