
/******************************************************************************
* MODULE     : QTMGuiHelper.cpp
* DESCRIPTION: QT Gui helper class.
*              Infrastructure for delayed menu installation 
* COPYRIGHT  : (C) 2008 Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "QTMGuiHelper.hpp"
#if QT_VERSION >= 0x060000
#include "QTMWaitDialog.hpp"
#endif
#include "qt_tm_widget.hpp"
#include "qt_utilities.hpp"
#include "scheme.hpp"
#include "iterator.hpp"
#include <QFileOpenEvent>

void
QTMGuiHelper::doUpdate () {
BEGIN_SLOT
  // cout << "UPDATE " << texmacs_time () << LF;
  gui->update();
END_SLOT
}

void
QTMGuiHelper::doRefresh () {
BEGIN_SLOT
  emit refresh();
END_SLOT
}

bool
QTMGuiHelper::eventFilter (QObject *obj, QEvent *event) {
  if (event->type() == QEvent::FileOpen) {
    static bool new_window_flag= false;
    QFileOpenEvent* openEvent = static_cast<QFileOpenEvent *>(event);
    const QUrl url = openEvent->url();
    QByteArray tmp;
    if (url.isLocalFile())
      tmp= openEvent->file().toUtf8();
    else
      tmp= url.toDisplayString().toUtf8();
    const string s (tmp.constData(), tmp.size());
    const char *win= new_window_flag? ":new-window": ":current-window";
    if (DEBUG_EVENTS)
      debug_events << "File open event: " << s << " " << win << LF;
    exec_delayed (scheme_cmd (list_object (symbol_object ("load-buffer"),
                              object (url_system (s)), eval (win))));
    new_window_flag= true;
    return true;
  } else {
      // standard event processing
    return QObject::eventFilter (obj, event);
  }
}

void
QTMGuiHelper::aboutToShowMainMenu() {
BEGIN_SLOT
  //cout << "Show :" << menu_count << LF;
#if QT_VERSION >= 0x060000
  QTMFreezeWatchdog::pause();
#endif
  menu_count++;
END_SLOT
}

void 
QTMGuiHelper::aboutToHideMainMenu() {
BEGIN_SLOT
  menu_count--;
#if QT_VERSION >= 0x060000
  QTMFreezeWatchdog::resume();
#endif
  //cout << "Hide :" << menu_count << " " << N(waiting_widgets) <<  LF;
  if (menu_count <= 0) {
    menu_count = 0;
    QTimer::singleShot (0, the_gui->gui_helper, SLOT (doPopWaitingWidgets ()));
#if QT_VERSION >= 0x050000
    // get the active widget and process_keyboard_focus
    QTMWidget::setFocusToLast();
#endif
  }
END_SLOT
}

void 
QTMGuiHelper::doPopWaitingWidgets() {
BEGIN_SLOT
#if QT_VERSION >= 0x060000
  if (gui && gui->is_wait_pumping ()) {
    QTimer::singleShot (50, this, SLOT (doPopWaitingWidgets ()));
    return;
  }
#endif
  if (!is_nil (waiting_widgets)) {
    if (DEBUG_QT)
      debug_qt << "Installing postponed menu" << LF;
    qt_tm_widget_rep* wid = waiting_widgets->item;
    waiting_widgets = waiting_widgets->next;
    wid->install_main_menu();
  }
END_SLOT
}

void
QTMGuiHelper::emitTmSlotRefresh (string kind) {
BEGIN_SLOT
  emit tmSlotRefresh (kind);
END_SLOT
}
