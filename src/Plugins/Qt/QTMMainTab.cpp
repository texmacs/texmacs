/******************************************************************************
* MODULE     : QTMMainTab.cpp
* DESCRIPTION: Base class for widgets that can be displayed as tabs or windows.
* COPYRIGHT  : (C) 2026 Liza Belos
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include <QtGlobal>

#if QT_VERSION >= 0x060000

#include "QTMMainTab.hpp"
#include "QTMMainTabWindow.hpp"

#include <QWidget>
#include <QEvent>

static QTMMainTabWindow*
findParentTabWindow (const QWidget *widget) {
  const QWidget *current = widget;
  while (current != nullptr) {
    QTMMainTabWindow *tabWindow =
      qobject_cast<QTMMainTabWindow*> (const_cast<QWidget*> (current));
    if (tabWindow != nullptr) return tabWindow;
    current = current->parentWidget ();
  }
  return nullptr;
}

QTMMainTab::QTMMainTab (QWidget *parent) : QMainWindow (parent) {
  mTitle = windowTitle ();
  mIcon  = windowIcon ();
}

QTMMainTab::~QTMMainTab () {
  mBeingDestroyed = true;
  emit windowOrTabClosed ();
}

QPointer<QTMMainTabWindow>
QTMMainTab::parentTabWindow () const {
  return QPointer<QTMMainTabWindow> (findParentTabWindow (this));
}

QString
QTMMainTab::tabTitle () const {
  QString title = windowTitle ();
  title.replace (QStringLiteral ("[*]"),
                 isWindowModified () ? QStringLiteral ("*") : QString ());
  return title;
}

void
QTMMainTab::setWindowOrTabTitle (const QString &title) {
  mTitle = title;
  setWindowTitle (title);
}

void
QTMMainTab::setWindowOrTabIcon (const QIcon &icon) {
  mIcon = icon;
  setWindowIcon (icon);
  emit tabIconChanged (icon);
}

void
QTMMainTab::changeEvent (QEvent *event) {
  // setWindowTitle () and setWindowModified () only reach the platform
  // for top-level windows; when embedded as a tab, forward both to the
  // tab window so each tab stays synchronized with its window title.
  if (!mBeingDestroyed) {
    if (event->type () == QEvent::WindowTitleChange) {
      mTitle = windowTitle ();
      emit tabTitleChanged (tabTitle ());
    } else if (event->type () == QEvent::ModifiedChange) {
      emit tabTitleChanged (tabTitle ());
      emit tabModifiedChanged (isWindowModified ());
    }
  }
  QMainWindow::changeEvent (event);
}

void
QTMMainTab::resizeWindowOrTab (const QSize &size) {
  QTMMainTabWindow *tabWindow = findParentTabWindow (this);
  if (tabWindow != nullptr) {
    resize (size);
    updateGeometry ();
    return;
  }
  resize (size);
}

void
QTMMainTab::closeWindowOrTab () {
  const bool wasInTabWindow = (findParentTabWindow (this) != nullptr);
  emit windowOrTabClosed ();
  if (!wasInTabWindow) {
    close ();
  }
}

#endif // QT_VERSION >= 0x060000
