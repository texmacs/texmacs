
/******************************************************************************
 * MODULE     : QTMApplication.hpp
 * DESCRIPTION:
 * COPYRIGHT  :
 *******************************************************************************
 * This software falls under the GNU general public license version 3 or later.
 * It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
 * in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
 ******************************************************************************/

#ifndef QTMAPPLICATION_HPP
#define QTMAPPLICATION_HPP

#include <QApplication>
#include <QIcon>
#include <QStyle>
#include <QStyleFactory>
#include <QFileSystemWatcher>
#include "string.hpp"
#include "sys_utils.hpp"
#include "url.hpp"
#include "boot.hpp"
#include "gui.hpp"
#include "QTMKeyboard.hpp"
#include "QTMOnscreenKeyboard.hpp"
#include "QTMIconManager.hpp"
#if QT_VERSION >= 0x060000
#include "QTMMainTabWindow.hpp"
#endif

/* Platforms on which the tabbed main window (preference "enable tab")
   is supported */
#if QT_VERSION >= 0x060000 && (defined(OS_MINGW) || defined(OS_MACOS))
#define QTM_TAB_WINDOW_SUPPORTED
#endif

void init_palette (QApplication* app);
void init_style_sheet (QApplication* app);
void set_standard_style_sheet (QWidget *w);

#if defined(Q_OS_MAC) && QT_VERSION < 0x060000 
#include "QTMMacPasteboardMimePDF.hpp"
#endif

/******************************************************************************
* Local server to receive basic commands (e.g. open files and urls)
******************************************************************************/

#include <QObject>
#include <QLocalServer>
#include <QLocalSocket>

class QTMLocalServer: public QObject {
  Q_OBJECT
  QLocalServer* server;
  bool alive;
  QHash<QLocalSocket*,QString> received;
  FILE* lock_file;
public:
  QTMLocalServer ();
  ~QTMLocalServer ();
  bool is_alive ();

private slots:
  void onNewConnection ();
  void readClientData ();
  void onClientDisconnected ();
};

bool send_to_single_instance (string s);

/******************************************************************************
* QApplication
******************************************************************************/

class QTMApplication: public QApplication {
  Q_OBJECT

#if defined(Q_OS_MAC) && QT_VERSION < 0x060000 
  QMacPasteboardMimePDF mac_pasteboard_mime_pdf;
#endif
  
public:
  
  QTMApplication (int& argc, char** argv);

  void load();
  
  void init_theme ();

  void set_window_icon (string icon_path);
  
  virtual bool notify (QObject* receiver, QEvent* event);

#if QT_VERSION >= 0x060000
  QTMIconManager& icon_manager() {
    return mIconManager;
  }
#endif

  inline QTMKeyboard &keyboard() {
    return mKeyboard;
  }

  inline bool useNewToolbar() {
    return mUseNewToolbar;
  }

  inline bool useTabWindow() {
    return mUseTabWindow;
  }

#if QT_VERSION >= 0x060000
  inline QTMMainTabWindow &mainTabWindow() {
    QTMMainTabWindow* win = QTMMainTabWindow::topTabWindow();
    if (!win) win = new QTMMainTabWindow();
    return *win;
  }
#endif

  inline QTMOnscreenKeyboard* onscreenKeyboard() {
    return mOnscreenKeyboard;
  }

  void toggleOnScreenKeyboardVisibility();

  void notify_preference (string var);

public slots:
    void onCssFileChanged(const QString &path);

signals:
  void themeChanged();

private:
#if QT_VERSION >= 0x060000
  bool mPixmapManagerInitialized = false;
  QTMIconManager mIconManager;
#endif
  QTMKeyboard mKeyboard;
  QPointer<QTMOnscreenKeyboard> mOnscreenKeyboard;
  bool mUseNewToolbar = false;
  bool mUseTabWindow = false;
  QPointer<QFileSystemWatcher> mCssWatcher = nullptr;
  QString mCurrentCssPath;
  QTMLocalServer mLocalServer;
};

inline QTMApplication *tmapp() {
  ASSERT (!headless_mode, "invalid call of tmapp() in headless mode");
  return dynamic_cast<QTMApplication *>(qApp);
}

void qt_notify_preference (string var);

/* How much tool tip positions should be raised (in pixels) so that tool tips
   appear right below the mouse pointer (non zero on macOS only) */
int qt_tooltip_raise ();

class QTMCoreApplication: public QCoreApplication {
  Q_OBJECT
  
public:
  QTMCoreApplication (int& argc, char** argv) :
    QCoreApplication (argc, argv) {}

  void set_window_icon (string icon_path) {
    (void) icon_path;
  }

  virtual bool notify (QObject* receiver, QEvent* event)
  {
    try {
      return QCoreApplication::notify (receiver, event);
    }
    catch (string s) {
      qt_error << "Thrown " << s << LF;
      the_exception= s;
    }
    return false;
  }
};

#endif   // QTMAPPLICATION_HPP
