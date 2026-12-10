#include "QTMApplication.hpp"
#include <QTimer>
#include <QFile>
#if QT_VERSION >= 0x060000
#include <QFileSystemWatcher>
#endif
#include "qt_utilities.hpp"
#if defined(OS_MACOS) && QT_VERSION >= 0x060000
#include <QHelpEvent>
#include <QScreen>
#include <QToolButton>
#include <QToolTip>
#include "MacOS/mac_utilities.h"
#endif

/******************************************************************************
* QTMApplication
******************************************************************************/

QTMApplication::QTMApplication (int& argc, char** argv) :
  QApplication (argc, argv), mOnscreenKeyboard(nullptr), mCssWatcher(nullptr) {
#if QT_VERSION >= 0x060000
    mCssWatcher = new QFileSystemWatcher(this);
    connect(mCssWatcher, &QFileSystemWatcher::fileChanged, 
            this, &QTMApplication::onCssFileChanged);
#endif
}

void QTMApplication::load() {
#if QT_VERSION >= 0x060000 && defined(OS_MINGW)
  mUseNewToolbar = true;
#else
  mUseNewToolbar = false;
#endif
#ifdef QTM_TAB_WINDOW_SUPPORTED
  mUseTabWindow = get_user_preference ("enable tab", "off") == "on";
#else
  mUseTabWindow = false;
#endif

#if QT_VERSION >= 0x060000
  mPixmapManagerInitialized = false;
#endif

  init_theme ();

  mOnscreenKeyboard = new QTMOnscreenKeyboard();
  mOnscreenKeyboard->hide();

#if QT_VERSION >= 0x060000
  if (mUseTabWindow) new QTMMainTabWindow();
#endif
}

void QTMApplication::init_theme () {
#if !defined(OS_MACOS) && QT_VERSION >= 0x060000
  setStyle(QStyleFactory::create("Windows"));
#endif    
  string theme= get_user_preference ("gui theme", "default");
  if (theme != "default" && theme != "light" && theme != "dark") {
    std_warning << "Invalid GUI theme preference: " << theme << ", falling back to default." << LF;
    theme = "default";
  }
#if QT_VERSION < 0x060000
    if (theme == "default") 
      theme = get_default_theme ();
    if (theme == "light")
      tm_style_sheet= "$TEXMACS_PATH/misc/themes/standard-light.css";
    else if (theme == "dark")
      tm_style_sheet= "$TEXMACS_PATH/misc/themes/standard-dark.css";
#else
    if (theme == "default") 
      theme = get_default_theme ();
    if (theme == "light")
      tm_style_sheet= "$TEXMACS_PATH/misc/themes/qt6-light.css";
    else if (theme == "dark")
      tm_style_sheet= "$TEXMACS_PATH/misc/themes/qt6-dark.css";

    string density= get_user_preference ("gui density", "default");
    if (!mUseTabWindow) density = "default";
    if (density == "default")
      density = "normal";
    if (density == "normal")
      tm_style_density= "$TEXMACS_PATH/misc/themes/standard-density-normal.css";
    else if (density == "compact")
      tm_style_density= "$TEXMACS_PATH/misc/themes/standard-density-compact.css";
    else if (density == "large")
      tm_style_density= "$TEXMACS_PATH/misc/themes/standard-density-large.css";

    if (mCssWatcher != nullptr) {
      if (!mCssWatcher->files ().isEmpty ())
        mCssWatcher->removePaths (mCssWatcher->files ());
      QString qcss_path= utf8_to_qstring (concretize (url_system (tm_style_sheet)));
      mCssWatcher->addPath(qcss_path);
      QString qdensity_path= utf8_to_qstring (concretize (url_system (tm_style_density)));
      mCssWatcher->addPath(qdensity_path);
    }
#endif
  
  init_palette (this);
  init_style_sheet (this);
}

void QTMApplication::set_window_icon (string icon_path) {
  url icon_url= url_system (get_env ("TEXMACS_PATH") * icon_path);
  if (exists (icon_url)) {
    const c_string _icon (as_string (icon_url));
    setWindowIcon (QIcon ((const char*) _icon));
  }
  else {
    std_warning << "Could not find TeXmacs icon file: " << as_string (icon_url) << LF;
  }
}

#if defined(OS_MACOS) && QT_VERSION >= 0x060000
static double
qt_scale_factor () {
  // The mac_tooltip_* functions return points, while Qt positions are
  // divided by the QT_SCALE_FACTOR set for the "gui scaling" preference
  static const double qt_scale= [] () {
    bool ok= false;
    double f= qEnvironmentVariable ("QT_SCALE_FACTOR").toDouble (&ok);
    return (ok && f > 0) ? f : 1.0;
  } ();
  return qt_scale;
}

/* The tool tip of a tool button is shown just below the button (as in
   native macOS tool bars) instead of below the pointer, so that it does not
   depend on where the pointer is on the button. */
static bool
show_tool_button_tooltip (QToolButton* button) {
  QString text= button->toolTip ();
  if (text.isEmpty () || !button->isVisible ()) return false;
  QPoint below= button->mapToGlobal (QPoint (0, button->height () + 2));
  // Qt places the tip at the given position plus the cursor offset
  int offset= (int) (mac_tooltip_cursor_height () / qt_scale_factor ());
  QToolTip::showText (below - QPoint (2, offset), text, button, QRect (),
                      button->toolTipDuration ());
  // Make sure that the tip is exactly there (and remains on the screen)
  for (QWidget* tip: QApplication::topLevelWidgets ()) {
    if (!tip->isVisible () || tip->objectName () != "qtooltip_label") continue;
    QPoint p= below;
    if (QScreen* screen= button->screen ()) {
      QRect g= screen->availableGeometry ();
      if (p.x () + tip->width () > g.right ()) p.setX (g.right () - tip->width ());
      if (p.x () < g.left ()) p.setX (g.left ());
      if (p.y () + tip->height () > g.bottom ())
        p.setY (button->mapToGlobal (QPoint (0, 0)).y () - tip->height () - 2);
    }
    if (tip->pos () != p) tip->move (p);
  }
  return true;
}
#endif

int
qt_tooltip_raise () {
#if defined(OS_MACOS) && QT_VERSION >= 0x060000
  if (headless_mode) return 0;
  return (int) (mac_tooltip_raise () / qt_scale_factor ());
#else
  return 0;
#endif
}

bool QTMApplication::notify (QObject* receiver, QEvent* event)
{
  try {
#if defined(OS_MACOS) && QT_VERSION >= 0x060000
    // Tool buttons: tool tip below the button.  Other widgets: Qt places
    // tool tips below the pointer by the height of the cursor image, which
    // is padded on recent versions of macOS: raise the position of tool tip
    // requests so that tool tips appear right below the arrow.  The local
    // position is kept, so that per item tool tips still work.
    if (event->type () == QEvent::ToolTip) {
      if (QToolButton* button= qobject_cast<QToolButton*> (receiver))
        if (show_tool_button_tooltip (button)) {
          event->accept ();
          return true;
        }
      int raise= qt_tooltip_raise ();
      if (raise > 0) {
        QHelpEvent* help= static_cast<QHelpEvent*> (event);
        QHelpEvent raised (QEvent::ToolTip, help->pos (),
                           help->globalPos () - QPoint (0, raise));
        bool done= QApplication::notify (receiver, &raised);
        event->setAccepted (raised.isAccepted ());
        return done;
      }
    }
#endif
    return QApplication::notify (receiver, event);
  }
  catch (string s) {
    //c_string cs (s);
    //tm_failure (cs);
    //qt_error << "Thrown " << s << LF;
    the_exception= s;
  }
  return false;
}

void QTMApplication::notify_preference (string var) {
#if QT_VERSION >= 0x060000
  if (mUseTabWindow && (var == "gui theme" || var == "gui density")) {
    init_theme ();
    emit themeChanged();
  }
  else if (var == "gui theme") {
    init_theme ();
    emit themeChanged();
  }
#endif
}

void qt_notify_preference (string var) {
  QTMApplication* app= qobject_cast<QTMApplication*> (QCoreApplication::instance ());
  if (app) app->notify_preference (var);
}


void QTMApplication::onCssFileChanged(const QString &path) {
  (void) path;
  init_theme();
  emit themeChanged();
}

void QTMApplication::toggleOnScreenKeyboardVisibility() {
#if QT_VERSION >= 0x060000
  if (mUseTabWindow && QTMMainTabWindow::topTabWindow()) {
    QTMMainTabWindow::topTabWindow()->attachKeyboard();
  }
#endif
  if (mOnscreenKeyboard) {
    if (mOnscreenKeyboard->isVisible()) {
      mOnscreenKeyboard->hide();
    } else {
      mOnscreenKeyboard->show();
    }
  }
}

/******************************************************************************
* Single instance and messages
******************************************************************************/


QTMLocalServer::QTMLocalServer (): QObject (NULL) {
  server= NULL;
  alive= false;
  lock_file= NULL;
#if defined(Q_OS_MAC)
  return;
#endif
  if (headless_mode) return;
  url f= "$TEXMACS_HOME_PATH/system/tmp/localserver.lock";
  lock_file= texmacs_fopen (concretize (f), "w", false);
  if (lock_file == NULL) {
    //qCritical () << "QTMLocalServer failed to open lock file";
    return;
  }
  texmacs_lock_file (lock_file, true);
  if (lock_file == NULL) {
    //qCritical () << "QTMLocalServer failed to grab lock file";
    return;
  }
  server= new QLocalServer (this);
  connect (server, &QLocalServer::newConnection, this,
	   &QTMLocalServer::onNewConnection);
  if (!QLocalServer::removeServer ("org.texmacs.local")) {
    //qCritical () << "QTMLocalServer failed to grab org.texmacs.local";
    return;
  }      
  if (!server->listen ("org.texmacs.local")) {
    //qCritical () << "QTMLocalServer failed to start: "
    //             << server->errorString ();
    return;
  }
  //qDebug () << "QTMLocalServer is running...";
  alive= true;
}

QTMLocalServer::~QTMLocalServer () {
  if (server) {
    server->close ();
    server->deleteLater ();
  }
  if (lock_file)
    texmacs_fclose (lock_file);     
}

bool
QTMLocalServer::is_alive () { return alive; }

static bool
message_complete (string s) { // same format as tm_link
  int start= 0;
  int i, n= N(s);
  for (i=start; i<n; i++)
    if (s[i] == '\n') break;
  if (i == n) return false;
  return (n - (i+1)) >= as_int (s (start, i));
}

static string
message_receive (string& s) {
  int start= 0;
  int i, n= N(s);
  for (i=start; i<n; i++)
    if (s[i] == '\n') break;
  if (i == n) return "";
  int l= as_int (s (start, i++));
  string r= s (i, i+l);
  s= s (i+l, n);
  return r;
}

static void
apply_command (string s) {
  // make sure that commands are not arbitrary for security purpose
  object t= string_to_object (s);
  if (is_list (t) && !is_null (t) && !is_null (cdr(t)) &&
      is_symbol (car(t)) && as_symbol (car(t)) == "load-buffer" &&
      is_string (cadr(t)))
    eval (t);
}

void
QTMLocalServer::onNewConnection () {
  QLocalSocket *client= server->nextPendingConnection ();
  if (!client) return;
  // qDebug () << "New local client connected";
  connect (client, &QLocalSocket::readyRead, this,
	   &QTMLocalServer::readClientData);
  connect (client, &QLocalSocket::disconnected, this,
	   &QTMLocalServer::onClientDisconnected);
}

void
QTMLocalServer::readClientData () {
  QLocalSocket* client= qobject_cast<QLocalSocket*> (sender ());
  if (!client) return;
  QByteArray data= client->readAll ();
  if (received.contains (client))
    received[client] += QString::fromUtf8 (data);
  else
    received[client]= QString::fromUtf8 (data);
  // qDebug () << "Local server received: " << received[client];
  string msg= from_qstring_utf8 (received[client]);
  if (message_complete (msg))
    apply_command (message_receive (msg));
}

void
QTMLocalServer::onClientDisconnected () {
  QLocalSocket* client= qobject_cast<QLocalSocket*> (sender ());
  if (!client) return;
  QString cmd;
  if (received.contains (client))
    received.remove (client);
}

bool
send_to_single_instance (string s) {
  QLocalSocket socket;
  socket.connectToServer ("org.texmacs.local");
  if (!socket.waitForConnected (1000)) // 1s
    return false;
  string msg= (as_string (N (s)) * "\n") * s; // same as tm_link
  int failed= 0;
  while (msg != "") {
    if (failed > 20) break; // wait for at most 10s in total
    long long n= socket.write (&(msg[0]), N(msg));
    socket.flush ();
    if (n < 0) break;
    msg= msg (n, N(msg));
    if (n == 0) {
      socket.waitForBytesWritten (500); // ms
      failed++;
    }
  }
  socket.close ();
  return msg == "";
}
