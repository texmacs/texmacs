
/******************************************************************************
 * MODULE     : qt_gui.cpp
 * DESCRIPTION: QT display class
 * COPYRIGHT  : (C) 2008  Massimiliano Gubinelli
 *******************************************************************************
 * This software falls under the GNU general public license version 3 or later.
 * It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
 * in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
 ******************************************************************************/

#include <locale.h>

#include "convert.hpp"
#include "iterator.hpp"
#include "dictionary.hpp"
#include "file.hpp" // added for copy_as_graphics
#include "analyze.hpp"
#include "locale.hpp"
#include "message.hpp"
#include "scheme.hpp"
#include "tm_window.hpp"
#include "new_window.hpp"
#include "boot.hpp"

#include "qt_gui.hpp"
#include "qt_utilities.hpp"
#include "qt_renderer.hpp" // for the_qt_renderer
#include "qt_simple_widget.hpp"
#include "qt_window_widget.hpp"
#include "QTMApplication.hpp"
#include "QTMMimeData.hpp"

#if QT_VERSION < 0x060000
#include <QDesktopWidget>
#include <QStackedLayout>
#endif

#include <QClipboard>
#include <QBuffer>
#include <QFileOpenEvent>
#include <QLabel>
#include <QSocketNotifier>
#include <QSetIterator>
#if QT_VERSION >= 0x060000
#include <QThread>
#endif
#include <QTranslator>
#include <QLocale>
#include <QMimeData>
#include <QTextDocumentFragment>
#include <QByteArray>
#include <QCoreApplication>
#include <QLibraryInfo>
#include <QImage>
#include <QUrl>
#include <QApplication>

#include "QTMGuiHelper.hpp"
#if QT_VERSION >= 0x060000
#include "QTMWaitDialog.hpp"
#endif
#include "QTMWidget.hpp"
#include "QTMWindow.hpp"

#ifdef MACOSX_EXTENSIONS
#include "MacOS/mac_utilities.h"
#endif

#if (QT_VERSION >= 0x050000)
#include <QtPlugin>

#ifdef qt_static_plugin_xcb
Q_IMPORT_PLUGIN(QXcbIntegrationPlugin)
#endif
#ifdef qt_static_plugin_qjpeg
Q_IMPORT_PLUGIN(qjpeg)
#endif
#ifdef qt_static_plugin_qgif
Q_IMPORT_PLUGIN(qgif)
#endif
#ifdef qt_static_plugin_qico
Q_IMPORT_PLUGIN(qico)
#endif
#ifdef qt_static_plugin_qsvg
Q_IMPORT_PLUGIN(qsvg)
#endif

//#ifdef WIN32 
//Q_IMPORT_PLUGIN(QWindowsIntegrationPlugin)
//#endif
#ifdef QT_MAC_USE_COCOA
Q_IMPORT_PLUGIN(QCocoaIntegrationPlugin)
#endif
#endif

qt_gui_rep* the_gui = NULL;
int nr_windows = 0; // FIXME: fake variable, referenced in tm_server

/******************************************************************************
* FIXME: temporary hack by Joris
* Additional wait mechanism to keep CPU usage down
******************************************************************************/

#ifdef QT_CPU_FIX
#include <unistd.h>

static double tm_count= 0.0;
static double tm_delay= 1.0;

void
tm_wake_up () {
  tm_delay= 1.0;
}

void
tm_sleep () {
  //tm_count += 1.0;
  tm_delay= 1.0001 * tm_delay;
  if (tm_delay > 250000.0) tm_delay= 250000;
  //cout << tm_count << ", " << tm_delay << "\r";
  //cout.flush ();
  usleep ((int) floor (tm_delay));
}
#endif

/******************************************************************************
* Constructor and geometry
******************************************************************************/

qt_gui_rep::qt_gui_rep (int &argc, char **argv):
#if QT_VERSION >= 0x060000
interrupted (false), waitDialog (nullptr), wait_pump_depth (0),
updatetimer_was_active (false), popup_wid_time (0), q_translator (0),
#else
interrupted (false), waitWindow (NULL), popup_wid_time (0), q_translator (0),
#endif
time_credit (100), do_check_events (false), updating (false), 
needing_update (false)
{
  (void) argc; (void) argv;
  timeout_time = texmacs_time () + time_credit;
  
  gui_helper = new QTMGuiHelper (this);
  if (QCoreApplication* app = QCoreApplication::instance ())
    app->installEventFilter (gui_helper);
  
#if defined(QT_MAC_USE_COCOA) \
  || (defined(OS_MACOS) && QT_VERSION >= 0x060000)
    //HACK: this filter is needed to overcome a bug in Qt/Cocoa
  extern void mac_install_filter(); // defined in src/Plugins/MacOS/mac_app.mm
  mac_install_filter();
#endif
  
  set_output_language (get_locale_language ());
  refresh_language();
  
  updatetimer = new QTimer (gui_helper);
  updatetimer->setSingleShot (true);
#if QT_VERSION < 0x060000
  QObject::connect (updatetimer, SIGNAL (timeout()),
                    gui_helper, SLOT (doUpdate()));
#else
  QObject::connect (updatetimer, &QTimer::timeout,
                    gui_helper, &QTMGuiHelper::doUpdate);
#endif
  // (void) default_font ();

#if QT_VERSION < 0x060000
  if (!retina_manual) {
    retina_manual= true;
#  ifdef MACOSX_EXTENSIONS
    double mac_hidpi = mac_screen_scale_factor();
    if (DEBUG_STD)
      debug_boot << "Mac Screen scaleFfactor: " << mac_hidpi <<  "\n";
          
    if (mac_hidpi == 2) {
      if (DEBUG_STD) debug_boot << "Setting up HiDPI mode\n";
#   if (QT_VERSION < 0x050000)
      retina_factor= 2;
      if (tm_style_sheet == "") retina_scale = 1.4;
      else retina_scale = 1.0;
      if (!retina_iman) {
        retina_iman  = true;
        retina_icons = 2;
        // retina_icons = 1;
        // retina_icons = 2;  // FIXME: why is this not better?
      }
#   else
      retina_factor= 2;      
#   endif
    }
#  else
    SI w, h;
    get_extents (w, h);
    if (DEBUG_STD)
      debug_boot << "Screen extents: " << w/PIXEL << " x " << h/PIXEL << "\n";
    if (min (w, h) >= 1440 * PIXEL) {
      retina_zoom = 2;
      retina_scale= (tm_style_sheet == ""? 1.0: 1.6666);
      if (!retina_iman) {
        retina_iman  = true;
        retina_icons = 2;
      }
    }
#  endif
  }
  if (has_user_preference ("retina-factor"))
    retina_factor= get_user_preference ("retina-factor") == "on"? 2: 1;
  if (has_user_preference ("retina-zoom"))
    retina_zoom= get_user_preference ("retina-zoom") == "on"? 2: 1;
  if (has_user_preference ("retina-icons"))
    retina_icons= get_user_preference ("retina-icons") == "on"? 2: 1;
  if (has_user_preference ("retina-scale"))
    retina_scale= as_double (get_user_preference ("retina-scale"));
#endif
}

/* important routines */
void
qt_gui_rep::get_extents (SI& width, SI& height) {
  coord2 size (480 * PIXEL, 320 * PIXEL);
  if (!headless_mode) {
#if QT_VERSION < 0x060000
    if (QApplication::desktop ())
      size = from_qsize (QApplication::desktop ()->size ());
#else
    if (QScreen* scr = QGuiApplication::primaryScreen ())
      size = from_qsize (scr->size ()); // todo : improve this
#endif
  }
  width  = size.x1;
  height = size.x2;
}

void
qt_gui_rep::get_max_size (SI& width, SI& height) {
  width = 8000 * PIXEL;
  height = 6000 * PIXEL;
}

qt_gui_rep::~qt_gui_rep()  {
#if QT_VERSION >= 0x060000
  QTMFreezeWatchdog::stop ();
  set_busy_pump_handler (NULL);
  if (waitDialog) {
    waitDialog->clear ();
    delete waitDialog.data ();
  }
  if (gui_helper) delete gui_helper.data();
#else
  if (gui_helper) delete gui_helper.data();
  while (waitDialogs.count()) {
    if (waitDialogs.last()) waitDialogs.last()->deleteLater();
    waitDialogs.removeLast();
  }
  if (waitWindow) delete waitWindow.data();
    // delete updatetimer; we do not need this given that gui_helper is the
    // parent of updatetimer
#endif
}


/******************************************************************************
 * interclient communication
 ******************************************************************************/

static QByteArray
clipboard_text (const QMimeData* md) {
  // The plain text of the clipboard, for pasting it in a given format
  // ("Paste from"). Some applications put only HTML on the clipboard, and a
  // read can fail (Qt under Wayland then keeps an empty result for the
  // format): try the textual formats one after the other (UTF8_STRING is
  // offered by many applications under Wayland), then the text of the HTML.
  QByteArray buf= md->text ().toUtf8 ();
  if (!buf.isEmpty ()) return buf;
  const char* types[]= { "text/plain;charset=utf-8", "text/plain",
                         "UTF8_STRING" };
  for (const char* type: types)
    if (md->hasFormat (type)) {
      buf= md->data (type);
      if (!buf.isEmpty ()) return buf;
    }
  if (md->hasHtml ())
    buf= QTextDocumentFragment::fromHtml (md->html ()).toPlainText ().toUtf8 ();
  return buf;
}

bool
qt_gui_rep::get_selection (string key, tree& t, string& s, string format) {
  if (DEBUG_QT)
    debug_qt << "qt_gui_rep::get_selection,  key=" << key
	     << ", format=" << format << LF;
  QClipboard *cb = QApplication::clipboard ();
  QClipboard::Mode mode = QClipboard::Clipboard;
  bool direct_selection= (key == "extern");
  if (direct_selection) key= "primary";
  const bool has_selection = (cb && cb->supportsSelection ());
  if (key == "mouse" && has_selection)
    if (key == "mouse") mode = QClipboard::Selection;
  if (cb != NULL) (void) cb->text (); // workaround for wayland+gnome
  const QMimeData *md = cb ? cb->mimeData (mode) : nullptr;
  QByteArray buf;
  string input_format;
  
  s = "";
  t = "none";
  // Knowing when we owns (or not) the content is not clear
  bool owns = (format != "temp" && format != "wrapbuf" && key != "primary") &&
  !(key == "mouse" && has_selection);
  
  if (!owns && md && md->hasFormat ("application/x-texmacs-pid")) {
    buf = md->data ("application/x-texmacs-pid");
    if (!(buf.isEmpty())) {
      owns = string (buf.constData(), buf.size())
      == as_string (QCoreApplication::applicationPid ());
    }
  }
  
  if (owns) {
    if (!selection_t->contains (key)) return false;
    t = copy (selection_t [key]);
    s = copy (selection_s [key]);
    return true;
  }
  if (!md) return false;
  
  if (DEBUG_QT)
    debug_qt << "get_selection format: ["  << format << "] mime-types: [" 
             << from_qstring(md->formats().join(",")) << "]" << LF;

  if (format == "default") {
    if (md->hasFormat ("application/x-texmacs-clipboard")) {
      buf = md->data ("application/x-texmacs-clipboard");
      input_format = "texmacs-snippet";
    }
    else if (md->hasImage ()) {
      if (md->hasUrls ()) {
        QList<QUrl> l= md->urls ();
        if (l.size () == 1) {
          s= from_qstring (l[0].toString ());
          input_format = "linked-picture";
        }
      }
      else {
        QBuffer qbuf(&buf);
        QImage image= qvariant_cast<QImage> (md->imageData());
        qbuf.open (QIODevice::WriteOnly);
        image.save (&qbuf, "PNG");
        input_format = "picture";
      }
    }
    else if (md->hasHtml ()) {
      buf = md->html().toUtf8 ();
      input_format = "html-snippet";
    }
    else if (md->hasFormat ("text/plain;charset=utf-8")) {
      buf = md->data ("text/plain;charset=utf-8");
      input_format = "verbatim-snippet";
    }
    else {
      buf = md->text().toUtf8 ();
      input_format = "verbatim-snippet";
    }
  }
  else if (format == "html" && md->hasHtml ())
    buf = md->html().toUtf8 ();
  else buf = clipboard_text (md);
  if (!(buf.isEmpty())) s << string (buf.constData(), buf.size());
  if (input_format == "html-snippet" && seems_buggy_html_paste (s))
    s = correct_buggy_html_paste (s);
  if (input_format != "picture" && seems_buggy_paste (s))
    s = correct_buggy_paste (s);
  if (input_format != "" &&
      input_format != "picture" &&
      input_format != "linked-picture" &&
      !direct_selection)
    s = as_string (call ("convert", s, input_format, "texmacs-snippet"));
  if (input_format == "html-snippet") {
    tree t = as_tree (call ("convert", s, "texmacs-snippet", "texmacs-tree"));
    t = default_with_simplify (t);
    s = as_string (call ("convert", t, "texmacs-tree", "texmacs-snippet"));
  }
  if (input_format == "picture") {
    tree t (IMAGE);
    QSize size= qvariant_cast<QImage>(md->imageData()).size ();
    int ww= size.width (), hh= size.height ();
    string w, h;
    qt_pretty_image_size (ww, hh, w, h);
    t << tuple (tree (RAW_DATA, s), "png") << w << h << "" << "";
    s= as_string (call ("convert", t, "texmacs-tree", "texmacs-snippet"));
  }
  if (input_format == "linked-picture") {
    tree im (IMAGE, s, "", "", "", "");
    s= as_string (call ("convert", im, "texmacs-tree", "texmacs-snippet"));
  }
  t = tuple ("extern", s);

  if (DEBUG_QT)
    debug_qt << "get_selection t: " << t << LF;

  return true;
}

bool
qt_gui_rep::set_selection (string key, tree t, string s, string format) {
  selection_t (key)= copy (t); // tuple ("texmacs", selection_tree, mode, lan)
  selection_s (key)= copy (s);
  QClipboard *cb = QApplication::clipboard ();
  if (!cb) return true;
  QClipboard::Mode mode = QClipboard::Clipboard;
  if (key == "primary");
  else if (key == "mouse" && cb->supportsSelection())
    mode = QClipboard::Selection;
  else return true;
  cb->clear (mode);
  c_string _s (s);
  int N_s= N(s);
  if (format == "default") {
    // use our customized QMimeData to advertize all mimetype we can do;
    // data of desired form is evaluated only when receiving a request
    // see QTMMimeData.*pp
    QMimeData *md= new QTMMimeData (t, s);
    cb->setMimeData (md, mode);
    return true;
  }
  // format is specified: use standard QMimeData to deliver it
  QMimeData *md = new QMimeData;
  if (format == "verbatim") {
    string enc = get_preference ("texmacs->verbatim:encoding");
    if (enc == "auto")
      enc = get_locale_charset ();
    if (enc == "utf-8" || enc == "UTF-8")
      md->setText (QString::fromUtf8 (_s, N_s));
    else
      md->setText (QString::fromLatin1 (_s, N_s));
  }
  else if (format == "html") {
    md->setHtml (QString::fromUtf8 (_s, N_s));
    md->setText (QString::fromLatin1 (_s, N_s));
  }
  else if (format == "latex") {
    string enc = get_preference ("texmacs->latex:encoding"); 
    if (enc == "utf-8" || enc == "UTF-8" || enc == "cork")
      md->setText (utf8_to_qstring (s));
    else
      md->setText (QString::fromLatin1 (_s, N_s));
    QByteArray data (_s, N_s);
    md->setData ("application/x-tex", data);
    md->setData ("text/x-tex", data);
  }
  else
    md->setText (QString::fromLatin1 (_s, N_s));
  cb->setMimeData (md, mode);
  // ownership of mimedata is transferred to clipboard (no memory leak)
  return true;
}

void
qt_gui_rep::clear_selection (string key) {
  selection_t->reset (key);
  selection_s->reset (key);
  
  QClipboard *cb = QApplication::clipboard();
  if (!cb) return;
  QClipboard::Mode mode = QClipboard::Clipboard;
  if (key == "primary");
  else if (key == "mouse" && cb->supportsSelection())
    mode = QClipboard::Selection;
  else return;
  
  bool owns = false;
  const QMimeData *md = cb->mimeData (mode);
  if (md) owns = md->hasFormat ("application/x-texmacs-clipboard");
  if (owns) cb->clear (mode);
}

/******************************************************************************
 * Miscellaneous
 ******************************************************************************/

void qt_gui_rep::set_mouse_pointer (string name) { (void) name; }
  // FIXME: implement this function
void qt_gui_rep::set_mouse_pointer (string curs_name, string mask_name)
{ (void) curs_name; (void) mask_name; } ;

/******************************************************************************
 * Main loop
 ******************************************************************************/

extern bool texmacs_started;

#if QT_VERSION >= 0x060000
static void
qt_busy_pump_handler () {
  if (the_gui != NULL)
    the_gui->pump_wait_events (true);
}

void
qt_gui_rep::show_wait_indicator (widget w, string message, string arg) {
  if (headless_mode) return;
  if (DEBUG_QT)
    debug_qt << "show_wait_indicator \"" << message << "\"\"" << arg << "\"\n";

  qt_widget_rep* wid = static_cast<qt_widget_rep*> (w.rep);
  QWidget* parentWin = (wid && wid->qwid) ? wid->qwid->window () : nullptr;

  if (!waitDialog) waitDialog = new QTMWaitDialog ();

  if (N(message)) {
    string tmp = message;
    if (arg != "") tmp = tmp * " " * arg * "...";
    waitDialog->pushMessage (parentWin, to_qstring (tmp));
  } else {
    waitDialog->popMessage (parentWin);
    if (!waitDialog->isActive ()) {
      QTMWidget::setFocusToLast ();
      if (wid && wid->qwid) wid->qwid->activateWindow ();
      if (wid) send_keyboard_focus (wid);
    }
  }
  need_update ();
}

void
qt_gui_rep::set_wait_progress (int current, int total) {
  if (headless_mode) return;
  if (!waitDialog) waitDialog = new QTMWaitDialog ();
  waitDialog->setProgress (nullptr, current, total);
  need_update ();
}

void
qt_gui_rep::pump_wait_events (bool allow_auto_show) {
  if (headless_mode || !texmacs_started || wait_pump_depth > 0) return;
  if (qApp && QThread::currentThread () != qApp->thread ()) return;

  if (waitDialog && waitDialog->isActive ()) {
    waitDialog->pumpEvents (15, false);
  } else if (allow_auto_show && is_gui_freeze_detected ()) {
    if (QApplication::activePopupWidget () != nullptr ||
        QApplication::activeModalWidget () != nullptr) {
      QTMFreezeWatchdog::heartbeat ();
      return;
    }
    if (!waitDialog) waitDialog = new QTMWaitDialog ();
    waitDialog->showAutoWait (nullptr, qt_translate ("Please wait") + QStringLiteral ("..."));
    need_update ();
  }
}

void
qt_gui_rep::enter_wait_pump () {
  if (wait_pump_depth == 0) {
    updatetimer_was_active = (updatetimer && updatetimer->isActive ());
    if (updatetimer_was_active) updatetimer->stop ();
  }
  wait_pump_depth++;
}

void
qt_gui_rep::leave_wait_pump () {
  if (wait_pump_depth > 0) wait_pump_depth--;
  if (wait_pump_depth == 0 && !updating && updatetimer) {
    if (needing_update)          updatetimer->start (0);
    else if (updatetimer_was_active) updatetimer->start (15);
  }
}
#else
void
qt_gui_rep::show_wait_indicator (widget w, string message, string arg)  {
  if (headless_mode) return;
  if (DEBUG_QT)
    debug_qt << "show_wait_indicator \"" << message << "\"\"" << arg << "\"\n";
  
  qt_widget_rep* wid = static_cast<qt_widget_rep*> (w.rep);
  
    // we move the texmacs window during an operation.
    // We need to disable updates of the window to avoid erasure of the canvas
    // area
    //  wid->wid->setUpdatesEnabled (false);
  
    //FIXME: we must center the wait widget wrt the current active window
  
  if (!waitWindow) {
    QWidget* parentWin = (wid && wid->qwid) ? wid->qwid->window() : nullptr;
    waitWindow = new QWidget (parentWin);
    waitWindow->setWindowFlags (Qt::Window | Qt::FramelessWindowHint
				| Qt::WindowStaysOnTopHint);
    QStackedLayout *layout = new QStackedLayout();
    layout->setSizeConstraint (QLayout::SetFixedSize);
    waitWindow->setLayout (layout);
  }
  
  if (waitDialogs.count() && waitDialogs.last()) {
    waitWindow->layout()->removeWidget (waitDialogs.last().data());
  }
  
  if (N(message)) {
      // push a new wait message in the list
    
    if (arg != "") message = message * " " * arg * "...";
    
    QLabel* lab = new  QLabel();
    lab->setFocusPolicy (Qt::NoFocus);
    lab->setMargin (15);
    lab->setText (to_qstring (message));
    waitDialogs << lab;
  } else {
      // pop the next wait message from the list
    if (waitDialogs.count()) {
      if (waitDialogs.last()) waitDialogs.last()->deleteLater();
      waitDialogs.removeLast();
    }
  }
  
  if (waitDialogs.count()) {
    if (waitDialogs.last())
      waitWindow->layout()->addWidget (waitDialogs.last().data());
    waitWindow->updateGeometry();
    {
      QSize sz = waitWindow->geometry().size();
      QRect rect = QRect (QPoint (0,0),sz);
        //HACK:
        // processEvents is needed to let Qt update windows coordinates in the case
      qApp->processEvents (QEventLoop::ExcludeUserInputEvents);
        //ENDHACK
      if (waitWindow && wid && wid->qwid && wid->qwid->window()) {
        QPoint pt = wid->qwid->window()->geometry().center();
        rect.moveCenter (pt);
        waitWindow->move (rect.topLeft());
      }
      
    }
    if (waitWindow) waitWindow->show();
    qApp->processEvents (QEventLoop::ExcludeUserInputEvents);
    if (waitWindow) waitWindow->repaint();
  } else {
    if (waitWindow) waitWindow->close();
  }

  if (wid && wid->qwid) wid->qwid->activateWindow ();
  if (wid) send_keyboard_focus (wid);
    // next time we do update the dialog will disappear
  need_update();
}
#endif

void (*the_interpose_handler) (void) = NULL;

void gui_interpose (void (*r) (void)) { the_interpose_handler = r; }

void
qt_gui_rep::event_loop () {
  QCoreApplication* app;
  if (headless_mode)
    app = QCoreApplication::instance ();
  else
    app = QApplication::instance ();
#if QT_VERSION >= 0x060000
  if (!headless_mode) {
    set_busy_pump_handler (qt_busy_pump_handler);
    if (are_threads_enabled ())
      QTMFreezeWatchdog::start ();
  }
#endif
  update();
    //need_update();
  app->exec();
#if QT_VERSION >= 0x060000
  QTMFreezeWatchdog::stop ();
  set_busy_pump_handler (NULL);
#endif
}


/******************************************************************************
 * Main routines
 ******************************************************************************/

void
gui_open (int& argc, char** argv) {
    // start the gui
    // new QApplication (argc,argv); now in texmacs.cpp
  the_gui = tm_new<qt_gui_rep> (argc, argv);
  
#ifdef MACOSX_EXTENSIONS
  mac_begin_remote();
#endif

  // Qt and Guile want to change the locale.
  // We reset it to have POSIX functions parse correctly the configuration files
  // (see as_double() in string.cpp)

  setlocale (LC_NUMERIC, "C");
}

void
gui_start_loop () {
  // start the main loop
  the_gui->event_loop ();
}

void
gui_close () {
    // cleanly close the gui
  ASSERT (the_gui != NULL, "gui not yet open");
  tm_delete (the_gui);
  the_gui = NULL;
  
#ifdef MACOSX_EXTENSIONS
  mac_end_remote();
#endif
}

void
gui_root_extents (SI& width, SI& height) {
    // get the screen size
  the_gui->get_extents (width, height);
}

void
gui_maximal_extents (SI& width, SI& height) {
    // get the maximal size of a window (can be larger than the screen size)
  the_gui->get_max_size (width, height);
}

void
gui_refresh () {
  the_gui->refresh_language();
}

string
gui_version () {
#if (QT_VERSION >= 0x060000)
  return "qt6";
#else
#if (QT_VERSION >= 0x050000)
  return "qt5";
#else
  return "qt4";
#endif
#endif
}

bool
qt_support_functionality (string s) {
  QTMApplication* app = headless_mode
    ? nullptr
    : qobject_cast<QTMApplication*> (QCoreApplication::instance ());
  if (s == "tab") {
#ifdef QTM_TAB_WINDOW_SUPPORTED
    return (app != nullptr) ? app->useTabWindow () : false;
#else
    return false;
#endif
  }
  if (s == "tab-capable") {
#ifdef QTM_TAB_WINDOW_SUPPORTED
    return true;
#else
    return false;
#endif
  }
  if (s == "density") {
#ifdef QTM_TAB_WINDOW_SUPPORTED
    return (app != nullptr) ? app->useTabWindow () : false;
#else
    return false;
#endif
  }
#ifndef OS_ANDROID
  if (s == "multiwindow") {
    return (app != nullptr) ? !app->useTabWindow () : true;
  }
#endif
  return false;
}

/******************************************************************************
 * Queued processing
 ******************************************************************************/

/*!
 We process a maximum of max events. There are two kind of events: those
 which need a pass on interpose_handler just after and the others. We count
 only the first kind of events. In update() we call this function with
 max = 1 so that only one of these "sensible" events is handled. Otherwise
 updating the internal TeXmacs structure becomes very slow. This can be
 considered a limitation of the current implementation of interpose_handler
 Likewise this function is just a hack to get things working properly.
 */

static int keyboard_events = 0;
static int keyboard_special= 0;

void
qt_gui_rep::process_queued_events (int max) {
  int count = 0;
  while (max < 0 || count < max)  {
    const queued_event& ev = waiting_events.next();
    if (ev.x1 == qp_type::QP_NULL) break;
#ifdef QT_CPU_FIX
    if (ev.x1 != qp_type::QP_NULL &&
        ev.x1 != qp_type::QP_SOCKET_NOTIFICATION &&
        ev.x1 != qp_type::QP_DELAYED_COMMANDS)
      tm_wake_up ();
#endif
    switch (ev.x1) {
      case qp_type::QP_NULL :
        break;
      case qp_type::QP_KEYPRESS :
      {
        typedef triple<widget, string, time_t > T;
        T x = open_box <T> (ev.x2);
        if (!is_nil (x.x1)) {
          concrete_simple_widget (x.x1)->handle_keypress (x.x2, x.x3);
          keyboard_events++;
          if (N(x.x2) > 1) keyboard_special++;
        }
      }
        break;
      case qp_type::QP_KEYBOARD_FOCUS :
      {
        typedef triple<widget, bool, time_t > T;
        T x = open_box <T> (ev.x2);
        if (!is_nil (x.x1))
          concrete_simple_widget (x.x1)->handle_keyboard_focus (x.x2, x.x3);
      }
        break;
      case qp_type::QP_MOUSE :
      {
        typedef sextuple<string, SI, SI, int, time_t, array<double> > T1;
        typedef pair<widget, T1> T;
        T x = open_box <T> (ev.x2);
        if (!is_nil (x.x1))
          concrete_simple_widget (x.x1)->handle_mouse (x.x2.x1, x.x2.x2,
                                                       x.x2.x3, x.x2.x4,
                                                       x.x2.x5, x.x2.x6);
      }
        break;
      case qp_type::QP_RESIZE :
      {
        typedef triple<widget, SI, SI > T;
        T x = open_box <T> (ev.x2);
        if (!is_nil (x.x1))
          concrete_simple_widget (x.x1)->handle_notify_resize (x.x2, x.x3) ;
      }
        break;
      case qp_type::QP_COMMAND :
      {
        command cmd = open_box <command> (ev.x2) ;
        if (!is_nil (cmd)) cmd->apply();
      }
        break;
      case qp_type::QP_COMMAND_ARGS :
      {
        typedef pair<command, object> T;
        T x = open_box <T> (ev.x2);
        if (!is_nil (x.x1)) x.x1->apply (x.x2);
      }
        break;
      case qp_type::QP_DELAYED_COMMANDS :
      {
        delayed_commands.exec_pending();
      }
        break;
        
      default:
        FAILED ("Unexpected queued event");
    }
    switch (ev.x1) {
      case qp_type::QP_COMMAND:
      case qp_type::QP_COMMAND_ARGS:
      case qp_type::QP_RESIZE:
      case qp_type::QP_DELAYED_COMMANDS:
        break;
      default:
        count++;
        break;
    }
  }
}

void
qt_gui_rep::process_keypress (qt_simple_widget_rep *wid, string key, time_t t) {
  typedef triple<widget, string, time_t > T;
  add_event (queued_event (qp_type::QP_KEYPRESS,
                           close_box<T> (T (wid, key, t))));
}

void
qt_gui_rep::process_keyboard_focus (qt_simple_widget_rep *wid, bool has_focus,
                                    time_t t ) {
  typedef triple<widget, bool, time_t > T;
  add_event (queued_event (qp_type::QP_KEYBOARD_FOCUS,
                           close_box<T> (T (wid, has_focus, t))));
}

void
qt_gui_rep::process_mouse (qt_simple_widget_rep *wid, string kind, SI x, SI y,
                           int mods, time_t t, array<double> data) {
  typedef sextuple<string, SI, SI, int, time_t, array<double> > T1;
  typedef pair<widget, T1> T;
  add_event (queued_event (qp_type::QP_MOUSE,
                           close_box<T> (T (wid, T1 (kind, x, y, mods, t, data)))));
}

void
qt_gui_rep::process_resize (qt_simple_widget_rep *wid, SI x, SI y ) {
  typedef triple<widget, SI, SI > T;
  add_event (queued_event (qp_type::QP_RESIZE, close_box<T> (T (wid, x, y))));
}

void
qt_gui_rep::process_command (command _cmd) {
  add_event (queued_event (qp_type::QP_COMMAND, close_box<command> (_cmd)));
}

void
qt_gui_rep::process_command (command _cmd, object _args) {
  typedef pair<command, object > T;
  add_event (queued_event (qp_type::QP_COMMAND_ARGS,
                           close_box<T> (T (_cmd,_args))));
}

void
qt_gui_rep::process_delayed_commands () {
  add_event (queued_event (qp_type::QP_DELAYED_COMMANDS, blackbox()));
}

/*!
  FIXME: add more types and refine, compare with X11 version.
 */
bool
qt_gui_rep::check_event (int type) {
    // do not interrupt if not updating (e.g. while painting the icons in menus)
  if (!updating || !do_check_events) return false;
  
  switch (type) {
    case INTERRUPT_EVENT:
#if QT_VERSION >= 0x060000
      if (!TM_LIKELY (!is_gui_freeze_detected ()))
        pump_wait_events (true);
#endif
      if (interrupted) return true;
      else {
        time_t now = texmacs_time ();
        if (now - timeout_time < 0) return false;
        timeout_time = now + time_credit;
        interrupted  = !waiting_events.is_empty();
        return interrupted;
      }
    case INTERRUPTED_EVENT:
      return interrupted;
    default:
      return false;
  }
}

void
qt_gui_rep::set_check_events (bool enable_check) {
  do_check_events = enable_check;
}

void
qt_gui_rep::add_event (const queued_event& ev) {
  waiting_events.append (ev);
  if (updating) {
    needing_update = true;
  } else {
    need_update();
      // NOTE: we cannot update now since sometimes this seems to give problems
      // to the update of the window size after a resize. In that situation
      // sometimes when the window receives focus again, update will be called
      // for the focus_in event and interpose_handler is run which sends a
      // slot_extent message to the widget causing a wrong resize of the window.
      // This seems to cure the problem.
  }
}


/*!
 This is called by doUpdate(), which in turn is fired by a timer activated in
 needs_update(), and ensuring that interpose_handler() is run during a pass in
 the event loop after we reactivate the timer with a pause (see FIXME below).
 */

void
qt_gui_rep::update () {
#if QT_VERSION >= 0x060000
  if (wait_pump_depth > 0) {
    needing_update = true;
    return;
  }
#endif
#ifdef QT_CPU_FIX
  time_t std_delay= 1;
  tm_sleep ();
#else
  time_t std_delay= 90 / 6;
#endif

  if (updating) {
    cout << "NESTED UPDATING: This should not happen" << LF;
    need_update();
    return;
  }

    // cout << "<" << texmacs_time() << " " << N(delayed_queue) << " ";
  
  updatetimer->stop();
  updating = true;
#if QT_VERSION >= 0x060000
  QTMFreezeWatchdog::heartbeat ();
#endif
  
  static int count_events    = 0;
  static int max_proc_events = 40;

  struct UpdateStateGuard {
    bool completed;
    qt_gui_rep* gui;
    int& count_events;
    time_t std_delay;
    UpdateStateGuard (qt_gui_rep* g, int& ce, time_t d)
      : completed (false), gui (g), count_events (ce), std_delay (d) {}
    ~UpdateStateGuard () {
      if (!completed) {
        keyboard_events       = 0;
        keyboard_special      = 0;
        count_events          = 0;
        gui->interrupted      = false;
        gui->updating         = false;
#if QT_VERSION >= 0x060000
        QTMFreezeWatchdog::heartbeat ();
#endif
        if (gui->updatetimer != nullptr)
          gui->updatetimer->start (std_delay);
      }
    }
  } guard (this, count_events, std_delay);

  bool postpone_treatment = false;
#ifdef USE_EXCEPTIONS
  try {
#endif
  time_t     now = texmacs_time();
  needing_update = false;
  time_credit    = 9 / (waiting_events.size() + 1);

#if QT_VERSION >= 0x060000
  if (waitDialog && (waitDialog->isActive () || waitDialog->isVisible ())) {
    waitDialog->clear ();
    QTMWidget::setFocusToLast ();
  }
#else
  if (waitDialogs.count()) {
    if (waitWindow && waitDialogs.last())
      waitWindow->layout()->removeWidget (waitDialogs.last().data());
    if (waitWindow) waitWindow->close();
    while (waitDialogs.count()) {
      if (waitDialogs.last()) waitDialogs.last()->deleteLater();
      waitDialogs.removeLast();
    }
  }
#endif
    
  if (popup_wid_time > 0 && now > popup_wid_time) {
    popup_wid_time = 0;
    if (!is_nil (_popup_wid))
      _popup_wid->send (SLOT_VISIBILITY, close_box<bool> (true));
  }
  
    // 2.
    // Manage delayed commands
  
  if (texmacs_started && delayed_commands.must_wait (now))
    process_delayed_commands();
  
    // 3.
    // If there are pending events in the private queue process them until the
    // limit in processed events is reached.
    // If there are no events or the limit is reached then proceed to a redraw.
  
  if (waiting_events.size() == 0) {
      // If there are no waiting events call the interpose handler at least once
    //if (the_interpose_handler) the_interpose_handler();
  }
  else while (waiting_events.size() > 0 && count_events < max_proc_events) {
    process_queued_events (1);
    count_events++;
    //if (the_interpose_handler) the_interpose_handler();
  }

  if (waiting_events.size() > 0) {
    cout << "warning: too many pending events in qt_gui_rep::update()" << LF;
  }

  // Repaint invalid regions and redraw
  postpone_treatment= (keyboard_events > 0 && keyboard_special == 0);
  keyboard_events = 0;
  keyboard_special= 0;
  count_events    = 0;
  
  interrupted  = false;
  timeout_time = texmacs_time() + time_credit;

  if (!postpone_treatment) {
    if (the_interpose_handler) the_interpose_handler();
    qt_simple_widget_rep::repaint_all ();
  }
#ifdef USE_EXCEPTIONS
  }
  catch (string s) {
    the_exception    = s;
    keyboard_events  = 0;
    keyboard_special = 0;
    count_events     = 0;
    interrupted      = false;
    handle_exceptions ();
  }
#endif
  
  if (waiting_events.size() > 0) needing_update = true;
  if (interrupted)               needing_update = true;
  if (!headless_mode && nr_windows == 0) qApp->quit();
  
  time_t delay = delayed_commands.lapse - texmacs_time();
  if (needing_update) delay = 0;
  else                delay = std::max ((time_t)0, std::min (std_delay, delay));
  if (postpone_treatment) delay= 9; // NOTE: force occasional display
 
#if QT_VERSION >= 0x060000
  QTMFreezeWatchdog::heartbeat ();
#endif
  updatetimer->start (delay);
  updating = false;
  guard.completed = true;
  
    // FIXME: we need to ensure that the interpose_handler is run at regular
    //        intervals (1/6th of sec) so that informations on the footbar are
    //        updated. (this should be better handled by promoting code in
    //        tm_editor::apply_changes (which is activated only after idle
    //        periods) at the level of delayed commands in the gui.
    //        The interval cannot be too small to keep CPU usage low in idle state
}

void
qt_gui_rep::force_update() {
  if (updating) needing_update = true;
  else          update();
}

void
qt_gui_rep::need_update () {
#if QT_VERSION >= 0x060000
  if (updating || wait_pump_depth > 0) needing_update = true;
  else                                 updatetimer->start (0);
#else
  if (updating) needing_update = true;
  else          updatetimer->start (0);
#endif
    // 0 ms - call immediately when all other events have been processed
}

void needs_update () {
  the_gui->need_update();
}

/*! Called upon change of output language.
 
 We currently emit a signal which forces every QTMAction to change his text
 according to the new language, but the preferred Qt way seems to use
 LanguageChange events (these are triggered upon installation of QTranslators)
 */
void
qt_gui_rep::refresh_language() {
  /* FIXME: why is this here? We don't use QTranslators...
  QTranslator* qtr = new QTranslator();
  if (qtr->load ("qt_" +
                 QLocale (to_qstring 
                           (language_to_locale (get_output_language()))).name(),
                 QLibraryInfo::location (QLibraryInfo::TranslationsPath))) {
    if (q_translator)
      qApp->removeTranslator (q_translator);
    qApp->installTranslator (qtr);
    q_translator = qtr;
  } else {
    delete qtr;
  }
   */
  gui_helper->doRefresh();
}

/*! Display a popup help balloon (i.e. a tooltip) at window coordinates x, y
 
 We use a dedicated wrapper QWidget which handles mouse events: as soon as the
 mouse is moved out of we hide it.
 Problem: the widget need not appear below the mouse pointer, thus making it
 impossible to access links or widgets inside it.
 Solution?? as soon as the mouse moves (out of the widget), start a timer,
 giving enough time to the user to move (back) into the widget, then abort the
 close operation if he gets there.
 */
void
qt_gui_rep::show_help_balloon (widget wid, SI x, SI y) {
  if (!has_current_window ()) return;
  if (popup_wid_time > 0) return;
  
  _popup_wid = popup_window_widget (wid, "Balloon");
  SI winx = 0, winy = 0;
  // HACK around wrong? reporting of window widget for embedded texmacs-inputs:
  // call get_window on the current window (concrete_window()->win is set to
  // the texmacs-input widget whenever there is one)
  widget win = get_window (concrete_window()->win);
  if (is_nil (win)) win = concrete_window()->win;
  if (!is_nil (win)) get_position (win, winx, winy);
  if (!is_nil (_popup_wid)) {
    set_position (_popup_wid, x+winx, y+winy);
    popup_wid_time = texmacs_time() + 66;
  }
    // update() will eventually show the widget
}


/******************************************************************************
 * Font support
 ******************************************************************************/

/*! Sets the name of the default font.
 @note This is ignored since Qt handles fonts for the widgets.
 */
void
set_default_font (string name) {
  (void) name;
}

/*! Gets the default font or monospaced font (if tt is true).
 @return A null font since this function is not called in the Qt port.
 */
font
get_default_font (bool tt, bool mini, bool bold) {
  (void) tt; (void) mini; (void) bold;
  if (DEBUG_QT) debug_qt << "get_default_font(): SHOULD NOT BE CALLED\n";
  return NULL;  //return tex_font (this, "ecrm", 10, 300, 0);
}

/*! Loads the metric and glyphs of a system font.
 You are not forced to provide any system fonts.
 */
void
load_system_font (string fam, int sz, int dpi, font_metric& fnm, font_glyphs& fng)
{
  (void) fam; (void) sz; (void) dpi; (void) fnm; (void) fng;
  if (DEBUG_QT) debug_qt << "load_system_font(): SHOULD NOT BE CALLED\n";
}


/******************************************************************************
 * Clipboard support
 ******************************************************************************/

bool
set_selection (string key, tree t, string s, string format) {
    // Copy a selection 't' to the clipboard 'cb'.
    // Returns true on success.
  return the_gui->set_selection (key, t, s, format);
}

bool
get_selection (string key, tree& t, string& s, string format) {
    // Retrieve the selection 't' with string equivalent 's' from clipboard 'cb'
    // Returns true on success; sets t to (extern s) for external selections
  return the_gui->get_selection (key, t, s, format);
}

void
clear_selection (string key) {
    // Clear the selection on clipboard 'cb'
  the_gui->clear_selection (key);
}

bool
qt_gui_rep::put_graphics_on_clipboard (url file) {
  string extension = suffix (file) ;
  
    // for bitmaps this works :
  if ((extension == "bmp") || (extension == "png") ||
      (extension == "jpg") || (extension == "jpeg")) {
    QClipboard *clipboard = QApplication::clipboard();
    if (!clipboard) return false;
    c_string tmp (concretize (file));
    clipboard->setImage (QImage (QString (tmp)));
  }
  else {
      // vector formats
      // Are there applications receiving eps, pdf,... through the clipboard?
      // I have not experimented with EMF/WMF (windows) or SVM (Ooo)
    QClipboard *clipboard = QApplication::clipboard();
    if (!clipboard) return false;
    QString mime ="image/*"; // generic image format;
    if (extension == "eps") mime = "application/postscript";
    if (extension == "pdf") mime = "application/pdf";
    if (extension == "svg") mime = "image/svg+xml"; //this works with Inskcape version >= 0.47
    
    string filecontent;
    load_string (file, filecontent, false);
    if (filecontent == "") {
      if (DEBUG_QT)
	debug_qt << "qt_gui_rep::put_graphics_on_clipboard, "
		 << "cannot load " << file << "\n";
      return false;
    }
    // warning: we need to tell Qt the size of the byte buffer
    c_string tmp (filecontent);
    QByteArray rawdata (tmp, N(filecontent));

    QMimeData *mymimeData = new QMimeData;
    mymimeData->setData (mime, rawdata);
    
    clipboard->setMimeData (mymimeData);// default mode = QClipboard::Clipboard
  }
  return true;
}

/******************************************************************************
* Miscellaneous
******************************************************************************/

int char_clip = 0;

void
beep () {
    // Issue a beep
  QApplication::beep();
}

bool
check_event (int type) {
    // Check whether an event of one of the above types has occurred;
    // we check for keyboard events while repainting windows
  return the_gui->check_event (type);
}

void
show_help_balloon (widget balloon, SI x, SI y) {
    // Display a help balloon at position (x, y); the help balloon should
    // disappear as soon as the user presses a key or moves the mouse
  the_gui->show_help_balloon (balloon, x, y);
}

void
show_wait_indicator (widget base, string message, string argument) {
  // Display a wait indicator with a message and an optional argument
  // The indicator might for instance be displayed at the center of
  // the base widget which triggered the lengthy operation;
  // the indicator should be removed if the message is empty
  the_gui->show_wait_indicator (base, message, argument);
}

void
set_wait_indicator_progress (int current, int total) {
#if QT_VERSION >= 0x060000
  if (the_gui != NULL)
    the_gui->set_wait_progress (current, total);
#else
  (void) current;
  (void) total;
#endif
}

void
external_event (string type, time_t t) {
    // External events, such as pushing a button of a remote infrared commander
  QTMWidget *tm_focus = qobject_cast<QTMWidget*>(qApp->focusWidget());
  if (tm_focus) {
    simple_widget_rep* wid = tm_focus->tm_widget();
    if (wid) the_gui -> process_keypress (wid, type, t);
  }
}

/******************************************************************************
 * Delayed commands
 ******************************************************************************/

command_queue::command_queue() : lapse (0), wait (true) { }
command_queue::~command_queue() { clear_pending(); /* implicit */ }

void
command_queue::exec (object cmd) {
  q << cmd;
  start_times << (((time_t) texmacs_time ()) - 1000000000);
  lapse = texmacs_time();
  the_gui->need_update();
  wait= true;
}

void
command_queue::exec_pause (object cmd) {
  q << cmd;
  start_times << ((time_t) texmacs_time ());
  lapse = texmacs_time();
  the_gui->need_update();
  wait= true;
}

void
command_queue::exec_pending () {
  array<object> a = q;
  array<time_t> b = start_times;
  q = array<object> (0);
  start_times = array<time_t> (0);
  time_t batch_now = texmacs_time ();
  int n = N(a);
  array<int> bg_idx;

  // Pass 1: immediate commands (scheduled via exec(), not exec_pause())
  for (int i = 0; i < n; i++) {
    time_t dt = batch_now - b[i];
    if (dt >= 1000000000)
      (void) call (a[i]);
    else if (dt >= 0)
      bg_idx << i;
  }

  // Pass 2: due background commands ordered earliest-deadline-first with time-slicing
  int m = N(bg_idx);
  for (int i = 1; i < m; i++) {
    int key = bg_idx[i];
    int j = i - 1;
    while (j >= 0 && b[bg_idx[j]] > b[key]) {
      bg_idx[j + 1] = bg_idx[j];
      j--;
    }
    bg_idx[j + 1] = key;
  }

  int executed_bg = 0;
  const time_t max_slice = 15;
  for (int k = 0; k < m; k++) {
    if (!headless_mode && executed_bg > 0 &&
        ((texmacs_time () - batch_now) >= max_slice ||
         (the_gui != NULL && !the_gui->waiting_events.is_empty ()))) {
      for (int r = k; r < m; r++) {
        int idx = bg_idx[r];
        q << a[idx];
        start_times << b[idx];
      }
      break;
    }
    int idx = bg_idx[k];
    object obj = call (a[idx]);
    executed_bg++;
    if (is_int (obj)) {
      time_t after = texmacs_time ();
      time_t pause = as_int (obj);
      q << a[idx];
      start_times << (after + pause);
    }
  }

  // Pass 3: future commands
  for (int i = 0; i < n; i++) {
    if ((batch_now - b[i]) < 0) {
      q << a[i];
      start_times << b[i];
    }
  }

  if (N(q) > 0) {
    wait = true;  // wait_for_delayed_commands
    lapse = start_times[0];
    int nq = N(start_times);
    for (int i = 1; i < nq; i++) {
      if (lapse > start_times[i]) lapse = start_times[i];
    }
  } else
    wait = false;
}

void
command_queue::clear_pending () {
  q = array<object> (0);
  start_times = array<time_t> (0);
  wait = false;
}

bool
command_queue::must_wait (time_t now) const {
  return wait && (lapse <= now);
}


/******************************************************************************
 * Delayed commands interface
 ******************************************************************************/

void exec_delayed (object cmd) {
  the_gui->delayed_commands.exec(cmd);
}
void exec_delayed_pause (object cmd) {
  the_gui->delayed_commands.exec_pause(cmd);
}
void clear_pending_commands () {
  the_gui->delayed_commands.clear_pending();
}


/******************************************************************************
 * Queued events
 ******************************************************************************/

typedef sextuple<string, SI, SI, int, time_t, array<double> > mouse_event_data;
typedef pair<widget, mouse_event_data> mouse_event_payload;

static bool
merge_event_move (queued_event& back, const queued_event& ev,
               const mouse_event_payload& prev,
               const mouse_event_payload& cur) {
  if (prev.x2.x1 != "move" || cur.x2.x1 != "move") return false;
  if ((cur.x2.x4 & 31) != 0) return false;
  if (N(prev.x2.x6) != 0 || N(cur.x2.x6) != 0) return false;
  back= ev;
  return true;
}

static bool
merge_event_wheel (queued_event& back,
                const mouse_event_payload& prev,
                const mouse_event_payload& cur) {
  if (prev.x2.x1 != "wheel" || cur.x2.x1 != "wheel") return false;
  if (N(prev.x2.x6) != 2 || N(cur.x2.x6) != 2) return false;
  array<double> p= prev.x2.x6;
  array<double> c= cur.x2.x6;
  array<double> merged;
  merged << (p[0] + c[0]) << (p[1] + c[1]);
  mouse_event_data data (cur.x2.x1, cur.x2.x2, cur.x2.x3,
                         cur.x2.x4, cur.x2.x5, merged);
  back= queued_event (qp_type::QP_MOUSE,
                      close_box<mouse_event_payload> (mouse_event_payload (cur.x1, data)));
  return true;
}

static bool
merge_event_mouse (queued_event& back, const queued_event& ev) {
  mouse_event_payload prev= open_box<mouse_event_payload> (back.x2);
  mouse_event_payload cur = open_box<mouse_event_payload> (ev.x2);
  if (prev.x1.rep != cur.x1.rep || prev.x2.x4 != cur.x2.x4) return false;
  return merge_event_move (back, ev, prev, cur) ||
         merge_event_wheel (back, prev, cur);
}

static bool
merge_event_resize (queued_event& back, const queued_event& ev) {
  typedef triple<widget, SI, SI> resize_payload;
  resize_payload prev= open_box<resize_payload> (back.x2);
  resize_payload cur = open_box<resize_payload> (ev.x2);
  if (prev.x1.rep != cur.x1.rep) return false;
  back= ev;
  return true;
}

event_queue::event_queue() : q (0), head (0) { }

void
event_queue::append (const queued_event& ev) {
  int n= N(q);
  if (head < n && q[n - 1].x1 == ev.x1) {
    if (ev.x1 == qp_type::QP_MOUSE  && merge_event_mouse  (q[n - 1], ev)) return;
    if (ev.x1 == qp_type::QP_RESIZE && merge_event_resize (q[n - 1], ev)) return;
  }
  q << ev;
}

queued_event
event_queue::next () {
  int n= N(q);
  if (head >= n)
    return queued_event();
  queued_event ev = q[head];
  q[head]= queued_event();
  head++;
  if (head >= n) {
    q = array<queued_event> (0);
    head= 0;
  }
  else if (head >= 64 && head * 2 >= n) {
    q = range (q, head, n);
    head= 0;
  }
  return ev;
}

bool
event_queue::is_empty() const {
  return head >= N(q);
}

int
event_queue::size() const {
  return N(q) - head;
}
