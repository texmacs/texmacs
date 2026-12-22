
/******************************************************************************
* MODULE     : QTMWaitDialog.cpp
* DESCRIPTION: Modal wait indicator dialog with message stack, progress bar,
*              safe event pumping, and background freeze watchdog.
* COPYRIGHT  : (C) 2025-2026 Liza Belos
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include <QtGlobal>

#if QT_VERSION >= 0x060000

#include "QTMWaitDialog.hpp"
#include "QTMApplication.hpp"
#include "boot.hpp"
#include "qt_gui.hpp"
#include "qt_utilities.hpp"

#include <QApplication>
#include <QCloseEvent>
#include <QCoreApplication>
#include <QElapsedTimer>
#include <QFrame>
#include <QGuiApplication>
#include <QHBoxLayout>
#include <QLabel>
#include <QProgressBar>
#include <QScreen>
#include <QVBoxLayout>
#include <QWindow>

#include <atomic>
#include <chrono>
#include <condition_variable>
#include <mutex>
#include <thread>

namespace {

int64_t
steady_now_ms () {
  return std::chrono::duration_cast<std::chrono::milliseconds> (
           std::chrono::steady_clock::now ().time_since_epoch ())
    .count ();
}

std::mutex              g_wd_mutex;
std::condition_variable g_wd_cv;
std::thread             g_wd_thread;
std::atomic<bool>       g_wd_running (false);
std::atomic<bool>       g_wd_stop_requested (false);
std::atomic<int64_t>    g_wd_last_heartbeat_ms (0);
std::atomic<int>        g_wd_pause_depth (0);

void
watchdog_loop () {
  std::unique_lock<std::mutex> lock (g_wd_mutex);
  while (!g_wd_stop_requested.load (std::memory_order_relaxed)) {
    g_wd_cv.wait_for (
      lock,
      std::chrono::milliseconds (QTMFreezeWatchdog::kPollIntervalMs),
      [] () { return g_wd_stop_requested.load (std::memory_order_relaxed); });
    if (g_wd_stop_requested.load (std::memory_order_relaxed)) break;

    if (g_wd_pause_depth.load (std::memory_order_relaxed) > 0) {
      set_gui_freeze_detected (false);
      continue;
    }

    int64_t elapsed = steady_now_ms () -
                      g_wd_last_heartbeat_ms.load (std::memory_order_relaxed);
    if (elapsed >= QTMFreezeWatchdog::kFreezeThresholdMs) {
      set_gui_freeze_detected (true);
    }
  }
}

struct WaitPumpGuard {
  qt_gui_rep* gui;
  explicit WaitPumpGuard (qt_gui_rep* g) : gui (g) {
    if (gui) gui->enter_wait_pump ();
  }
  ~WaitPumpGuard () {
    if (gui) gui->leave_wait_pump ();
  }
};

} // namespace

void
QTMFreezeWatchdog::start () {
  if (!are_threads_enabled ()) {
    if (DEBUG_QT) debug_qt << "QTMFreezeWatchdog::start skipped (threads disabled)\n";
    return;
  }
  std::lock_guard<std::mutex> lock (g_wd_mutex);
  if (g_wd_running.load (std::memory_order_relaxed)) return;
  g_wd_stop_requested.store (false, std::memory_order_relaxed);
  g_wd_last_heartbeat_ms.store (steady_now_ms (), std::memory_order_relaxed);
  set_gui_freeze_detected (false);
  g_wd_running.store (true, std::memory_order_relaxed);
  g_wd_thread = std::thread (watchdog_loop);
  if (DEBUG_QT) debug_qt << "QTMFreezeWatchdog::start started\n";
}

void
QTMFreezeWatchdog::stop () {
  std::thread to_join;
  {
    std::lock_guard<std::mutex> lock (g_wd_mutex);
    if (!g_wd_running.load (std::memory_order_relaxed)) return;
    g_wd_stop_requested.store (true, std::memory_order_relaxed);
    g_wd_running.store (false, std::memory_order_relaxed);
    g_wd_cv.notify_all ();
    if (g_wd_thread.joinable ()) to_join = std::move (g_wd_thread);
  }
  if (to_join.joinable ()) to_join.join ();
  set_gui_freeze_detected (false);
}

void
QTMFreezeWatchdog::heartbeat () {
  g_wd_last_heartbeat_ms.store (steady_now_ms (), std::memory_order_relaxed);
  set_gui_freeze_detected (false);
}

void
QTMFreezeWatchdog::pause () {
  g_wd_pause_depth.fetch_add (1, std::memory_order_relaxed);
  set_gui_freeze_detected (false);
}

void
QTMFreezeWatchdog::resume () {
  int prev = g_wd_pause_depth.fetch_sub (1, std::memory_order_relaxed);
  if (prev <= 1) {
    g_wd_pause_depth.store (0, std::memory_order_relaxed);
    heartbeat ();
  }
}

QTMWaitDialog::QTMWaitDialog (QWidget* parent)
  : QDialog (parent),
    iconLabel (nullptr),
    messageLabel (nullptr),
    progressBar (nullptr),
    autoShown (false),
    allowClose (false),
    determinateMode (false),
    lastPumpMs (0) {
  setModal (true);
  setWindowTitle (QStringLiteral ("TeXmacs"));
  setWindowFlags (Qt::Dialog | Qt::FramelessWindowHint
                  | Qt::WindowStaysOnTopHint);
  setAutoFillBackground (true);
  setAttribute (Qt::WA_TranslucentBackground, false);

  QVBoxLayout* outerLayout = new QVBoxLayout (this);
  outerLayout->setContentsMargins (0, 0, 0, 0);

  QFrame* frame = new QFrame (this);
  frame->setFrameShape (QFrame::StyledPanel);
  frame->setFrameShadow (QFrame::Raised);
  frame->setLineWidth (1);
  outerLayout->addWidget (frame);

  QHBoxLayout* contentLayout = new QHBoxLayout (frame);
  contentLayout->setContentsMargins (14, 12, 14, 12);
  contentLayout->setSpacing (12);

  iconLabel = new QLabel (frame);
  tmapp ()->icon_manager ().setLabelPixmap (iconLabel, "TeXmacs", 256, 256);
  iconLabel->setAlignment (Qt::AlignCenter);
  iconLabel->setFixedSize (32, 32);
  iconLabel->setScaledContents (true);
  contentLayout->addWidget (iconLabel, 0, Qt::AlignVCenter);

  QVBoxLayout* textLayout = new QVBoxLayout ();
  textLayout->setSpacing (6);
  contentLayout->addLayout (textLayout, 1);

  messageLabel = new QLabel (frame);
  messageLabel->setMinimumWidth (220);
  messageLabel->setAlignment (Qt::AlignLeft | Qt::AlignVCenter);
  textLayout->addWidget (messageLabel);

  progressBar = new QProgressBar (frame);
  progressBar->setMinimumWidth (220);
  progressBar->setFixedHeight (14);
  resetProgressBar ();
  textLayout->addWidget (progressBar);
}

QTMWaitDialog::~QTMWaitDialog () {}

void
QTMWaitDialog::reject () {
  if (allowClose) QDialog::reject ();
}

void
QTMWaitDialog::closeEvent (QCloseEvent* event) {
  if (allowClose) QWidget::closeEvent (event);
  else            event->ignore ();
}

QWidget*
QTMWaitDialog::resolveParentWindow (QWidget* hint) const {
  if (hint && hint->window () && hint->window () != this)
    return hint->window ();
  if (QWidget* aw = QApplication::activeWindow (); aw && aw != this)
    return aw;
  if (lastParentWin && lastParentWin != this && lastParentWin->isVisible ())
    return lastParentWin.data ();
  const QWidgetList topLevels = QApplication::topLevelWidgets ();
  for (QWidget* w : topLevels) {
    if (w && w != this && w->isVisible () && w->isWindow ())
      return w;
  }
  return nullptr;
}

void
QTMWaitDialog::updateMessageLabel () {
  if (messages.isEmpty ()) {
    messageLabel->setText (QString ());
    return;
  }
  QString msg = messages.first ();
  if (messages.count () >= 2)
    msg += QStringLiteral ("\n") + messages.last ();
  messageLabel->setText (msg);
}

void
QTMWaitDialog::resetProgressBar () {
  progressBar->setRange (0, 0);
  progressBar->setTextVisible (false);
  determinateMode = false;
}

void
QTMWaitDialog::showAndPosition (QWidget* parentWin) {
  QWidget* p = resolveParentWindow (parentWin);
  if (p) lastParentWin = p;

  adjustSize ();
  QSize sz = sizeHint ();
  if (!sz.isValid () || sz.isEmpty ()) sz = geometry ().size ();
  QRect rect (QPoint (0, 0), sz);

  if (p) {
    rect.moveCenter (p->geometry ().center ());
  } else {
    if (QScreen* scr = QGuiApplication::primaryScreen ())
      rect.moveCenter (scr->availableGeometry ().center ());
  }
  move (rect.topLeft ());

  const bool isWayland =
    QGuiApplication::platformName ().startsWith (QStringLiteral ("wayland"));
  if (isWayland && p && p->windowHandle ()) {
    if (!windowHandle ()) createWinId ();
    if (QWindow* ww = windowHandle ())
      ww->setTransientParent (p->windowHandle ());
  }

  const bool wasVisible = isVisible ();
  show ();
  raise ();

  if (isWayland && !wasVisible) {
    QElapsedTimer timer;
    timer.start ();
    while (isVisible () && (!windowHandle () || !windowHandle ()->isExposed ()) &&
           timer.elapsed () < 100) {
      pumpEvents (10, true);
    }
  }

  repaint ();
  if (DEBUG_QT)
    debug_qt << "QTMWaitDialog::show visible=" << (isVisible () ? 1 : 0) << LF;
}

void
QTMWaitDialog::hideDialog () {
  allowClose = true;
  close ();
  if (isVisible ()) hide ();
  allowClose = false;
  if (DEBUG_QT)
    debug_qt << "QTMWaitDialog::hide visible=" << (isVisible () ? 1 : 0)
             << " modal=" << (QApplication::activeModalWidget () == this ? 1 : 0)
             << LF;
}

void
QTMWaitDialog::pushMessage (QWidget* parentWin, const QString& text) {
  if (text.isEmpty ()) return;
  messages << text;
  autoShown = false;
  updateMessageLabel ();
  showAndPosition (parentWin);
  pumpEvents (15, true);
}

void
QTMWaitDialog::popMessage (QWidget* parentWin) {
  if (!messages.isEmpty ()) messages.removeLast ();
  if (!messages.isEmpty ()) {
    updateMessageLabel ();
    showAndPosition (parentWin);
    pumpEvents (15, true);
  } else {
    clear ();
  }
}

void
QTMWaitDialog::setProgress (QWidget* parentWin, int current, int total) {
  if (total > 0 && current >= 0) {
    int val = qBound (0, current, total);
    if (!determinateMode || progressBar->maximum () != total) {
      progressBar->setRange (0, total);
      progressBar->setTextVisible (true);
      determinateMode = true;
    }
    progressBar->setValue (val);
    if (!isActive ()) {
      autoShown = true;
      messageLabel->setText (qt_translate ("Please wait") + QStringLiteral ("..."));
      showAndPosition (parentWin);
    }
    pumpEvents (10, val == 0 || val == total);
  } else {
    resetProgressBar ();
    if (isActive ()) pumpEvents (10, false);
  }
}

void
QTMWaitDialog::showAutoWait (QWidget* parentWin, const QString& fallbackText) {
  if (QApplication::activePopupWidget () != nullptr) return;
  if (QWidget* modal = QApplication::activeModalWidget (); modal && modal != this)
    return;

  if (!isActive ()) {
    autoShown = true;
    messageLabel->setText (fallbackText);
    resetProgressBar ();
    showAndPosition (parentWin);
    pumpEvents (15, true);
  } else {
    pumpEvents (15, false);
  }
}

void
QTMWaitDialog::clear () {
  messages.clear ();
  autoShown = false;
  resetProgressBar ();
  if (messageLabel) messageLabel->setText (QString ());
  if (isVisible () || QApplication::activeModalWidget () == this) hideDialog ();
  QTMFreezeWatchdog::heartbeat ();
}

void
QTMWaitDialog::pumpEvents (int maxMs, bool force) {
  if (headless_mode) return;
  int64_t now = steady_now_ms ();
  if (!force && (now - lastPumpMs) < 33) return;
  lastPumpMs = now;

  WaitPumpGuard guard (the_gui);
  QCoreApplication::processEvents (
    QEventLoop::ExcludeUserInputEvents | QEventLoop::ExcludeSocketNotifiers,
    maxMs);
}

#endif // QT_VERSION >= 0x060000
