
/******************************************************************************
* MODULE     : QTMWaitDialog.hpp
* DESCRIPTION: Modal wait indicator dialog with message stack, progress bar,
*              safe event pumping, and background freeze watchdog.
* COPYRIGHT  : (C) 2025-2026 Liza Belos
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef QTMWAITDIALOG_HPP
#define QTMWAITDIALOG_HPP

#include <QtGlobal>

#if QT_VERSION >= 0x060000

#include <QCloseEvent>
#include <QDialog>
#include <QLabel>
#include <QList>
#include <QPointer>
#include <QProgressBar>
#include <QString>
#include <QWidget>
#include <cstdint>

/**
 * @brief Lightweight background watchdog monitoring main-thread responsiveness.
 *
 * Uses atomic timestamps to detect when the GUI event loop stops reporting
 * heartbeats for at least kFreezeThresholdMs. It never touches Qt widgets,
 * Guile, or fast_alloc.
 */
class QTMFreezeWatchdog {
public:
  /** @brief Inactivity delay in milliseconds before flagging a freeze. */
  static constexpr int64_t kFreezeThresholdMs = 600;
  /** @brief Polling interval in milliseconds for the watchdog thread. */
  static constexpr int     kPollIntervalMs    = 150;

  /**
   * @brief Start the watchdog thread if background threads are enabled.
   */
  static void start ();

  /**
   * @brief Stop and join the watchdog thread cleanly (idempotent).
   */
  static void stop ();

  /**
   * @brief Record main-thread activity and clear the freeze-detected flag.
   */
  static void heartbeat ();

  /**
   * @brief Temporarily suspend freeze detection (nestable).
   */
  static void pause ();

  /**
   * @brief Resume freeze detection after a matching pause() call.
   */
  static void resume ();
};

/**
 * @brief Modal wait indicator dialog displayed during long TeXmacs operations.
 *
 * Supports nested messages, a determinate or indeterminate progress bar
 * (controllable from C++ or Scheme), re-entrancy-safe event pumping,
 * automatic display when QTMFreezeWatchdog flags a freeze, and Wayland
 * transientParent/expose handling.
 */
class QTMWaitDialog : public QDialog {
  Q_OBJECT

public:
  /**
   * @brief Construct a new modal QTMWaitDialog.
   * @param parent Optional parent widget.
   */
  explicit QTMWaitDialog (QWidget* parent = nullptr);

  /**
   * @brief Destroy the wait dialog.
   */
  ~QTMWaitDialog () override;

  /**
   * @brief Check whether the dialog has stacked messages or was auto-shown.
   * @return True if the dialog is currently active, false otherwise.
   */
  bool isActive () const { return !messages.isEmpty () || autoShown; }

  /**
   * @brief Push a wait message onto the stack and show the dialog.
   * @param parentWin Window used for centering and Wayland transientParent.
   * @param text Message text to display (ignored if empty).
   */
  void pushMessage (QWidget* parentWin, const QString& text);

  /**
   * @brief Pop the latest wait message from the stack and update or hide the dialog.
   * @param parentWin Window used for centering if messages remain.
   */
  void popMessage (QWidget* parentWin);

  /**
   * @brief Update the progress bar value and range.
   * @param parentWin Window used for centering if the dialog is auto-shown.
   * @param current Current progress value (negative resets to indeterminate).
   * @param total Total progress range (<= 0 resets to indeterminate).
   */
  void setProgress (QWidget* parentWin, int current, int total);

  /**
   * @brief Display a fallback wait message when a freeze is detected.
   * @param parentWin Window used for centering and Wayland transientParent.
   * @param fallbackText Fallback message shown if no explicit message is active.
   */
  void showAutoWait (QWidget* parentWin, const QString& fallbackText);

  /**
   * @brief Clear all stacked messages, reset progress, and hide the dialog.
   */
  void clear ();

  /**
   * @brief Pump OS and paint events safely without re-entering qt_gui_rep::update().
   * @param maxMs Maximum duration in milliseconds passed to processEvents().
   * @param force Bypass the 33 ms throttle when true.
   */
  void pumpEvents (int maxMs = 15, bool force = false);

protected:
  /**
   * @brief Ignore Escape/reject unless an internal close is in progress.
   */
  void reject () override;

  /**
   * @brief Ignore external close events unless an internal close is in progress.
   * @param event Close event received by the dialog.
   */
  void closeEvent (QCloseEvent* event) override;

private:
  QWidget* resolveParentWindow (QWidget* hint) const;
  void     updateMessageLabel ();
  void     resetProgressBar ();
  void     showAndPosition (QWidget* parentWin);
  void     hideDialog ();

  QLabel*           iconLabel;
  QLabel*           messageLabel;
  QProgressBar*     progressBar;
  QList<QString>    messages;
  QPointer<QWidget> lastParentWin;
  bool              autoShown;
  bool              allowClose;
  bool              determinateMode;
  int64_t           lastPumpMs;
};

#endif // QT_VERSION >= 0x060000
#endif // QTMWAITDIALOG_HPP
