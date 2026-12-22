// todo : faire une class Window pour le close
// todo : faire une class Window pour avoir la bare de move sur android
// todo : bouton retour sur android

/******************************************************************************
* MODULE     : QTMMainTabWindow.cpp
* DESCRIPTION: A tab window that handle multiple moving tabs into windows.
* COPYRIGHT  : (C) 2025 Liza Belos
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "QTMMainTabWindow.hpp"

#if QT_VERSION >= 0x060000

#include "QTMOnscreenKeyboard.hpp"
#include "QTMApplication.hpp"
#include "QTMWidget.hpp"

#include "scheme.hpp"

#include <QMouseEvent>
#include <QMenuBar>
#include <QWindow>
#include <QTabBar>
#include <QApplication>
#include <QPushButton>
#include <QPainter>
#include <QPaintEvent>
#include <QVBoxLayout>
#include <QHBoxLayout>
#include <QWidget>
#include <QStackedLayout>
#include <QDockWidget>
#include <QStyle>
#include <QStylePainter>
#include <QStyleOptionTab>
#include <QLabel>
#include <QTimer>

#ifdef OS_ANDROID
#include "android.hpp"
#endif


#include <QScreen>
#if QT_VERSION < 0x060000
#include <QDesktopWidget>
#endif

static inline QPoint event_global_pos(const QMouseEvent* event) {
#if QT_VERSION >= 0x060000
  return event->globalPosition().toPoint();
#else
  return event->globalPos();
#endif
}

#if defined(OS_MINGW64)
#include <dwmapi.h> 
#include <windowsx.h>
void applyWindowsAcrylicAndUnifiedToolbar(QWidget* widget);
#elif defined(OS_MINGW)
#include <dwmapi.h> 
#include <windowsx.h>
static inline void applyWindowsAcrylicAndUnifiedToolbar(QWidget* widget) { (void) widget; }
#endif

#ifdef OS_MACOS
#include "MacOS/mac_utilities.h"

// Horizontal room kept free after the traffic light buttons, and on the left
// of the tabs when the buttons are hidden (native full screen)
static constexpr int MacTitleBarButtonsMargin = 8;
static constexpr int MacTitleBarEdgeMargin = 6;
// Used until the native buttons can be measured
static constexpr int MacTitleBarButtonsFallbackWidth = 78;
#endif

QPointer<QTMMainTabWindow> QTMMainTabWindow::gTopTabWindow = nullptr;


class QTMLeftAlignedTabBar : public QTabBar {
public:
  using QTabBar::QTabBar;

  int maximumTabWidth = 0; // 0: no limit

protected:
  // Extra room around the text drawn by paintEvent
  static constexpr int TextLeftPadding = 6;
  static constexpr int TextRightPadding = 4;

  QSize tabSizeHint(int index) const override {
    QSize s = QTabBar::tabSizeHint(index);
    if (!expanding()) {
      // Tabs keep their size hint: make it account for the text padding
      s.rwidth() += TextLeftPadding + TextRightPadding;
      if (maximumTabWidth > 0 && s.width() > maximumTabWidth)
        s.setWidth(maximumTabWidth);
    }
    return s;
  }

  void paintEvent(QPaintEvent *event) override {
    Q_UNUSED(event);

    QStylePainter painter(this);
    const bool isDropTargetHover = property("tmTabDragHover").toBool();

    if (isDropTargetHover) {
      painter.save();
      painter.setRenderHint(QPainter::Antialiasing, true);

      // Draw a soft overlay + outline to show this tab bar is a drop target.
      QRect hoverRect = rect().adjusted(1, 1, -2, -2);
      QColor fillColor(54, 157, 255, 32);
      QColor borderColor(54, 157, 255, 190);
      painter.setPen(QPen(borderColor, 2));
      painter.setBrush(fillColor);
      painter.drawRoundedRect(hoverRect, 6, 6);

      painter.restore();
    }

    for (int i = 0; i < count(); ++i) {
      QStyleOptionTab option;
      initStyleOption(&option, i);

      painter.drawControl(QStyle::CE_TabBarTabShape, option);

      QRect textRect = style()->subElementRect(QStyle::SE_TabBarTabText, &option, this);
      textRect.adjust(TextLeftPadding, 0, -TextRightPadding, 0);

#ifdef OS_MINGW
      // on windows, the text has a smaller font
      painter.setPen(option.palette.color(isEnabled() ? QPalette::Normal : QPalette::Disabled,
                                          QPalette::WindowText));
      // reduce the font size
      QFont f = painter.font();
      f.setPointSize(9);
      painter.setFont(f);
#else
      painter.setPen(option.palette.color(isEnabled() ? QPalette::Normal : QPalette::Disabled,
                                          QPalette::WindowText));
#endif
      // Elide for the font and the room actually used for the text
      const QString text = painter.fontMetrics().elidedText(
        tabText(i), elideMode(), textRect.width());
      painter.drawText(textRect, Qt::AlignLeft | Qt::AlignVCenter, text);
    }
  }
};


static int findCloseButtonTabIndex(QTabBar* tabBar, QPushButton* closeBtn) {
  if (tabBar == nullptr || closeBtn == nullptr) return -1;
  for (int i = 0; i < tabBar->count(); ++i) {
    if (tabBar->tabButton(i, QTabBar::RightSide) == closeBtn) return i;
  }
  return -1;
}


QTMMainTabWindow::~QTMMainTabWindow() {
  for (const BackButtonProvider &entry : mBackButtonProviders) {
    if (entry.provider) disconnect(entry.provider.data(), nullptr, this, nullptr);
  }
  mBackButtonProviders.clear();
  for (QTMMainTab *tab : findChildren<QTMMainTab *>()) {
    disconnect(tab, nullptr, this, nullptr);
  }
  if (mKeyboardDock != nullptr && !headless_mode && tmapp() != nullptr) {
    QTMOnscreenKeyboard* keyboard = tmapp()->onscreenKeyboard();
    if (keyboard != nullptr && mKeyboardDock->widget() == keyboard) {
      keyboard->hide();
      keyboard->setParent(nullptr);
      mKeyboardDock->setWidget(nullptr);
    }
  }
  if (gTopTabWindow == this) gTopTabWindow = nullptr;
}

QTMMainTabWindow::QTMMainTabWindow() {
#ifdef OS_MACOS
  /*
    The header row (tabs) is drawn inside the title bar band, like in
    Safari or Xcode: the client area extends below a transparent title bar
    and the header reserves room for the traffic light buttons.  Since we
    lay out this band ourselves, the safe area margins of the title bar
    must not be added to the contents margins of the window.
  */
#if QT_VERSION >= QT_VERSION_CHECK(6, 9, 0)
  setWindowFlag(Qt::ExpandedClientAreaHint, true);
  setWindowFlag(Qt::NoTitleBarBackgroundHint, true);
#endif
  setAttribute(Qt::WA_ContentsMarginsRespectsSafeArea, false);
#endif // OS_MACOS

  mCentralContainer = new QWidget(this);
  mCentralLayout = new QVBoxLayout(mCentralContainer);
  mCentralLayout->setContentsMargins(0, 0, 0, 0);
  mCentralLayout->setSpacing(0);

  mHeader = new QWidget(mCentralContainer);
  mHeader->setObjectName("mainTabWindowHeader");
  mHeaderLayout = new QHBoxLayout(mHeader);
  mHeaderLayout->setContentsMargins(0, 0, 0, 0);
  mHeaderLayout->setSpacing(0);

#ifdef OS_MACOS
  mTitleBarButtonsSpacer = new QWidget(mHeader);
  mTitleBarButtonsSpacer->setObjectName("mainTabWindowButtonsSpacer");
  mTitleBarButtonsSpacer->setSizePolicy(QSizePolicy::Fixed, QSizePolicy::Expanding);
  mTitleBarButtonsSpacer->setFixedWidth(MacTitleBarButtonsFallbackWidth);
  mHeaderLayout->addWidget(mTitleBarButtonsSpacer);
#endif

#ifdef OS_MINGW
  // add a spacer of a few pixel
  mIconSpacerLeft = new QWidget(mHeader);
  mIconSpacerLeft->setSizePolicy(QSizePolicy::Fixed, QSizePolicy::Expanding);
  mIconSpacerLeft->setFixedWidth(10);
  mHeaderLayout->addWidget(mIconSpacerLeft);
  // add the texmacs icon as a first widget of the headerLayout
  mIconLabel = new QLabel(mHeader);
  // QIcon tmicon = tmapp()->icon_manager().getIcon("TeXmacs");
  // mIconLabel->setPixmap(tmicon.pixmap(16, 16));
  tmapp()->icon_manager().setLabelPixmap(mIconLabel, "TeXmacs", 16, 16);
  mHeaderLayout->addWidget(mIconLabel, 0, Qt::AlignVCenter);
  // add another spacer
  mIconSpacerRight = new QWidget(mHeader);
  mIconSpacerRight->setSizePolicy(QSizePolicy::Fixed, QSizePolicy::Expanding);
  mIconSpacerRight->setFixedWidth(10);
  mHeaderLayout->addWidget(mIconSpacerRight);
#endif

  QTMLeftAlignedTabBar* tabBar = new QTMLeftAlignedTabBar(mCentralContainer);
  mTabBar = tabBar;
  mTabBar->setTabsClosable(false);
  mTabBar->setMovable(false);
  mTabBar->setUsesScrollButtons(false);
  mTabBar->setElideMode(Qt::ElideRight);
  mTabBar->setObjectName("mainTabWindowTabs");
#ifdef OS_MACOS
  // Keep free space after the tabs: it is the part of the title bar band
  // which moves (and zooms) the window.  The document mode makes the macOS
  // style align the tabs on the left instead of centering them.
  mTabBar->setExpanding(false);
  mTabBar->setDocumentMode(true);
  tabBar->maximumTabWidth = DefaultMaxTabWidth;
  // The macOS style adds layout margins around tab bars, which would make
  // the header taller than the tabs and misalign them with the traffic lights
  mTabBar->setAttribute(Qt::WA_LayoutUsesWidgetRect);
#endif

  mBackButton = new QPushButton(QString::fromUtf8("\u2190"), mCentralContainer);
  mBackButton->setObjectName("BackButton");
  mBackButton->setVisible(false);
#ifdef OS_MACOS
  mBackButton->setAttribute(Qt::WA_LayoutUsesWidgetRect);
#endif
  connect(mBackButton, &QPushButton::clicked,
          this, &QTMMainTabWindow::onBackButtonClicked);

  mStackHost = new QWidget(mCentralContainer);
  mStackedLayout = new QStackedLayout(mStackHost);
  mStackedLayout->setContentsMargins(0, 0, 0, 0);

  mTabBar->setProperty("tmSingleTab", true);

  mHeaderLayout->addWidget(mBackButton, 0, Qt::AlignVCenter);
  mHeaderLayout->addWidget(mTabBar, 1);

#if defined(OS_MINGW)
  mWindowsCaptionSpacer = new QWidget(mHeader);
  mWindowsCaptionSpacer->setSizePolicy(QSizePolicy::Fixed, QSizePolicy::Expanding);

  const int reservedCaptionWidth = 200;
  mWindowsCaptionSpacer->setFixedWidth(reservedCaptionWidth);
  mHeaderLayout->addWidget(mWindowsCaptionSpacer);
#endif

  mCentralLayout->addWidget(mHeader);
  mCentralLayout->addWidget(mStackHost, 1);
  setCentralWidget(mCentralContainer);

  /*
    We do not delete the tab window ourselves.
    We let Qt delete the tab window when the user close it.
  */
  setAttribute(Qt::WA_DeleteOnClose);
  setAttribute(Qt::WA_StyledBackground, true);

  // remove the border and padding
  setDefaultStyle();

  connect(mTabBar, &QTabBar::currentChanged,
          this, &QTMMainTabWindow::onCurrentTabChanged);
  connect(mTabBar, &QTabBar::tabMoved,
          this, &QTMMainTabWindow::onTabMoved);

  // move the tab window to the center of the screen
  #if QT_VERSION >= 0x050e00
  QScreen *scr = screen();
  if (!scr && !QApplication::screens().isEmpty()) scr = QApplication::screens().at(0);
  QRect screenGeometry = scr ? scr->geometry() : QRect(0, 0, 1024, 768);
#elif QT_VERSION >= 0x050000
  QRect screenGeometry = QApplication::desktop()->screenGeometry();
#else
  QRect screenGeometry = QRect(0, 0, 1024, 768);
#endif
#if !defined(OS_ANDROID)
  resize(screenGeometry.width() * 0.75, screenGeometry.height() * 0.75);
  move(screenGeometry.center() - rect().center());

  installEventFilter(this);
  mTabBar->installEventFilter(this);
#else
  showMaximized();
  setMaximumSize(screenGeometry.width(), screenGeometry.height());
#endif

  gTopTabWindow = this;

#if defined(OS_MINGW)
  #if QT_VERSION >= 0x060000
  applyWindowsAcrylicAndUnifiedToolbar(this);
#endif
#elif defined(OS_MACOS)
  // Create the native window now so that the title bar can be configured
  // and measured; the window is shown together with its first tab (see
  // showWidget), which avoids flashing an empty window at startup or at the
  // center of the screen when a tab is dragged out.
  mac_setup_tab_window_title_bar(this);
  updateTitleBarLayout();
#else
  show();
#endif

#ifdef OS_ANDROID
  attachKeyboard();
#endif
}

void QTMMainTabWindow::resizeEvent(QResizeEvent *event) {
  QMainWindow::resizeEvent(event);

  // update the dock max height if exist
  if (mKeyboardDock != nullptr) {
    mKeyboardDock->setMaximumHeight(max(150, height() * 3 / 4));
  }
  
}

void QTMMainTabWindow::showEvent(QShowEvent *event) {
  QMainWindow::showEvent(event);
#ifdef OS_MACOS
  // The native window may have been recreated by Qt in the meantime
  mac_setup_tab_window_title_bar(this);
  updateTitleBarLayout();
#endif
  attachKeyboard();
}

void QTMMainTabWindow::changeEvent(QEvent *event) {
  QMainWindow::changeEvent(event);
#ifdef OS_MACOS
  if (event->type() == QEvent::WindowStateChange) {
    // Entering or leaving the native full screen mode hides or shows the
    // title bar together with the traffic lights.  Qt reports the change at
    // the end of the transition; measure again once AppKit is done.
    updateTitleBarLayout();
    QPointer<QTMMainTabWindow> self(this);
    QTimer::singleShot(0, this, [self]() {
      if (self) self->updateTitleBarLayout();
    });
  }
#endif
}

void QTMMainTabWindow::updateTitleBarLayout() {
#ifdef OS_MACOS
  if (mHeader == nullptr || mTitleBarButtonsSpacer == nullptr) return;
  int titleBarHeight = 0, buttonsRight = 0;
  if (!mac_title_bar_metrics(this, titleBarHeight, buttonsRight)) return;
  const int inset = (buttonsRight > 0)
                  ? buttonsRight + MacTitleBarButtonsMargin
                  : MacTitleBarEdgeMargin;
  if (mTitleBarButtonsSpacer->minimumWidth() != inset)
    mTitleBarButtonsSpacer->setFixedWidth(inset);
  // The header covers at least the whole title bar band, so that the
  // document never goes below the traffic lights.
  if (mHeader->minimumHeight() != titleBarHeight)
    mHeader->setMinimumHeight(titleBarHeight);
#endif
}

QRect QTMMainTabWindow::headerRect() const {
  // Header row (back button, tabs, title bar band on macOS) in the
  // coordinates of this window
  if (mHeader != nullptr && mHeader->isVisible())
    return QRect(mHeader->mapTo(this, QPoint(0, 0)), mHeader->size());
  if (mTabBar != nullptr)
    return QRect(QPoint(0, mTabBar->mapTo(this, QPoint(0, 0)).y()),
                 QSize(width(), mTabBar->height()));
  return QRect();
}

void QTMMainTabWindow::closeEvent(QCloseEvent *event) {
  // Allow real close when the window is already empty.
  if (mStackedLayout == nullptr || mStackedLayout->count() == 0) {
    event->accept();
#ifdef OS_ANDROID
    // todo : move this somewhere else, to avoid spaghetti code
    bool hasOtherTabWindows = false;
    for (QWidget *widget : QApplication::topLevelWidgets()) {
      QTMMainTabWindow *tabWindow = qobject_cast<QTMMainTabWindow *>(widget);
      if (tabWindow && tabWindow != this) {
        hasOtherTabWindows = true;
        break;
      }
    }
    if (!hasOtherTabWindows) {
      stop_android_service();
      QTimer::singleShot(100, qApp, &QCoreApplication::quit);
    }
#endif
    return;
  }

  for (int i = 0; i < mStackedLayout->count(); ++i) {
    QPointer<QTMMainTab> tab = qobject_cast<QTMMainTab *>(mStackedLayout->widget(i));
    if (tab != nullptr) {
      emit tab->requestClose();
    }
  }
  event->ignore();
}

void QTMMainTabWindow::onWindowActivated() {
  gTopTabWindow = this;
}

void QTMMainTabWindow::onDoubleClickOnEmptyTabBarSpace() {
  eval ("new-document*");
}

bool QTMMainTabWindow::eventFilterWindow(QObject *obj, QEvent *event) {

  // on activated, attach the keyboard
  if (event->type() == QEvent::WindowActivate) {
    attachKeyboard();
  }


#ifdef OS_WINDOWS
  const bool isFrameless = true;
#else
  const bool isFrameless = windowFlags().testFlag(Qt::FramelessWindowHint);
#endif

  if (event->type() == QEvent::WindowActivate) {
    onWindowActivated();
  }

#ifdef OS_MACOS
  // Mouse events reaching the window itself come from the empty parts of
  // the header (e.g. around the traffic lights): they act as a title bar.
  switch (event->type()) {
  case QEvent::MouseButtonPress:
  case QEvent::MouseButtonDblClick:
    if (headerRect().contains(static_cast<QMouseEvent *>(event)->pos()) &&
        handleTitleBandMouseEvent(event))
      return true;
    break;
  case QEvent::MouseMove:
  case QEvent::MouseButtonRelease:
    if (mTitleBandPressed && handleTitleBandMouseEvent(event)) return true;
    break;
  default:
    break;
  }
#endif

  // 1. Detect Mouse Press in empty tab space (frameless fallback only)
  if (isFrameless && mTabBar != nullptr && event->type() == QEvent::MouseButtonPress) {
    QMouseEvent *mouseEvent = static_cast<QMouseEvent *>(event);
    int x = mouseEvent->pos().x();
    int y = mouseEvent->pos().y();
    const QRect tabBarRect(mTabBar->mapTo(this, QPoint(0, 0)), mTabBar->size());
    // Check if clicked in empty space to the right of tabs
    if (x > tabBarRect.right() && y < headerRect().bottom()) {
      if (mouseEvent->button() == Qt::LeftButton) {
        isDraggingFramelessWindow = true;
        dragPosition = event_global_pos(mouseEvent) - frameGeometry().topLeft();
        event->accept();
        return true;
      }
    }
  }

  // 2. Handle Mouse Move to drag the window (frameless fallback only)
  if (isFrameless && event->type() == QEvent::MouseMove && isDraggingFramelessWindow) {
    QMouseEvent *mouseEvent = static_cast<QMouseEvent *>(event);
    if (mouseEvent->buttons() & Qt::LeftButton) {
      move(event_global_pos(mouseEvent) - dragPosition);
      event->accept();
      return true;
    }
  }

  // 3. Handle Mouse Release (frameless fallback only)
  if (isFrameless && event->type() == QEvent::MouseButtonRelease && isDraggingFramelessWindow) {
    isDraggingFramelessWindow = false;
    event->accept();
    return true;
  }

  // 4. Double click logic for "new-document*"
  if (mTabBar != nullptr && event->type() == QEvent::MouseButtonDblClick) {
     QMouseEvent *mouseEvent = static_cast<QMouseEvent *>(event);
     const QRect tabBarRect(mTabBar->mapTo(this, QPoint(0, 0)), mTabBar->size());
     if (mouseEvent->pos().x() > tabBarRect.right() &&
       mouseEvent->pos().y() < headerRect().bottom()) {
         onDoubleClickOnEmptyTabBarSpace();
         return true;
     }
  }

  return QMainWindow::eventFilter(obj, event);
}

#ifdef OS_MACOS
/*
  The client area extends below the transparent title bar, so AppKit no
  longer moves or zooms the window when the empty parts of the title bar
  band are dragged or double clicked: do it ourselves.  The system move is
  only started once the mouse really moves, so that plain clicks and double
  clicks are delivered normally.
*/
bool QTMMainTabWindow::handleTitleBandMouseEvent(QEvent *event) {
  QMouseEvent *mouseEvent = static_cast<QMouseEvent *>(event);
  switch (event->type()) {
  case QEvent::MouseButtonPress:
    if (mouseEvent->button() != Qt::LeftButton) return false;
    mTitleBandPressed = true;
    mTitleBandPressPos = event_global_pos(mouseEvent);
    return true;
  case QEvent::MouseMove:
    if (!mTitleBandPressed) return false;
    if (!(mouseEvent->buttons() & Qt::LeftButton)) {
      mTitleBandPressed = false;
      return false;
    }
    if ((event_global_pos(mouseEvent) - mTitleBandPressPos).manhattanLength()
        < QApplication::startDragDistance())
      return true;
    mTitleBandPressed = false;
    if (windowHandle() != nullptr) windowHandle()->startSystemMove();
    return true;
  case QEvent::MouseButtonRelease:
    if (!mTitleBandPressed) return false;
    mTitleBandPressed = false;
    return true;
  case QEvent::MouseButtonDblClick:
    if (mouseEvent->button() != Qt::LeftButton) return false;
    mTitleBandPressed = false;
    mac_title_bar_double_click(this);
    return true;
  default:
    return false;
  }
}
#endif

bool QTMMainTabWindow::eventFilterTabBar(QObject *obj, QEvent *event) {
#ifdef OS_MACOS
  // The free space after the tabs belongs to the title bar band
  if (mTabBar != nullptr) {
    switch (event->type()) {
    case QEvent::MouseButtonPress:
    case QEvent::MouseButtonDblClick:
      if (mTabBar->tabAt(static_cast<QMouseEvent *>(event)->pos()) == -1 &&
          handleTitleBandMouseEvent(event))
        return true;
      break;
    case QEvent::MouseMove:
    case QEvent::MouseButtonRelease:
      if (mTitleBandPressed && handleTitleBandMouseEvent(event)) return true;
      break;
    default:
      break;
    }
  }
#endif

#if defined(OS_MINGW)
  if (event->type() == QEvent::MouseButtonDblClick) {
    QMouseEvent *mouseEvent = static_cast<QMouseEvent *>(event);
    if (mouseEvent->button() == Qt::LeftButton) {
      if (isMaximized()) showNormal();
      else showMaximized();
      return true;
    }
  }
#endif

  if (event->type() == QEvent::MouseButtonPress) {
    handleTabBarMousePress(static_cast<QMouseEvent *>(event));
  }

  if (event->type() == QEvent::MouseMove && 
      (mDragState.isMovingTab || mDragState.isMovingWindow)) {
    handleTabBarMouseMove(static_cast<QMouseEvent *>(event));
  }

  if (event->type() == QEvent::MouseButtonRelease && 
      (mDragState.isMovingTab || mDragState.isMovingWindow)) {
    handleTabBarMouseRelease();
  }
  
  return QMainWindow::eventFilter(obj, event);
}

bool QTMMainTabWindow::eventFilter(QObject *obj, QEvent *event) {
  if (obj == this) {
    return eventFilterWindow(obj, event);
  }

  if (obj == mTabBar) {
    return eventFilterTabBar(obj, event);
  }

  return QMainWindow::eventFilter(obj, event);
}

void QTMMainTabWindow::showWidget(QTMMainTab *widget) {
  if (widget == nullptr || mTabBar == nullptr || mStackedLayout == nullptr) return;

  const int existingIndex = mStackedLayout->indexOf(widget);
  if (existingIndex != -1) {
    mTabBar->setTabText(existingIndex, widget->tabTitle());
    mTabBar->setCurrentIndex(existingIndex);
    mStackedLayout->setCurrentWidget(widget);
    if (!isVisible()) show();
    activateWindow();
    raise();
    return;
  }

  if (QPointer<QTMMainTabWindow> oldParent = widget->parentTabWindow()) {
    if (oldParent != this) oldParent->removeWidget(widget);
  }

  widget->setProperty("tmCloseRequestPending", false);
  widget->setMinimumSize(0, 0);
  widget->setMaximumSize(QWIDGETSIZE_MAX, QWIDGETSIZE_MAX);
  widget->setSizePolicy(QSizePolicy::Expanding, QSizePolicy::Expanding);

  // Page first, tab afterwards: adding the first tab emits currentChanged,
  // whose handler expects the page to be in the stack already.
  mStackedLayout->addWidget(widget);
  const int tabIndex = mTabBar->addTab(widget->windowIcon(), widget->tabTitle());
  mTabBar->setCurrentIndex(tabIndex);
  mStackedLayout->setCurrentWidget(widget);

  
    connect(widget, &QTMMainTab::windowOrTabClosed,
      this, &QTMMainTabWindow::onWindowOrTabClosed, Qt::UniqueConnection);

    connect(widget, &QTMMainTab::tabTitleChanged,
      this, &QTMMainTabWindow::onTabTitleChangedFromSender, Qt::UniqueConnection);

    connect(widget, &QTMMainTab::tabIconChanged,
      this, &QTMMainTabWindow::onTabIconChangedFromSender, Qt::UniqueConnection);

    connect(widget, &QTMMainTab::tabModifiedChanged,
      this, &QTMMainTabWindow::onTabModifiedChangedFromSender, Qt::UniqueConnection);

  // Create a custom close button for this tab
  QPushButton* closeBtn = new QPushButton(mTabBar);
  closeBtn->setObjectName("closebutton");
  closeBtn->setFlat(true);
  closeBtn->setFocusPolicy(Qt::NoFocus);
  closeBtn->setToolTip("Close tab");
  // Use a Unicode cross character for the close button
  closeBtn->setText(QString::fromUtf8("\u00D7")); // ×
  QFont f = closeBtn->font();
  f.setBold(true);
  closeBtn->setFont(f);

  // Connect the button to close the tab
  connect(closeBtn, &QPushButton::clicked,
          this, &QTMMainTabWindow::onCloseButtonClicked);

  // Set the custom close button on the right side of the tab
  mTabBar->setTabButton(tabIndex, QTabBar::RightSide, closeBtn);
  mTabBar->setTabButton(tabIndex, QTabBar::LeftSide, nullptr);

  onTabBarCountChange();
  updateWindowTitle();

  // On macOS, new tab windows are only shown together with their first tab
  if (!isVisible()) show();
}

QTMMainTab *QTMMainTabWindow::currentTab() const {
  if (mStackedLayout == nullptr) return nullptr;
  return qobject_cast<QTMMainTab *>(mStackedLayout->currentWidget());
}

bool QTMMainTabWindow::isInBackgroundTab(const QWidget *widget) {
  for (const QWidget *w = widget; w != nullptr; w = w->parentWidget()) {
    const QTMMainTab *tab = qobject_cast<const QTMMainTab *>(w);
    if (tab == nullptr) continue;
    QPointer<QTMMainTabWindow> tabWindow = tab->parentTabWindow();
    return tabWindow != nullptr && tabWindow->currentTab() != tab;
  }
  return false;
}

/*
  Removes the tab at the given index from the tab bar and the stack, and
  returns its page.  The page has to leave the stack *before* the tab leaves
  the tab bar: QTabBar::removeTab emits currentChanged, whose handler selects
  the page with the same index in the stack, so both containers must already
  agree at that point.  (Otherwise, closing a tab on the left of the current
  one displayed the wrong document.)
*/
QTMMainTab *QTMMainTabWindow::takeTabAt(int index) {
  if (mTabBar == nullptr || mStackedLayout == nullptr) return nullptr;
  if (index < 0 || index >= mStackedLayout->count() ||
      index >= mTabBar->count()) return nullptr;

  QWidget *page = mStackedLayout->widget(index);
  QTMMainTab *tab = qobject_cast<QTMMainTab *>(page);
  if (page != nullptr) disconnect(page, nullptr, this, nullptr);
  QWidget *closeButton = mTabBar->tabButton(index, QTabBar::RightSide);

  if (page != nullptr) mStackedLayout->removeWidget(page);
  mTabBar->removeTab(index);
  if (closeButton != nullptr) closeButton->deleteLater();
  return tab;
}

void QTMMainTabWindow::removeWidget(QTMMainTab *widget) {
  if (widget == nullptr || mTabBar == nullptr || mStackedLayout == nullptr) return;
  disconnect(widget, nullptr, this, nullptr);
  const int index = mStackedLayout->indexOf(widget);
  if (index == -1) return;

  takeTabAt(index);
  if (!widget->isBeingDestroyed()) {
    widget->hide();
    widget->setParent(nullptr);
    widget->setProperty("tmCloseRequestPending", false);
  }

  if (mTabBar->count() > 0 && mTabBar->currentIndex() == -1) {
    mTabBar->setCurrentIndex(0);
  }

  // When a window is closed, TeXmacs makes some other view current, which
  // may be the one of a background tab: make the visible document current
  // again.
  if (mTabBar->count() > 0) {
    mFocusResync = true;
    scheduleFocusCurrentTab();
  }

  onTabBarCountChange();

  if (mTabBar->count() == 0) closeAndSetTopTabWindow();
}

void QTMMainTabWindow::closeTab(int index) {
  if (mStackedLayout == nullptr || mTabBar == nullptr) return;
  if (index < 0 || index >= mStackedLayout->count()) return;

  QTMMainTab *tab = qobject_cast<QTMMainTab *>(mStackedLayout->widget(index));
  if (tab == nullptr) return;

  // Guard against duplicate close requests from multiple close triggers
  // (custom button + tab bar close request in the same UI cycle).
  if (tab->property("tmCloseRequestPending").toBool()) return;
  tab->setProperty("tmCloseRequestPending", true);

  // If the close is cancelled upstream, allow retry after a short delay.
  QTimer *resetTimer = new QTimer(tab);
  resetTimer->setSingleShot(true);
  QPointer<QTMMainTab> safeTab(tab);
  connect(resetTimer, &QTimer::timeout,
          this, [this, safeTab, resetTimer]() {
    if (safeTab && mStackedLayout && mStackedLayout->indexOf(safeTab) != -1) {
      safeTab->setProperty("tmCloseRequestPending", false);
    }
    resetTimer->deleteLater();
  });
  resetTimer->start(1500);

  // Ask the owner to run its close workflow (save prompt, cancellation, etc.).
  emit tab->requestClose();
}

void QTMMainTabWindow::tabTitleChanged(QTMMainTab *widget, QString title) {
  if (mStackedLayout == nullptr || mTabBar == nullptr) return;
  int index = mStackedLayout->indexOf(widget);
  if (index != -1) mTabBar->setTabText(index, title);
  if (widget != nullptr && widget == currentTab()) updateWindowTitle();
}

/*
  The title of the tab window (used by the window list of the system, e.g.
  Mission Control, the Window menu or the task bar) and its modified state
  (dot in the close button on macOS) follow the current tab.
*/
void QTMMainTabWindow::updateWindowTitle() {
  QTMMainTab *tab = currentTab();
  if (tab == nullptr || tab->isBeingDestroyed()) return;
  QString title = tab->windowTitle();
  title.remove("[*]");
  setWindowTitle(title + "[*]");
  setWindowModified(tab->isWindowModified());
}

void QTMMainTabWindow::closeAndSetTopTabWindow() {
  gTopTabWindow = nullptr;
  for (QWidget *widget : QApplication::topLevelWidgets()) {
    QTMMainTabWindow *tabWindow = qobject_cast<QTMMainTabWindow *>(widget);
    if (tabWindow && tabWindow != this && tabWindow->isVisible()) {
      gTopTabWindow = tabWindow;
      break;
    }
  }
  close();
}

void QTMMainTabWindow::setDefaultStyle() {
  if (mTabBar == nullptr) return;
  mTabBar->setProperty("tmTabDragHover", false);
  mTabBar->style()->unpolish(mTabBar);
  mTabBar->style()->polish(mTabBar);
  mTabBar->update();
}

void QTMMainTabWindow::setHoverStyle() {
  if (mTabBar == nullptr) return;
  mTabBar->setProperty("tmTabDragHover", true);
  mTabBar->style()->unpolish(mTabBar);
  mTabBar->style()->polish(mTabBar);
  mTabBar->update();
}

void QTMMainTabWindow::registerBackButtonProvider(
  QWidget *provider,
    const std::function<void()> &onBack) {
  if (provider == nullptr) return;

  for (BackButtonProvider &entry : mBackButtonProviders) {
    if (entry.provider == provider) {
      entry.onBack = onBack;
      refreshBackButtonState();
      return;
    }
  }

  BackButtonProvider entry;
  entry.provider = provider;
  entry.onBack = onBack;
  entry.visible = false;
  mBackButtonProviders.append(entry);

  connect(provider, &QObject::destroyed,
          this, &QTMMainTabWindow::onBackButtonProviderDestroyed);

  refreshBackButtonState();
}

void QTMMainTabWindow::unregisterBackButtonProvider(QWidget *provider) {
  if (provider == nullptr) return;

  disconnect(provider, nullptr, this, nullptr);
  for (int i = mBackButtonProviders.count() - 1; i >= 0; --i) {
    if (mBackButtonProviders[i].provider == provider) {
      mBackButtonProviders.removeAt(i);
    }
  }

  refreshBackButtonState();
}

void QTMMainTabWindow::setBackButtonProviderVisible(QWidget *provider, bool visible) {
  if (provider == nullptr) return;

  for (BackButtonProvider &entry : mBackButtonProviders) {
    if (entry.provider == provider) {
      entry.visible = visible;
      refreshBackButtonState();
      return;
    }
  }
}

void QTMMainTabWindow::refreshBackButtonState() {
  if (mTabBar == nullptr || mBackButton == nullptr) return;

  BackButtonProvider *activeProvider = nullptr;
  for (int i = mBackButtonProviders.count() - 1; i >= 0; --i) {
    BackButtonProvider &entry = mBackButtonProviders[i];
    if (entry.provider == nullptr) continue;
    if (!entry.visible) continue;
    if (!entry.provider->isVisibleTo(this)) continue;
    activeProvider = &entry;
    break;
  }

  if (activeProvider == nullptr || mTabBar->count() <= 0) {
    mBackButton->setVisible(false);
    if (mIconLabel != nullptr) mIconLabel->setVisible(true);
    if (mIconSpacerLeft != nullptr) mIconSpacerLeft->setVisible(true);
    return;
  }

  mBackButton->setVisible(true);
  if (mIconLabel != nullptr) mIconLabel->setVisible(false);
  if (mIconSpacerLeft != nullptr) mIconSpacerLeft->setVisible(false);
}

void QTMMainTabWindow::handleTabBarMousePress(QMouseEvent *event) {
  if (mTabBar == nullptr) return;
  if (event->button() != Qt::LeftButton) return;

  if (mTabBar->count() == 1) {
    mDragState.isMovingWindow = true;
    mDragState.movingWindowStartPos = event_global_pos(event);
    mDragState.newTabWindow = this;
    mDragState.movingTabIndex = 0;
    QRect firstTabRect = mTabBar->tabRect(0);
    mDragState.movingTabStartPos = event->pos() - firstTabRect.topLeft();
    // This window follows the mouse: keep the grabbed point under it
    mDragState.grabOffset = mTabBar->mapTo(this, event->pos());
  } else {
    int x = event->pos().x();
    int y = event->pos().y();
    int tabBarWidth = mTabBar->width();
    int tabBarHeight = mTabBar->height();
    if (x >= 0 && y >= 0 && x < tabBarWidth && y < tabBarHeight) {
      int pressedTabIndex = mTabBar->tabAt(QPoint(x, y));
      if (pressedTabIndex != -1) {
        mDragState.isMovingTab = true;
        mDragState.movingTabIndex = pressedTabIndex;
        QRect pressedTabRect = mTabBar->tabRect(pressedTabIndex);
        mDragState.movingTabStartPos = event->pos() - pressedTabRect.topLeft();
        // Once detached, the tab becomes the first tab of a new window with
        // the same header layout as this one
        mDragState.grabOffset =
          mTabBar->mapTo(this, mTabBar->tabRect(0).topLeft()) +
          mDragState.movingTabStartPos;
      }
    }
  }
}

void QTMMainTabWindow::handleTabBarMouseMove(QMouseEvent *event) {
  if (mTabBar == nullptr || mStackedLayout == nullptr) return;

  if (mDragState.isMovingTab) {
    int x = event->pos().x();
    int y = event->pos().y();
    int tabBarWidth = mTabBar->width();
    int tabBarHeight = mTabBar->height();
    
    // Check if mouse moved beyond drag threshold
    if (x >= tabBarWidth + TabDragThresholdPx || y >= tabBarHeight + TabDragThresholdPx ||
        x < -TabDragThresholdPx || y < -TabDragThresholdPx) {
      // Detach tab into new window
      if (mDragState.movingTabIndex < 0 ||
          mDragState.movingTabIndex >= mStackedLayout->count() ||
          mDragState.movingTabIndex >= mTabBar->count()) {
        mDragState.reset();
        return;
      }
      if (qobject_cast<QTMMainTab *>(
            mStackedLayout->widget(mDragState.movingTabIndex)) == nullptr) {
        mDragState.reset();
        return;
      }
      QPointer<QTMMainTabWindow> newWindow = new QTMMainTabWindow();
      mDragState.newTabWindow = newWindow;
      QTMMainTab *widgetToMove = takeTabAt(mDragState.movingTabIndex);
      if (widgetToMove == nullptr) {
        mDragState.reset();
        return;
      }
      widgetToMove->setParent(nullptr);
      newWindow->move(event_global_pos(event) - mDragState.grabOffset);
#ifdef OS_MACOS
      // Do not take the activation while the mouse is still dragging the
      // tab; the new window is activated when the tab is dropped.
      newWindow->setAttribute(Qt::WA_ShowWithoutActivating, true);
#endif
      newWindow->showWidget(widgetToMove);
#ifdef OS_MACOS
      if (newWindow) newWindow->setAttribute(Qt::WA_ShowWithoutActivating, false);
#endif
      onTabBarCountChange();
      mDragState.isMovingTab = false;
      mDragState.isMovingWindow = true;
      mDragState.movingWindowStartPos = event_global_pos(event);
      mDragState.movingTabIndex = 0;
    } else if (x >= 0 && y >= 0 && x < tabBarWidth && y < tabBarHeight) {
      // Reorder tabs inside the same bar while dragging.
      const int hoverTabIndex = mTabBar->tabAt(QPoint(x, y));
      if (hoverTabIndex != -1 &&
          mDragState.movingTabIndex >= 0 &&
          mDragState.movingTabIndex < mTabBar->count() &&
          hoverTabIndex != mDragState.movingTabIndex) {
        mTabBar->moveTab(mDragState.movingTabIndex, hoverTabIndex);
        mDragState.movingTabIndex = hoverTabIndex;
      }
    }
  }
  
  if (mDragState.isMovingWindow) {
    if (mDragState.newTabWindow) {
      mDragState.newTabWindow->move(event_global_pos(event) - mDragState.grabOffset);
    }

    updateDropTargetHover(event);
  }
}

void QTMMainTabWindow::updateDropTargetHover(QMouseEvent *event) {
  mDragState.targetTabWindow = nullptr;
  const QPoint globalPos = event_global_pos(event);

  for (QWidget *tabWidget : QApplication::topLevelWidgets()) {
    QTMMainTabWindow *tabWindow = qobject_cast<QTMMainTabWindow *>(tabWidget);
    if (tabWindow == nullptr || !tabWindow->isVisible() || tabWindow->mTabBar == nullptr) continue;

    // The whole header row of the other window is a drop target
    const QPoint localPos = tabWindow->mapFromGlobal(globalPos);
    QRect dropRect = tabWindow->headerRect();
    dropRect.setLeft(0);
    dropRect.setWidth(tabWindow->width());

    if (mDragState.targetTabWindow == nullptr &&
        tabWindow != mDragState.newTabWindow &&
        dropRect.contains(localPos)) {
      if (DEBUG_QT_WIDGETS) cout << "mouse is over another tab bar" << LF;
      mDragState.targetTabWindow = tabWindow;
      if (!tabWindow->mTabBar->property("tmTabDragHover").toBool())
        tabWindow->setHoverStyle();
    }
    else if (tabWindow->mTabBar->property("tmTabDragHover").toBool()) {
      tabWindow->setDefaultStyle();
    }
  }
}

void QTMMainTabWindow::handleTabBarMouseRelease() {
  if (mTabBar == nullptr || mStackedLayout == nullptr) return;

  mDragState.isMovingWindow = false;
  mDragState.isMovingTab = false;
  
  if (mDragState.targetTabWindow != nullptr) {
    if (DEBUG_QT_WIDGETS) cout << "move the tab to the target tab window" << LF;
    QPointer<QTMMainTabWindow> sourceTabWindow = mDragState.newTabWindow;
    if (!sourceTabWindow) sourceTabWindow = this;
    if (!sourceTabWindow || sourceTabWindow->mTabBar == nullptr ||
        sourceTabWindow->mStackedLayout == nullptr) {
      mDragState.targetTabWindow->setDefaultStyle();
      mDragState.reset();
      return;
    }

    const int sourceIndex = mDragState.movingTabIndex;
    if (sourceIndex < 0 || sourceIndex >= sourceTabWindow->mStackedLayout->count() ||
        sourceIndex >= sourceTabWindow->mTabBar->count()) {
      mDragState.targetTabWindow->setDefaultStyle();
      mDragState.reset();
      return;
    }

    if (qobject_cast<QTMMainTab *>(
          sourceTabWindow->mStackedLayout->widget(sourceIndex)) == nullptr) {
      mDragState.targetTabWindow->setDefaultStyle();
      mDragState.reset();
      return;
    }
    QPointer<QTMMainTabWindow> targetTabWindow = mDragState.targetTabWindow;
    QTMMainTab *widgetToMove = sourceTabWindow->takeTabAt(sourceIndex);
    if (widgetToMove != nullptr) {
      widgetToMove->setParent(nullptr);
      targetTabWindow->showWidget(widgetToMove);
    }
    targetTabWindow->setDefaultStyle();
    targetTabWindow->raise();
    targetTabWindow->activateWindow();
    mDragState.targetTabWindow = nullptr;

    if (sourceTabWindow) {
      sourceTabWindow->onTabBarCountChange();
      if (sourceTabWindow->mTabBar && sourceTabWindow->mTabBar->count() == 0) {
        if (DEBUG_QT_WIDGETS) cout << "close the tab window" << LF;
        sourceTabWindow->closeAndSetTopTabWindow();
      }
    }
  }
  else if (mDragState.newTabWindow && mDragState.newTabWindow != this) {
    // A tab was dragged out into its own window: activate it now
    mDragState.newTabWindow->raise();
    mDragState.newTabWindow->activateWindow();
  }

  mDragState.reset();
}

#if defined(OS_MINGW) || defined(OS_MACOS)
#if QT_VERSION >= 0x060000
bool QTMMainTabWindow::nativeEvent(const QByteArray &eventType, void *message, qintptr *result) {
#else
bool QTMMainTabWindow::nativeEvent(const QByteArray &eventType, void *message, long *result) {
#endif
#if defined(OS_MINGW)
    MSG* msg = static_cast<MSG*>(message);
    if (!msg || !result) return false;
    HWND hwnd = msg->hwnd;

    if (msg->message == WM_NCHITTEST) {
        LRESULT hit = 0;
        bool handled = DwmDefWindowProc(hwnd, msg->message, msg->wParam, msg->lParam, &hit);
        
        // 1. Laisser DWM gérer ses propres boutons système
        if (handled && hit != HTNOWHERE && hit != HTCLIENT) {
            *result = hit;
            return true;
        }

        // 2. Extraire les coordonnées globales
        int x = GET_X_LPARAM(msg->lParam);
        int y = GET_Y_LPARAM(msg->lParam);
        
        RECT winRect;
        GetWindowRect(hwnd, &winRect);
        int localX = x - winRect.left;
        int localY = y - winRect.top;

        // 3. Recréer les bordures de redimensionnement (Essentiel car WM_NCCALCSIZE les a supprimées)
        bool isMaximized = IsZoomed(hwnd);
        if (!isMaximized) {
            const int BORDER_WIDTH = 8; // Épaisseur standard d'une bordure Windows
            int winWidth = winRect.right - winRect.left;
            int winHeight = winRect.bottom - winRect.top;

            bool left = localX < BORDER_WIDTH;
            bool right = localX >= winWidth - BORDER_WIDTH;
            bool top = localY < BORDER_WIDTH;
            bool bottom = localY >= winHeight - BORDER_WIDTH;

            if (top && left) { *result = HTTOPLEFT; return true; }
            if (top && right) { *result = HTTOPRIGHT; return true; }
            if (bottom && left) { *result = HTBOTTOMLEFT; return true; }
            if (bottom && right) { *result = HTBOTTOMRIGHT; return true; }
            if (left) { *result = HTLEFT; return true; }
            if (right) { *result = HTRIGHT; return true; }
            if (top) { *result = HTTOP; return true; }
            if (bottom) { *result = HTBOTTOM; return true; }
        }

        // 4. Gérer le déplacement de la fenêtre (HTCAPTION)
        POINT clientPt { x, y };
        ScreenToClient(hwnd, &clientPt);
        const qreal dpr = devicePixelRatioF() > 0.0 ? devicePixelRatioF() : 1.0;
        const QPoint qtLocalPos(qRound(clientPt.x / dpr), qRound(clientPt.y / dpr));
        const QRect header = headerRect();
        if (header.contains(qtLocalPos)) {
            const bool onBackButton =
                (mBackButton != nullptr && mBackButton->isVisible() &&
                 QRect(mBackButton->mapTo(this, QPoint(0, 0)), mBackButton->size()).contains(qtLocalPos));
            bool onTab = false;
            if (mTabBar != nullptr) {
                const QRect tabBarRect(mTabBar->mapTo(this, QPoint(0, 0)), mTabBar->size());
                if (tabBarRect.contains(qtLocalPos)) {
                    const QPoint tabPos = mTabBar->mapFrom(this, qtLocalPos);
                    if (mTabBar->tabAt(tabPos) != -1 || mTabBar->childAt(tabPos) != nullptr) {
                        onTab = true;
                    } else if (mTabBar->count() > 0) {
                        const QRect tabsSpan = mTabBar->tabRect(0).united(mTabBar->tabRect(mTabBar->count() - 1));
                        onTab = tabsSpan.contains(tabPos);
                    }
                }
            }
            if (!onBackButton && !onTab) {
                *result = HTCAPTION;
                return true;
            }
        }

        // Sinon, c'est un clic normal dans l'application
        *result = HTCLIENT;
        return true;
    }

    if (msg->message == WM_NCCALCSIZE && msg->wParam == TRUE) {
        *result = 0;
        return true;
    }
#endif
    
    return QMainWindow::nativeEvent(eventType, message, result);
}
#endif


void QTMMainTabWindow::onTabBarCountChange() {
  if (mTabBar == nullptr) return;
  if (mTabBar->count() <= 1) {
    mTabBar->setProperty("tmSingleTab", true);
    mTabBar->style()->unpolish(mTabBar);
    mTabBar->style()->polish(mTabBar);

    // hide the close button of all tabs
    for (int i = 0; i < mTabBar->count(); i++) {
      QWidget* closeButton = mTabBar->tabButton(i, QTabBar::RightSide);
      if (closeButton != nullptr) closeButton->setVisible(false);
    }
  } else {
    mTabBar->setProperty("tmSingleTab", false);
    mTabBar->style()->unpolish(mTabBar);
    mTabBar->style()->polish(mTabBar);

    // show the close button of all tabs
    for (int i = 0; i < mTabBar->count(); i++) {
      QWidget* closeButton = mTabBar->tabButton(i, QTabBar::RightSide);
      if (closeButton != nullptr) closeButton->setVisible(true);
    }
  }

  refreshBackButtonState();
}

void QTMMainTabWindow::onTabMoved(int from, int to) {
  if (mStackedLayout == nullptr || mTabBar == nullptr) return;
  if (from == to) return;
  if (from < 0 || to < 0) return;
  if (from >= mStackedLayout->count() || to >= mStackedLayout->count()) return;

  QWidget *widget = mStackedLayout->widget(from);
  if (widget == nullptr) return;

  mStackedLayout->removeWidget(widget);
  mStackedLayout->insertWidget(to, widget);
  mStackedLayout->setCurrentIndex(mTabBar->currentIndex());
}

void QTMMainTabWindow::attachKeyboard() {
  QTMOnscreenKeyboard* keyboard = tmapp()->onscreenKeyboard();

  if (keyboard == nullptr) return;

  // if the dock widget is created and the keyboard is not attached, attach it
  if (mKeyboardDock == nullptr) {
    mKeyboardDock = new QDockWidget(this);
    mKeyboardDock->setObjectName("OnscreenKeyboardDock");
    mKeyboardDock->setAllowedAreas(Qt::BottomDockWidgetArea);
    mKeyboardDock->setFeatures(QDockWidget::NoDockWidgetFeatures);
    mKeyboardDock->setTitleBarWidget(new QWidget(mKeyboardDock));
    mKeyboardDock->setMinimumHeight(60);
    addDockWidget(Qt::BottomDockWidgetArea, mKeyboardDock);

    mKeyboardDock->setMaximumHeight(max(150, height() * 3 / 4));

    connect(keyboard, &QTMOnscreenKeyboard::visibilityChanged,
            this, &QTMMainTabWindow::onKeyboardVisibilityChanged);
  }

  QWidget *parentWidget = keyboard->parentWidget();

  if (parentWidget != mKeyboardDock) {
    QDockWidget *otherDock = qobject_cast<QDockWidget *>(parentWidget);
    bool isVisible = false;
    if (otherDock != nullptr) {
      isVisible = otherDock->isVisible();
      otherDock->hide();
    }
    mKeyboardDock->setWidget(keyboard);
    if (isVisible) {
      mKeyboardDock->show();
      keyboard->show();
      int h = keyboard->lastHeight();
      if (h <= 0) h = keyboard->sizeHint().height();
      if (h > 0) {
        int maxH = max(150, height() * 3 / 4);
        if (h > maxH && maxH > 0) h = maxH;
        QList<QDockWidget*> docks;
        docks.append(mKeyboardDock.data());
        QList<int> sizes;
        sizes.append(h);
        resizeDocks(docks, sizes, Qt::Vertical);
      }
    } else {
      mKeyboardDock->hide();
    }
  }
}

void QTMMainTabWindow::onBackButtonClicked() {
  refreshBackButtonState();
  QPointer<QTMMainTabWindow> self(this);
  for (int i = mBackButtonProviders.count() - 1; i >= 0; --i) {
    const BackButtonProvider &entry = mBackButtonProviders.at(i);
    if (entry.provider == nullptr) continue;
    if (!entry.visible) continue;
    if (!entry.provider->isVisibleTo(this)) continue;
    std::function<void()> callback = entry.onBack;
    if (callback) callback();
    break;
  }
  if (self) self->refreshBackButtonState();
}

#ifdef OS_MACOS
/*
  With a native menu bar, the QMenuBar of each tab is attached to the tab
  window; the one attached last is displayed.  Re-attach the menu bar of the
  current tab (this is what QMenuBar does when it is reparented).
*/
static void
activateNativeMenuBar (QTMMainTab *tab) {
  if (tab == nullptr || tab->isBeingDestroyed()) return;
  QMenuBar *menuBar = qobject_cast<QMenuBar *>(tab->menuWidget());
  if (menuBar == nullptr || !menuBar->isNativeMenuBar()) return;
  QEvent event(QEvent::ParentChange);
  QCoreApplication::sendEvent(menuBar, &event);
}
#endif

void QTMMainTabWindow::onCurrentTabChanged(int index) {
  if (mStackedLayout != nullptr && index >= 0 && index < mStackedLayout->count())
    mStackedLayout->setCurrentIndex(index);
  refreshBackButtonState();
  updateWindowTitle();
#ifdef OS_MACOS
  activateNativeMenuBar(currentTab());
#endif
  scheduleFocusCurrentTab();
}

/*
  When the current tab changes, the keyboard focus must go to the document
  shown in the new tab: otherwise it stays on (or near) the hidden tab and
  TeXmacs keeps considering the previous document as the current one.
*/
void QTMMainTabWindow::scheduleFocusCurrentTab() {
  if (mFocusScheduled) return;
  mFocusScheduled = true;
  QPointer<QTMMainTabWindow> self(this);
  QTimer::singleShot(0, this, [self]() {
    if (!self) return;
    self->mFocusScheduled = false;
    self->focusCurrentTab();
  });
}

void QTMMainTabWindow::focusCurrentTab() {
  QTMMainTab *tab = currentTab();
  if (tab == nullptr || tab->isBeingDestroyed() || !tab->isVisible()) return;

  // While a tab is being dragged, wait until the mouse is released
  if (QApplication::mouseButtons() != Qt::NoButton) {
    QPointer<QTMMainTabWindow> self(this);
    QTimer::singleShot(100, this, [self]() {
      if (self) self->scheduleFocusCurrentTab();
    });
    return;
  }

  const bool resync = mFocusResync;
  mFocusResync = false;

  // The editor canvas of the tab (for documents)
  QTMWidget *canvas = QTMWidget::getLastFocusedWidget();
  if (canvas == nullptr || !tab->isAncestorOf(canvas) || !canvas->isVisible()) {
    canvas = nullptr;
    const QList<QTMWidget *> canvases = tab->findChildren<QTMWidget *>();
    for (QTMWidget *c : canvases) {
      if (c->isVisible() && c->focusPolicy() != Qt::NoFocus) {
        canvas = c;
        break;
      }
    }
  }

  QWidget *focused = QApplication::focusWidget();
  if (focused != nullptr && tab->isAncestorOf(focused)) {
    if (qobject_cast<QTMWidget *>(focused) != nullptr) {
      // The focus did not move, so TeXmacs gets no focus notification:
      // trigger one, so that the visible document becomes current again.
      if (resync && isActiveWindow()) {
        focused->clearFocus();
        focused->setFocus(Qt::OtherFocusReason);
      }
      return;
    }
    // The focus only landed here because Qt moved it along the focus chain
    // (e.g. on a tool bar) when the previous tab was hidden: give it to the
    // document instead.  Dialogs (no canvas) keep their focus.
    if (canvas == nullptr) return;
  }

  QWidget *target = canvas;
  if (target == nullptr) {
    QWidget *w = tab->focusWidget();
    if (w != nullptr && w != tab && tab->isAncestorOf(w) &&
        w->isVisible() && w->isEnabled())
      target = w;
  }
  // Does not activate the window: if it is inactive, the widget will receive
  // the focus when the window becomes active.
  if (target != nullptr) target->setFocus(Qt::OtherFocusReason);
}

void QTMMainTabWindow::onWindowOrTabClosed() {
  QTMMainTab *widget = qobject_cast<QTMMainTab *>(sender());
  if (widget == nullptr) return;
  removeWidget(widget);
}

void QTMMainTabWindow::onTabTitleChangedFromSender(const QString &title) {
  QTMMainTab *widget = qobject_cast<QTMMainTab *>(sender());
  if (widget == nullptr) return;
  tabTitleChanged(widget, title);
}

void QTMMainTabWindow::onTabIconChangedFromSender(const QIcon &icon) {
  QTMMainTab *widget = qobject_cast<QTMMainTab *>(sender());
  if (widget == nullptr || mStackedLayout == nullptr || mTabBar == nullptr) return;
  const int index = mStackedLayout->indexOf(widget);
  if (index != -1) mTabBar->setTabIcon(index, icon);
}

void QTMMainTabWindow::onTabModifiedChangedFromSender(bool modified) {
  QTMMainTab *widget = qobject_cast<QTMMainTab *>(sender());
  if (widget != nullptr && widget == currentTab()) setWindowModified(modified);
}

void QTMMainTabWindow::onCloseButtonClicked() {
  QPushButton *closeBtn = qobject_cast<QPushButton *>(sender());
  const int idx = findCloseButtonTabIndex(mTabBar, closeBtn);
  if (idx != -1) closeTab(idx);
}

void QTMMainTabWindow::onCloseResetTimeout() {
  QTimer *resetTimer = qobject_cast<QTimer *>(sender());
  if (resetTimer == nullptr || mStackedLayout == nullptr) return;
  qulonglong rawTabPtr = resetTimer->property("tmCloseResetTab").toULongLong();
  QTMMainTab *guardedTab = reinterpret_cast<QTMMainTab *>(rawTabPtr);
  if (guardedTab == nullptr) return;
  if (mStackedLayout->indexOf(guardedTab) != -1) {
    guardedTab->setProperty("tmCloseRequestPending", false);
  }
}

void QTMMainTabWindow::onBackButtonProviderDestroyed(QObject *provider) {
  for (int i = mBackButtonProviders.count() - 1; i >= 0; --i) {
    const BackButtonProvider &entry = mBackButtonProviders.at(i);
    if (entry.provider.isNull() || static_cast<QObject *>(entry.provider.data()) == provider) {
      mBackButtonProviders.removeAt(i);
    }
  }
  refreshBackButtonState();
}

void QTMMainTabWindow::onKeyboardVisibilityChanged(bool visible) {
  if (mKeyboardDock == nullptr) return;
  if (mKeyboardDock->isVisible() == visible) return;

  mKeyboardDock->setVisible(visible);
  if (visible) {
    QTMOnscreenKeyboard* keyboard = tmapp()->onscreenKeyboard();
    int h = keyboard ? keyboard->lastHeight() : 0;
    if (h <= 0 && keyboard) {
      h = keyboard->sizeHint().height();
    }
    if (h > 0) {
      int maxH = max(150, height() * 3 / 4);
      if (h > maxH && maxH > 0) h = maxH;
      QList<QDockWidget*> docks;
      docks.append(mKeyboardDock.data());
      QList<int> sizes;
      sizes.append(h);
      resizeDocks(docks, sizes, Qt::Vertical);

      QPointer<QTMMainTabWindow> self(this);
      QTimer::singleShot(0, this, [self, h]() {
        if (self && self->mKeyboardDock && self->mKeyboardDock->isVisible()) {
          int maxH = max(150, self->height() * 3 / 4);
          int targetH = (maxH > 0 && h > maxH) ? maxH : h;
          QList<QDockWidget*> docks;
          docks.append(self->mKeyboardDock.data());
          QList<int> sizes;
          sizes.append(targetH);
          self->resizeDocks(docks, sizes, Qt::Vertical);
        }
      });
    }
  }
}

#endif // QT_VERSION >= 0x060000