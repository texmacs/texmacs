
/******************************************************************************
 * MODULE     : qt_tm_widget.cpp
 * DESCRIPTION: The main TeXmacs input widget and its embedded counterpart.
 * COPYRIGHT  : (C) 2008  Massimiliano Gubinelli
 *******************************************************************************
 * This software falls under the GNU general public license version 3 or later.
 * It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
 * in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
 ******************************************************************************/

#include "QTMToolbar.hpp"
#include <QToolButton>
#include <QDialog>
#include <QComboBox>
#include <QStatusBar>
#include <QDockWidget>
#include <QMainWindow>
#include <QMenuBar>
#include <QLayoutItem>
#include <QPushButton>
#include <QScrollArea>
#include <QScroller>
#include <QScrollBar>
#include "QTMApplication.hpp"

#include "config.h"
#include "analyze.hpp"
#include "scheme.hpp"

#include "qt_tm_widget.hpp"
#include "qt_utilities.hpp"
#include "qt_renderer.hpp"
#include "qt_gui.hpp"
#include "qt_picture.hpp"

#include "qt_dialogues.hpp"
#include "qt_simple_widget.hpp"
#include "qt_window_widget.hpp"
#include "qt_menu.hpp"
#include "QTMWindow.hpp"
#include "QTMStyle.hpp"      // qtstyle()
#include "QTMGuiHelper.hpp"  // needed to connect()
#include "QTMInteractivePrompt.hpp"
#include "QTMInteractiveInputHelper.hpp"

int menu_count = 0;  // zero if no menu is currently being displayed
list<qt_tm_widget_rep*> waiting_widgets;

#if QT_VERSION < 0x060000
static void
replaceActions (QWidget* dest,  QList<QAction*>* src) {
  //NOTE: the parent hierarchy of the actions is not modified while installing
  //      the menu in the GUI (see qt_menu.hpp for this memory management
  //      policy)
  if (src == NULL || dest == NULL)
    FAILED ("replaceActions expects valid objects");
  dest->setUpdatesEnabled (false);
  QList<QAction *> list = dest->actions();
  for (int i = 0; i < list.count(); i++) {
    QAction* a = list[i];
    dest->removeAction (a);
  }
  for (int i = 0; i < src->count(); i++) {
    QAction* a = (*src)[i];
    dest->addAction(a);
  }
  dest->setUpdatesEnabled (true);
}

static void
replaceButtons (QToolBar* dest, QList<QAction*>* src) {
  if (src == NULL || dest == NULL)
    FAILED ("replaceButtons expects valid objects");
  dest->setUpdatesEnabled (false);
  bool visible = dest->isVisible();
  if (visible) dest->hide(); //TRICK: to avoid flicker of the dest widget
  replaceActions (dest, src);
  QList<QObject*> list = dest->children();
  for (int i = 0; i < list.count(); ++i) {
    QToolButton* button = qobject_cast<QToolButton*> (list[i]);
    if (button) {
      button->setPopupMode (QToolButton::InstantPopup);
      if (tm_style_sheet == "")
        button->setStyle (qtmstyle());
    }
  }
  if (visible) dest->show(); //TRICK: see above
  dest->setUpdatesEnabled (true);
}
#endif

void
QTMInteractiveInputHelper::commit (int result) {
  QPointer<QObject> safeSender = sender();
  if (!safeSender) return;

  if (wid && result == QDialog::Accepted) {
    QString  item = "#f";
    QComboBox* cb = safeSender->findChild<QComboBox*> ("input");
    if (cb)  item = cb->currentText();
    static_cast<qt_input_text_widget_rep*>(wid->int_input.rep)->input =
      from_qstring (item);
    static_cast<qt_input_text_widget_rep*>(wid->int_input.rep)->cmd ();
  }

  if (safeSender) safeSender->deleteLater();
}


/******************************************************************************
* qt_tm_widget_rep
******************************************************************************/

qt_tm_widget_rep::qt_tm_widget_rep(int mask, command _quit)
 : qt_window_widget_rep (new QTMWindow (0), "popup", _quit), helper (this),
   prompt (NULL), full_screen (false)
{
  type = texmacs_widget;

  main_widget = concrete (::glue_widget (true, true, 1, 1));
  
  // decode mask
  visibility[0] = (mask & 1)   == 1;   // header
  visibility[1] = (mask & 2)   == 2;   // main
  visibility[2] = (mask & 4)   == 4;   // mode
  visibility[3] = (mask & 8)   == 8;   // focus
  visibility[4] = (mask & 16)  == 16;  // user
  visibility[5] = (mask & 32)  == 32;  // footer
  visibility[6] = (mask & 64)  == 64;  // right side tools
  visibility[7] = (mask & 128) == 128; // left side tools
  visibility[8] = (mask & 256) == 256; // bottom tools
  visibility[9] = (mask & 512) == 512; // extra bottom tools

  // general setup for main window

  QMainWindow* mw= mainwindow ();
#if QT_VERSION >= 0x060000
  QWidget *mw_central = new QWidget (mw);
  QVBoxLayout* central_layout = new QVBoxLayout (mw_central);
  central_layout->setContentsMargins (0, 0, 0, 0);
  central_layout->setSpacing (0);
#endif
  if (tm_style_sheet == "") {
    mw->setStyle (qtmstyle ());
    if (!tmapp()->useNewToolbar())
      mw->menuBar()->setStyle (qtmstyle ());
  }

#if QT_VERSION >= 0x060000
  int retina_scale = 1;
  int retina_icons = 1;
  (void) retina_icons;
#endif

  if (!tmapp()->useNewToolbar()) {
#ifdef Q_OS_MAC
    if (!use_native_menubar) {
      mw->menuBar()->setNativeMenuBar(false);
      if (tm_style_sheet != "") {
        int min_h= (int) floor (28 * retina_scale);
        mw->menuBar()->setMinimumHeight (min_h);
      }
    }
#else
    if (tm_style_sheet != "") {
      int min_h= (int) floor (28 * retina_scale);
      mw->menuBar()->setMinimumHeight (min_h);
    }
#endif
  }

#if QT_VERSION >= 0x060000 && !defined(OS_MACOS)
  tmapp()->icon_manager().setWindowIcon(mw, "TeXmacs");
#endif
 
  // there is a bug in the early implementation of toolbars in Qt 4.6
  // which has been fixed in 4.6.2 (at least)
  // this is why we change dimension of icons
  
#if (defined(Q_OS_MAC)&&(QT_VERSION>=QT_VERSION_CHECK(4,6,0))&&(QT_VERSION<QT_VERSION_CHECK(4,6,2)))
  mw->setIconSize (QSize (22, 30));  
#else
  mw->setIconSize (QSize (17, 17));
#endif
  mw->setFocusPolicy (Qt::NoFocus);
  
  // status bar
#if QT_VERSION < 0x060000
  QStatusBar* bar= new QStatusBar(mw);
  leftLabel= new QLabel (qt_translate ("Welcome to TeXmacs"), mw);
  rightLabel= new QLabel (qt_translate ("Booting"), mw);
  leftLabel->setFrameStyle (QFrame::NoFrame);
  rightLabel->setFrameStyle (QFrame::NoFrame);
  leftLabel->setIndent (8);
  leftLabel->setSizePolicy (QSizePolicy::Ignored, QSizePolicy::Preferred);
  rightLabel->setSizePolicy (QSizePolicy::Minimum, QSizePolicy::Ignored);

#ifdef OS_ANDROID
  QPushButton *keyboardButton = new QPushButton ("", bar);
  QIcon keyboardIcon= tmapp()->icon_manager().getIcon("tm_prefs_keyboard");
  keyboardButton->setIcon (keyboardIcon);
  bar->addWidget (keyboardButton);
  QObject::connect (keyboardButton, &QPushButton::clicked, []() {
    tmapp()->toggleOnScreenKeyboardVisibility();
  });
#endif // OS_ANDROID
  bar->addWidget (leftLabel, 1);
  bar->addPermanentWidget (rightLabel);
  if (tm_style_sheet == "")
    bar->setStyle (qtmstyle ());
  
  // NOTE (mg): the following setMinimumWidth command disable automatic 
  // enlarging of the status bar and consequently of the main window due to 
  // long messages in the left label. I found this strange solution here
  // http://www.archivum.info/qt-interest@trolltech.com/2007-05/01453/Re:-QStatusBar-size.html
  // The solution if due to Martin Petricek. He adds:
  //    The docs says: If minimumSize() is set, the minimum size hint will be ignored.
  //    Probably the minimum size hint was size of the lengthy message and
  //    internal layout was enlarging the satusbar and the main window
  //    Maybe the notice about QLayout that is at minimumSizeHint should be
  //    also at minimumSize, didn't notice it first time and spend lot of time
  //    trying to figure this out :)
  
  bar->setMinimumWidth (2);
#ifdef Q_OS_LINUX
  int min_h= (int) floor (28 * retina_scale);
  bar->setMinimumHeight (min_h);
#else // Q_OS_LINUX
#if (QT_VERSION >= 0x050000)
  if (tm_style_sheet != "") {
    int min_h= (int) floor (28 * retina_scale);
#ifdef OS_ANDROID
    min_h *= 1.5;
#endif // OS_ANDROID
    bar->setMinimumHeight (min_h);
  }
#else // QT_VERSION >= 0x050000
  double status_scale=
    (((double) retina_icons) > retina_scale? 1.5: retina_scale);
  if (status_scale > 1.0) {
    int std_h= (os_mingw ()? 28: 20);
    int min_h= (int) floor (std_h * status_scale);
    bar->setMinimumHeight (min_h);
  }
#endif // QT_VERSION >= 0x050000 
#endif // Q_OS_LINUX

  mw->setStatusBar (bar);
#endif // QT_VERSION < 0x060000
 
#if QT_VERSION >= 0x060000
  if (tmapp()->useNewToolbar() && !use_native_menubar) {
    menuToolBar   = new QTMToolbar ("menuToolBar", QSize (), mw);
    menuToolBar->setObjectName ("menuToolBar");
  }

  mainToolBar   = new QTMToolbar ("mainToolBar", QSize (), mw);
  mainToolBar->setObjectName ("mainToolBar");
  modeToolBar   = new QTMToolbar ("modeToolBar", QSize (), mw);
  modeToolBar->setObjectName ("modeToolBar");
  focusToolBar  = new QTMToolbar ("focusToolBar", QSize (), mw);
  focusToolBar->setObjectName ("focusToolBar");
  userToolBar   = new QTMToolbar ("userToolBar", QSize(), mw);
  userToolBar->setObjectName ("userToolBar");
#else
  mainToolBar   = new QToolBar ("main toolbar", mw);
  modeToolBar   = new QToolBar ("mode toolbar", mw);
  focusToolBar  = new QToolBar ("focus toolbar", mw);
  userToolBar   = new QToolBar ("user toolbar", mw);
#endif // QT_VERSION >= 0x060000

  bottomTools   = new QDockWidget ("bottom tools", mw);
  extraTools    = new QDockWidget ("extra tools", mw);
  sideTools     = new QDockWidget ("side tools", mw);
  leftTools     = new QDockWidget ("left tools", mw);

#if QT_VERSION >= 0x050000
  {
    // scrollable side tools
    QScrollArea *sa = new QScrollArea(mw);
	  sa->setObjectName ("SideToolScrollArea");
	  sa->setWidgetResizable (true);
	  sa->setVerticalScrollBarPolicy (Qt::ScrollBarAlwaysOff);
	  sa->setHorizontalScrollBarPolicy (Qt::ScrollBarAlwaysOff);
	  sa->setFrameStyle (QFrame::NoFrame);
	  sa->show ();
    sideTools->setWidget (sa);
  }
#endif

    // HACK: Wrap the dock in a "fake" window widget (last parameter = true) to
    // have clicks report the right position.
  static int cnt=0;
  string dock_name = "dock:" * as_string(cnt++);
  dock_window_widget = tm_new<qt_window_widget_rep> (sideTools, dock_name,
                                                     command(), true);
  
  if (tm_style_sheet == "") {
    if (!tmapp()->useNewToolbar()) {
      mainToolBar->setStyle (qtmstyle ());
      modeToolBar->setStyle (qtmstyle ());
      focusToolBar->setStyle (qtmstyle ());
      userToolBar->setStyle (qtmstyle ());
    }
    sideTools->setStyle (qtmstyle ());
    leftTools->setStyle (qtmstyle ());
    bottomTools->setStyle (qtmstyle ());
    extraTools->setStyle (qtmstyle ());
  }

#if QT_VERSION < 0x060000
  {
    // set proper sizes for icons
    QImage *pxm = xpm_image ("tm_new.xpm");
    QSize sz = (pxm ? pxm->size() : QSize (24, 24));
    tweak_iconbar_size (sz);
    mainToolBar->setIconSize (sz);
    pxm = xpm_image ("tm_section.xpm");
    sz = (pxm ? pxm->size() : QSize (20, 20));
    tweak_iconbar_size (sz);
    modeToolBar->setIconSize (sz);
    pxm = xpm_image ("tm_add.xpm");
    sz = (pxm ? pxm->size() : QSize (16, 16));
    tweak_iconbar_size (sz);
    focusToolBar->setIconSize (sz);
  }

  // Why we need fixed height:
  // The height of the toolbar is actually determined by the font height.
  // And the font height is not fixed. If the height of the toolbar is not
  // fixed, the stretching of it will make the document area floating and
  // triggers the re-rendering of the full document.
  //
  // NOTICE: setFixedHeight must be after setIconSize
  // TODO: the size of the toolbar should be calculated dynamically
#if (QT_VERSION >= 0x050000)
#if defined (Q_OS_MAC) || defined (Q_OS_WIN)
  int toolbarHeight= 30 * retina_icons;
  mainToolBar->setFixedHeight (toolbarHeight + 8 * retina_icons);
  modeToolBar->setFixedHeight (toolbarHeight + 4 * retina_icons);
  focusToolBar->setFixedHeight (toolbarHeight);
#else // defined (Q_OS_MAC) || defined (Q_OS_WIN)
  int toolbarHeight= 30;
  mainToolBar->setFixedHeight (toolbarHeight + 8);
  modeToolBar->setFixedHeight (toolbarHeight + 4);
  focusToolBar->setFixedHeight (toolbarHeight);
#endif // defined (Q_OS_MAC) || defined (Q_OS_WIN)
#else // QT_VERSION >= 0x050000
#ifdef Q_OS_MAC
  if (retina_icons > 1) {
    int toolbarHeight= 30;
    mainToolBar->setFixedHeight (toolbarHeight + 8);
    modeToolBar->setFixedHeight (toolbarHeight + 4);
    focusToolBar->setFixedHeight (toolbarHeight);
  }
#else // Q_OS_MAC
  int toolbarHeight= 30 * retina_icons;
  mainToolBar->setFixedHeight (toolbarHeight + 8);
  modeToolBar->setFixedHeight (toolbarHeight + 4);
  focusToolBar->setFixedHeight (toolbarHeight);  
#endif // Q_OS_MAC
#endif // (QT_VERSION >= 0x050000)
  if (tm_style_sheet != "") {
    double scale= retina_scale;
#if (QT_VERSION < 0x050000 && defined (Q_OS_MAC))
    scale= max (scale, 0.6 * ((double) retina_icons));
#endif // (QT_VERSION < 0x050000 && defined (Q_OS_MAC))
    int h1= (int) floor (38 * scale + 0.5);
    int h2= (int) floor (34 * scale + 0.5);
    int h3= (int) floor (30 * scale + 0.5);
    mainToolBar->setFixedHeight (h1);
    modeToolBar->setFixedHeight (h2);
    focusToolBar->setFixedHeight (h3);
  }
  
  QWidget *cw= new QWidget(mw);
  cw->setObjectName("centralWidget");  // this is important for styling toolbars.
  
    // The main layout
  
  QVBoxLayout *bl = new QVBoxLayout (cw);
  bl->setContentsMargins (0, 1, 0, 0);
  bl->setSpacing (0);
  cw->setLayout (bl);
  QWidget* q = main_widget->as_qwidget(mw); // force creation of QWidget
  q->setParent (qwid); // q->layout()->removeWidget(q) will reset the parent to this
  bl->addWidget (q);
  
  mw->setCentralWidget (cw);
#endif // QT_VERSION < 0x060000

  mainToolBar->setObjectName ("mainToolBar");
  modeToolBar->setObjectName ("modeToolBar");
  focusToolBar->setObjectName ("focusToolBar");
  userToolBar->setObjectName ("userToolBar");
  bottomTools->setObjectName ("bottomTools");
  extraTools->setObjectName ("extraTools");
  sideTools->setObjectName ("sideTools");
  leftTools->setObjectName ("leftTools");

#if QT_VERSION >= 0x060000
  if (menuToolBar) {
    menuToolBar->setObjectName ("menuToolBar");
    menuToolBar->setFixedHeight (32);
    central_layout->addWidget (menuToolBar);
  }

  central_layout->addWidget (mainToolBar);
  central_layout->addWidget (modeToolBar);
  central_layout->addWidget (focusToolBar);
  central_layout->addWidget (userToolBar);



  mainWidget = new QWidget(mw);
  mainLayout = new QVBoxLayout(mainWidget);
  mainLayout->setContentsMargins(0, 0, 0, 0);
  mainLayout->setSpacing(0);
  mainWidget->setLayout(mainLayout);
  central_layout->addWidget(mainWidget);


  QWidget* q = main_widget->as_qwidget(mainWidget); // force creation of QWidget  
  mainLayout->addWidget (q);

#else // QT_VERSION >= 0x060000

  mw->addToolBar (mainToolBar);
  mw->addToolBarBreak ();
  mw->addToolBar (modeToolBar);
  mw->addToolBarBreak ();
  mw->addToolBar (focusToolBar);
  mw->addToolBarBreak ();
  mw->addToolBar (userToolBar);
  mw->addToolBarBreak ();
#endif

  sideTools->setAllowedAreas (Qt::AllDockWidgetAreas);
  sideTools->setFeatures (QDockWidget::DockWidgetMovable |
                         QDockWidget::DockWidgetFloatable);
  sideTools->setFloating (false);
  sideTools->setTitleBarWidget (new QWidget()); // Disables title bar
  mw->addDockWidget (Qt::RightDockWidgetArea, sideTools);

  leftTools->setAllowedAreas (Qt::AllDockWidgetAreas);
  leftTools->setFeatures (QDockWidget::DockWidgetMovable |
                         QDockWidget::DockWidgetFloatable);
  leftTools->setFloating (false);
  leftTools->setTitleBarWidget (new QWidget()); // Disables title bar
  mw->addDockWidget (Qt::LeftDockWidgetArea, leftTools);

  bottomTools->setAllowedAreas (Qt::BottomDockWidgetArea);
  bottomTools->setFeatures (QDockWidget::NoDockWidgetFeatures);
  bottomTools->setFloating (false);
  bottomTools->setTitleBarWidget (new QWidget()); // Disables title bar
  //bottomTools->setMinimumHeight (10);             // Avoids warning
  bottomTools->setContentsMargins (0, 0, 0, 0);
  mw->addDockWidget (Qt::BottomDockWidgetArea, bottomTools);

  extraTools->setAllowedAreas (Qt::BottomDockWidgetArea);
  extraTools->setFeatures (QDockWidget::NoDockWidgetFeatures);
  extraTools->setFloating (false);
  extraTools->setTitleBarWidget (new QWidget()); // Disables title bar
  //extraTools->setMinimumHeight (10);             // Avoids warning
  extraTools->setContentsMargins (3, 6, 3, -2);  // Hacks hacks hacks... :(
  mw->addDockWidget (Qt::BottomDockWidgetArea, extraTools);

    // FIXME? add DockWidgetClosable and connect the close signal
    // to the scheme code
    //  QObject::connect(sideDock, SIGNAL(closeEvent()), 
    //                   someHelper, SLOT(call_scheme_hide_side_tools()));  

  
  // handles visibility
  // at this point all the toolbars are empty so we avoid showing them
  // same for the menu bar if we are not on the Mac (where we do not have
  // other options)
  
  mainToolBar->setVisible (false);
  modeToolBar->setVisible (false);
  focusToolBar->setVisible (false);
  userToolBar->setVisible (false);
  sideTools->setVisible (false);
  leftTools->setVisible (false);
  bottomTools->setVisible (false);
  extraTools->setVisible (false);
#if QT_VERSION < 0x060000
  mainwindow()->statusBar()->setVisible (true);
#if !defined(Q_OS_MAC)
  if (!tmapp()->useNewToolbar())
    mainwindow()->menuBar()->setVisible (false);
#endif
#endif
  QPalette pal;
  QColor bgcol= to_qcolor (tm_background);
  pal.setColor (QPalette::Mid, bgcol);
  mainwindow()->setPalette(pal);

#if QT_VERSION >= 0x060000
  statusBar = new QWidget(mw);
  statusBar->setObjectName("statusBar");
  statusBar->setAttribute(Qt::WA_StyledBackground, true);
  QHBoxLayout *statusBarLayout = new QHBoxLayout(statusBar);
  statusBarLayout->setContentsMargins(0, 0, 0, 0);
  statusBarLayout->setSpacing(0);
  leftLabel = new QLabel(qt_translate("Welcome to TeXmacs"), statusBar);
  rightLabel = new QLabel(qt_translate("Booting"), statusBar);
  leftLabel->setMinimumWidth (0);
  rightLabel->setMinimumWidth (0);
  leftLabel->setSizePolicy (QSizePolicy::Ignored, QSizePolicy::Preferred);
  rightLabel->setSizePolicy (QSizePolicy::Minimum, QSizePolicy::Ignored);
  rightLabel->setAlignment (Qt::AlignRight | Qt::AlignVCenter);

  QPushButton *keyboardButton = new QPushButton ("", statusBar);
  keyboardButton->setObjectName("keyboardToggleButton");
  keyboardButton->setSizePolicy (QSizePolicy::Fixed, QSizePolicy::Expanding);
  tmapp()->icon_manager().setPushButtonIcon (keyboardButton, "tm_prefs_keyboard");
  QObject::connect (keyboardButton, &QPushButton::clicked,
                    tmapp(), &QTMApplication::toggleOnScreenKeyboardVisibility);

  statusBarLayout->addWidget (keyboardButton);
  statusBarLayout->addWidget(leftLabel, 1);
  statusBarLayout->addWidget(rightLabel);

  central_layout->addWidget(statusBar);
  

  mw->setCentralWidget (mw_central);

  mw->statusBar()->setVisible (false);
#endif
}

qt_tm_widget_rep::~qt_tm_widget_rep () {
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_tm_widget_rep::~qt_tm_widget_rep of widget "
                  << type_as_string() << LF;
  
    // clear any residual waiting menu installation
  waiting_widgets = remove(waiting_widgets, this);
}

void
qt_tm_widget_rep::tweak_iconbar_size (QSize& sz) {
#ifdef Q_OS_LINUX
  if (sz.height () >= 24) {
    sz.setWidth (sz.width () + 2);
    sz.setHeight (sz.height () + 8);
  }
  else if (sz.height () >= 20) {
    sz.setWidth (sz.width () + 1);
    sz.setHeight (sz.height () + 4);
  }
  else if (sz.height () >= 16) {
    sz.setHeight (sz.height () + 4);
  }
#else
  if (sz.height () >= 24) {
    sz.setWidth (sz.width () + 2);
    sz.setHeight (sz.height () + 6);
  }
  else if (sz.height () >= 20) {
    sz.setHeight (sz.height () + 2);
  }
  else if (sz.height () >= 16) {
    sz.setHeight (sz.height () + 2);
  }
#endif
  //sz.setHeight ((int) floor (sz.height () * retina_scale + 0.5));
}


/*! Return ourselves as a window widget.
 \param name A unique identifier for the window (e.g. "TeXmacs:3")
 */
widget
qt_tm_widget_rep::plain_window_widget (string name, command _quit, int b) {
  (void) b;
  (void) _quit; // The widget already has a command. Don't overwrite. 
  orig_name = name;
  return this;
}

void
qt_tm_widget_rep::update_visibility () {
#define XOR(exp1,exp2) (((!exp1) && (exp2)) || ((exp1) && (!exp2)))

  auto has_toolbar_actions = [] (QWidget* tb) {
    if (!tb) return false;
#if QT_VERSION >= 0x060000
    // QTMToolbar always contains the two navigation buttons.
    // Additional tool buttons correspond to actual toolbar actions.
    return tb->findChildren<QToolButton*> ().count() > 2;
#else
    return !tb->actions ().isEmpty ();
#endif
  };

  bool old_mainVisibility = mainToolBar ? mainToolBar->isVisible() : false;
  bool old_modeVisibility = modeToolBar ? modeToolBar->isVisible() : false;
  bool old_focusVisibility = focusToolBar ? focusToolBar->isVisible() : false;
  bool old_userVisibility = userToolBar ? userToolBar->isVisible() : false;
  bool old_sideVisibility = sideTools ? sideTools->isVisible() : false;
  bool old_leftVisibility = leftTools ? leftTools->isVisible() : false;
  bool old_bottomVisibility = bottomTools ? bottomTools->isVisible() : false;
  bool old_extraVisibility = extraTools ? extraTools->isVisible() : false;
#if QT_VERSION < 0x060000
  bool old_statusVisibility = (mainwindow() && mainwindow()->statusBar()) ? mainwindow()->statusBar()->isVisible() : false;
#else
  bool old_statusVisibility = statusBar ? statusBar->isVisible() : false;
#endif

  bool new_mainVisibility = visibility[1] && visibility[0] && has_toolbar_actions(mainToolBar);
  bool new_modeVisibility = visibility[2] && visibility[0] && has_toolbar_actions(modeToolBar);
  bool new_focusVisibility = visibility[3] && visibility[0] && has_toolbar_actions(focusToolBar);
  bool new_userVisibility = visibility[4] && visibility[0] && has_toolbar_actions(userToolBar);
  bool new_statusVisibility = visibility[5];
  bool new_sideVisibility = visibility[6];
  bool new_leftVisibility = visibility[7];
  bool new_bottomVisibility = visibility[8];
  bool new_extraVisibility = visibility[9];
  
  if (mainToolBar && XOR(old_mainVisibility,  new_mainVisibility) )
    mainToolBar->setVisible (new_mainVisibility);
  if (modeToolBar && XOR(old_modeVisibility,  new_modeVisibility) )
    modeToolBar->setVisible (new_modeVisibility);
  if (focusToolBar && XOR(old_focusVisibility,  new_focusVisibility) )
    focusToolBar->setVisible (new_focusVisibility);
  if (userToolBar && XOR(old_userVisibility,  new_userVisibility) )
    userToolBar->setVisible (new_userVisibility);
  if (sideTools && XOR(old_sideVisibility,  new_sideVisibility) )
    sideTools->setVisible (new_sideVisibility);
  if (leftTools && XOR(old_leftVisibility,  new_leftVisibility) )
    leftTools->setVisible (new_leftVisibility);
  if (bottomTools && XOR(old_bottomVisibility,  new_bottomVisibility) )
    bottomTools->setVisible (new_bottomVisibility);
  if (extraTools && XOR(old_extraVisibility,  new_extraVisibility) )
    extraTools->setVisible (new_extraVisibility);
  if (XOR(old_statusVisibility,  new_statusVisibility)) {
#if QT_VERSION < 0x060000
    if (mainwindow() && mainwindow()->statusBar())
      mainwindow()->statusBar()->setVisible (new_statusVisibility);
#else
    if (statusBar)
      statusBar->setVisible (new_statusVisibility);
#endif
  }
#if !defined(Q_OS_MAC) || QT_VERSION >= 0x060000
  if (!tmapp()->useNewToolbar() && mainwindow()
      && !use_native_menubar && mainwindow()->menuBar()) {
    bool old_menuVisibility = mainwindow()->menuBar()->isVisible();
    bool new_menuVisibility = visibility[0];
    if ( XOR(old_menuVisibility,  new_menuVisibility) )
      mainwindow()->menuBar()->setVisible (new_menuVisibility);
  }
#endif

#undef XOR

  if (tm_style_sheet == "" && use_mini_bars && leftLabel && rightLabel) {
    QFont f = leftLabel->font();
    int fs = as_int (get_preference ("gui:mini-fontsize", QTM_MINI_FONTSIZE));
    f.setPointSize (qt_zoom (fs > 0 ? fs : QTM_MINI_FONTSIZE));
    leftLabel->setFont(f);
    rightLabel->setFont(f);
  }
}

widget
qt_tm_widget_rep::read(slot s, blackbox index) {
  widget ret;
  
  switch (s) {
    case SLOT_CANVAS:
      check_type_void (index, s);
      ret = abstract (main_widget);
      break;
      
    default:
      return qt_window_widget_rep::read(s, index);
  }
  
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_tm_widget_rep::read " << slot_name (s)
                  << "\t\tfor widget\t" << type_as_string() << LF;
  
  return ret;
}

void
qt_tm_widget_rep::send (slot s, blackbox val) {
  switch (s) {
    case SLOT_INVALIDATE:
    case SLOT_INVALIDATE_ALL:
    case SLOT_EXTENTS:
    case SLOT_SCROLL_POSITION:
    case SLOT_ZOOM_FACTOR:
    case SLOT_MOUSE_GRAB:
      if (!is_nil (main_widget))
        main_widget->send(s, val);
      return;
    case SLOT_KEYBOARD_FOCUS:
    {
      check_type<bool> (val, s);
      bool focus = open_box<bool> (val);
#if QT_VERSION >= 0x060000
      // A document in a background tab must not steal the keyboard focus
      // from the visible tab (all tabs share the same top level window)
      if (focus && canvas() && QTMMainTabWindow::isInBackgroundTab (canvas()))
        break;
#endif
      if (focus && canvas() && !canvas()->hasFocus())
        canvas()->setFocus (Qt::OtherFocusReason);
    }
      break;
    case SLOT_HEADER_VISIBILITY:
    {
      check_type<bool>(val, s);
      visibility[0] = open_box<bool> (val);
      update_visibility();
    }
      break;
    case SLOT_MAIN_ICONS_VISIBILITY:
    {
      check_type<bool>(val, s);
      visibility[1] = open_box<bool> (val);
      update_visibility();
    }
      break;
    case SLOT_MODE_ICONS_VISIBILITY:
    {
      check_type<bool>(val, s);
      visibility[2] = open_box<bool> (val);
      update_visibility();
    }
      break;
    case SLOT_FOCUS_ICONS_VISIBILITY:
    {
      check_type<bool>(val, s);
      visibility[3] = open_box<bool> (val);
      update_visibility();
    }
      break;
    case SLOT_USER_ICONS_VISIBILITY:
    {
      check_type<bool>(val, s);
      visibility[4] = open_box<bool> (val);
      update_visibility();
    }
      break;

    case SLOT_FOOTER_VISIBILITY:
    {
      check_type<bool>(val, s);
      visibility[5] = open_box<bool> (val);
      update_visibility();
    }
      break;
    case SLOT_SIDE_TOOLS_VISIBILITY:
    {
      check_type<bool>(val, s);
      visibility[6] = open_box<bool> (val);
      update_visibility();
    }
      break;
    case SLOT_LEFT_TOOLS_VISIBILITY:
    {
      check_type<bool>(val, s);
      visibility[7] = open_box<bool> (val);
      update_visibility();
    }
      break;
    case SLOT_BOTTOM_TOOLS_VISIBILITY:
    {
      check_type<bool>(val, s);
      visibility[8] = open_box<bool> (val);
      update_visibility();
    }
      break;
    case SLOT_EXTRA_TOOLS_VISIBILITY:
    {
      check_type<bool>(val, s);
      visibility[9] = open_box<bool> (val);
      update_visibility();
    }
      break;

    case SLOT_LEFT_FOOTER:
    {
      check_type<string>(val, s);
      string msg = open_box<string> (val);
      if (leftLabel) {
        leftLabel->setText (to_qstring (msg));
        leftLabel->update ();
      }
    }
      break;
    case SLOT_RIGHT_FOOTER:
    {
      check_type<string>(val, s);
      string msg= open_box<string> (val);
      if (rightLabel) {
        rightLabel->setText (to_qstring (msg));
        rightLabel->update ();
      }
    }
      break;
    case SLOT_SCROLLBARS_VISIBILITY:
        // ignore this: qt handles scrollbars independently
        //                send_int (THIS, "scrollbars", val);
      break;
    case SLOT_INTERACTIVE_MODE:
    {
      check_type<bool>(val, s);

      if (open_box<bool> (val) == true) {
        if (!is_nil (int_prompt) && !is_nil (int_input)) {
          if (prompt) {
            prompt->hide();
            prompt->deleteLater();
            prompt = nullptr;
          }
#if QT_VERSION >= 0x060000
          prompt = new QTMInteractivePrompt (int_prompt, int_input, statusBar);
          if (statusBar && statusBar->layout()) {
            if (leftLabel) leftLabel->hide();
            if (rightLabel) rightLabel->hide();
            if (QHBoxLayout* l = qobject_cast<QHBoxLayout*> (statusBar->layout()))
              l->addWidget (prompt, 1);
            else
              statusBar->layout()->addWidget (prompt);
          }
#else
          prompt = new QTMInteractivePrompt (int_prompt, int_input, mainwindow());
          if (mainwindow() && mainwindow()->statusBar()) {
              if (leftLabel) mainwindow()->statusBar()->removeWidget (leftLabel);
              if (rightLabel) mainwindow()->statusBar()->removeWidget (rightLabel);
              if (prompt) mainwindow()->statusBar()->addWidget (prompt, 1);
          }
#endif
          if (prompt) prompt->start();
        }
      } else {
        if (prompt) prompt->end();
#if QT_VERSION >= 0x060000
        if (statusBar && statusBar->layout() && prompt) {
          statusBar->layout()->removeWidget (prompt);
          prompt->hide();
        }
#else
        if (mainwindow() && mainwindow()->statusBar()) {
            if (prompt) mainwindow()->statusBar()->removeWidget (prompt);
            if (leftLabel) mainwindow()->statusBar()->addWidget (leftLabel, 1);
            if (rightLabel) mainwindow()->statusBar()->addPermanentWidget (rightLabel);
        }
#endif
        if (leftLabel) leftLabel->show();
        if (rightLabel) rightLabel->show();
        if (prompt) prompt->deleteLater();
        prompt = NULL;
#if (QT_VERSION >= 0x060000)
	if (canvas() && !canvas()->hasFocus())
	  canvas()->setFocus (Qt::OtherFocusReason);
#endif
      }
    }
      break;
    case SLOT_FILE:
    {
      check_type<string>(val, s);
      string file = open_box<string> (val);
      if (DEBUG_QT_WIDGETS) debug_widgets << "\tFile: " << file << LF;
#if (QT_VERSION >= 0x040400)
      if (mainwindow()) mainwindow()->setWindowFilePath (utf8_to_qstring (file));
#endif
    }
      break;
    case SLOT_POSITION:
    {
      check_type<coord2>(val, s);
      if (get_user_preference("disable texmacs window positioning") == "on") {
        break;
      }
      coord2 p= open_box<coord2> (val);
      // When the window is displayed as a tab, its geometry is managed
      // by the layout of the tab window
      if (mainwindow() && mainwindow()->isWindow())
        mainwindow()->move (to_qpoint (p));
    }
      break;
    case SLOT_SIZE:
    {
      check_type<coord2>(val, s);
      coord2 p= open_box<coord2> (val);
      if (mainwindow() && mainwindow()->isWindow())
        mainwindow()->resize (to_qsize (p));
    }
      break;
    case SLOT_DESTROY:
    {
      ASSERT (is_nil (val), "type mismatch");
      if (!is_nil (quit))
        quit ();
      the_gui->need_update ();
    }
      break;
    case SLOT_FULL_SCREEN:
    {
      check_type<bool> (val, s);
      set_full_screen(open_box<bool> (val));
    }
      break;
    default:
      qt_window_widget_rep::send (s, val);
      return;
  }
  
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_tm_widget_rep: sent " << slot_name (s) 
                  << "\t\tto widget\t"      << type_as_string() << LF;
}

blackbox
qt_tm_widget_rep::query (slot s, int type_id) {
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_tm_widget_rep: queried " << slot_name(s)
                  << "\t\tto widget\t" << type_as_string() << LF;
  
  switch (s) {
    case SLOT_SCROLL_POSITION:
    case SLOT_EXTENTS:
    case SLOT_VISIBLE_PART:
    case SLOT_ZOOM_FACTOR:
      return main_widget->query(s, type_id);

    case SLOT_HEADER_VISIBILITY:
      check_type_id<bool> (type_id, s);
      return close_box<bool> (visibility[0]);
      
    case SLOT_MAIN_ICONS_VISIBILITY:
      check_type_id<bool> (type_id, s);
      return close_box<bool> (visibility[1]);
    
    case SLOT_MODE_ICONS_VISIBILITY:
      check_type_id<bool> (type_id, s);
      return close_box<bool> (visibility[2]);

    case SLOT_FOCUS_ICONS_VISIBILITY:
      check_type_id<bool> (type_id, s);
      return close_box<bool> (visibility[3]);      

    case SLOT_USER_ICONS_VISIBILITY:
      check_type_id<bool> (type_id, s);
      return close_box<bool> (visibility[4]);
      
    case SLOT_FOOTER_VISIBILITY:
      check_type_id<bool> (type_id, s);
      return close_box<bool> (visibility[5]);

    case SLOT_SIDE_TOOLS_VISIBILITY:
      check_type_id<bool> (type_id, s);
      return close_box<bool> (visibility[6]);

    case SLOT_LEFT_TOOLS_VISIBILITY:
      check_type_id<bool> (type_id, s);
      return close_box<bool> (visibility[7]);

    case SLOT_BOTTOM_TOOLS_VISIBILITY:
      check_type_id<bool> (type_id, s);
      return close_box<bool> (visibility[8]);
      
    case SLOT_EXTRA_TOOLS_VISIBILITY:
      check_type_id<bool> (type_id, s);
      return close_box<bool> (visibility[9]);
      
    case SLOT_INTERACTIVE_INPUT:
    {
      check_type_id<string> (type_id, s);
      qt_input_text_widget_rep* w = 
        static_cast<qt_input_text_widget_rep*> (int_input.rep);
      if (w && w->ok)
        return close_box<string> (scm_quote (w->input));
      else
        return close_box<string> ("#f");
    }

    case SLOT_POSITION:
    {
      check_type_id<coord2> (type_id, s);
      // For a tab, return the position of the tab window
      if (mainwindow())
        return close_box<coord2> (from_qpoint (mainwindow()->window()->frameGeometry().topLeft()));
      return close_box<coord2> (coord2(0,0));
    }
      
    case SLOT_SIZE:
    {
      check_type_id<coord2> (type_id, s);
      if (mainwindow()) return close_box<coord2> (from_qsize (mainwindow()->size()));
      return close_box<coord2> (coord2(0,0));
    }

    case SLOT_INTERACTIVE_MODE:
      check_type_id<bool> (type_id, s);
      return close_box<bool> (prompt && prompt->isActive());

    default:
      return qt_window_widget_rep::query (s, type_id);
  }
}

void
qt_tm_widget_rep::install_main_menu () {
#if QT_VERSION >= 0x060000
  if (!tmapp()->useNewToolbar() || use_native_menubar) {
#endif

    if (main_menu_widget == waiting_main_menu_widget) return;
    main_menu_widget = waiting_main_menu_widget;
    if (is_nil (main_menu_widget)) return;
    QList<QAction*>* src = main_menu_widget->get_qactionlist();
    if (!src || !mainwindow() || !mainwindow()->menuBar()) return;
    QMenuBar* dest = mainwindow()->menuBar();
    dest->clear();
    for (int i = 0; i < src->count(); i++) {
      QAction* a = (*src)[i];
      if (a->menu()) {
        //TRICK: Mac native QMenuBar accepts only menus which are already populated
        // this will cause a problem for us, since menus are lazy and populated only after triggering
        // this is the reason we add a dummy action before inserting the menu
        if (a->menu()->actions().isEmpty())
          a->menu()->addAction("native menubar trick");
        dest->addAction(a->menu()->menuAction());
  #if DISABLE_QTMTOOLBAR
        QObject::connect (a->menu(),         SIGNAL (aboutToShow()),
                          the_gui->gui_helper, SLOT (aboutToShowMainMenu()),
                          Qt::UniqueConnection);
        QObject::connect (a->menu(),         SIGNAL (aboutToHide()),
                          the_gui->gui_helper, SLOT (aboutToHideMainMenu()),
                          Qt::UniqueConnection);
  #else
        QObject::connect (a->menu(), &QMenu::aboutToShow,
                          the_gui->gui_helper, &QTMGuiHelper::aboutToShowMainMenu,
                          Qt::UniqueConnection);
        QObject::connect (a->menu(), &QMenu::aboutToHide,
                          the_gui->gui_helper, &QTMGuiHelper::aboutToHideMainMenu,
                          Qt::UniqueConnection);
  #endif
      }
    }

#if QT_VERSION >= 0x060000
  } else {

    if (main_menu_widget == waiting_main_menu_widget) return;
    main_menu_widget = waiting_main_menu_widget;
    if (is_nil (main_menu_widget)) return;
    QList<QAction*>* src = main_menu_widget->get_qactionlist();
    if (!src || !menuToolBar) return;
    QTMToolbar* dest = menuToolBar;

    if (tm_style_sheet == "")
      dest->setStyle (qtmstyle ());

    dest->clear();
    for (int i = 0; i < src->count(); i++) {
      QAction* a = (*src)[i];
      if (a->menu()) {
        dest->addAction(a->menu()->menuAction());
        QObject::connect (a->menu(), &QMenu::aboutToShow,
                          the_gui->gui_helper, &QTMGuiHelper::aboutToShowMainMenu,
                          Qt::UniqueConnection);
        QObject::connect (a->menu(), &QMenu::aboutToHide,
                          the_gui->gui_helper, &QTMGuiHelper::aboutToHideMainMenu,
                          Qt::UniqueConnection);
      }
    }
    dest->addRightSpacer();
    
  }
#endif
}


void
qt_tm_widget_rep::write (slot s, blackbox index, widget w) {
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_tm_widget_rep::write " << slot_name (s) << LF;
  
  switch (s) {
        // Widget w is usually a qt_simple_widget_rep, with a QTMWidget as
        // underlying widget. We must discard the current main_widget and
        // display the new. But while switching buffers the widget w is a
        // glue_widget, so we may not just use canvas() everywhere.
    case SLOT_SCROLLABLE:
    {
      check_type_void (index, s);
      if (is_nil (w)) return;

#if QT_VERSION >= 0x060000
      if (!mainWidget || !mainLayout)
        return;
#else
      if (!mainwindow() || !centralwidget() || !centralwidget()->layout())
        return;
#endif
      
      QWidget* q = is_nil (main_widget) ? nullptr : main_widget->qwid.data();
      if (q) q->hide();
#if QT_VERSION < 0x060000
      QLayout* l = centralwidget()->layout();
#else
      QLayout* l = mainLayout;
#endif
      if (l && q) l->removeWidget(q);
      if (q) q->deleteLater();

      q = concrete(w)->as_qwidget(mainwindow());   // force creation of the new QWidget
      if (l && q) l->addWidget(q);
      /* " When you use a layout, you do not need to pass a parent when
       constructing the child widgets. The layout will automatically reparent
       the widgets (using QWidget::setParent()) so that they are children of 
       the widget on which the layout is installed " */
      main_widget = concrete (w);
        // canvas() now returns the new QTMWidget (or 0)
      
      if (scrollarea() && scrollarea()->surface())   // Fix size to draw margins around.
        scrollarea()->surface()->setSizePolicy (QSizePolicy::Fixed,
                                                QSizePolicy::Fixed);
      send_keyboard_focus (abstract (main_widget));
    }
      break;
      
    case SLOT_MAIN_MENU:
      check_type_void (index, s);
    {
      waiting_main_menu_widget = concrete (w);
      if (menu_count <= 0)
        install_main_menu();
      else if (!contains (waiting_widgets, this))
          // menu interaction ongoing, postpone new menu installation until done
        waiting_widgets << this;
    }
      break;
      
    case SLOT_MAIN_ICONS:
      check_type_void (index, s);
    {
      main_icons_widget = concrete (w);
      QList<QAction*>* list = main_icons_widget->get_qactionlist();
      if (list && mainToolBar) {
#if QT_VERSION >= 0x060000
        mainToolBar->replaceButtons (list);
#else
        replaceButtons (mainToolBar, list);
#endif
        update_visibility();
      }
    }
      break;
      
    case SLOT_MODE_ICONS:
      check_type_void (index, s);
    {
      mode_icons_widget = concrete (w);
      QList<QAction*>* list = mode_icons_widget->get_qactionlist();
      if (list && modeToolBar) {
#if QT_VERSION >= 0x060000
        modeToolBar->replaceButtons (list);
#else
        replaceButtons (modeToolBar, list);
#endif
        update_visibility();
      }
    }
      break;
      
    case SLOT_FOCUS_ICONS:
      check_type_void (index, s);
    {
      bool can_update = true;
#if (QT_VERSION >= 0x050000)
      // BUG:
      // there is a problem with updateActions  which apparently
      // reset a running input method in Qt5.
      //
      // This is (probably) also relate to
      // bug #47338 [CJK] input disappears immediately
      // see http://lists.gnu.org/archive/html/texmacs-dev/2017-09/msg00000.html
      
      // HACK: we just disable the focus bar updating while preediting.
      // This seems enough since the other toolbars are not usually updated
      // while performing an input method keyboard sequence
      if (canvas()) can_update = !canvas()->isPreediting();
#endif
      if (can_update) {
        focus_icons_widget = concrete (w);
        QList<QAction*>* list = focus_icons_widget->get_qactionlist();
        if (list && focusToolBar) {
#if QT_VERSION >= 0x060000
          focusToolBar->replaceButtons (list);
#else
          replaceButtons (focusToolBar, list);
#endif
          update_visibility();
        }
      }
    }
      break;
      
    case SLOT_USER_ICONS:
      check_type_void (index, s);
    {   
      user_icons_widget = concrete (w);
      QList<QAction*>* list = user_icons_widget->get_qactionlist();
      if (list && userToolBar) {
#if QT_VERSION >= 0x060000
        userToolBar->replaceButtons (list);
#else
        replaceButtons (userToolBar, list);
#endif
        update_visibility();
      }
    }
      break;
      
    case SLOT_SIDE_TOOLS:
      check_type_void (index, s);
    {
#if QT_VERSION >= 0x050000
      side_tools_widget = concrete (w);
      QWidget* new_qwidget = side_tools_widget->as_qwidget(mainwindow());
      if (sideTools) {
          QScrollArea *scrollArea = dynamic_cast<QScrollArea*>(sideTools->widget());
          if (scrollArea) {
              QWidget* old_qwidget = scrollArea->widget();
              if (old_qwidget) old_qwidget->deleteLater();
              scrollArea->setWidget (new_qwidget);
          }
      }
      update_visibility();
#if (QT_VERSION >= 0x050000)
      if (extraTools && mainwindow()) {
          QList<QDockWidget*> l1;
          l1.append ((QDockWidget*) extraTools);
          QList<int> l2;
          l2.append (1);
          mainwindow()->resizeDocks (l1, l2, Qt::Horizontal);
      }
#endif
      if (new_qwidget) new_qwidget->show();
#endif
    }
      break;

    case SLOT_LEFT_TOOLS:
      check_type_void (index, s);
    {
      left_tools_widget = concrete (w);
      QWidget* new_qwidget = left_tools_widget->as_qwidget(mainwindow());
      if (leftTools) {
        QWidget* old_qwidget = leftTools->widget();
        if (old_qwidget) old_qwidget->deleteLater();
        leftTools->setWidget (new_qwidget);
      }
      update_visibility();
#if (QT_VERSION >= 0x050000)
      if (extraTools && mainwindow()) {
        QList<QDockWidget*> l1;
        l1.append ((QDockWidget*) extraTools);
        QList<int> l2;
        l2.append (1);
        mainwindow()->resizeDocks (l1, l2, Qt::Horizontal);
      }
#endif
      if (new_qwidget) new_qwidget->show();
    }
      break;

    case SLOT_BOTTOM_TOOLS:
      check_type_void (index, s);
    {
      bottom_tools_widget = concrete (w);
#ifdef OS_ANDROID
      QScrollArea* new_qwidget = new QScrollArea();
      QWidget* new_qwidget_content = bottom_tools_widget->as_qwidget(new_qwidget);
      new_qwidget->setWidgetResizable (true);
      new_qwidget->setWidget (new_qwidget_content);
      new_qwidget->setFrameStyle (QFrame::NoFrame);

      new_qwidget->setAttribute(Qt::WA_AcceptTouchEvents);
      new_qwidget->setAttribute(Qt::WA_TouchPadAcceptSingleTouchEvents);
      QScroller::grabGesture(new_qwidget, QScroller::TouchGesture);
#else
      QWidget* new_qwidget = bottom_tools_widget->as_qwidget(mainwindow());
#endif

      if (bottomTools) {
          QWidget* old_qwidget = bottomTools->widget();
          if (old_qwidget) old_qwidget->deleteLater();
          bottomTools->setWidget (new_qwidget);
      }
      update_visibility();
#if (QT_VERSION >= 0x050000)
      if (bottomTools && mainwindow()) {
          QList<QDockWidget*> l1;
          l1.append ((QDockWidget*) bottomTools);
          QList<int> l2;
          l2.append (1);
          mainwindow()->resizeDocks (l1, l2, Qt::Vertical);
      }
#endif
      if (new_qwidget) new_qwidget->show();
    }
      break;
      
    case SLOT_EXTRA_TOOLS:
      check_type_void (index, s);
    {
      extra_tools_widget = concrete (w);
      QWidget* new_qwidget = extra_tools_widget->as_qwidget(mainwindow());
      if (extraTools) {
          QWidget* old_qwidget = extraTools->widget();
          if (old_qwidget) old_qwidget->deleteLater();
          extraTools->setWidget (new_qwidget);
      }
      update_visibility();
#if (QT_VERSION >= 0x050000)
      if (extraTools && mainwindow()) {
          QList<QDockWidget*> l1;
          l1.append ((QDockWidget*) extraTools);
          QList<int> l2;
          l2.append (1);
          mainwindow()->resizeDocks (l1, l2, Qt::Vertical);
      }
#endif
      if (new_qwidget) new_qwidget->show();
    }
      break;
      
    case SLOT_INTERACTIVE_PROMPT:
      check_type_void (index, s);
      int_prompt= concrete (w);
      break;
      
    case SLOT_INTERACTIVE_INPUT:
      check_type_void (index, s);
      int_input= concrete (w);
      break;

    default:
      qt_window_widget_rep::write (s, index, w);
  }
}

void set_standard_style_sheet (QWidget* w);

void
qt_tm_widget_rep::set_full_screen(bool flag) {
  full_screen = flag;
  if (!mainwindow()) return;
  QWidget *win = mainwindow()->window();  
  if (win) {
    if (flag ) {
      QPalette pal;
      pal.setColor(QPalette::Mid, QColor (0, 0, 0));
      mainwindow()->setPalette(pal);
      mainwindow()->setStyleSheet ("* { background: #000000; }");
       win->setWindowState(win->windowState() | Qt::WindowFullScreen);
    }
    else {
      QPalette pal;
      QColor bgcol= to_qcolor (tm_background);
      pal.setColor (QPalette::Mid, bgcol);
      mainwindow()->setPalette(pal);
      set_standard_style_sheet (mainwindow());
      bool cache = visibility[0];
      visibility[0] = false;
      update_visibility();
//      win->showNormal();
      win->setWindowState(win->windowState() & ~Qt::WindowFullScreen);

      visibility[0] = cache;
      update_visibility();
    }
  }
  
  if (scrollarea()) {
      scrollarea()->setHorizontalScrollBarPolicy(flag ? Qt::ScrollBarAlwaysOff : Qt::ScrollBarAsNeeded);
      scrollarea()->setVerticalScrollBarPolicy(flag ? Qt::ScrollBarAlwaysOff : Qt::ScrollBarAsNeeded);
  }
}


/******************************************************************************
 * qt_tm_embedded_widget_rep
 ******************************************************************************/

qt_tm_embedded_widget_rep::qt_tm_embedded_widget_rep (command _quit) 
 : qt_widget_rep (embedded_tm_widget), quit (_quit) {
  main_widget = ::glue_widget (true, true, 1, 1);
}

void
qt_tm_embedded_widget_rep::send (slot s, blackbox val) {

  switch (s) {
    case SLOT_INVALIDATE:
    case SLOT_INVALIDATE_ALL:
    case SLOT_EXTENTS:
    case SLOT_SCROLL_POSITION:
    case SLOT_ZOOM_FACTOR:
    case SLOT_MOUSE_GRAB:
      if (!is_nil (main_widget))
        main_widget->send(s, val);
      return;

       /// FIXME: decide what to do with these for embedded widgets
    case SLOT_HEADER_VISIBILITY:
    case SLOT_MAIN_ICONS_VISIBILITY:    
    case SLOT_MODE_ICONS_VISIBILITY:
    case SLOT_FOCUS_ICONS_VISIBILITY:
    case SLOT_USER_ICONS_VISIBILITY:
    case SLOT_FOOTER_VISIBILITY:
    case SLOT_SIDE_TOOLS_VISIBILITY:
    case SLOT_LEFT_TOOLS_VISIBILITY:
    case SLOT_BOTTOM_TOOLS_VISIBILITY:
    case SLOT_EXTRA_TOOLS_VISIBILITY:
    case SLOT_LEFT_FOOTER:
    case SLOT_RIGHT_FOOTER:
    case SLOT_SCROLLBARS_VISIBILITY:
    case SLOT_INTERACTIVE_MODE:
    case SLOT_FILE:
      break;
 
    case SLOT_DESTROY:
    {
      ASSERT (is_nil (val), "type mismatch");
      if (!is_nil (quit))
        quit ();
      the_gui->need_update ();
    }
      break;
      
    default:
      qt_widget_rep::send (s, val);
      return;
  }
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_tm_embedded_widget_rep: sent " << slot_name (s) 
                  << "\t\tto widget\t" << type_as_string() << LF;  
}

blackbox
qt_tm_embedded_widget_rep::query (slot s, int type_id) {
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_tm_embedded_widget_rep::query " << slot_name (s) << LF;
  
  switch (s) {
    case SLOT_IDENTIFIER:
    {
      if (qwid) {
        widget_rep* wid = qt_window_widget_rep::widget_from_qwidget(qwid);
        if (wid) return wid->query (s, type_id);
      }
      return close_box<int>(0);
    }

    case SLOT_SCROLL_POSITION:
    case SLOT_EXTENTS:
    case SLOT_VISIBLE_PART:
    case SLOT_ZOOM_FACTOR:
    case SLOT_POSITION:
    case SLOT_SIZE:
      if (!is_nil (main_widget))
        return main_widget->query (s, type_id);
      else
        return qt_widget_rep::query (s, type_id);
        /// FIXME: decide what to do with these for embedded widgets
    case SLOT_HEADER_VISIBILITY:
    case SLOT_MAIN_ICONS_VISIBILITY:
    case SLOT_MODE_ICONS_VISIBILITY:
    case SLOT_FOCUS_ICONS_VISIBILITY:
    case SLOT_USER_ICONS_VISIBILITY:
    case SLOT_FOOTER_VISIBILITY:
    case SLOT_SIDE_TOOLS_VISIBILITY:
    case SLOT_LEFT_TOOLS_VISIBILITY:
    case SLOT_BOTTOM_TOOLS_VISIBILITY:
    case SLOT_EXTRA_TOOLS_VISIBILITY:
      check_type_id<bool> (type_id, s);
      return close_box<bool> (false);

    default:
      return qt_widget_rep::query (s, type_id);
  }
}

widget
qt_tm_embedded_widget_rep::read (slot s, blackbox index) {
  widget ret;
  
  switch (s) {
    case SLOT_CANVAS:
      check_type_void (index, s);
      ret = main_widget;
      break;
    default:
      return qt_widget_rep::read(s, index);
  }
  
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_tm_widget_rep::read " << slot_name (s) 
                  << "\t\tfor widget\t" << type_as_string() << LF;
  
  return ret;
}

void
qt_tm_embedded_widget_rep::write (slot s, blackbox index, widget w) {
  if (DEBUG_QT_WIDGETS)
    debug_widgets << "qt_tm_embedded_widget_rep::write " << slot_name (s) << LF;

  switch (s) {
      // Widget w is a qt_simple_widget_rep, with a QTMWidget as underlying
      // widget. We must discard the current QTMWidget and display the new.
      // see qt_tm_widget_rep::write()
    case SLOT_SCROLLABLE:
    {
      check_type_void (index, s);
      main_widget = w;
    }
      break;
        /// FIXME: decide what to do with these for embedded widgets
    case SLOT_MAIN_MENU:
    case SLOT_MAIN_ICONS:
    case SLOT_MODE_ICONS:
    case SLOT_FOCUS_ICONS:
    case SLOT_USER_ICONS:
    case SLOT_SIDE_TOOLS:
    case SLOT_LEFT_TOOLS:
    case SLOT_BOTTOM_TOOLS:
    case SLOT_EXTRA_TOOLS:
    case SLOT_INTERACTIVE_INPUT:
    case SLOT_INTERACTIVE_PROMPT:
    default:
      qt_widget_rep::write (s, index, w);
  }
}

QWidget*
qt_tm_embedded_widget_rep::as_qwidget(QWidget* parent_widget) {
  qwid = new QWidget(parent_widget);
  QVBoxLayout* l = new QVBoxLayout();
  l->setContentsMargins (0,0,0,0);
  qwid->setLayout (l);
  l->addWidget (concrete(main_widget)->as_qwidget(qwid));
  return qwid;
}

QLayoutItem*
qt_tm_embedded_widget_rep::as_qlayoutitem (QWidget* parent_widget) {
  return new QWidgetItem(as_qwidget(parent_widget));
}
