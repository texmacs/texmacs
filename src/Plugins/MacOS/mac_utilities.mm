/******************************************************************************
 * MODULE     : mac_utilities.mm
 * DESCRIPTION: Cocoa related utilites (also for TeXmacs/Qt)
 * COPYRIGHT  : (C) 2010  Massimiliano Gubinelli
 *******************************************************************************
 * This software falls under the GNU general public license version 3 or later.
 * It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
 * in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
 ******************************************************************************/

#include "boot.hpp"
#include "url.hpp"
#include "mac_utilities.h"
#include "tm_timer.hpp"
#include "gui.hpp"
#include "analyze.hpp"
#include "hashset.hpp"
#include "iterator.hpp"

#undef FAILED // redefined by CARBON
#define extend CARBON_extends // avoid name collision
#include "Cocoa/mac_cocoa.h"
#include <Carbon/Carbon.h>
#include <crt_externs.h>
#include <dlfcn.h>
#include "HIDRemote.h"
#undef extend

#undef FAILED // restore TeXmacs definition
#ifdef USE_EXCEPTIONS
#define FAILED(msg) { tm_throw (msg); }
#else
#ifdef DEBUG_ASSERT
#define FAILED(msg) { tm_failure (msg); assert (false); }
#else
#define FAILED(msg) { tm_failure (msg); }
#endif
#endif

#ifdef QTTEXMACS
#include <QApplication>
#include <QKeyEvent>
#include <QString>
#include <QMainWindow>
#include "Qt/QTMWidget.hpp"
#include "Qt/qt_gui.hpp"
#include "Qt/qt_utilities.hpp"
#endif

#if __MAC_OS_X_VERSION_MIN_REQUIRED >= 1012
#define NSKeyDown NSEventTypeKeyDown
#define NSKeyUp NSEventTypeKeyUp
#define NSControlKeyMask NSEventModifierFlagControl
#define NSAlternateKeyMask NSEventModifierFlagOption
#define NSCommandKeyMask NSEventModifierFlagCommand
#define NSKeyDownMask NSEventMaskKeyDown
#define NSKeyUpMask NSEventMaskKeyUp
#endif

bool 
mac_alternate_startup () {
#if __MAC_OS_X_VERSION_MIN_REQUIRED >= 1060
  NSUInteger nsmods = [NSEvent modifierFlags];
  return (nsmods &  NSAlternateKeyMask);
#else
  return ((CGEventSourceFlagsState(kCGEventSourceStateCombinedSessionState) 
           & NSDeviceIndependentModifierFlagsMask) == kCGEventFlagMaskAlternate);
#endif
}


#ifdef AQUATEXMACS
void 
mac_fix_paths () {
  NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
  /* add appropriate TEXMACS_PATH to the current environment */
#if 0
  setenv("TEXMACS_PATH",
         [[[[NSBundle mainBundle] resourcePath] 
           stringByAppendingPathComponent:@"share/TeXmacs"] 
          cStringUsingEncoding:NSUTF8StringEncoding],
         1);
#endif
  /* add TeX directory */
  /* FIXME: make this user-defined */
  // FIXME: encoding here is not quite correct!!!
  setenv("PATH",
         [[[NSString stringWithCString:getenv("PATH") encoding:NSASCIIStringEncoding] 
           stringByAppendingString:@":/usr/texbin"]
          cStringUsingEncoding:NSUTF8StringEncoding],
         1); 
  setenv("GUILE_LOAD_PATH","/opt/local/share/guile/1.8",1);
  system("printenv");
  [pool release];  
}
#endif




#ifdef QTTEXMACS
#if 1
//HACK:
// the following code fixes a bug in Qt/Cocoa which do not correctly handle
// Ctrl+Tab key combination. In particular no QKeyDown event is generated for
// Shift+Tab and Ctrl+Tab. For this reason we intercept the event at the Cocoa
// level and just perform manually the translation to equivalent Qt event which
// is then sent directly to the focused widget. 
// It is rather simplistic approach but seems to work.
// Since it is an hack, the filter is  installed  only if we link againts the 
// bugged version of Qt.
// This filter is installed in qt_gui.cpp
// To use the API we need to compile in ObjC 2.0 since blocks are required

NSEvent *
mac_handler_body (NSEvent *event) {
  if (get_user_preference("use experimental keyboard patches") == "on") {
    return event;
  }
  if (([event type] == NSKeyDown) || ([event type] == NSKeyUp)) {
    NSString *nss = [event charactersIgnoringModifiers];
    if ([nss length] > 0) {
      unichar key = [nss characterAtIndex:0];
      if ((key == NSTabCharacter) || (key == NSBackTabCharacter) ) {
        NSUInteger nsmods = [event modifierFlags];
#if QT_VERSION < 0x060000
        Qt::KeyboardModifiers modifs = 0;
#else
        Qt::KeyboardModifiers modifs = Qt::NoModifier;
#endif
        if (key == NSBackTabCharacter) modifs |= Qt::ShiftModifier;
        if (nsmods &  NSControlKeyMask) modifs |= Qt::MetaModifier;
        if (nsmods &  NSAlternateKeyMask) modifs |= Qt::AltModifier;
        if (nsmods &  NSCommandKeyMask) modifs |= Qt::ControlModifier;

#if 0 // DEBUGGING CODE
        QString str;
        if (key == NSBackTabCharacter) str.append("Shift+");
        if (nsmods &  NSControlKeyMask) str.append("Ctrl+");
        if (nsmods &  NSAlternateKeyMask) str.append("Alt+");
        if (nsmods &  NSCommandKeyMask) str.append("Meta+");
        str.append("Tab");
        cout << from_qstring (str) << LF;
#endif
        if (!headless_mode) {
          QKeyEvent *qe = new QKeyEvent(([event type] == NSKeyDown) ? 
                                        QEvent::KeyPress : QEvent::KeyRelease, 
                                        Qt::Key_Tab, modifs);
          QApplication::postEvent(qApp->focusWidget(), qe);
	}
        return nil;
      }
      if (key == 0x0051 || key == 0x0071) {
        NSUInteger nsmods = [event modifierFlags];
#if QT_VERSION < 0x060000
        Qt::KeyboardModifiers modifs = 0;
#else
        Qt::KeyboardModifiers modifs = Qt::NoModifier;
#endif
        if (key == NSBackTabCharacter) modifs |= Qt::ShiftModifier;
        if (nsmods &  NSControlKeyMask) modifs |= Qt::MetaModifier;
        if (nsmods &  NSAlternateKeyMask) modifs |= Qt::AltModifier;
        if (nsmods &  NSCommandKeyMask) modifs |= Qt::ControlModifier;
        if (nsmods & NSCommandKeyMask) {
          if (!headless_mode) {
            QKeyEvent *qe = new QKeyEvent(([event type] == NSKeyDown) ? 
                                          QEvent::KeyPress : QEvent::KeyRelease, 
                                          Qt::Key_Q, modifs);
            QApplication::postEvent(qApp->focusWidget(), qe);
	  }
          return nil;
        }
      }
    }
  }
  return event;
}

// With the experimental keyboard patches, the keys follow the normal path of
// Qt, except the Command+Tab combinations: the windows of AppKit keep their
// key down events (keyboard navigation) and only send the key up events to
// the views, whereas the macOS look and feel binds some of them (A-C-tab is
// Command+Option+Tab).  These events are sent directly to the view with the
// keyboard focus, which handles them like any other key.
static NSEvent *
mac_command_tab_handler (NSEvent *event) {
  if ([event type] == NSKeyDown && [event keyCode] == kVK_Tab &&
      ([event modifierFlags] & NSCommandKeyMask) != 0 &&
      get_user_preference ("use experimental keyboard patches") == "on") {
    NSWindow *window= [event window];
    NSResponder *view= [window firstResponder];
    Protocol *qt_window= NSProtocolFromString (@"QNSWindowProtocol");
    if (window != nil && [view isKindOfClass: [NSView class]] &&
        (qt_window == nil || [[window class] conformsToProtocol: qt_window])) {
      [view keyDown: event];
      return nil;
    }
  }
  return event;
}
  
void 
mac_install_filter () {
  if (get_user_preference("use experimental keyboard patches") == "on") {
#if NS_BLOCKS_AVAILABLE
    NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
    [NSEvent addLocalMonitorForEventsMatchingMask: NSKeyDownMask
                                          handler: ^ (NSEvent *event) {
      return mac_command_tab_handler (event);
    }];
    [pool release];
#endif
    return;
  }
#if NS_BLOCKS_AVAILABLE
  NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
  
  NSEvent * (^mac_handler)(NSEvent * ) = ^ (NSEvent *event) {
    return mac_handler_body(event);
  };
  [NSEvent addLocalMonitorForEventsMatchingMask: NSKeyDownMask | NSKeyUpMask 
                                        handler:mac_handler];
  [pool release];
  
#endif
}

#endif // HACK
#endif // QTTEXMACS

//#ifdef Q_WS_MAC
#if 0

// this code is not used. It was an hack. Maybe sometimes in the future we
// should drop it

void 
cancel_tracking (NSMenu *menu) {
  [menu cancelTracking];
  for (NSMenuItem *item in [menu itemArray]) {
    if ([item submenu]) {
      cancel_tracking([item submenu]);
    }
  }
}


void 
mac_cancel_menu_tracking () {
#ifdef QT_MAC_USE_COCOA
  NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init];
  NSMenu *mainMenu = [  [NSApplication sharedApplication]
                      mainMenu];
  [mainMenu cancelTrackingWithoutAnimation];
  {
    NSString *nss = [NSString stringWithCString:"\x1b" encoding:NSASCIIStringEncoding];
    NSEvent *ke = [NSEvent keyEventWithType: NSKeyDown location:NSMakePoint(0,0) modifierFlags:0 
                                  timestamp:1 windowNumber:0 context:0 characters:nss 
                charactersIgnoringModifiers:nss isARepeat:NO keyCode:0x1b];
    [mainMenu performKeyEquivalent:ke];
  }
  cancel_tracking(mainMenu);
  [pool release];
#else
  CancelMenuTracking(AcquireRootMenu(), true, 0);
#endif
}
#endif

/*********************/
/* remote controller */
/*********************/

@interface TMRemoteDelegate : NSObject <HIDRemoteDelegate> 
{
  // -- HID Remote --
	HIDRemote			*hidRemote;
}
- (void) setupRemote ;
- (void) cleanupRemote ;
- (void) startStopRemote:(bool) _start;
- (NSString *) buttonNameForButtonCode:(HIDRemoteButtonCode)buttonCode;
@end

@implementation TMRemoteDelegate
- (void) setupRemote
{
	if (!hidRemote)
	{
		if ((hidRemote = [[HIDRemote alloc] init]) != nil)
		{
			[hidRemote setDelegate:self];
		}
	}
}

static string 
from_nsstring (NSString *s) {
  const char *cstr = [s cStringUsingEncoding:NSUTF8StringEncoding];
  return utf8_to_cork(string((char*)cstr));
}


- (void) hidRemote:(HIDRemote *)theHidRemote
   eventWithButton:(HIDRemoteButtonCode)buttonCode
         isPressed:(BOOL)isPressed
fromHardwareWithAttributes:(NSMutableDictionary *)attributes
{
  (void) theHidRemote; (void) attributes;
  NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init]; 
  mac_remote_button (from_nsstring([self buttonNameForButtonCode:buttonCode]), isPressed);
  [pool release];
}

- (void) cleanupRemote
{
	if ([hidRemote isStarted])
	{
		[hidRemote stopRemoteControl];
	}
	[hidRemote setDelegate:nil];
	[hidRemote release];
	hidRemote = nil;
}

- (NSString *)buttonNameForButtonCode:(HIDRemoteButtonCode)buttonCode
{
	switch (buttonCode)
	{
		case kHIDRemoteButtonCodeUp:
			return (@"ir-up");
      break;
      
		case kHIDRemoteButtonCodeDown:
			return (@"ir-down");
      break;
      
		case kHIDRemoteButtonCodeLeft:
			return (@"ir-left");
      break;
      
		case kHIDRemoteButtonCodeRight:
			return (@"ir-right");
      break;
      
		case kHIDRemoteButtonCodeCenter:
			return (@"ir-center");
      break;
      
		case kHIDRemoteButtonCodePlay:
			return (@"ir-play");
      break;
      
		case kHIDRemoteButtonCodeMenu:
			return (@"ir-menu");
      break;
      
		case kHIDRemoteButtonCodeUpHold:
			return (@"ir-up-hold");
      break;
      
		case kHIDRemoteButtonCodeDownHold:
			return (@"ir-down-hold");
      break;
      
		case kHIDRemoteButtonCodeLeftHold:
			return (@"ir-left-hold");
      break;
      
		case kHIDRemoteButtonCodeRightHold:
			return (@"ir-right-hold");
      break;
      
		case kHIDRemoteButtonCodeCenterHold:
			return (@"ir-center-hold");
      break;
      
		case kHIDRemoteButtonCodePlayHold:
			return (@"ir-play-hold");
      break;
      
		case kHIDRemoteButtonCodeMenuHold:
			return (@"ir-menu-hold");
      break;
      
    default:
      ;
	}
	
  return ([NSString stringWithFormat:@"ir-button-%x", (int)buttonCode]);
}

- (void) startStopRemote:(bool) _start
{
	// Has the HID Remote already been started?
	if ([hidRemote isStarted] && (!_start))
	{
		// HID Remote already started. Stop it.
		[hidRemote stopRemoteControl];
	}
	else if (_start)
	{
		// HID Remote has not been started yet. Start it.
		HIDRemoteMode remoteMode = kHIDRemoteModeNone;
		NSString *remoteModeName = nil;
		(void) remoteMode;
		(void) remoteModeName;
#ifdef X11TEXMACS
    int mode = 1;
#else
    int mode = 2;
#endif

		switch (mode)
		{
			case 0:
				remoteMode = kHIDRemoteModeShared;
				remoteModeName = @"shared";
        break;
        
			case 1:
				remoteMode = kHIDRemoteModeExclusive;
				remoteModeName = @"exclusive";
        break;
        
			case 2:
				remoteMode = kHIDRemoteModeExclusiveAuto;
				remoteModeName = @"exclusive (auto)";
        break;
		}
#if QT_VERSION < 0x060000   
		// Check whether the installation of Candelair is required to reliably operate in this mode
		if ([HIDRemote isCandelairInstallationRequiredForRemoteMode:remoteMode])
		{
			// Reliable usage of the remote in this mode under this operating system version
			// requires the Candelair driver to be installed. Tell the user about it.
			NSAlert *alert;
			
			if ((alert = [NSAlert alertWithMessageText:NSLocalizedString(@"Candelair driver installation necessary", @"")
			                             defaultButton:NSLocalizedString(@"Download", @"")
                                 alternateButton:NSLocalizedString(@"More information", @"")
                                     otherButton:NSLocalizedString(@"Cancel", @"")
                       informativeTextWithFormat:NSLocalizedString(@"An additional driver needs to be installed before %@ can reliably access the remote under the OS version installed on your computer.", @""), [[NSBundle mainBundle] objectForInfoDictionaryKey:(id)kCFBundleNameKey]]) != nil)
			{
				switch ([alert runModal])
				{
					case NSAlertDefaultReturn:
						[[NSWorkspace sharedWorkspace] openURL:[NSURL URLWithString:@"http://www.candelair.com/download/"]];
            break;
            
					case NSAlertAlternateReturn:
						[[NSWorkspace sharedWorkspace] openURL:[NSURL URLWithString:@"http://www.candelair.com/"]];
            break;
				}
			}
		}	
		else
		{
			// Candelair is either already installed or not required under this OS release => proceed!
			if ([hidRemote startRemoteControl:remoteMode])
			{
				// Start was successful, perform UI changes and log it.
//				[self appendToLog:[NSString stringWithFormat:@"-- Starting HID Remote in %@ mode successful --", remoteModeName]];
//				[startStopButton setTitle:@"Stop"];
//				[modeButton setEnabled:NO];
			}
			else
			{
				// Start failed. Log about it
//				[self appendToLog:[NSString stringWithFormat:@"Starting HID Remote in %@ mode failed", remoteModeName]];
			}
		}
#endif
	}
}

@end


TMRemoteDelegate* remote_delegate = nil;

void 
mac_begin_remote () {
  NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init]; 
  if (!remote_delegate) {
    remote_delegate = [[TMRemoteDelegate alloc] init];
  }
  [remote_delegate setupRemote];
  [remote_delegate startStopRemote:true];
  [pool release];
}

void 
mac_end_remote () {
  NSAutoreleasePool *pool = [[NSAutoreleasePool alloc] init]; 
  [remote_delegate startStopRemote:false];
  [remote_delegate cleanupRemote];
  [pool release];
}

void 
mac_remote_button (string button, bool pressed) {
  if (pressed) external_event (button, texmacs_time ());
}


// scale factor detection
// from http://src.chromium.org/svn/trunk/src/ui/gfx/screen_mac.mm

#if !defined(MAC_OS_X_VERSION_10_7) || \
MAC_OS_X_VERSION_MAX_ALLOWED < MAC_OS_X_VERSION_10_7

@interface NSScreen (LionAPI)
- (CGFloat)backingScaleFactor;
@end

#endif  // 10.7

#if QT_VERSION < 0x060000
double
mac_screen_scale_factor() {
  CGFloat scale;
  NSScreen *screen = [NSScreen mainScreen];
    
  if ([screen respondsToSelector:@selector(backingScaleFactor)])
      scale = [screen backingScaleFactor];
  else
      scale = [screen userSpaceScaleFactor];
  return scale;
}
#endif

// end scale factor detection

/* A bug in OSX Yosemite inserts duplicate entries in the environment. This
 affects child processes: in particular, the PATH is not properly inherited
 unless we remove the duplicates and most plugins fail to start (since they are
 indirectly invoked through tm_* scripts.
 
 This code is adapted from Joe Cheng's https://github.com/jcheng5/envmunge
 */
void
mac_fix_yosemite_bug() {
#if MAC_OS_X_VERSION_MAX_ALLOWED > MAC_OS_X_VERSION_10_9
#if defined (MAC_OS_X_VERSION_10_10)
  hashset<string> entries;
  hashset<string> duplicates;
  
    // Find duplicate entries in the environment
  for (char** entry = *_NSGetEnviron(); *entry; ++entry) {
    array<string> pair = tokenize (string (*entry), "=");
    if (N(pair) < 2) continue;
    string key = pair[0];
    if (entries->contains(key)) duplicates->insert(key);
    else                        entries->insert(key);
  }
    // Remove duplicate entries
  iterator<string> it = iterate (duplicates);
  while (it->busy()) {
    c_string name (it->next());
    const char* val = getenv (name); // remember value (first one on the list?)
    if (val != NULL) {
      unsetenv (name);       // removes all instances of name
      setenv (name, val, 0); // restore name=val
    }
  }
#endif   // defined (MAC_OS_X_VERSION_10_10)
#endif
}


static id background_activity= nil;

void
mac_begin_server () {
#if MAC_OS_X_VERSION_MAX_ALLOWED > MAC_OS_X_VERSION_10_8
#if defined (MAC_OS_X_VERSION_10_9)
  if (background_activity == nil) {
    id background_activity = [[NSProcessInfo processInfo]
                               beginActivityWithOptions: NSActivityBackground
                              reason: @"TeXmacs server running"];
    [background_activity retain];
  }
#endif
#endif
}

void
mac_end_server () {
#if MAC_OS_X_VERSION_MAX_ALLOWED > MAC_OS_X_VERSION_10_8
#if defined (MAC_OS_X_VERSION_10_9)
  if (background_activity) {
    [[NSProcessInfo processInfo] endActivity: background_activity];
    [background_activity release];
  }
#endif
#endif
}



#ifdef QTTEXMACS

/******************************************************************************
* Title bar integration for the tabbed main window (QTMMainTabWindow)
*
* The tab bar is drawn inside the title bar band: the client area is extended
* below a transparent title bar (Qt::ExpandedClientAreaHint and
* Qt::NoTitleBarBackgroundHint since Qt 6.9) and the title text is hidden,
* while the traffic light buttons stay where AppKit puts them.
******************************************************************************/

static NSWindow*
mac_native_window (QWidget* widget) {
  if (widget == nullptr) return nil;
  QWidget* top= widget->window ();
  if (top == nullptr) return nil;
  NSView* view= reinterpret_cast<NSView*> (top->winId ());
  return view == nil ? nil : [view window];
}

void
mac_setup_tab_window_title_bar (QWidget* widget) {
  NSWindow* win= mac_native_window (widget);
  if (win == nil) return;
#if QT_VERSION < QT_VERSION_CHECK(6,9,0)
  // Older Qt versions cannot request this through window flags.  Note that
  // Qt resets the style mask whenever it updates the window flags, so this
  // has to be reapplied (see QTMMainTabWindow::showEvent).
  [win setStyleMask: [win styleMask] | NSWindowStyleMaskFullSizeContentView];
  [win setTitlebarAppearsTransparent: YES];
#endif
  // The window title would otherwise be drawn on top of the tabs
  [win setTitleVisibility: NSWindowTitleHidden];
  if (@available (macOS 11.0, *))
    [win setTitlebarSeparatorStyle: NSTitlebarSeparatorStyleNone];
}

bool
mac_title_bar_metrics (QWidget* widget, int& height, int& buttons_right) {
  // Height of the title bar band covering the content view and right edge
  // of the visible traffic light buttons (in window coordinates)
  height= 0;
  buttons_right= 0;
  NSWindow* win= mac_native_window (widget);
  if (win == nil) return false;
  NSUInteger mask= [win styleMask];
  if ((mask & NSWindowStyleMaskFullScreen) != 0) return true;
  if ((mask & NSWindowStyleMaskFullSizeContentView) == 0) return true;
  NSRect frame = [win frame];
  NSRect layout= [win contentLayoutRect];
  CGFloat h= NSHeight (frame) - NSMaxY (layout);
  if (h > 0) height= (int) ceil (h);
  const NSWindowButton kinds[3]=
    { NSWindowCloseButton, NSWindowMiniaturizeButton, NSWindowZoomButton };
  CGFloat right= 0;
  for (int i=0; i<3; i++) {
    NSButton* b= [win standardWindowButton: kinds[i]];
    if (b == nil || [b isHidden]) continue;
    NSRect r= [b convertRect: [b bounds] toView: nil];
    if (NSMaxX (r) > right) right= NSMaxX (r);
  }
  buttons_right= (int) ceil (right);
  return true;
}

void
mac_title_bar_double_click (QWidget* widget) {
  // Perform the action chosen by the user for double clicks on title bars
  // (System Settings > Desktop & Dock)
  NSWindow* win= mac_native_window (widget);
  if (win == nil) return;
  NSUserDefaults* defaults= [NSUserDefaults standardUserDefaults];
  NSString* action= [defaults stringForKey: @"AppleActionOnDoubleClick"];
  if (action == nil)
    action= [defaults boolForKey: @"AppleMiniaturizeOnDoubleClick"]?
              @"Minimize": @"Maximize";
  if ([action isEqualToString: @"None"]) return;
  if ([action isEqualToString: @"Minimize"]) [win performMiniaturize: nil];
  else [win performZoom: nil];
}

/******************************************************************************
* Placement of tool tips
******************************************************************************/

static CGFloat
mac_arrow_extent () {
  // Height (in points) of the visible part of the arrow cursor below its
  // hot spot; the cursor image itself is padded with transparent pixels
  static CGFloat extent= -1;
  if (extent >= 0) return extent;
  extent= 18; // fallback
  NSCursor* arrow= [NSCursor arrowCursor];
  NSImage* image= [arrow image];
  if (image == nil || [image size].height <= 0) return extent;
  CGImageRef cg= [image CGImageForProposedRect: NULL context: nil hints: nil];
  if (cg == NULL) return extent;
  size_t w= CGImageGetWidth (cg), h= CGImageGetHeight (cg);
  if (w == 0 || h == 0) return extent;
  unsigned char* data= (unsigned char*) calloc (w * h, 4);
  if (data == NULL) return extent;
  CGColorSpaceRef space= CGColorSpaceCreateDeviceRGB ();
  CGContextRef ctx= CGBitmapContextCreate (data, w, h, 8, 4 * w, space,
                                           kCGImageAlphaPremultipliedLast);
  CGColorSpaceRelease (space);
  if (ctx != NULL) {
    CGContextDrawImage (ctx, CGRectMake (0, 0, w, h), cg);
    CGContextRelease (ctx);
    // rows are stored from top to bottom
    long last= -1;
    for (size_t y= 0; y < h; y++)
      for (size_t x= 0; x < w; x++)
        if (data[4 * (y * w + x) + 3] > 12) { last= (long) y; break; }
    if (last >= 0) {
      CGFloat bottom= (last + 1) * [image size].height / h;
      extent= MAX (0, bottom - [arrow hotSpot].y);
    }
  }
  free (data);
  return extent;
}

static CGFloat
mac_cursor_scale () {
  // Pointer size chosen in the accessibility settings
  NSDictionary* access= [[NSUserDefaults standardUserDefaults]
                          persistentDomainForName: @"com.apple.universalaccess"];
  if (access == nil) return 1;
  float s= [access[@"cursorSize"] floatValue];
  return s > 0 ? s : 1;
}

double
mac_tooltip_cursor_height () {
  // Offset by which Qt 6 places tool tips below the pointer: the height of
  // the image of the current cursor (see QTipLabel::placeTip and
  // QCocoaCursor::size)
  NSCursor* cursor= [NSCursor currentSystemCursor];
  if (cursor == nil || [cursor image] == nil) return 0;
  return [[cursor image] size].height * mac_cursor_scale ();
}

double
mac_tooltip_raise () {
  // Recent versions of macOS pad the arrow image (28x40 points for an arrow
  // ending about 18 points below its hot spot), so that Qt places tool tips
  // far below the pointer.  Return by how many points the position given
  // to Qt should be raised for tool tips to appear right below the arrow.
  CGFloat wanted= mac_arrow_extent () * mac_cursor_scale () + 3;
  return MAX (0, mac_tooltip_cursor_height () - wanted);
}

/******************************************************************************
* Characters of the keys in the current keyboard layout
*
* The functions of the Text Input Sources API live in the Carbon framework,
* which TeXmacs does not link: they are looked up at run time (the framework
* is always loaded by AppKit).
******************************************************************************/

typedef TISInputSourceRef (*mac_tis_copy_source) ();
typedef void* (*mac_tis_get_property) (TISInputSourceRef, CFStringRef);
typedef UInt8 (*mac_lm_get_kbd_type) ();

static bool                 mac_tis_loaded= false;
static mac_tis_copy_source  mac_tis_copy_layout= NULL;
static mac_tis_copy_source  mac_tis_copy_ascii_layout= NULL;
static mac_tis_get_property mac_tis_property= NULL;
static mac_lm_get_kbd_type  mac_kbd_type= NULL;
static CFStringRef          mac_tis_layout_data= NULL;

static bool
mac_tis_load () {
  if (!mac_tis_loaded) {
    mac_tis_loaded= true;
    (void) dlopen ("/System/Library/Frameworks/Carbon.framework/Carbon",
                   RTLD_LAZY | RTLD_GLOBAL);
    mac_tis_copy_layout= (mac_tis_copy_source)
      dlsym (RTLD_DEFAULT, "TISCopyCurrentKeyboardLayoutInputSource");
    mac_tis_copy_ascii_layout= (mac_tis_copy_source)
      dlsym (RTLD_DEFAULT, "TISCopyCurrentASCIICapableKeyboardLayoutInputSource");
    mac_tis_property= (mac_tis_get_property)
      dlsym (RTLD_DEFAULT, "TISGetInputSourceProperty");
    mac_kbd_type= (mac_lm_get_kbd_type) dlsym (RTLD_DEFAULT, "LMGetKbdType");
    CFStringRef* key= (CFStringRef*)
      dlsym (RTLD_DEFAULT, "kTISPropertyUnicodeKeyLayoutData");
    if (key != NULL) mac_tis_layout_data= *key;
  }
  return mac_tis_copy_layout != NULL && mac_tis_property != NULL &&
         mac_tis_layout_data != NULL;
}

static CFDataRef
mac_layout_data (TISInputSourceRef src) {
  if (src == NULL) return NULL;
  return (CFDataRef) mac_tis_property (src, mac_tis_layout_data);
}

string
mac_key_character (int keycode, bool shift, bool option, bool command,
                   bool complete_dead_keys) {
  if (keycode < 0 || keycode >= 128 || !mac_tis_load ()) return "";
  TISInputSourceRef src= mac_tis_copy_layout ();
  if (mac_layout_data (src) == NULL && mac_tis_copy_ascii_layout != NULL) {
    if (src != NULL) CFRelease (src);
    src= mac_tis_copy_ascii_layout ();
  }
  CFDataRef data= mac_layout_data (src);
  if (data == NULL) {
    if (src != NULL) CFRelease (src);
    return "";
  }
  const UCKeyboardLayout* layout=
    (const UCKeyboardLayout*) CFDataGetBytePtr (data);
  UInt32 mods= 0;
  if (shift  ) mods |= shiftKey;
  if (option ) mods |= optionKey;
  if (command) mods |= cmdKey;
  UInt32 kbd_type= mac_kbd_type != NULL ? mac_kbd_type () : 0;
  UInt32 dead= 0;
  UniChar buf[8];
  UniCharCount len= 0;
  OSStatus status= UCKeyTranslate (layout, (UInt16) keycode, kUCKeyActionDown,
                                   (mods >> 8) & 0xFF, kbd_type, 0,
                                   &dead, 8, &len, buf);
  if (status == noErr && len == 0 && dead != 0 && complete_dead_keys)
    status= UCKeyTranslate (layout, kVK_Space, kUCKeyActionDown, 0,
                            kbd_type, 0, &dead, 8, &len, buf);
  CFRelease (src);
  if (status != noErr || len == 0) return "";
  QByteArray utf8= QString ((const QChar*) buf, (int) len).toUtf8 ();
  return string (utf8.constData (), utf8.size ());
}

#endif
