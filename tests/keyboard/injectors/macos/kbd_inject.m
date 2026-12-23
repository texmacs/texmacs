/******************************************************************************
* MODULE     : kbd_inject.m
* DESCRIPTION: macOS key injector for the keyboard shortcut test
*              (tests/keyboard/kbd_test.py)
* COPYRIGHT  : (C) 2026  TeXmacs developers
*******************************************************************************
* This dynamic library is loaded into TeXmacs with DYLD_INSERT_LIBRARIES (the
* test program builds it with clang).  It does not need the Accessibility
* permission: it synthesizes *native* NSEvents inside the TeXmacs process and
* posts them to the application event queue, so that they follow exactly the
* path of real keystrokes (NSApplication -> menus key equivalents -> NSWindow
* -> QNSView -> input method -> Qt -> QTMWidget -> QTMKeyboardEvent).
*
* The characters of the events are computed from the current keyboard layout
* with UCKeyTranslate, like the window server does for real keystrokes.
* Characters which need a dead key are typed as "dead key, space"; since the
* text input system does not compose synthesized events, the injector
* completes the composition itself (see "Dead keys" below).
*
* Menu items started by keys (native menus) are not run, see "Native menus".
*
* Protocol (files in $TMKBD_DIR, see scheme/kbd-test.scm):
*   ready                         created when the injector is listening
*   request.txt + request.go      lines "stroke<TAB>MODS<TAB>KEY",
*                                 "reset" or "populate-menus"
*   response.txt + response.go    one line per request line
*   menu-actions.txt              menu items which keys would have run
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#import <Cocoa/Cocoa.h>
#import <Carbon/Carbon.h>
#import <objc/runtime.h>

static NSString *gDir = nil;
static NSTimer  *gTimer = nil;
static TISInputSourceRef gSource = NULL;

/******************************************************************************
* Dead keys
*******************************************************************************
* For real keystrokes, the text input system composes "dead key, key": the
* dead key creates marked text and the next key replaces it with the composed
* text (insertText:"^" for "dead circumflex, space").  The text input system
* does not keep the dead key state for synthesized events: it commits the
* marked text and then inserts the characters of the next event ("ˆ^").
* We therefore complete the composition ourselves, exactly where the text
* input system does it: when the input context handles the next key event.
******************************************************************************/

// composed texts of the key events which terminate dead keys, indexed by
// the timestamps of these events (several strokes may be posted at once)
static NSMutableDictionary<NSNumber*,NSString*> *gComposeQueue= nil;
static BOOL (*gOrigHandleEvent) (id, SEL, NSEvent*) = NULL;

static BOOL
tmkbd_handle_event (id self, SEL sel, NSEvent *ev) {
  // events store their timestamps in nanoseconds: compare approximately
  NSNumber *stamp= nil;
  if ([ev type] == NSEventTypeKeyDown)
    for (NSNumber *t in gComposeQueue)
      if (fabs ([t doubleValue] - [ev timestamp]) < 1e-7) stamp= t;
  NSString *text= stamp ? gComposeQueue[stamp] : nil;
  if (text) {
    [gComposeQueue removeObjectForKey: stamp];
    id client= [(NSTextInputContext*) self client];
    if (client && [client respondsToSelector: @selector (hasMarkedText)] &&
        [client hasMarkedText]) {
      [client insertText: text
        replacementRange: NSMakeRange (NSNotFound, 0)];
      return YES;
    }
  }
  return gOrigHandleEvent (self, sel, ev);
}

static void
tmkbd_install_compose_hook (void) {
  Method m= class_getInstanceMethod ([NSTextInputContext class],
                                     @selector (handleEvent:));
  if (!m) return;
  gOrigHandleEvent= (BOOL (*) (id, SEL, NSEvent*)) method_getImplementation (m);
  method_setImplementation (m, (IMP) tmkbd_handle_event);
}

static NSString *
tmkbd_path (NSString *name) {
  return [gDir stringByAppendingPathComponent: name];
}

/******************************************************************************
* Keyboard layout
******************************************************************************/

static const UCKeyboardLayout *
tmkbd_layout (void) {
  if (gSource) CFRelease (gSource);
  gSource= TISCopyCurrentKeyboardLayoutInputSource ();
  CFDataRef data= gSource ?
    TISGetInputSourceProperty (gSource, kTISPropertyUnicodeKeyLayoutData) : NULL;
  if (!data) {
    if (gSource) CFRelease (gSource);
    gSource= TISCopyCurrentASCIICapableKeyboardLayoutInputSource ();
    data= gSource ?
      TISGetInputSourceProperty (gSource, kTISPropertyUnicodeKeyLayoutData) : NULL;
  }
  return data ? (const UCKeyboardLayout*) CFDataGetBytePtr (data) : NULL;
}

static NSString *
tmkbd_layout_name (void) {
  if (!gSource) tmkbd_layout ();
  if (!gSource) return @"?";
  NSString *s= (__bridge NSString*)
    TISGetInputSourceProperty (gSource, kTISPropertyInputSourceID);
  return s ? s : @"?";
}

static UInt32
tmkbd_carbon_mods (NSEventModifierFlags flags) {
  UInt32 m= 0;
  if (flags & NSEventModifierFlagShift)    m |= shiftKey;
  if (flags & NSEventModifierFlagControl)  m |= controlKey;
  if (flags & NSEventModifierFlagOption)   m |= optionKey;
  if (flags & NSEventModifierFlagCommand)  m |= cmdKey;
  if (flags & NSEventModifierFlagCapsLock) m |= alphaLock;
  return (m >> 8) & 0xFF;
}

static NSString *
tmkbd_translate (const UCKeyboardLayout *layout, UInt16 kc,
                 NSEventModifierFlags flags, UInt32 *dead, OptionBits opts) {
  if (!layout) return @"";
  UniChar buf[16];
  UniCharCount len= 0;
  OSStatus st= UCKeyTranslate (layout, kc, kUCKeyActionDown,
                               tmkbd_carbon_mods (flags), LMGetKbdType (),
                               opts, dead, 16, &len, buf);
  if (st != noErr) return @"";
  return [NSString stringWithCharacters: buf length: len];
}

static BOOL
tmkbd_searchable_keycode (UInt16 kc) {
  // keys of the main block which produce characters (no keypad, no
  // modifiers, no function or editing keys)
  if (kc == kVK_Return || kc == kVK_Tab || kc == kVK_Space ||
      kc == kVK_Delete || kc == kVK_Escape || kc == kVK_ANSI_KeypadEnter)
    return NO;
  if (kc >= 54 && kc <= 64) return NO;     // modifiers, F17
  if (kc >= 65 && kc <= 92) return NO;     // keypad and some function keys
  if (kc >= 96) return NO;                 // function and editing keys
  return YES;
}

typedef struct {
  BOOL found;
  BOOL dead;           // the character is obtained with "dead key, space"
  UInt16 kc;
  NSEventModifierFlags flags;
} tmkbd_loc;

static tmkbd_loc
tmkbd_find_char (NSString *c) {
  const UCKeyboardLayout *layout= tmkbd_layout ();
  NSEventModifierFlags mods[4]= {
    0, NSEventModifierFlagShift, NSEventModifierFlagOption,
    NSEventModifierFlagShift | NSEventModifierFlagOption };
  // like a user: prefer the key with the fewest modifiers, the character
  // being produced either directly or as "dead key, space"
  for (int m=0; m<4; m++) {
    for (UInt16 kc=0; kc<128; kc++) {
      if (!tmkbd_searchable_keycode (kc)) continue;
      UInt32 dead= 0;
      NSString *s= tmkbd_translate (layout, kc, mods[m], &dead, 0);
      if ([s isEqualToString: c]) return (tmkbd_loc) { YES, NO, kc, mods[m] };
    }
    for (UInt16 kc=0; kc<128; kc++) {
      if (!tmkbd_searchable_keycode (kc)) continue;
      UInt32 dead= 0;
      NSString *s= tmkbd_translate (layout, kc, mods[m], &dead, 0);
      if ([s length] == 0 && dead != 0) {
        NSString *t= tmkbd_translate (layout, kVK_Space, 0, &dead, 0);
        if ([t isEqualToString: c]) return (tmkbd_loc) { YES, YES, kc, mods[m] };
      }
    }
  }
  return (tmkbd_loc) { NO, NO, 0, 0 };
}

/******************************************************************************
* Named keys
******************************************************************************/

typedef struct {
  const char *name;
  UInt16 kc;
  unichar ch;                  // NSEvent characters (0: use the layout)
  NSEventModifierFlags extra;  // flags that real events carry
} tmkbd_named;

static const tmkbd_named tmkbd_named_keys[]= {
  { "space",     kVK_Space,         0,      0 },
  { "tab",       kVK_Tab,           '\t',   0 },
  { "return",    kVK_Return,        '\r',   0 },
  { "enter",     kVK_ANSI_KeypadEnter, 0x03, NSEventModifierFlagNumericPad },
  { "escape",    kVK_Escape,        0x1b,   0 },
  { "backspace", kVK_Delete,        0x7f,   0 },
  { "delete",    kVK_ForwardDelete, NSDeleteFunctionKey,   NSEventModifierFlagFunction },
  { "insert",    kVK_Help,          NSHelpFunctionKey,     NSEventModifierFlagFunction },
  { "home",      kVK_Home,          NSHomeFunctionKey,     NSEventModifierFlagFunction },
  { "end",       kVK_End,           NSEndFunctionKey,      NSEventModifierFlagFunction },
  { "pageup",    kVK_PageUp,        NSPageUpFunctionKey,   NSEventModifierFlagFunction },
  { "pagedown",  kVK_PageDown,      NSPageDownFunctionKey, NSEventModifierFlagFunction },
  { "left",  kVK_LeftArrow,  NSLeftArrowFunctionKey,
    NSEventModifierFlagFunction | NSEventModifierFlagNumericPad },
  { "right", kVK_RightArrow, NSRightArrowFunctionKey,
    NSEventModifierFlagFunction | NSEventModifierFlagNumericPad },
  { "down",  kVK_DownArrow,  NSDownArrowFunctionKey,
    NSEventModifierFlagFunction | NSEventModifierFlagNumericPad },
  { "up",    kVK_UpArrow,    NSUpArrowFunctionKey,
    NSEventModifierFlagFunction | NSEventModifierFlagNumericPad },
  { "F1",  kVK_F1,  NSF1FunctionKey,  NSEventModifierFlagFunction },
  { "F2",  kVK_F2,  NSF2FunctionKey,  NSEventModifierFlagFunction },
  { "F3",  kVK_F3,  NSF3FunctionKey,  NSEventModifierFlagFunction },
  { "F4",  kVK_F4,  NSF4FunctionKey,  NSEventModifierFlagFunction },
  { "F5",  kVK_F5,  NSF5FunctionKey,  NSEventModifierFlagFunction },
  { "F6",  kVK_F6,  NSF6FunctionKey,  NSEventModifierFlagFunction },
  { "F7",  kVK_F7,  NSF7FunctionKey,  NSEventModifierFlagFunction },
  { "F8",  kVK_F8,  NSF8FunctionKey,  NSEventModifierFlagFunction },
  { "F9",  kVK_F9,  NSF9FunctionKey,  NSEventModifierFlagFunction },
  { "F10", kVK_F10, NSF10FunctionKey, NSEventModifierFlagFunction },
  { "F11", kVK_F11, NSF11FunctionKey, NSEventModifierFlagFunction },
  { "F12", kVK_F12, NSF12FunctionKey, NSEventModifierFlagFunction },
  { "F13", kVK_F13, NSF13FunctionKey, NSEventModifierFlagFunction },
  { "F14", kVK_F14, NSF14FunctionKey, NSEventModifierFlagFunction },
  { "F15", kVK_F15, NSF15FunctionKey, NSEventModifierFlagFunction },
  { "F16", kVK_F16, NSF16FunctionKey, NSEventModifierFlagFunction },
  { "F17", kVK_F17, NSF17FunctionKey, NSEventModifierFlagFunction },
  { "F18", kVK_F18, NSF18FunctionKey, NSEventModifierFlagFunction },
  { "F19", kVK_F19, NSF19FunctionKey, NSEventModifierFlagFunction },
  { "F20", kVK_F20, NSF20FunctionKey, NSEventModifierFlagFunction },
  { NULL, 0, 0, 0 }
};

static const tmkbd_named *
tmkbd_find_named (NSString *name) {
  for (int i=0; tmkbd_named_keys[i].name; i++)
    if ([name isEqualToString: @(tmkbd_named_keys[i].name)])
      return &tmkbd_named_keys[i];
  return NULL;
}

/******************************************************************************
* Posting events
******************************************************************************/

static NSWindow *
tmkbd_target_window (void) {
  NSWindow *w= [NSApp keyWindow];
  if (w) return w;
  for (NSWindow *v in [NSApp orderedWindows])
    if ([v isVisible] && [v canBecomeKeyWindow] &&
        [NSStringFromClass ([[v contentView] class]) containsString: @"QNSView"])
      return v;
  return [NSApp mainWindow];
}

static NSString *
tmkbd_activate (void) {
  NSWindow *w= tmkbd_target_window ();
  if (![NSApp isActive]) {
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
    [NSApp activateIgnoringOtherApps: YES];
#pragma clang diagnostic pop
  }
  if (w && ![w isKeyWindow]) [w makeKeyAndOrderFront: nil];
  return [NSString stringWithFormat: @"active=%d key=%d",
          (int) [NSApp isActive], (int) (w != nil && [w isKeyWindow])];
}

static NSTimeInterval gLastStamp= 0;

static NSTimeInterval
tmkbd_post (NSEventType type, UInt16 kc, NSEventModifierFlags flags,
            NSString *chars, NSString *chars_im) {
  NSWindow *w= tmkbd_target_window ();
  // distinct timestamps identify the events (see tmkbd_handle_event)
  NSTimeInterval stamp= [[NSProcessInfo processInfo] systemUptime];
  if (stamp < gLastStamp + 2e-6) stamp= gLastStamp + 2e-6;
  gLastStamp= stamp;
  NSEvent *ev=
    [NSEvent keyEventWithType: type
                     location: NSZeroPoint
                modifierFlags: flags
                    timestamp: stamp
                 windowNumber: w ? [w windowNumber] : 0
                      context: nil
                   characters: chars
  charactersIgnoringModifiers: chars_im
                    isARepeat: NO
                      keyCode: kc];
  if (ev) [NSApp postEvent: ev atStart: NO];
  return stamp;
}

static const struct { NSEventModifierFlags flag; UInt16 kc; } tmkbd_mod_keys[]= {
  { NSEventModifierFlagControl, kVK_Control },
  { NSEventModifierFlagOption,  kVK_Option },
  { NSEventModifierFlagShift,   kVK_Shift },
  { NSEventModifierFlagCommand, kVK_Command },
};

static void
tmkbd_post_modifiers (NSEventModifierFlags flags, BOOL press) {
  NSEventModifierFlags cur= press ? 0 : flags;
  for (int i=0; i<4; i++) {
    int j= press ? i : 3 - i;
    if (!(flags & tmkbd_mod_keys[j].flag)) continue;
    if (press) cur |= tmkbd_mod_keys[j].flag;
    else cur &= ~tmkbd_mod_keys[j].flag;
    tmkbd_post (NSEventTypeFlagsChanged, tmkbd_mod_keys[j].kc, cur, @"", @"");
  }
}

static NSString *
tmkbd_flags_desc (NSEventModifierFlags f) {
  NSMutableString *s= [NSMutableString string];
  if (f & NSEventModifierFlagControl) [s appendString: @"ctrl+"];
  if (f & NSEventModifierFlagOption)  [s appendString: @"opt+"];
  if (f & NSEventModifierFlagShift)   [s appendString: @"shift+"];
  if (f & NSEventModifierFlagCommand) [s appendString: @"cmd+"];
  return s;
}

static NSString *
tmkbd_printable (NSString *s) {
  NSMutableString *r= [NSMutableString string];
  for (NSUInteger i=0; i<[s length]; i++) {
    unichar c= [s characterAtIndex: i];
    if (c < 32 || c == 127 || (c >= 0xF700 && c <= 0xF8FF))
      [r appendFormat: @"\\x%x", c];
    else [r appendFormat: @"%C", c];
  }
  return r;
}

static NSString *
tmkbd_stroke (NSString *mods, NSString *key) {
  NSEventModifierFlags flags= 0;
  if ([mods containsString: @"S"]) flags |= NSEventModifierFlagShift;
  if ([mods containsString: @"C"]) flags |= NSEventModifierFlagControl;
  if ([mods containsString: @"A"]) flags |= NSEventModifierFlagOption;
  if ([mods containsString: @"M"]) flags |= NSEventModifierFlagCommand;
  if ([mods containsString: @"H"]) return @"error\thyper modifier not available";

  const UCKeyboardLayout *layout= tmkbd_layout ();
  const tmkbd_named *nk= tmkbd_find_named (key);
  UInt16 kc;
  NSEventModifierFlags all;
  NSString *chars, *chars_im;
  BOOL dead= NO;
  if (nk) {
    kc= nk->kc;
    all= flags | nk->extra;
    if (nk->ch != 0) {
      unichar ch= nk->ch;
      if (ch == '\t' && (flags & NSEventModifierFlagShift)) ch= 0x19;
      chars= [NSString stringWithCharacters: &ch length: 1];
      chars_im= chars;
    }
    else {
      UInt32 st= 0;
      chars= tmkbd_translate (layout, kc, all, &st, 0);
      st= 0;
      chars_im= tmkbd_translate (layout, kc, all & NSEventModifierFlagShift,
                                 &st, kUCKeyTranslateNoDeadKeysMask);
    }
  }
  else {
    tmkbd_loc loc= tmkbd_find_char (key);
    if (!loc.found)
      return [NSString stringWithFormat:
              @"error\tcharacter '%@' not found on layout %@",
              key, tmkbd_layout_name ()];
    kc= loc.kc;
    all= flags | loc.flags;
    dead= loc.dead && (flags & ~NSEventModifierFlagShift) == 0;
    UInt32 st= 0;
    chars= tmkbd_translate (layout, kc, all, &st, 0);
    st= 0;
    chars_im= tmkbd_translate (layout, kc, all & NSEventModifierFlagShift,
                               &st, kUCKeyTranslateNoDeadKeysMask);
  }

  tmkbd_post_modifiers (all & (NSEventModifierFlagShift |
                               NSEventModifierFlagControl |
                               NSEventModifierFlagOption |
                               NSEventModifierFlagCommand), YES);
  tmkbd_post (NSEventTypeKeyDown, kc, all, chars, chars_im);
  tmkbd_post (NSEventTypeKeyUp, kc, all, chars, chars_im);
  tmkbd_post_modifiers (all & (NSEventModifierFlagShift |
                               NSEventModifierFlagControl |
                               NSEventModifierFlagOption |
                               NSEventModifierFlagCommand), NO);
  NSString *desc= [NSString stringWithFormat: @"%@key%d chars='%@' im='%@'",
                   tmkbd_flags_desc (all), (int) kc,
                   tmkbd_printable (chars), tmkbd_printable (chars_im)];
  if (dead) {
    // a character obtained with a dead key: the user types "dead key, space"
    UInt32 st= 0;
    (void) tmkbd_translate (layout, kc, all, &st, 0);
    NSString *composed= tmkbd_translate (layout, kVK_Space, 0, &st, 0);
    NSTimeInterval stamp=
      tmkbd_post (NSEventTypeKeyDown, kVK_Space, 0, @" ", @" ");
    gComposeQueue[@(stamp)]= composed;
    tmkbd_post (NSEventTypeKeyUp, kVK_Space, 0, @" ", @" ");
    desc= [desc stringByAppendingFormat: @" (dead key) + space chars='%@'",
           tmkbd_printable (composed)];
  }
  return [@"ok\t" stringByAppendingString: desc];
}

/******************************************************************************
* Native menus
*******************************************************************************
* With native menus, AppKit may run a menu item for a key equivalent instead
* of sending the key to the window, for instance when Qt does not recognize
* the key (Command+Shift+/ types "/" with layouts which ignore Shift when
* Command is pressed, but matches the "?" of a menu item for AppKit).  The
* test must never run commands: the actions of menu items started by keys
* are not performed but written to the file "menu-actions.txt" of $TMKBD_DIR,
* which scheme/kbd-test.scm reads after each test.  Like in other macOS
* applications, the key equivalent of a disabled menu item is also taken by
* the menu (the system beeps): these keys are written to the file too.
******************************************************************************/

static BOOL (*gOrigSendAction) (id, SEL, SEL, id, id) = NULL;
static BOOL (*gOrigPerformKeyEquivalent) (id, SEL, NSEvent*) = NULL;

static void
tmkbd_note_menu_action (NSMenuItem *item, NSString *note) {
  NSString *path= tmkbd_path (@"menu-actions.txt");
  NSString *line= [NSString stringWithFormat: @"%@ (%@%@)%@\n", [item title],
                   tmkbd_flags_desc ([item keyEquivalentModifierMask]),
                   tmkbd_printable ([item keyEquivalent]), note];
  NSString *old= [NSString stringWithContentsOfFile: path
                                           encoding: NSUTF8StringEncoding
                                              error: nil];
  [(old ? [old stringByAppendingString: line] : line)
    writeToFile: path atomically: YES encoding: NSUTF8StringEncoding error: nil];
}

static BOOL
tmkbd_send_action (id self, SEL sel, SEL action, id target, id sender) {
  NSEvent *ev= [NSApp currentEvent];
  if (action != NULL && [sender isKindOfClass: [NSMenuItem class]] &&
      ev != nil && [ev type] == NSEventTypeKeyDown) {
    tmkbd_note_menu_action ((NSMenuItem*) sender, @"");
    return YES;
  }
  return gOrigSendAction (self, sel, action, target, sender);
}

static NSMenuItem *
tmkbd_disabled_item (NSMenu *menu, NSEvent *ev) {
  // disabled menu item whose key equivalent is the key of the event
  NSEventModifierFlags mask= NSEventModifierFlagCommand |
    NSEventModifierFlagControl | NSEventModifierFlagOption;
  NSString *a= [[ev charactersIgnoringModifiers] lowercaseString];
  NSString *b= [[ev characters] lowercaseString];
  for (NSMenuItem *it in [menu itemArray]) {
    if ([it hasSubmenu]) {
      NSMenuItem *r= tmkbd_disabled_item ([it submenu], ev);
      if (r) return r;
    }
    else if (![it isEnabled] && [[it keyEquivalent] length] > 0 &&
             ([it keyEquivalentModifierMask] & mask) ==
             ([ev modifierFlags] & mask)) {
      NSString *k= [[it keyEquivalent] lowercaseString];
      if ([k isEqualToString: a] || [k isEqualToString: b]) return it;
    }
  }
  return nil;
}

static BOOL
tmkbd_perform_key_equivalent (id self, SEL sel, NSEvent *ev) {
  BOOL r= gOrigPerformKeyEquivalent (self, sel, ev);
  if (r && self == [NSApp mainMenu] && [ev type] == NSEventTypeKeyDown) {
    NSMenuItem *it= tmkbd_disabled_item ((NSMenu*) self, ev);
    if (it) tmkbd_note_menu_action (it, @" disabled");
  }
  return r;
}

static void
tmkbd_install_menu_hook (void) {
  Method m= class_getInstanceMethod ([NSApplication class],
                                     @selector (sendAction:to:from:));
  if (m) {
    gOrigSendAction= (BOOL (*) (id, SEL, SEL, id, id))
      method_getImplementation (m);
    method_setImplementation (m, (IMP) tmkbd_send_action);
  }
  m= class_getInstanceMethod ([NSMenu class],
                              @selector (performKeyEquivalent:));
  if (m) {
    gOrigPerformKeyEquivalent= (BOOL (*) (id, SEL, NSEvent*))
      method_getImplementation (m);
    method_setImplementation (m, (IMP) tmkbd_perform_key_equivalent);
  }
}

/******************************************************************************
* Commands
******************************************************************************/

static NSString *
tmkbd_reset (void) {
  NSTextInputContext *ic= [NSTextInputContext currentInputContext];
  if (!ic) {
    NSResponder *r= [tmkbd_target_window () firstResponder];
    if ([r isKindOfClass: [NSView class]]) ic= [(NSView*) r inputContext];
  }
  [gComposeQueue removeAllObjects];
  if (ic) {
    // end a composition left by the previous test (e.g. Option+u is a dead
    // key with U.S. layouts): the client commits its marked text
    id client= [ic client];
    if (client && [client respondsToSelector: @selector (hasMarkedText)] &&
        [client hasMarkedText] &&
        [client respondsToSelector: @selector (unmarkText)])
      [client unmarkText];
    [ic discardMarkedText];
  }
  return [NSString stringWithFormat: @"ok\treset %@ layout=%@",
          tmkbd_activate (), tmkbd_layout_name ()];
}

static int tmkbd_populated= 0;

static void
tmkbd_populate (NSMenu *menu, int depth) {
  if (!menu || depth > 6) return;
  id<NSMenuDelegate> d= [menu delegate];
  if (d && [d respondsToSelector: @selector (menuNeedsUpdate:)])
    [d menuNeedsUpdate: menu];
  if (d && [d respondsToSelector: @selector (menuWillOpen:)])
    [d menuWillOpen: menu];
  tmkbd_populated++;
  for (NSMenuItem *it in [[menu itemArray] copy])
    if ([it hasSubmenu]) tmkbd_populate ([it submenu], depth + 1);
  if (d && [d respondsToSelector: @selector (menuDidClose:)])
    [d menuDidClose: menu];
}

static int
tmkbd_count_equivalents (NSMenu *menu, NSMutableArray *names) {
  int n= 0;
  for (NSMenuItem *it in [menu itemArray]) {
    if ([it hasSubmenu]) n += tmkbd_count_equivalents ([it submenu], names);
    else if ([[it keyEquivalent] length] > 0) {
      n++;
      if ([names count] < 400)
        [names addObject: [NSString stringWithFormat: @"%@%@=%@",
                           tmkbd_flags_desc ([it keyEquivalentModifierMask]),
                           tmkbd_printable ([it keyEquivalent]), [it title]]];
    }
  }
  return n;
}

static NSString *
tmkbd_populate_menus (void) {
  tmkbd_populated= 0;
  NSMenu *main= [NSApp mainMenu];
  for (NSMenuItem *it in [[main itemArray] copy])
    if ([it hasSubmenu]) tmkbd_populate ([it submenu], 0);
  NSMutableArray *names= [NSMutableArray array];
  int n= tmkbd_count_equivalents (main, names);
  NSString *list= [names componentsJoinedByString: @" ; "];
  NSMutableArray *tops= [NSMutableArray array];
  for (NSMenuItem *it in [main itemArray]) [tops addObject: [it title]];
  return [NSString stringWithFormat:
          @"ok\tpopulated %d menus [%@], %d key equivalents: %@",
          tmkbd_populated, [tops componentsJoinedByString: @","], n, list];
}

/******************************************************************************
* Polling the request file
******************************************************************************/

static void
tmkbd_poll (void) {
  NSFileManager *fm= [NSFileManager defaultManager];
  if (![fm fileExistsAtPath: tmkbd_path (@"request.go")]) return;
  NSString *req= [NSString stringWithContentsOfFile: tmkbd_path (@"request.txt")
                                           encoding: NSUTF8StringEncoding
                                              error: nil];
  [fm removeItemAtPath: tmkbd_path (@"request.go") error: nil];
  [fm removeItemAtPath: tmkbd_path (@"request.txt") error: nil];
  NSMutableArray *out= [NSMutableArray array];
  BOOL activated= NO;
  for (NSString *line in [req componentsSeparatedByString: @"\n"]) {
    if ([line length] == 0) continue;
    NSArray *f= [line componentsSeparatedByString: @"\t"];
    NSString *cmd= f[0];
    if ([cmd isEqualToString: @"reset"])
      [out addObject: tmkbd_reset ()];
    else if ([cmd isEqualToString: @"populate-menus"])
      [out addObject: tmkbd_populate_menus ()];
    else if ([cmd isEqualToString: @"stroke"] && [f count] >= 3) {
      if (!activated) { (void) tmkbd_activate (); activated= YES; }
      // a tab character in KEY would have been split: rejoin the fields
      NSString *key= [[f subarrayWithRange: NSMakeRange (2, [f count] - 2)]
                       componentsJoinedByString: @"\t"];
      [out addObject: tmkbd_stroke (f[1], key)];
    }
    else [out addObject: [@"error\tbad request: " stringByAppendingString: line]];
  }
  NSString *resp= [[out componentsJoinedByString: @"\n"]
                    stringByAppendingString: @"\n"];
  [resp writeToFile: tmkbd_path (@"response.txt") atomically: YES
           encoding: NSUTF8StringEncoding error: nil];
  [@"go\n" writeToFile: tmkbd_path (@"response.go") atomically: YES
              encoding: NSUTF8StringEncoding error: nil];
}

__attribute__((constructor))
static void
tmkbd_init (void) {
  const char *d= getenv ("TMKBD_DIR");
  // do not propagate the injection to the child processes of TeXmacs
  unsetenv ("DYLD_INSERT_LIBRARIES");
  if (!d) return;
  gDir= [[NSString alloc] initWithUTF8String: d];
  gComposeQueue= [NSMutableDictionary dictionary];
  tmkbd_install_compose_hook ();
  tmkbd_install_menu_hook ();
  dispatch_async (dispatch_get_main_queue (), ^{
    gTimer= [NSTimer timerWithTimeInterval: 0.01 repeats: YES
                                     block: ^(NSTimer *t) {
      (void) t;
      @autoreleasepool { tmkbd_poll (); }
    }];
    [[NSRunLoop mainRunLoop] addTimer: gTimer forMode: NSRunLoopCommonModes];
    [@"ready\n" writeToFile: tmkbd_path (@"ready") atomically: YES
                   encoding: NSUTF8StringEncoding error: nil];
  });
}
