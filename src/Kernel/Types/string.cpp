
/******************************************************************************
* MODULE     : string.cpp
* DESCRIPTION: Fixed size strings with reference counting.
*              Zero characters can be part of string.
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "string.hpp"
#include <atomic>
#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#if defined(HAS_INT_CHARCONV) || defined(HAS_FLOAT_CHARCONV)
#include <charconv>
#endif

/******************************************************************************
* Low level routines and constructors
******************************************************************************/

void
string_rep::resize (int m) {
  bool old_heap= (a != sbo);
  if (m <= SBO_CAP) {
    if (old_heap) {
      int old_cap= string_round_length (n);
      if (m > 0) memcpy (sbo, a, m);
      string_raw_free (a, old_cap);
      a= sbo;
    }
  }
  else {
    int new_cap= string_round_length (m);
    int old_cap= old_heap ? string_round_length (n) : 0;
    if (!old_heap || new_cap != old_cap) {
      char* b= string_raw_alloc (new_cap);
      int k= (m < n ? m : n);
      if (k > 0) memcpy (b, a, k);
      if (old_heap) string_raw_free (a, old_cap);
      a= b;
    }
  }
  n= m;
}

string::string (char c) {
  rep= tm_new<string_rep> (1);
  rep->a[0]=c;
}

string::string (char c, int n) {
  rep= tm_new<string_rep> (n);
  if (n > 0) memset (rep->a, c, n);
}

string::string (const char* a) {
  int n=strlen(a);
  rep= tm_new<string_rep> (n);
  if (n > 0) memcpy (rep->a, a, n);
}

string::string (const char* a, int n) {
  rep= tm_new<string_rep> (n);
  if (n > 0) memcpy (rep->a, a, n);
}

/******************************************************************************
* Common routines for strings
******************************************************************************/

bool
string::operator == (const char* s) const {
  int i, n= rep->n;
  const char* S= rep->a;
  for (i=0; i<n; i++) {
    if (s[i]!=S[i]) return false;
    if (s[i]=='\0') return false;
  }
  return (s[i]=='\0');
}

bool
string::operator != (const char* s) const {
  return !(*this == s);
}

bool
string::operator == (const string& a) const {
  if (rep == a.rep) return true;
  if (rep->n!=a->n) return false;
  return rep->n == 0 || memcmp (rep->a, a->a, rep->n) == 0;
}

bool
string::operator != (const string& a) const {
  return !(*this == a);
}

string
string::operator () (int begin, int end) const {
  if (end <= begin) return string();

  begin = max(min(rep->n, begin), 0);
  end = max(min(rep->n, end), 0);
  int len= end - begin;
  if (len <= 0) return string();
  string r (len);
  memcpy (r->a, rep->a + begin, len);
  return r;
}

string
copy (const string& s) {
  int n=N(s);
  string r (n);
  if (n > 0) memcpy (&r[0], &s[0], n);
  return r;
}

string&
operator << (string& a, char x) {
  a->resize (N(a)+ 1);
  a [N(a)-1]=x;
  return a;
}

string&
operator << (string& a, const string& b) {
  int k1= N(a), k2=N(b);
  a->resize (k1+k2);
  if (k2 > 0) memcpy (&a[k1], &b[0], k2);
  return a;
}

string
operator * (const string& a, const string& b) {
  int n1=N(a), n2=N(b);
  string c(n1+n2);
  if (n1 > 0) memcpy (&c[0], &a[0], n1);
  if (n2 > 0) memcpy (&c[n1], &b[0], n2);
  return c;
}

string
operator * (const char* a, const string& b) {
  int n1= strlen(a), n2= N(b);
  string c(n1+n2);
  if (n1 > 0) memcpy (&c[0], a, n1);
  if (n2 > 0) memcpy (&c[n1], &b[0], n2);
  return c;
}

string
operator * (const string& a, const char* b) {
  int n1= N(a), n2= strlen(b);
  string c(n1+n2);
  if (n1 > 0) memcpy (&c[0], &a[0], n1);
  if (n2 > 0) memcpy (&c[n1], b, n2);
  return c;
}

bool
operator < (const string& s1, const string& s2) {
  if (s1.operator->() == s2.operator->()) return false;
  int n1= N(s1), n2= N(s2);
  int m= (n1 < n2 ? n1 : n2);
  if (m > 0) {
    const char* p1= &s1[0];
    const char* p2= &s2[0];
    for (int i=0; i<m; i++) {
      if (p1[i]<p2[i]) return true;
      if (p2[i]<p1[i]) return false;
    }
  }
  return n1<n2;
}

bool
operator <= (const string& s1, const string& s2) {
  if (s1.operator->() == s2.operator->()) return true;
  int n1= N(s1), n2= N(s2);
  int m= (n1 < n2 ? n1 : n2);
  if (m > 0) {
    const char* p1= &s1[0];
    const char* p2= &s2[0];
    for (int i=0; i<m; i++) {
      if (p1[i]<p2[i]) return true;
      if (p2[i]<p1[i]) return false;
    }
  }
  return n1<=n2;
}

tm_ostream&
operator << (tm_ostream& out, const string& a) {
  out->write (&a[0], N(a));
  return out;
}

int
hash (const string& s) {
  int h=0, n=N(s);
  if (n == 0) return 0;
  const char* p= &s[0];
  for (int i=0; i<n; i++) {
    h=(h<<9)+(h>>23);
    h=h+((int) p[i]);
  }
  return h;
}

/******************************************************************************
* Conversion routines
******************************************************************************/

bool
as_bool (string s) {
  return (s == "true" || s == "#t");
}

int
as_int (string s) {
  int i=0, n=N(s), val=0;
  if (n==0) return 0;
  if (s[0]=='-') i++;
  while (i<n) {
    if (s[i]<'0') break;
    if (s[i]>'9') break;
    val *= 10;
    val += (int) (s[i]-'0');
    i++;
  }
  if (s[0]=='-') val=-val;
  return val;
}


long int
as_long_int (string s) {
  int i=0, n=N(s);
  long int val=0;
  if (n==0) return 0;
  if (s[0]=='-') i++;
  while (i<n) {
    if (s[i]<'0') break;
    if (s[i]>'9') break;
    val *= 10;
    val += (int) (s[i]-'0');
    i++;
  }
  if (s[0]=='-') val=-val;
  return val;
}

double
as_double (string s) {
  double x= 0.0;
  int n= N(s);
  if (n == 0) return x;
#ifdef HAS_FLOAT_CHARCONV
  const char* p= &s[0];
  const char* end= p + n;
  while (p < end && (*p == ' ' || *p == '\t' || *p == '\n' ||
                     *p == '\r' || *p == '\f' || *p == '\v'))
    p++;
  if (p == end) return x;
  if (*p == '+' && p + 1 < end &&
      ((p[1] >= '0' && p[1] <= '9') || p[1] == '.'))
    p++;
  auto res= std::from_chars (p, end, x);
  if (res.ec == std::errc () &&
      !(res.ptr < end && (*res.ptr == 'x' || *res.ptr == 'X')))
    return x;
  x= 0.0;
#endif
  {
    int i;
    STACK_NEW_ARRAY (buf, char, n+1);
    for (i=0; i<n; i++) buf[i]=s[i];
    buf[n]='\0';
    sscanf (buf, "%lf", &x);
    STACK_DELETE_ARRAY (buf);
  } // in order to avoid segmentation fault due to compiler bug
  return x;
}

char*
as_charp (string s) {
  int i, n= N(s);
  char *s2= tm_new_array<char> (n+1);
  for (i=0; i<n; i++) s2[i]=s[i];
  s2[n]= '\0';
  return s2;
}

string
as_string_bool (bool f) {
  if (f) return string ("true");
  else return string ("false");
}

#ifdef HAS_INT_CHARCONV
template<typename T>
static inline string
as_string_int_fast (T val) {
  char buf[64];
  auto res= std::to_chars (buf, buf + sizeof (buf), val);
  return string (buf, (int) (res.ptr - buf));
}
#endif

string
as_string (int i) {
#ifdef HAS_INT_CHARCONV
  return as_string_int_fast (i);
#else
  char buf[64];
#ifdef HAVE_SNPRINTF
  snprintf (buf, 64, "%i", i);
#else
  sprintf (buf, "%i", i);
#endif
  // sprintf (buf, "%i\0", i);
  return string (buf);
#endif
}

string
as_string (unsigned int i) {
#ifdef HAS_INT_CHARCONV
  return as_string_int_fast (i);
#else
  char buf[64];
#ifdef HAVE_SNPRINTF
  snprintf (buf, 64, "%u", i);
#else
  sprintf (buf, "%u", i);
#endif
  // sprintf (buf, "%u\0", i);
  return string (buf);
#endif
}

string
as_string (long int i) {
#ifdef HAS_INT_CHARCONV
  return as_string_int_fast (i);
#else
  char buf[64];
#ifdef HAVE_SNPRINTF
  snprintf (buf, 64, "%li", i);
#else
  sprintf (buf, "%li", i);
#endif
  // sprintf (buf, "%li\0", i);
  return string (buf);
#endif
}

string
as_string (long long int i) {
#ifdef HAS_INT_CHARCONV
  return as_string_int_fast (i);
#else
  char buf[64];
#ifdef HAVE_SNPRINTF  
#  ifdef OS_MINGW
  snprintf (buf, 64, "%I64d", i);
#  else
  snprintf (buf, 64, "%lli", i);
#  endif
#else
#  ifdef OS_MINGW
  sprintf (buf, "%I64d", i);
#  else
  sprintf (buf, "%lli", i);
#  endif
#endif
  // sprintf (buf, "%lli\0", i);
  return string (buf);
#endif
}

string
as_string (unsigned long int i) {
#ifdef HAS_INT_CHARCONV
  return as_string_int_fast (i);
#else
  char buf[64];
#ifdef HAVE_SNPRINTF    
  snprintf (buf, 64, "%lu", i);
#else
  sprintf (buf, "%lu", i);
#endif
  // sprintf (buf, "%lu\0", i);
  return string (buf);
#endif
}

string
as_string (double x) {
  char buf[64];
#ifdef HAS_FLOAT_CHARCONV
  auto res= std::to_chars (buf, buf + sizeof (buf), x,
                           std::chars_format::general, 6);
  if (res.ec == std::errc ())
    return string (buf, (int) (res.ptr - buf));
#endif
#ifdef HAVE_SNPRINTF    
  snprintf (buf, 64, "%g", x);
#else
  sprintf (buf, "%g", x);
#endif
  // sprintf (buf, "%g\0", x);
  return string(buf);
}

string
as_string (const char* s) {
  return string (s);
}

string
as_string (const unsigned char* s) {
    return string(reinterpret_cast<const char*>(s));
}

bool
is_empty (string s) {
  return N(s) == 0;
}

bool
is_bool (string s) {
  return (s == "true") || (s == "false");
}

bool
is_int (string s) {
  int i=0, n=N(s);
  if (n==0) return false;
  if (s[i]=='+') i++;
  if (s[i]=='-') i++;
  if (i==n) return false;
  for (; i<n; i++)
    if ((s[i]<'0') || (s[i]>'9')) return false;
  return true;
}

bool
is_double (string s) {
  int i=0, n=N(s);
  if (n==0) return false;
  if (s[i]=='+') i++;
  if (s[i]=='-') i++;
  if (i==n) return false;
  for (; i< n; i++)
    if ((s[i]<'0') || (s[i]>'9')) break;
  if (i==n) return true;
  if (s[i]=='.') {
    i++;
    if (i==n) return false;
    for (; i< n; i++)
      if ((s[i]<'0') || (s[i]>'9')) break;
  }
  if (i==n) return true;
  if (s[i++]!='e') return false;
  if (s[i]=='+') i++;
  if (s[i]=='-') i++;
  if (i==n) return false;
  for (; i< n; i++)
    if ((s[i]<'0') || (s[i]>'9')) return false;
  return true;
}

bool
is_charp (string s) { (void) s;
  return true;
}

bool
is_quoted (string s) {
  int n=N(s);
  return (n>=2) && (s[0]=='\"') && (s[n-1]=='\"');
}

bool
is_id (string s) {
  int i=0, n=N(s);
  if (n==0) return false;
  for (i=0; i< n; i++) {
    if ((i>0) && (s[i]>='0') && (s[i]<='9')) continue;
    if ((s[i]>='a') && (s[i]<='z')) continue;
    if ((s[i]>='A') && (s[i]<='Z')) continue;
    if (s[i]=='_') continue;
    return false;
  }
  return true;
}

/******************************************************************************
* Error messages
******************************************************************************/

static void (*the_wait_handler) (string, string, int) = NULL;

void
set_wait_handler (void (*routine) (string, string, int)) {
  the_wait_handler= routine; }

void
system_wait (string message, string argument, int level) {
  if (the_wait_handler == NULL) {
    if (DEBUG_AUTO) {
      if (message == "") cout << "TeXmacs] Done" << LF;
      else {
	if (argument == "") cout << "TeXmacs] " << message << LF;
	else cout << "TeXmacs] " << message << " " << argument << LF;
	cout << "TeXmacs] Please wait..." << LF;
      }
    }
  }
  else the_wait_handler (message, argument, level);
}

static void (*the_wait_progress_handler) (int, int) = NULL;
static void (*the_busy_pump_handler) () = NULL;
static std::atomic<bool> the_gui_freeze_detected (false);

void
set_wait_progress_handler (void (*routine) (int, int)) {
  the_wait_progress_handler= routine;
}

void
system_wait_progress (int current, int total) {
  if (the_wait_progress_handler != NULL)
    the_wait_progress_handler (current, total);
}

void
set_busy_pump_handler (void (*routine) ()) {
  the_busy_pump_handler= routine;
}

void
system_pump_gui () {
  if (the_busy_pump_handler != NULL)
    the_busy_pump_handler ();
}

void
set_gui_freeze_detected (bool flag) {
  the_gui_freeze_detected.store (flag, std::memory_order_relaxed);
}

bool
is_gui_freeze_detected () {
  return the_gui_freeze_detected.load (std::memory_order_relaxed);
}

void
texmacs_guile_process_event () {
  if (TM_LIKELY (!the_gui_freeze_detected.load (std::memory_order_relaxed)))
    return;
  if (the_busy_pump_handler != NULL)
    the_busy_pump_handler ();
}
