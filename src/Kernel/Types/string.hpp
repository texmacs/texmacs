
/******************************************************************************
* MODULE     : string.hpp
* DESCRIPTION: Fixed size strings with reference counting and
*              pointer copying. Zero-characters are allowed in strings.
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef STRING_H
#define STRING_H
#include "basic.hpp"

static inline int
string_round_length (int n) {
  n= (n + 3) & (0xfffffffc);
  if (n < 24) return n;
  int i= 32;
  while (n > i) i <<= 1;
  return i;
}

static inline char*
string_raw_alloc (int cap) {
#if (!defined(NO_FAST_ALLOC)) && (!defined(X11TEXMACS))
  return (char*) fast_alloc ((size_t) cap);
#else
  return new char[cap];
#endif
}

static inline void
string_raw_free (char* p, int cap) {
#if (!defined(NO_FAST_ALLOC)) && (!defined(X11TEXMACS))
  fast_free ((void*) p, (size_t) cap);
#else
  (void) cap;
  delete[] p;
#endif
}

class string;
class string_rep: concrete_struct {
  static const int SBO_CAP = 24;
  int n;
  char* a;
  char sbo[SBO_CAP];

public:
  inline string_rep (): n(0), a(sbo) {}
  inline string_rep (int n2):
    n(n2), a((n2 <= SBO_CAP) ? sbo : string_raw_alloc (string_round_length (n2))) {}
  inline ~string_rep () {
    if (a != sbo) string_raw_free (a, string_round_length (n));
  }
  void resize (int n);

  friend class string;
  friend inline int N (const string& a);
};

class string {
  CONCRETE(string);
  inline string (): rep (tm_new<string_rep> ()) {}
  inline string (int n): rep (tm_new<string_rep> (n)) {}
  string (char c);
  string (char c, int n);
  string (const char *s);
  string (const char *s, int n);
  inline char& operator [] (int i) const { return rep->a[i]; }
  bool operator == (const char* s) const;
  bool operator != (const char* s) const;
  bool operator == (const string& s) const;
  bool operator != (const string& s) const;
  string operator () (int start, int end) const;
};
CONCRETE_CODE(string);

extern inline int N (const string& a) { return a->n; }
string   copy (const string& a);
tm_ostream& operator << (tm_ostream& out, const string& a);
string&  operator << (string& a, char);
string&  operator << (string& a, const string& b);
string   operator * (const char* a, const string& b);
string   operator * (const string& a, const string& b);
string   operator * (const string& a, const char* b);
bool     operator < (const string& a, const string& b);
bool     operator <= (const string& a, const string& b);
int      hash (const string& s);

bool     as_bool   (string s);
int      as_int    (string s);
long int as_long_int (string s);
double   as_double (string s);
char*    as_charp  (string s);
string   as_string_bool (bool f);
string   as_string (int i);
string   as_string (unsigned int i);
string   as_string (long int i);
string   as_string (long long int i);
string   as_string (unsigned long int i);
string   as_string (double x);
string   as_string (const char* s);
string   as_string (const unsigned char* s);
bool     is_empty  (string s);
bool     is_bool   (string s);
bool     is_int    (string s);
bool     is_double (string s);
bool     is_charp  (string s);

bool  is_quoted (string s);
bool  is_id     (string s);

void  set_wait_handler (void (*) (string, string, int));
void  system_wait (string message, string argument= "", int level= 0);
void  set_wait_progress_handler (void (*) (int, int));
void  system_wait_progress (int current, int total);
void  set_busy_pump_handler (void (*) ());
void  system_pump_gui ();
void  set_gui_freeze_detected (bool flag);
bool  is_gui_freeze_detected ();
void  texmacs_guile_process_event ();

template<typename C> inline string
print_to_string (C x) {
  string buf;
  tm_ostream out= string_ostream (buf);
  out << x;
  return buf;
}

/******************************************************************************
* C-style strings with automatic memory management
******************************************************************************/

class c_string;
class c_string_rep: concrete_struct {
  char* value;
  
private:
  inline c_string_rep (c_string_rep &): concrete_struct () {}
    // disable copy constructor
  inline c_string_rep& operator=(c_string_rep&) { return *this; }
    // disable assignment
  
public:
  inline c_string_rep (char* v = NULL): value (v) {}
  inline ~c_string_rep () { if (value != NULL) tm_delete_array (value); }
  friend class c_string;
};

class c_string {
  CONCRETE(c_string);
public:
  inline c_string ():
    rep (tm_new<c_string_rep> ()) {}
  inline c_string (int len):
    rep (tm_new<c_string_rep> (tm_new_array<char> (len))) {}
  inline c_string (string s):
    rep (tm_new<c_string_rep> (as_charp (s))) {}
  inline operator char* () const { return rep->value; }
};
CONCRETE_CODE(c_string);

#endif // defined STRING_H
