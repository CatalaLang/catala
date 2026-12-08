/* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2024 Inria, contributor:
   Denis Merigoux <denis.merigoux@inria.fr>, Louis Gesbert
   <louis.gesbert@inria.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. */


#include <stdio.h>
#include <stdlib.h>
#include <stdarg.h>
#include <setjmp.h>
#include <gmp.h>
#include <string.h>
#include <assert.h>

#include <dates_calc.h>
#include "catala_runtime.h"

__thread int catala_persistent_malloc_mode_on = 0;

enum catala_language catala_language = Catala_lang_En;
int catala_max_decimals = 6;

/* --- Error handling --- */

__thread const catala_code_position catala_empty_position =
  { NULL, 0, 0, 0, 0 };

__thread struct catala_error catala_error_raised =
  { NULL, 0, 0, NULL };

__thread jmp_buf catala_error_jump_buffer;
__thread int has_jump_buffer = 0;

void catala_error(catala_error_code code,
                  const catala_code_position * pos,
                  const int npos,
                  const char * note)
{
  catala_error_raised.code = code;
  catala_error_raised.position = pos;
  catala_error_raised.nb_positions = npos;
  catala_error_raised.note = note;
  catala_persistent_malloc_mode_on = 0;
  if (has_jump_buffer)
    longjmp(catala_error_jump_buffer, 1);
  else {
    fprintf(stderr, "\033[1;31m[ERROR]\033[m Catala error triggered outside of 'catala_do'\n");
    abort();
  }
}

/* --- Memory allocations --- */

#define BLOCKSIZE 16384

struct catala_heap
{
  void* mem;    /* Start of the allocated block */
  void* curptr; /* Pointer to the first unattributed yet byte in mem */
  void* end;    /* End boundary of the allocated block (excluded) */
  struct catala_heap* next;
};

__thread struct catala_heap catala_heap = {NULL, NULL, NULL, NULL};

#define MALLOC_CHECK(PTR)                                   \
  if (PTR == NULL) {                                        \
    catala_error_raised.code = catala_malloc_error;   \
    longjmp(catala_error_jump_buffer, 1);             \
  }

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wpointer-arith"

void* catala_malloc (size_t sz)
{
  void* ptr = catala_heap.curptr;
  void* nextptr = ptr + sz;
  if (catala_persistent_malloc_mode_on) {
    return malloc(sz);
  } else if (nextptr < catala_heap.end) {
    catala_heap.curptr = nextptr;
    return ptr;
  } else {
    size_t alloc_size =
      BLOCKSIZE * ((sz + BLOCKSIZE - 1) / BLOCKSIZE);
    void* mem = calloc(alloc_size, 1);
    struct catala_heap* next = malloc(sizeof(catala_heap));
    MALLOC_CHECK(mem);
    MALLOC_CHECK(next);
    *next = catala_heap;
    catala_heap.mem = mem;
    catala_heap.curptr = mem + sz;
    catala_heap.end = mem + alloc_size;
    catala_heap.next = next;
    return mem;
  }
}

void catala_free_all(void)
{
  struct catala_heap * next_ptr;
  while (catala_heap.mem != NULL) {
    free(catala_heap.mem);
    next_ptr = catala_heap.next;
    catala_heap = *catala_heap.next;
    free(next_ptr);
  }
}

void* catala_realloc(void* oldptr, size_t oldsize, size_t newsize)
{
  if (catala_persistent_malloc_mode_on) {
    return realloc(oldptr, newsize);
  } else if (newsize <= oldsize) {
    memset(oldptr + newsize, 0, oldsize - newsize);
    return oldptr;
  } else {
    void* ptr = catala_malloc(newsize);
    memcpy(ptr, oldptr, oldsize);
    return ptr;
  }
}

void catala_free(void* ptr, size_t sz)
{
  /* All pointers are freed in bulk by catala_free_all */
  return;
}
#pragma GCC diagnostic pop

void catala_set_persistent_malloc(void) {
  catala_persistent_malloc_mode_on++;
}
void catala_unset_persistent_malloc(void) {
  assert (catala_persistent_malloc_mode_on > 0);
  catala_persistent_malloc_mode_on--;
}

/* --- Base types --- */

const int catala_true_value = 1;
const int * const catala_true = &catala_true_value;
const int catala_false_value = 0;
const int * const catala_false = &catala_false_value;
const int catala_unitval = 0;

/* --- Constructors --- */

static mpz_t zconst_100;

#define CATALA_NEW_BOOL(X) \
  ((X) ? CATALA_TRUE : CATALA_FALSE)

#define CATALA_NEW_MPZ(X) \
  const mpz_ptr X = catala_malloc(sizeof(__mpz_struct)); \
  mpz_init(X)

#define CATALA_NEW_MPQ(X) \
  const mpq_ptr X = catala_malloc(sizeof(__mpq_struct)); \
  mpq_init(X)

CATALA_BOOL catala_new_bool(const int x)
{
  return CATALA_NEW_BOOL(x);
}

CATALA_INT catala_new_int(const signed long int val)
{
  CATALA_NEW_MPZ(ret);
  mpz_set_si(ret, val);
  return ret;
}

/* Arg is a null-terminated string */
CATALA_INT catala_new_int_str(const char* val)
{
  CATALA_NEW_MPZ(ret);
  mpz_set_str(ret, val, 10);
  return ret;
}

CATALA_DEC catala_new_frac (const signed long int num,
                            const unsigned long int den)
{
  CATALA_NEW_MPQ(ret);
  mpz_set_si(mpq_numref(ret), num);
  mpz_set_ui(mpq_denref(ret), den);
  mpq_canonicalize(ret);
  return ret;
}

CATALA_DEC catala_new_dec (const signed long int units,
                    const unsigned long int decimals)
{
  mpz_t zdec;
  int dcount = decimals;
  CATALA_NEW_MPQ(ret);
  mpz_init_set_ui(zdec, decimals);
  mpz_set_si(mpq_numref(ret), units);
  while (dcount > 0) {
    mpz_mul_ui(mpq_denref(ret), mpq_denref(ret), 10);
    dcount /= 10;
  }
  mpz_mul(mpq_numref(ret), mpq_numref(ret), mpq_denref(ret));
  mpz_add(mpq_numref(ret), mpq_numref(ret), zdec);
  mpz_clear(zdec);
  mpq_canonicalize(ret);
  return ret;
}

/* Arg is a null-terminated string that must be in fraction form (eg 1234/100,
   not 12.34) */
CATALA_DEC catala_new_dec_str(const char* val)
{
  CATALA_NEW_MPQ(ret);
  mpq_set_str(ret, val, 10);
  mpq_canonicalize(ret);
  return ret;
}

CATALA_MONEY catala_new_money(const signed long int val)
{
  CATALA_NEW_MPZ(ret);
  mpz_set_si(ret, val);
  return ret;
}

/* Arg is a null-terminated string */
CATALA_MONEY catala_new_money_str(const char* val)
{
  CATALA_NEW_MPZ(ret);
  mpz_set_str(ret, val, 10);
  return ret;
}

CATALA_DATE catala_new_date(const signed long int year,
                            const unsigned long int month,
                            const unsigned long int day)
{
  dc_date *ret = catala_malloc(sizeof(dc_date));
  int success = dc_make_date(ret, year, month, day);
  /* This could fail, but is expected to only be called with known, already
     validated arguments by the generated code */
  assert(success == dc_ok);
  return ret;
}

CATALA_DURATION catala_new_duration(const long int years,
                                    const long int months,
                                    const long int days)
{
  dc_period* ret = catala_malloc(sizeof(dc_period));
  dc_make_period(ret, years, months, days);
  return ret;
}

void catala_set_array(catala_array* ret, const int size, ...)
{
  int i;
  va_list args;
  ret->size = size;
  if (size > 0)
    ret->elements = catala_malloc(size * sizeof(void*));
  va_start (args, size);
  for (i = 0; i < size; i++)
    ret->elements[i] = va_arg(args, void*);
  va_end(args);
  return;
}

CATALA_ARRAY(X) catala_new_array(const int size, ...)
{
  int i;
  va_list args;
  catala_array* ret = catala_malloc(sizeof(catala_array));
  ret->size = size;
  if (size > 0)
    ret->elements = catala_malloc(size * sizeof(void*));
  va_start (args, size);
  for (i = 0; i < size; i++)
    ret->elements[i] = va_arg(args, void*);
  va_end(args);
  return ret;
}

CATALA_TUPLE(_) catala_new_tuple(const int size, ...)
{
  int i;
  va_list args;
  tuple_element* ret =
    catala_malloc(size * sizeof(tuple_element));
  va_start (args, size);
  for (i = 0; i < size; i++)
    ret[i].content = va_arg(args, void*);
  va_end(args);
  return ret;
}

/* --- Value embedding --- */

catala_value embed (const catala_type t, const void* v) {
  catala_value ret;
  ret.t = t;
  ret.v = v;
  return ret;
}

int catala_equal_durations(const catala_code_position* pos,
                           CATALA_DURATION x1, CATALA_DURATION x2) {
  long int y1 = dc_period_years(x1);
  long int m1 = dc_period_months(x1);
  long int d1 = dc_period_days(x1);
  long int y2 = dc_period_years(x2);
  long int m2 = dc_period_months(x2);
  long int d2 = dc_period_days(x2);
  if (y1 == y2 && m1 == m2 && d1 == d2)
    return 1;
  else if (d1 == 0 && d2 == 0)
    return (y1 * 12 + m1 == y2 * 12 + m2);
  else if (y1 == 0 && y2 == 0 && m1 == 0 && m2 == 0)
    return (d1 == d2);
  else {
    catala_error(catala_date_error, pos, 1,
                 "ambiguous comparison between durations in different units "
                 "(e.g. months vs. days)");
    abort();
  }
}

/* TODO: backport as dc_compare_periods to dates_calc ? */
int catala_compare_durations(const catala_code_position* pos,
                             CATALA_DURATION x1, CATALA_DURATION x2) {
  long int y1 = dc_period_years(x1);
  long int m1 = dc_period_months(x1);
  long int d1 = dc_period_days(x1);
  long int y2 = dc_period_years(x2);
  long int m2 = dc_period_months(x2);
  long int d2 = dc_period_days(x2);
  if (d1 == 0 && d2 == 0) {
    m1 = 12 * y1 + m1;
    m2 = 12 * y2 + m2;
    return m1 < m2 ? -1 : (m1 > m2);
  } else if (y1 == 0 && y2 == 0 && m1 == 0 && m2 == 0) {
    return d1 < d2 ? -1 : (d1 > d2);
  } else {
    catala_error(catala_date_error, pos, 1,
                 "ambiguous comparison between durations in different units "
                 "(e.g. months vs. days)");
  }
  abort();
}

int catala_equal_positions(const catala_code_position* x1,
                           const catala_code_position* x2) {
  return (strcmp(x1->filename, x2->filename) == 0
          && x1->start_line == x2->start_line
          && x1->end_line == x2->end_line
          && x1->start_column == x2->start_column
          && x1->end_column == x2->end_column);
}

#define COMPARE(X, Y) ((X) == (Y) ? 0 : (X) > (Y) ? 1 : -1)

int catala_compare_positions(const catala_code_position* x1,
                             const catala_code_position* x2) {
  int cmp = strcmp(x1->filename, x2->filename);
  if (cmp) return cmp;
  cmp = COMPARE(x1->start_line, x2->start_line);
  if (cmp) return cmp;
  cmp = COMPARE(x1->end_line, x2->end_line);
  if (cmp) return cmp;
  cmp = COMPARE(x1->start_column, x2->start_column);
  if (cmp) return cmp;
  cmp = COMPARE(x1->end_column, x2->end_column);
  return cmp;
}

/* generic pattern for the encoding of catala enums */
struct catala_enum {
  unsigned int code; /* this is actually a C enum; from what I could read,
                        casting to unsigned int is a reasonable assumption, but
                        there is still a possibility it breaks on exotic
                        compilers. (Even if smaller, the struct should pad it
                        for alignemnt so it mays till work) */
  void* payload;
};

int catala_equal_values (const catala_code_position* pos, const catala_value x1, const catala_value x2);
int catala_equal (const catala_type ty, const catala_code_position* pos, const void* x1, const void* x2) {
  switch (ty.kind) {
  case UNIT: return 1;
  case BOOL: return (!*(CATALA_BOOL)x1 == !*(CATALA_BOOL)x2);
  case INTEGER: return (mpz_cmp(x1, x2) == 0);
  case DECIMAL: return (mpq_equal(x1, x2));
  case MONEY: return (mpz_cmp(x1, x2) == 0);
  case DATE: return (dc_compare_dates(x1, x2) == 0);
  case DURATION: return catala_equal_durations(pos, x1, x2);
  case POSITION: return catala_equal_positions(x1, x2);
  default: return catala_equal_values(pos, embed(ty,x1), embed(ty,x2));
  }
}
int catala_equal_values (const catala_code_position* pos, const catala_value x1, const catala_value x2) {
  int i;
  if (x1.t.kind != x2.t.kind) return 0;
  switch (x1.t.kind) {
  case ARRAY: {
    const CATALA_ARRAY() a1 = x1.v;
    const CATALA_ARRAY() a2 = x2.v;
    if (a1->size != a2->size) return 0;
    for (i = 0; i < a1->size; i++)
      if (!catala_equal_values (pos,
                                embed(*x1.t.contents.tarray, a1->elements[i]),
                                embed(*x2.t.contents.tarray, a2->elements[i])))
        return 0;
    return 1;
  }
  case TUPLE: {
    const CATALA_TUPLE() a1 = x1.v;
    const CATALA_TUPLE() a2 = x2.v;
    if (x1.t.contents.ttuple.size != x2.t.contents.ttuple.size) return 0; /* Typing error */
    for (i = 0; i < x1.t.contents.ttuple.size; i++) {
      const catala_type * t1 = x1.t.contents.ttuple.elements[i];
      const catala_type * t2 = x2.t.contents.ttuple.elements[i];
      if (!catala_equal_values
          (pos,
           embed(*t1, a1[i].content),
           embed(*t2, a2[i].content)))
        return 0;
    }
    return 1;
  }
  case STRUCT: {
    /* Our struct contain only Catala values which are pointers.
       So we assume that a struct can be cast to an array of pointers. */
    const void* const* v1 = x1.v;
    const void* const* v2 = x2.v;
    if (strcmp(x1.t.contents.tstruct.name, x2.t.contents.tstruct.name)
        || x1.t.contents.tstruct.size != x2.t.contents.tstruct.size)
      return 0; /* Typing error */
    for (i = 0; i < x1.t.contents.tstruct.size; i++) {
      if (!catala_equal_values
          (pos,
           embed(x1.t.contents.tstruct.fields[i].ty, v1[i]),
           embed(x2.t.contents.tstruct.fields[i].ty, v2[i])))
        return 0;
    }
    return 1;
  }
  case ENUM: {
    const struct catala_enum * e1 = x1.v;
    const struct catala_enum * e2 = x2.v;
    if (strcmp(x1.t.contents.tenum.name, x2.t.contents.tenum.name))
      return 0; /* Typing error */
    return (e1->code == e2->code &&
            catala_equal_values
            (pos,
             embed(x1.t.contents.tenum.cases[e1->code].ty, e1->payload),
             embed(x2.t.contents.tenum.cases[e2->code].ty, e2->payload)));
  }
  case EXTERNAL: {
    if (strcmp(x1.t.contents.texternal.name, x2.t.contents.texternal.name))
      return 0;
    return x1.t.contents.texternal.equal(pos, x1.v, x2.v);
  }
  case FUNCTION:
  case POLY: {
    catala_error(catala_uncomparable_values, pos, 1, NULL);
    abort();
  }
  default:
    return catala_equal(x1.t, pos, x1.v, x2.v);
  }
}

int catala_compare_values (const catala_code_position* pos, const catala_value x1, const catala_value x2);
int catala_compare (const catala_type ty, const catala_code_position* pos, const void* x1, const void* x2) {
  switch (ty.kind) {
  case UNIT: return 0;
  case BOOL:
    return *(CATALA_BOOL)x1 ? (*(CATALA_BOOL)x2 ?  0 : 1) :
                              (*(CATALA_BOOL)x2 ? -1 : 0);
  case INTEGER: return (mpz_cmp(x1, x2));
  case DECIMAL: return (mpq_cmp(x1, x2));
  case MONEY: return (mpz_cmp(x1, x2));
  case DATE: return (dc_compare_dates(x1, x2));
  case DURATION: return catala_compare_durations(pos, x1, x2);
  case POSITION: return catala_compare_positions(x1, x2);
  default: return catala_compare_values(pos, embed(ty,x1), embed(ty,x2));
  }
}
#define MIN(X,Y) ((X) <= (Y) ? (X) : (Y))
int catala_compare_values (const catala_code_position* pos, const catala_value x1, const catala_value x2) {
  int i;
  if (x1.t.kind != x2.t.kind) return (x1.t.kind - x2.t.kind);
  switch (x1.t.kind) {
  case ARRAY: {
    const CATALA_ARRAY() a1 = x1.v;
    const CATALA_ARRAY() a2 = x2.v;
    for (i = 0; i < MIN(a1->size, a2->size); i++) {
      int cmp = catala_compare_values(pos,
          embed(*x1.t.contents.tarray, a1->elements[i]),
          embed(*x2.t.contents.tarray, a2->elements[i]));
      if (cmp) return cmp;
    }
    return COMPARE(a1->size, a2->size);
  }
  case TUPLE: {
    const CATALA_TUPLE() a1 = x1.v;
    const CATALA_TUPLE() a2 = x2.v;
    int cmp = COMPARE(x1.t.contents.ttuple.size, x2.t.contents.ttuple.size);
    if (cmp) return cmp;
    for (i = 0; i < x1.t.contents.ttuple.size; i++) {
      const catala_type * t1 = x1.t.contents.ttuple.elements[i];
      const catala_type * t2 = x2.t.contents.ttuple.elements[i];
      cmp = catala_compare_values (pos,
          embed(*t1, a1[i].content),
          embed(*t2, a2[i].content));
      if (cmp) return cmp;
    }
    return 0;
  }
  case STRUCT: {
    /* Our struct contain only Catala values which are pointers.
       So we assume that a struct can be cast to an array of pointers. */
    const void* const* v1 = x1.v;
    const void* const* v2 = x2.v;
    int cmp = strcmp(x1.t.contents.tstruct.name, x2.t.contents.tstruct.name);
    if (cmp) return cmp;
    cmp = COMPARE(x1.t.contents.tstruct.size, x2.t.contents.tstruct.size);
    if (cmp) return cmp;
    for (i = 0; i < x1.t.contents.tstruct.size; i++) {
      cmp = catala_compare_values (pos,
          embed(x1.t.contents.tstruct.fields[i].ty, v1[i]),
          embed(x2.t.contents.tstruct.fields[i].ty, v2[i]));
      if (cmp) return cmp;
    }
    return 0;
  }
  case ENUM: {
    const struct catala_enum * e1 = x1.v;
    const struct catala_enum * e2 = x2.v;
    int cmp = strcmp(x1.t.contents.tenum.name, x2.t.contents.tenum.name);
    if (cmp) return cmp;
    cmp = COMPARE(e1->code, e2->code);
    if (cmp) return cmp;
    return (catala_compare_values
            (pos,
             embed(x1.t.contents.tenum.cases[e1->code].ty, e1->payload),
             embed(x2.t.contents.tenum.cases[e2->code].ty, e2->payload)));
  }
  case EXTERNAL: {
    int cmp = strcmp(x1.t.contents.texternal.name, x2.t.contents.texternal.name);
    if (cmp > 0) return 1;
    if (cmp < 0) return -1;
    return x1.t.contents.texternal.compare(pos, x1.v, x2.v);
  }
  case FUNCTION:
  case POLY: {
    catala_error(catala_uncomparable_values, pos, 1, NULL);
    abort();
  }
  default:
    return catala_compare(x1.t, pos, x1.v, x2.v);
  }
}

const void* stdflush(void) {
  puts("");
  fflush(stdout);
  return NULL;
}
void stdprintf(const char * fmt, ...) {
  va_list args;
  va_start(args, fmt);
  gmp_vprintf(fmt, args);
  va_end(args);
}
struct catala_buf catala_stdbuf = { &stdprintf, 0, &stdflush };

const void* errflush(void) {
  fputs("", stderr);
  fflush(stderr);
  return NULL;
}
void errprintf(const char * fmt, ...) {
  va_list args;
  va_start(args, fmt);
  gmp_vfprintf(stderr, fmt, args);
  va_end(args);
}
struct catala_buf catala_errbuf = { &errprintf, 0, &errflush };

__thread char* strbuf = NULL;
__thread int strbufsize = 0;
const void* strflush(void) {
  void* ret = strbuf;
  if (ret == NULL) return ((const void*)"");
  strbuf = NULL;
  strbufsize = 0;
  return ret;
}
void strprintf(const char * fmt, ...) {
  va_list args;
  char* str;
  int size;
  va_start(args, fmt);
  size = gmp_vasprintf(&str, fmt, args);
  va_end(args);
  if (strbuf == NULL) {
    strbuf = str;
    strbufsize = size;
  } else {
    char* oldbuf = strbuf;
    strbuf = catala_malloc(strbufsize + size + 1);
    memcpy(strbuf, oldbuf, strbufsize);
    memcpy(strbuf + strbufsize, str, size + 1 /* include \0 */);
    strbufsize += size;
  }
}
struct catala_buf catala_strbuf = { &strprintf, 0, &strflush };

void print_integer_aux(char bigsep, struct catala_buf buf, mpz_t n) {
  mpz_t rem;
  mpz_init(rem);
  mpz_tdiv_qr_ui(n, rem, n, 1000);
  if (!mpz_sgn(n))
    buf.printf("%Zd", rem);
  else {
    print_integer_aux(bigsep, buf, n);
    buf.printf("%c%03Zd", bigsep, rem);
  }
}

void catala_print (struct catala_buf buf, const catala_value x) {
  int i;
  char bigsep, decsep;
  switch (catala_language) {
  case Catala_lang_Fr:
    bigsep = ' ';
    decsep = ',';
    break;
  case Catala_lang_En: default:
    bigsep = ',';
    decsep = '.';
    break;
  };
  switch (x.t.kind) {
  case UNINITIALIZED:
    buf.printf("???"); return;
  case UNIT:
    buf.printf("()"); return;
  case BOOL:
    switch (catala_language) {
    case Catala_lang_En:
      buf.printf("%s", *(CATALA_BOOL)x.v ? "true" : "false"); return;
    case Catala_lang_Fr:
      buf.printf("%s", *(CATALA_BOOL)x.v ? "vrai" : "faux"); return;
    case Catala_lang_Pl:
      buf.printf("%s", *(CATALA_BOOL)x.v ? "prawda" : "falsz"); return;
    }
  case INTEGER: {
    mpz_t abs;
    mpz_init (abs);
    mpz_abs(abs, x.v);
    if (mpz_sgn((mpz_ptr)x.v) < 0) buf.printf("-");
    print_integer_aux(bigsep, buf, abs);
    return;
  }
  case MONEY: {
    mpz_t units, cents;
    mpz_init(units), mpz_init(cents);
    mpz_tdiv_qr_ui(units, cents, x.v, 100);
    if (mpz_sgn((mpz_ptr)x.v) < 0) buf.printf("-");
    mpz_abs(units, units);
    mpz_abs(cents, cents);
    if (catala_language == Catala_lang_En) buf.printf("$");
    print_integer_aux(bigsep, buf, units);
    buf.printf("%c", decsep);
    buf.printf("%02Zd", cents);
    switch (catala_language) {
    case Catala_lang_Fr: buf.printf(" €"); return;
    case Catala_lang_Pl: buf.printf(" PLN"); return;
    default: return;
    }
  }
  case DECIMAL: {
    int i;
    mpz_t n, rem;
    mpz_ptr denom;
    denom = mpq_denref((mpq_ptr)x.v);
    mpz_init_set(n, mpq_numref((mpq_ptr)x.v));
    mpz_init(rem);
    mpz_tdiv_qr(n, rem, n, denom);
    print_integer_aux(bigsep, buf, n);
    buf.printf("%c", decsep);
    mpz_abs(rem, rem);
    for (i = 0; i < catala_max_decimals; i++) {
      mpz_mul_ui(rem, rem, 10);
      mpz_tdiv_qr(n, rem, rem, denom);
      if (i && i % 3 == 0) buf.printf("%c", bigsep);
      buf.printf("%Zd", n);
      if (!mpz_sgn(rem)) break;
    }
    if (mpz_sgn(rem)) buf.printf("…");
    return;
  }
  case DATE:
    buf.printf("|%04d-%02d-%02d|", dc_date_year(x.v), dc_date_month(x.v), dc_date_day(x.v));
    return;
  case DURATION:
    buf.printf("[");
    if (dc_period_years(x.v)) {
      buf.printf ("%d ", dc_period_years(x.v));
      switch (catala_language) {
      case Catala_lang_En: buf.printf("year"); break;
      case Catala_lang_Fr: buf.printf("an"); break;
      case Catala_lang_Pl: buf.printf("rok"); break;
      };
      if (labs(dc_period_years(x.v)) > 1 && catala_language != Catala_lang_Pl)
        buf.printf("s");
      if (dc_period_months(x.v) ||  dc_period_days(x.v))
        buf.printf(", ");
    }
    if (dc_period_months(x.v)) {
      buf.printf ("%d ", dc_period_months(x.v));
      switch (catala_language) {
      case Catala_lang_En: buf.printf("month"); break;
      case Catala_lang_Fr: buf.printf("mois"); break;
      case Catala_lang_Pl: buf.printf("miesiac"); break;
      };
      if (labs(dc_period_months(x.v)) > 1 && catala_language == Catala_lang_En)
        buf.printf("s");
      if (dc_period_days(x.v))
        buf.printf(", ");
    }
    if (dc_period_days(x.v) ||
        (!dc_period_years(x.v) && !dc_period_months(x.v))) {
      buf.printf ("%d ", dc_period_days(x.v));
      switch (catala_language) {
      case Catala_lang_En: buf.printf("day"); break;
      case Catala_lang_Fr: buf.printf("jour"); break;
      case Catala_lang_Pl: buf.printf("dzien"); break;
      };
      if (labs(dc_period_days(x.v)) > 1 && catala_language != Catala_lang_Pl)
        buf.printf("s");
    }
    buf.printf("]");
    return;
  case POSITION: {
    CATALA_POSITION pos = x.v;
    buf.printf("%s:%d.%d-%d.%d",
               pos->filename,
               pos->start_line,
               pos->start_column,
               pos->end_line,
               pos->end_column);
    return;
  }
  case ARRAY: {
    const catala_array * a = x.v;
    buf.printf("[");
    buf.indent += 2;
    for (i = 0; i < a->size; i++) {
      buf.printf("\n% *s", buf.indent, "");
      catala_print(buf, embed(*x.t.contents.tarray, a->elements[i]));
      buf.printf(";");
    }
    buf.indent -= 2;
    if (i == 0) buf.printf("]");
    else buf.printf("\n% *s]", buf.indent, "");
    return;
  }
  case TUPLE: {
    const CATALA_TUPLE() a = x.v;
    buf.printf("(");
    buf.indent += 1;
    for (i = 0; i < x.t.contents.ttuple.size; i++) {
      const catala_type * t = x.t.contents.ttuple.elements[i];
      if (i > 0) buf.printf(", ");
      catala_print(buf, embed(*t, a[i].content));
    }
    buf.indent -= 1;
    buf.printf(")");
    return;
  }
  case STRUCT: {
    const void* const* a = x.v;
    buf.printf("%s {", x.t.contents.tstruct.name);
    buf.indent += 2;
    for (i = 0; i < x.t.contents.tstruct.size; i++) {
      buf.printf("\n% *s-- %s: ", buf.indent, "", x.t.contents.tstruct.fields[i].name);
      catala_print(buf, embed(x.t.contents.tstruct.fields[i].ty, a[i]));
    }
    buf.indent -= 2;
    if (i == 0) buf.printf("}");
    else buf.printf("\n% *s}", buf.indent, "");
    return;
  }
  case ENUM: {
    const struct catala_enum * e = x.v;
    const struct catala_label_type t = x.t.contents.tenum.cases[e->code];
    buf.printf("%s", t.name);
    if (t.ty.kind != UNIT) {
      switch (catala_language) {
      case Catala_lang_En: buf.printf(" content "); break;
      case Catala_lang_Fr: buf.printf(" contenu "); break;
      case Catala_lang_Pl: buf.printf(" typu "); break;
      };
      buf.indent +=2;
      catala_print(buf, embed(t.ty, e->payload));
      buf.indent -=2;
    }
    return;
  }
  case EXTERNAL:
    x.t.contents.texternal.print(buf, x.v); return;
  case FUNCTION:
    buf.printf("<function>"); return;
  case POLY:
    buf.printf("<poly>"); return;
  }
}
static void json_quote (struct catala_buf buf, const char* s) {
  buf.printf("\"");
  for (; *s; s++) {
    switch (*s) {
    case '"': buf.printf("\\\""); break;
    case '\\': buf.printf("\\\\"); break;
    case '\n': buf.printf("\\n"); break;
    case '\t': buf.printf("\\t"); break;
    case '\r': buf.printf("\\r"); break;
    default:
      if ((unsigned char)*s < 0x20) buf.printf("\\u%04x", (unsigned char)*s);
      else buf.printf("%c", *s);
    }
  }
  buf.printf("\"");
}

void catala_tojson (struct catala_buf buf, const catala_value x) {
  int i;
  switch (x.t.kind) {
  case UNINITIALIZED:
    buf.printf("\"???\""); return;
  case UNIT:
    buf.printf("{}"); return;
  case BOOL:
    buf.printf("%s", *(CATALA_BOOL)x.v ? "true" : "false"); return;
  case INTEGER:
    buf.printf("\"%Zd\"", x.v); return;
  case MONEY: {
    mpz_t units, cents;
    mpz_init(units), mpz_init(cents);
    mpz_tdiv_qr(units, cents, x.v, zconst_100);
    mpz_abs(units, units);
    mpz_abs(cents, cents);
    buf.printf("\"%s%Zd.%02Zd\"", mpz_sgn((mpz_ptr)x.v) < 0 ? "-" : "", units, cents);
    return;
  }
  case DECIMAL: {
    buf.printf("\"%Qd\"", x.v);
    return;
  }
  case DATE:
    buf.printf("\"%04d-%02d-%02d\"", dc_date_year(x.v), dc_date_month(x.v), dc_date_day(x.v));
    return;
  case DURATION:
    buf.printf("{\"years\":%d,\"months\":%d,\"days\":%d}", dc_period_years(x.v), dc_period_months(x.v), dc_period_days(x.v));
    return;
  case POSITION: {
    CATALA_POSITION pos = x.v;
    buf.printf("{\"file\":");
    json_quote(buf, pos->filename);
    buf.printf(",\"start\":{\"line\":%u,\"character\":%u},\"end\":{\"line\":%u,\"character\":%u}}",
               pos->start_line,
               pos->start_column,
               pos->end_line,
               pos->end_column);
    return;
  }
  case ARRAY: {
    const catala_array * a = x.v;
    buf.printf("[");
    for (i = 0; i < a->size; i++) {
      if (i > 0) buf.printf(",");
      catala_tojson(buf, embed(*x.t.contents.tarray, a->elements[i]));
    }
    buf.printf("]");
    return;
  }
  case TUPLE: {
    const CATALA_TUPLE() a = x.v;
    buf.printf("[");
    for (i = 0; i < x.t.contents.ttuple.size; i++) {
      const catala_type * t = x.t.contents.ttuple.elements[i];
      if (i > 0) buf.printf(",");
      catala_tojson(buf, embed(*t, a[i].content));
    }
    buf.printf("]");
    return;
  }
  case STRUCT: {
    const void* const* a = x.v;
    buf.printf("{");
    for (i = 0; i < x.t.contents.tstruct.size; i++) {
      if (i > 0) buf.printf(",");
      buf.printf("\"%s\":", x.t.contents.tstruct.fields[i].name);
      catala_tojson(buf, embed(x.t.contents.tstruct.fields[i].ty, a[i]));
    }
    buf.printf("}");
    return;
  }
  case ENUM: {
    const struct catala_enum * e = x.v;
    const struct catala_label_type t = x.t.contents.tenum.cases[e->code];
    if (t.ty.kind == UNIT)
      buf.printf("\"%s\"", t.name);
    else {
      buf.printf("{\"%s\":", t.name);
      catala_tojson(buf, embed(t.ty, e->payload));
      buf.printf("}", t.name);
    }
    return;
  }
  case EXTERNAL:
    if (x.t.contents.texternal.to_json)
      x.t.contents.texternal.to_json(buf, x.v);
    else
      buf.printf("\"<external:%s>\"", x.t.contents.texternal.name);
    return;
  case FUNCTION:
    buf.printf("\"<function>\""); return;
  case POLY:
    buf.printf("\"<poly>\""); return;
  }
}

void* catala_fromjson (const catala_type ty, const catala_code_position* pos, const char* bin) {
  int i;
  switch (ty.kind) {
  case UNINITIALIZED:
  case UNIT:
  case BOOL:
  case INTEGER:
  case MONEY:
  case DECIMAL:
  case DATE:
  case DURATION:
  case POSITION:
  case ARRAY:
  case TUPLE:
  case STRUCT:
  case ENUM:
    catala_error(catala_impossible, pos, 1, "todo (fromjson)");
  case EXTERNAL:
    if (ty.contents.texternal.from_json)
      return ty.contents.texternal.from_json(pos, bin);
    else {
      catala_error(catala_impossible, pos, 1,
                   "no implementation of from_json provided for this type");
    }
  case FUNCTION:
    catala_error(catala_impossible, pos, 1, "Functions cannot be read from JSON");
  case POLY:
    catala_error(catala_impossible, pos, 1, "Cannot import object of undetermined shape from JSON");
  }
  abort();
}

/*   - base embedded types -    */

const catala_type catala_type_unit = {UNIT};
const catala_type catala_type_bool = {BOOL};
const catala_type catala_type_integer = {INTEGER};
const catala_type catala_type_decimal = {DECIMAL};
const catala_type catala_type_money = {MONEY};
const catala_type catala_type_date = {DATE};
const catala_type catala_type_duration = {DURATION};
const catala_type catala_type_position = {POSITION};
const catala_type catala_type_function = {FUNCTION};
const catala_type catala_type_poly = {POLY};

const catala_type catala_type_array(const catala_type ty) {
  catala_type ret;
  ret.kind = ARRAY;
  ret.contents.tarray = catala_malloc(sizeof(catala_type));
  *ret.contents.tarray = ty;
  return ret;
}
const catala_type catala_type_tuple(int size, ...) {
  int i;
  va_list args;
  catala_type ret;
  ret.kind = TUPLE;
  ret.contents.ttuple.size = size;
  ret.contents.ttuple.elements = catala_malloc(size * sizeof(void*));
  va_start (args, size);
  for (i = 0; i < size; i++) {
    catala_type * ty = catala_malloc(sizeof (catala_type));
    *ty = va_arg(args, catala_type);
    ret.contents.ttuple.elements[i] = ty;
  }
  va_end(args);
  return ret;
}
const catala_type catala_type_struct
  (catala_type* ret,
   struct catala_label_type * fields,
   const char* name,
   int size, ...)
{
  int i;
  va_list args;
  ret->contents.tstruct.name = name;
  ret->contents.tstruct.size = size;
  ret->contents.tstruct.fields = fields;
  va_start (args, size);
  for (i = 0; i < size; i++) {
    fields[i].name = va_arg(args, char*);
    fields[i].ty = va_arg(args, catala_type);
  }
  va_end(args);
  ret->kind = STRUCT;
  return *ret;
}
const catala_type catala_type_enum
  (catala_type* ret,
   struct catala_label_type * cases,
   const char* name,
   int size, ...)
{
  int i;
  va_list args;
  ret->contents.tenum.name = name;
  ret->contents.tenum.size = size;
  ret->contents.tenum.cases = cases;
  va_start (args, size);
  for (i = 0; i < size; i++) {
    cases[i].name = va_arg(args, char*);
    cases[i].ty = va_arg(args, catala_type);
  }
  va_end(args);
  ret->kind = ENUM;
  return *ret;
}
const catala_type catala_type_undef = { UNINITIALIZED };
const catala_type catala_type_optional(const catala_type ty) {
  catala_type ret;
  ret.kind = ENUM;
  ret.contents.tenum.size = 2;
  ret.contents.tenum.cases = catala_malloc(2*sizeof(struct catala_label_type));
  ret.contents.tenum.cases[0].ty = catala_type_unit;
  ret.contents.tenum.cases[1].ty = ty;
  switch (catala_language) {
    case Catala_lang_En:
      ret.contents.tenum.name = "Optional";
      ret.contents.tenum.cases[0].name = "Absent";
      ret.contents.tenum.cases[1].name = "Present";
      break;
    case Catala_lang_Fr:
      ret.contents.tenum.name = "Optionnel";
      ret.contents.tenum.cases[0].name = "Absent";
      ret.contents.tenum.cases[1].name = "Présent";
      break;
    case Catala_lang_Pl:
      ret.contents.tenum.name = "Opcjonalny";
      ret.contents.tenum.cases[0].name = "Nieobecny";
      ret.contents.tenum.cases[1].name = "Obecny";
      break;
  }
  return ret;
}


/* --- Operators --- */

CATALA_BOOL o_not(CATALA_BOOL b)
{
  return CATALA_NEW_BOOL(! *b);
}

CATALA_INT o_length(const CATALA_ARRAY() arr)
{
  return catala_new_int(arr->size);
}

CATALA_INT o_getDay(CATALA_DATE date)
{
  return catala_new_int(dc_date_day(date));
}

CATALA_INT o_getMonth(CATALA_DATE date)
{
  return catala_new_int(dc_date_month(date));
}

CATALA_INT o_getYear(CATALA_DATE date)
{
  return catala_new_int(dc_date_year(date));
}

CATALA_DATE o_firstDayOfMonth(CATALA_DATE date)
{
  dc_date *ret = catala_malloc(sizeof(dc_date));
  dc_first_day_of_month(ret, date);
  return ret;
}

CATALA_DATE o_lastDayOfMonth(CATALA_DATE date)
{
  dc_date *ret = catala_malloc(sizeof(dc_date));
  dc_last_day_of_month(ret, date);
  return ret;
}

CATALA_INT o_minus_int (CATALA_INT x)
{
  CATALA_NEW_MPZ(ret);
  mpz_neg(ret, x);
  return ret;
}

CATALA_DEC o_minus_rat (CATALA_DEC x)
{
  CATALA_NEW_MPQ(ret);
  mpq_neg(ret, x);
  return ret;
}

CATALA_MONEY o_minus_mon (CATALA_MONEY x)
{
  CATALA_NEW_MPZ(ret);
  mpz_neg(ret, x);
  return ret;
}

CATALA_DURATION o_minus_dur (CATALA_DURATION dur)
{
  dc_period* ret = catala_malloc(sizeof(dc_period));
  dc_neg_period(ret, dur);
  return ret;
}

static void round_div(mpz_ptr ret, mpz_srcptr num, mpz_srcptr den)
{
  mpz_t den1;
  int sign;
  mpz_init(den1);
  sign = mpz_sgn(num) * mpz_sgn(den);
  mpz_abs(ret, num);
  mpz_abs(den1, den);
  /* if x = n/d, this is (2*n + d) / (2*d) */
  mpz_mul_ui(ret, ret, 2);
  mpz_add(ret, ret, den1);
  mpz_mul_ui(den1, den1, 2);
  /* round towards -inf */
  mpz_fdiv_q(ret, ret, den1);
  mpz_clear(den1);
  mpz_mul_si(ret, ret, sign);
  return;
}

CATALA_INT o_toint_rat (CATALA_DEC x)
{
  CATALA_NEW_MPZ(ret);
  mpz_tdiv_q(ret, mpq_numref(x), mpq_denref(x));
  return ret;
}

CATALA_INT o_toint_mon (CATALA_MONEY x)
{
  CATALA_NEW_MPZ(ret);
  round_div(ret, x, zconst_100);
  return ret;
}


CATALA_DEC o_torat_int (CATALA_INT x)
{
  CATALA_NEW_MPQ(ret);
  mpq_set_z(ret, x);
  return ret;
}

CATALA_DEC o_torat_mon (CATALA_MONEY x)
{
  CATALA_NEW_MPQ(ret);
  mpz_set(mpq_numref(ret), x);
  mpz_set_ui(mpq_denref(ret), 100);
  mpq_canonicalize(ret);
  return ret;
}



CATALA_MONEY o_tomoney_rat (CATALA_DEC x)
{
  CATALA_NEW_MPZ(ret);
  mpz_mul_ui(ret, mpq_numref(x), 100);
  round_div(ret, ret, mpq_denref(x));
  return ret;
}

CATALA_MONEY o_tomoney_int (CATALA_INT x)
{
  return o_tomoney_rat(o_torat_int(x));
}

CATALA_DEC o_round_rat (CATALA_DEC x)
{
  CATALA_NEW_MPQ(ret);
  round_div(mpq_numref(ret), mpq_numref(x), mpq_denref(x));
  return ret;
}

CATALA_MONEY o_round_mon (CATALA_MONEY x)
{
  CATALA_NEW_MPZ(ret);
  round_div(ret, x, zconst_100);
  mpz_mul_ui(ret, ret, 100);
  return ret;
}

CATALA_BOOL o_and (CATALA_BOOL x1, CATALA_BOOL x2)
{
  return CATALA_NEW_BOOL(*x1 && *x2);
}

CATALA_BOOL o_or (CATALA_BOOL x1, CATALA_BOOL x2)
{
  return CATALA_NEW_BOOL(*x1 || *x2);
}

CATALA_BOOL o_xor (CATALA_BOOL x1, CATALA_BOOL x2)
{
  return CATALA_NEW_BOOL(*x1 != *x2);
}

CATALA_INT o_add_int_int (CATALA_INT x1, CATALA_INT x2)
{
  CATALA_NEW_MPZ(ret);
  mpz_add(ret, x1, x2);
  return ret;
}

CATALA_DEC o_add_rat_rat (CATALA_DEC x1, CATALA_DEC x2)
{
  CATALA_NEW_MPQ(ret);
  mpq_add(ret, x1, x2);
  return ret;
}

CATALA_MONEY o_add_mon_mon (CATALA_MONEY x1, CATALA_MONEY x2)
{
  CATALA_NEW_MPZ(ret);
  mpz_add(ret, x1, x2);
  return ret;
}

CATALA_DATE o_add_dat_dur (dc_date_rounding mode,
                           const catala_code_position* pos,
                           CATALA_DATE x1,
                           CATALA_DURATION x2)
{
  dc_date *ret = catala_malloc(sizeof(dc_date));
  if (dc_add_dates(ret, mode, x1, x2) != dc_ok)
    catala_error(catala_date_error, pos, 1,
                 "ambiguous date computation with no rounding mode specified");
  return ret;
}

CATALA_DURATION o_add_dur_dur (CATALA_DURATION x1, CATALA_DURATION x2)
{
  dc_period *ret = catala_malloc(sizeof(dc_period));
  dc_add_periods(ret, x1, x2);
  return ret;
}

CATALA_INT o_sub_int_int (CATALA_INT x1, CATALA_INT x2)
{
  CATALA_NEW_MPZ(ret);
  mpz_sub(ret, x1, x2);
  return ret;
}

CATALA_DEC o_sub_rat_rat (CATALA_DEC x1, CATALA_DEC x2)
{
  CATALA_NEW_MPQ(ret);
  mpq_sub(ret, x1, x2);
  return ret;
}

CATALA_MONEY o_sub_mon_mon (CATALA_MONEY x1, CATALA_MONEY x2)
{
  CATALA_NEW_MPZ(ret);
  mpz_sub(ret, x1, x2);
  return ret;
}

CATALA_DURATION o_sub_dat_dat (CATALA_DATE x1, CATALA_DATE x2)
{
  dc_period *ret = catala_malloc(sizeof(dc_period));
  dc_sub_dates(ret, x1, x2);
  return ret;
}

CATALA_DATE o_sub_dat_dur (dc_date_rounding mode,
                           const catala_code_position* pos,
                           CATALA_DATE x1, CATALA_DURATION x2)
{
  dc_period dur;
  dc_date *ret = catala_malloc(sizeof(dc_date));
  dc_neg_period(&dur, x2);
  if (dc_add_dates(ret, mode, x1, &dur) != dc_ok)
    catala_error(catala_date_error, pos, 1,
                 "ambiguous date computation with no rounding mode specified");
  return ret;
}

CATALA_DURATION o_sub_dur_dur (CATALA_DURATION x1, CATALA_DURATION x2)
{
  dc_period *ret = catala_malloc(sizeof(dc_period));
  dc_sub_periods(ret, x1, x2);
  return ret;
}

CATALA_INT o_mult_int_int (CATALA_INT x1, CATALA_INT x2)
{
  CATALA_NEW_MPZ(ret);
  mpz_mul(ret, x1, x2);
  return ret;
}

CATALA_DEC o_mult_rat_rat (CATALA_DEC x1, CATALA_DEC x2)
{
  CATALA_NEW_MPQ(ret);
  mpq_mul(ret, x1, x2);
  return ret;
}

CATALA_MONEY o_mult_mon_int (CATALA_MONEY x1, CATALA_INT x2)
{
  CATALA_NEW_MPZ(ret);
  mpz_mul(ret, x1, x2);
  return ret;
}

CATALA_MONEY o_mult_mon_rat (CATALA_MONEY x1, CATALA_DEC x2)
{
  CATALA_NEW_MPZ(ret);
  mpz_mul(ret, x1, mpq_numref(x2));
  round_div(ret, ret, mpq_denref(x2));
  return ret;
}

CATALA_DURATION o_mult_dur_int (CATALA_DURATION x1, CATALA_INT x2)
{
  const signed long int mult = mpz_get_si(x2);
  dc_period *ret = catala_malloc(sizeof(dc_period));
  dc_mul_periods(ret, x1, mult);
  return ret;
}

CATALA_DEC o_div_int_int (const catala_code_position* pos,
                          CATALA_INT x1,
                          CATALA_INT x2)
{
  CATALA_NEW_MPQ(ret);
  if (mpz_sgn(x2) == 0)
    catala_error(catala_division_by_zero, pos, 1, NULL);
  mpz_set(mpq_numref(ret), x1);
  mpz_set(mpq_denref(ret), x2);
  mpq_canonicalize(ret);
  return ret;
}

CATALA_DEC o_div_rat_rat (const catala_code_position* pos,
                          CATALA_DEC x1,
                          CATALA_DEC x2)
{
  CATALA_NEW_MPQ(ret);
  if (mpq_sgn(x2) == 0)
    catala_error(catala_division_by_zero, pos, 1, NULL);
  mpq_div(ret, x1, x2);
  return ret;
}

CATALA_DEC o_div_mon_mon (const catala_code_position* pos,
                          CATALA_MONEY x1,
                          CATALA_MONEY x2)
{
  CATALA_NEW_MPQ(ret);
  if (mpz_sgn(x2) == 0)
    catala_error(catala_division_by_zero, pos, 1, NULL);
  mpz_set(mpq_numref(ret), x1);
  mpz_set(mpq_denref(ret), x2);
  mpq_canonicalize(ret);
  return ret;
}

CATALA_MONEY o_div_mon_int (const catala_code_position* pos,
                            CATALA_MONEY x1,
                            CATALA_INT x2)
{
  CATALA_NEW_MPZ(ret);
  if (mpz_sgn(x2) == 0)
    catala_error(catala_division_by_zero, pos, 1, NULL);
  round_div(ret, x1, x2);
  return ret;
}

CATALA_MONEY o_div_mon_rat (const catala_code_position* pos,
                            CATALA_MONEY x1,
                            CATALA_DEC x2)
{
  CATALA_NEW_MPZ(ret);
  if (mpq_sgn(x2) == 0)
    catala_error(catala_division_by_zero, pos, 1, NULL);
  mpz_mul(ret, x1, mpq_denref(x2));
  round_div(ret, ret, mpq_numref(x2));
  return ret;
}

CATALA_DEC o_div_dur_dur (const catala_code_position* pos,
                          CATALA_DURATION x1,
                          CATALA_DURATION x2)
{
  long int days1, days2 = 0;
  CATALA_NEW_MPQ(ret);
  if (dc_period_to_days(&days1, x1) != dc_ok ||
      dc_period_to_days(&days2, x2) != dc_ok)
    catala_error(catala_date_error, pos, 1, "dividing durations that are not in days");
  if (days2 == 0)
    catala_error(catala_division_by_zero, pos, 1, NULL);
  mpz_set_si(mpq_numref(ret), days1);
  mpz_set_si(mpq_denref(ret), days2);
  mpq_canonicalize(ret);
  return ret;
}

CATALA_BOOL o_eq(const catala_type ty, const catala_code_position* pos,
                 const void* x1, const void* x2) {
  return CATALA_NEW_BOOL(catala_equal(ty, pos, x1, x2));
}

CATALA_BOOL o_lt (const catala_type ty, const catala_code_position* pos,
                  const void* x1, const void* x2) {
  return CATALA_NEW_BOOL(catala_compare(ty, pos, x1, x2) < 0);
}

CATALA_BOOL o_lte (const catala_type ty, const catala_code_position* pos,
                   const void* x1, const void* x2) {
  return CATALA_NEW_BOOL(catala_compare(ty, pos, x1, x2) <= 0);
}

CATALA_BOOL o_gt (const catala_type ty, const catala_code_position* pos,
                  const void* x1, const void* x2) {
  return CATALA_NEW_BOOL(catala_compare(ty, pos, x1, x2) > 0);
}

CATALA_BOOL o_gte (const catala_type ty, const catala_code_position* pos,
                   const void* x1, const void* x2) {
  return CATALA_NEW_BOOL(catala_compare(ty, pos, x1, x2) >= 0);
}

const CATALA_ARRAY(X) o_filter (const catala_closure* cls, const CATALA_ARRAY(X) x)
{
  int i;
  CATALA_BOOL (*f)(const CLOSURE_ENV, const void*) =
    (CATALA_BOOL(*)(const CLOSURE_ENV, const void*))cls->funcp;
  catala_array* ret = catala_malloc(sizeof(catala_array));
  ret->size = 0;
  ret->elements = catala_malloc(x->size * sizeof(void*));
  for (i=0; i < x->size; i++) {
    CATALA_BOOL cond = f (cls->env, x->elements[i]);
    if (cond == CATALA_TRUE)
      ret->elements[ret->size++] = x->elements[i];
  }
  return ret;
}

const CATALA_ARRAY(Y) o_map (const catala_closure* cls, const CATALA_ARRAY(X) x)
{
  int i;
  void* (*f)(const CLOSURE_ENV, const void*) =
    (void* (*)(const CLOSURE_ENV, const void*))cls->funcp;
  catala_array* ret = catala_malloc(sizeof(catala_array));
  ret->size = x->size;
  ret->elements = catala_malloc(x->size * sizeof(void*));
  for (i=0; i < x->size; i++)
    ret->elements[i] = f (cls->env, x->elements[i]);
  return ret;
}

const void* o_fold (const catala_closure* cls,
                    const void* init, const CATALA_ARRAY(X) x)
{
  int i;
  const void* acc = init;
  void* (*f)(const CLOSURE_ENV, const void*, const void*) =
    (void* (*)(const CLOSURE_ENV, const void*, const void*))cls->funcp;
  for (i=0; i < x->size; i++)
    acc = f (cls->env, acc, x->elements[i]);
  return acc;
}

const CATALA_OPTION(X) o_reduce (const catala_closure* cls, const CATALA_ARRAY(X) x)
{
  int i;
  const void* acc;
  void* (*f)(const CLOSURE_ENV, const void*, const void*) =
    (void* (*)(const CLOSURE_ENV, const void*, const void*))cls->funcp;
  if (x->size == 0) return CATALA_NONE;
  acc = x->elements[0];
  for (i=1; i < x->size; i++)
    acc = f (cls->env, acc, x->elements[i]);
  return catala_some(acc);
}

const CATALA_OPTION(X) o_find (const catala_closure* cls, const CATALA_ARRAY(X) x)
{
  int i;
  const void* acc;
  CATALA_BOOL (*f)(const CLOSURE_ENV, const void*) =
    (CATALA_BOOL (*)(const CLOSURE_ENV, const void*))cls->funcp;
  for (i=0; i < x->size; i++)
    if (f (cls->env, x->elements[i]) == CATALA_TRUE)
      return catala_some(x->elements[i]);
  return CATALA_NONE;
}

const CATALA_ARRAY(Z) o_map2 (const catala_code_position* pos,
                        const catala_closure* cls,
                        const CATALA_ARRAY(X) x,
                        const CATALA_ARRAY(Y) y)
{
  int i;
  void* (*f)(const CLOSURE_ENV, const void*, const void*) =
    (void* (*)(const CLOSURE_ENV, const void*, const void*))cls->funcp;
  catala_array* ret = catala_malloc(sizeof(catala_array));
  if (x->size != y->size)
    catala_error(catala_not_same_length, pos, 1, NULL);
  ret->size = x->size;
  ret->elements = catala_malloc(ret->size * sizeof(void*));
  for (i=0; i < x->size; i++)
    ret->elements[i] = f (cls->env, x->elements[i], y->elements[i]);
  return ret;
}

const CATALA_ARRAY(Z) o_concat (const CATALA_ARRAY(X) x,
                                const CATALA_ARRAY(Y) y)
{
  int i;
  catala_array* ret = catala_malloc(sizeof(catala_array));
  ret->size = x->size + y->size;
  ret->elements = catala_malloc(ret->size * sizeof(void*));
  for (i=0; i < x->size; i++)
    ret->elements[i] = x->elements[i];
  for (; i < ret->size; i++)
    ret->elements[i] = y->elements[i - x->size];
  return ret;
}

/* -- Implementation of merge sort -- */
/* (Catala requires a stable sort, and the libc's qsort() doesn't have this
   guarantee) */

void catala_merge(const catala_type ty, const catala_code_position* pos,
           const catala_closure* proj_cls,
           CATALA_ARRAY(X) arr, int start, int mid, int end, int sign)
{
  const void * value;
  int index;
  int start2 = mid + 1;
  void* (*proj)(const CLOSURE_ENV, const void*) =
    (void* (*)(const CLOSURE_ENV, const void*))proj_cls->funcp;
  if (sign *
      catala_compare(ty, pos, proj(proj_cls->env, arr->elements[mid]), proj(proj_cls->env, arr->elements[start2])) <= 0)
    return;
  while (start <= mid && start2 <= end)
    {
      if (sign *
          catala_compare(ty, pos, proj(proj_cls->env, arr->elements[start]), proj(proj_cls->env, arr->elements[start2])) <= 0)
        start++;
      else
        {
          value = arr->elements[start2];
          index = start2;
          while (index != start)
            {
              arr->elements[index] = arr->elements[index - 1];
              index--;
            }
          arr->elements[start] = value;
          start++;
          mid++;
          start2++;
        }
    }
}
void catala_mergeSort(const catala_type ty, const catala_code_position* pos,
               const catala_closure* proj_cls,
               CATALA_ARRAY(X) arr, int l, int r, int sign)
{
  int m;
  if (l < r)
    {
      m = l + (r - l) / 2;
      catala_mergeSort(ty, pos, proj_cls, arr, l, m, sign);
      catala_mergeSort(ty, pos, proj_cls, arr, m + 1, r, sign);
      catala_merge(ty, pos, proj_cls, arr, l, m, r, sign);
    }
}

const CATALA_ARRAY(X) o_sort_asc
  (const catala_type ty, const catala_code_position* pos,
   const catala_closure* proj_cls,
   const CATALA_ARRAY(X) arr)
{
  int i;
  catala_array* ret = catala_malloc(sizeof(catala_array));
  ret->size = arr->size;
  ret->elements = catala_malloc(arr->size * sizeof(void *));
  memcpy(ret->elements, arr->elements, arr->size * sizeof(void *));
  catala_mergeSort(ty, pos, proj_cls, ret, 0, arr->size - 1, 1);
  return ret;
}

const CATALA_ARRAY(X) o_sort_desc
  (const catala_type ty, const catala_code_position* pos,
   const catala_closure* proj_cls,
   const CATALA_ARRAY(X) arr)
{
  int i;
  catala_array* ret = catala_malloc(sizeof(catala_array));
  ret->size = arr->size;
  ret->elements = catala_malloc(arr->size * sizeof(void *));
  memcpy(ret->elements, arr->elements, arr->size * sizeof(void *));
  catala_mergeSort(ty, pos, proj_cls, ret, 0, arr->size - 1, -1);
  return ret;
}

/* -- Basic constructors, exceptions handling and init -- */

const catala_option catala_none = {catala_option_none, NULL};

const CATALA_OPTION(X) catala_some (const void* x) {
  catala_option* ret;
  ret = catala_malloc(sizeof(catala_option));
  ret->code = catala_option_some;
  ret->payload = x;
  return ret;
}

CATALA_BOOL catala_isnone (const CATALA_OPTION() opt)
{
  return CATALA_NEW_BOOL(opt->code == catala_option_none);
}

const CATALA_EXN(_) handle_exceptions
  (const CATALA_ARRAY(const CATALA_EXN) e)
{
  int i, j;
  unsigned int size = e->size;
  const CATALA_EXN(_) * excs = (const CATALA_OPTION() *)e->elements;
  for (i = 0; i < size && excs[i]->code == catala_option_none; i++) {}
  if (i >= size) return CATALA_NONE;
  for(j = i + 1; j < size && excs[j]->code == catala_option_none; j++) {}
  if (j < size) {
    int k, count;
    catala_code_position * pos =
      catala_malloc (size * sizeof(catala_code_position));
    pos[0] = *(catala_code_position *)((CATALA_TUPLE(_))(excs[i]->payload))[1].content;
    for (k = j, count = 1; k < size; k++)
      if (excs[k]->code == catala_option_some)
        pos[count++] = *(catala_code_position *)((CATALA_TUPLE(_))(excs[k]->payload))[1].content;
    catala_error(catala_conflict, pos, count, NULL);
  }
  return excs[i];
}


void* (*error_handler)(const struct catala_error *) = NULL;

void register_error_handler(void* (*f)(const struct catala_error *)){
  error_handler = f;
}


void catala_set_lang (enum catala_language lg) {
  catala_language = lg;
}

void set_max_decimals (int n) {
  catala_max_decimals = n;
}

void catala_init(void)
{
  mpz_init_set_ui(zconst_100, 100);
  mp_set_memory_functions(&catala_malloc,&catala_realloc,&catala_free);
  catala_persistent_malloc_mode_on = 0;
}

void* catala_do(void* (*f)(void))
{
  void* retval;
  catala_init();
  if (setjmp(catala_error_jump_buffer)) {
    char *error_kind;
    int i;
    const catala_code_position * pos = catala_error_raised.position;
    if (error_handler != NULL) {
      return error_handler(&catala_error_raised);
    }
    switch (catala_error_raised.code) {
    case catala_assertion_failed:
      error_kind = "Assertion failure";
      break;
    case catala_no_value:
      error_kind = "No value provided";
      break;
    case catala_conflict:
      error_kind = "Conflict between exceptions";
      break;
    case catala_division_by_zero:
      error_kind = "Division by zero";
      break;
    case catala_list_empty:
      error_kind = "Empty list";
      break;
    case catala_not_same_length:
      error_kind = "List lengths not matching";
      break;
    case catala_uncomparable_values:
      error_kind = "Attempting to compare values with uncomparable types";
      break;
    case catala_date_error:
      error_kind = "Date computation error";
      break;
    case catala_impossible:
      error_kind = "\"impossible\" computation reached";
      break;
    case catala_malloc_error:
      error_kind = "Out of memory";
      break;
    }
    /* Prints in the same format as the OCaml runtime. The messages differ though. */
    fprintf(stderr, "\033[1;31m[ERROR]\033[m ");
    for (i = 0; i < catala_error_raised.nb_positions; i++) {
      if (pos[i].filename)
        fprintf(stderr, "%s %s:%d.%d-%d.%d",
                i == 0 ? "At" : ",",
                pos[i].filename,
                pos[i].start_line,
                pos[i].start_column,
                pos[i].end_line,
                pos[i].end_column);
    }
    fprintf(stderr, "%s%s", i > 0 ? ": " : "", error_kind);
    if (catala_error_raised.note)
      fprintf(stderr, ". %s", catala_error_raised.note);
    fprintf(stderr, "\n");
    return NULL;
  }
  has_jump_buffer = 1;
  retval = f();
  has_jump_buffer = 0;
  return retval;
}

/* ---- Deep copy helpers ---- */

/* Free */

void catala_free_unit (CATALA_UNIT u) {
  /* Unit is a static value, no need to free it. */
  return;
}

void catala_free_bool (CATALA_BOOL b) {
  /* Booleans are static values, no need to free them. */
  return;
}

void catala_free_int (CATALA_INT i) {
  mpz_clear((mpz_ptr)i);
  free((void*)i);
  return;
}

void catala_free_dec (CATALA_DEC d) {
  mpq_clear((mpq_ptr)d);
  free((void*)d);
  return;
}

void catala_free_money (CATALA_MONEY m) {
  mpz_clear((mpz_ptr)m);
  free((void*)m);
  return;  
}

void catala_free_date(CATALA_DATE d) {
  free((dc_date*)d);
  return;
}

void catala_free_duration(CATALA_DURATION d) {
  free((dc_period*)d);
  return;
}

void catala_free_position(CATALA_POSITION p) {
  free((char*)p->filename);
  free((catala_code_position*)p);
  return;
}

void catala_free_ext(void* v, struct catala_texternal ext) {
  ext.free(v);
  return;
}

void catala_deep_free_internal(catala_value x) {
  if (!x.v) return;
  switch (x.t.kind) {
  case UNINITIALIZED: { break; }
  case UNIT: {
    catala_free_unit(x.v);
    break;
  }
  case BOOL: {
    catala_free_bool(x.v);
    break;
  }
  case INTEGER: {
    catala_free_int(x.v);
    break;
  }
  case MONEY: {
    catala_free_money(x.v);
    break;
  }
  case DECIMAL: {
    catala_free_dec(x.v);
    break;
  }
  case DATE: {
    catala_free_date(x.v);
    break;
  }
  case DURATION: {
    catala_free_duration(x.v);
    break;
  }
  case POSITION: {
    catala_free_position(x.v);
    break;
  }
  case ARRAY: {
    const catala_type* elts_typ = x.t.contents.tarray;
    catala_array* v = (catala_array*)x.v;
    int i;
    for(i = 0; i < v->size; i++) {
      catala_deep_free_internal(embed(*elts_typ, v->elements[i]));
    }
    free(v->elements);
    free(v);
    break;
  }
  case TUPLE: {
    const int size = x.t.contents.ttuple.size;
    tuple_element* v = (tuple_element*) x.v;
    int i;
    for (i = 0; i < size; i++) {
      const catala_type* elt_typ = x.t.contents.ttuple.elements[i];
      catala_deep_free_internal(embed(*elt_typ, v[i].content));
    }
    free(v);
    break;
  }
  case STRUCT: {
    const int size = x.t.contents.tstruct.size;
    void** v = (void**)x.v;
    int i;
    for (i = 0; i < size; i++) {
      catala_deep_free_internal(embed(x.t.contents.tstruct.fields[i].ty, v[i]));
    }
    free(v);
    break;
  }
  case ENUM: {
    struct catala_enum* v = (struct catala_enum*) x.v; 
    const int code = v->code;
    const catala_type t = x.t.contents.tenum.cases[code].ty;
    catala_deep_free_internal(embed(t, v->payload));
    free(v);
    break;
  }
  case EXTERNAL: {
    catala_free_ext((void*)x.v, x.t.contents.texternal);
    break;
  }
  case FUNCTION:
  case POLY:
  default:
    break;
  }
  return;
}

static void catala_deep_free_type(catala_type *t) {
  int i;
  switch (t->kind) {
  case ARRAY: {
    catala_deep_free_type(t->contents.tarray);
    free(t->contents.tarray);
    break;
  }
  case TUPLE: {
    for (i = 0; i < t->contents.ttuple.size; i++) {
      catala_deep_free_type((catala_type*)t->contents.ttuple.elements[i]);
      free((void*)t->contents.ttuple.elements[i]);
    }
    free(t->contents.ttuple.elements);
    break;
  }
  case STRUCT: {
    for (i = 0; i < t->contents.tstruct.size; i++)
      catala_deep_free_type(&t->contents.tstruct.fields[i].ty);
    free(t->contents.tstruct.fields);
    break;
  }
  case ENUM: {
    for (i = 0; i < t->contents.tenum.size; i++)
      catala_deep_free_type(&t->contents.tenum.cases[i].ty);
    free(t->contents.tenum.cases);
    break;
  }
  default: break;
  }
  return;
}

void catala_deep_free(catala_value x) {
  catala_set_persistent_malloc();
  catala_deep_free_internal(x);
  catala_deep_free_type(&x.t);
  catala_unset_persistent_malloc();
}

/* Copy */

#define FAIL_COPY(ret) do { \
    *ret = NULL;       \
    return 0;	       \
  } while(0)

int catala_copy_unit (void **ret, CATALA_UNIT u) {
  if (!u) { *ret = NULL; return 1; }
  *ret = (void*)CATALA_UNITVAL;
  return 1;
}

int catala_copy_bool (const int **ret, CATALA_BOOL b) {
  if (!b) { *ret = NULL; return 1; }
  *ret = *b ? CATALA_TRUE : CATALA_FALSE;
  return 1;
}

int catala_copy_int (mpz_ptr *ret, const CATALA_INT i) {
  *ret = catala_malloc(sizeof(__mpz_struct));
  if (!*ret) FAIL_COPY(ret);
  mpz_init_set(*ret, i);
  return 1;
}

int catala_copy_dec (mpq_ptr *ret, const CATALA_DEC d) {
  *ret = catala_malloc(sizeof(__mpq_struct));
  if (!*ret) FAIL_COPY(ret);
  mpq_init(*ret);
  mpq_set(*ret, d);
  return 1;  
}

int catala_copy_money (mpz_ptr *ret, const CATALA_MONEY m) {
  *ret = catala_malloc(sizeof(__mpz_struct));
  if (!*ret) FAIL_COPY(ret);
  mpz_init_set(*ret, m);
  return 1;
}

int catala_copy_date(dc_date **ret, CATALA_DATE d)
{
  int success;
  if (!d) { *ret = NULL; return 1; }
  *ret = catala_malloc(sizeof(dc_date));
  if (!*ret) FAIL_COPY(ret);
  success = dc_make_date(*ret, dc_date_year(d), dc_date_month(d), dc_date_day(d));
  if (!success) {
    free(*ret);
    FAIL_COPY(ret);
  }
  return 1;
}

int catala_copy_duration(dc_period **ret, CATALA_DURATION d)
{
  if (!d) { *ret = NULL; return 1; }
  *ret = catala_malloc(sizeof(dc_period));
  if (!*ret) FAIL_COPY(ret); 
  dc_make_period(*ret, dc_period_years(d),dc_period_months(d),dc_period_days(d));
  return 1;
}


int catala_copy_position(catala_code_position **ret, CATALA_POSITION p) {
  char* filename;
  size_t len;
  if (!p) { *ret = NULL; return 1; }
  *ret = (catala_code_position*)catala_malloc(sizeof(catala_code_position));
  if (!*ret) FAIL_COPY(ret);
  if (p->filename) {
    len = strlen(p->filename) + 1;
    filename = (char*)catala_malloc(sizeof(char) * len);
    if (!filename) {
      free(*ret);
      FAIL_COPY(ret);
    }
    strcpy(filename, p->filename);
  } 
  else 
    filename = NULL;
  (*ret)->filename = filename;
  (*ret)->start_line = p->start_line;
  (*ret)->start_column = p->start_column;
  (*ret)->end_line = p->end_line;
  (*ret)->end_column = p->end_column;
  return 1;
}

int catala_copy_ext(void **ret, const void* value, const struct catala_texternal ext) {
  return ext.copy(ret, value);
}

int catala_deep_copy_void(void** ret, const catala_value x) {
  switch (x.t.kind) {
  case UNINITIALIZED: { *ret = NULL; break; }
  case UNIT: {
    if (!catala_copy_unit(ret, x.v))
      FAIL_COPY(ret);
    break;
  }
  case BOOL: {
    if (!x.v || !catala_copy_bool((const int**)ret, x.v))
      FAIL_COPY(ret);
    break;
  }
  case INTEGER: {
    if (!x.v || !catala_copy_int((mpz_ptr *)ret, x.v))
      FAIL_COPY(ret);
    break;
  }
  case MONEY: {
    if (!x.v || !catala_copy_money((mpz_ptr *)ret, x.v))
      FAIL_COPY(ret);
    break;
  }
  case DECIMAL: {
    if (!x.v || !catala_copy_dec ((mpq_ptr *)ret, x.v))
      FAIL_COPY(ret);
    break;
  }
  case DATE: {
    if (!x.v || !catala_copy_date((dc_date **)ret, x.v))
      FAIL_COPY(ret);
    break;
  }
  case DURATION: {
    if (!x.v || !catala_copy_duration((dc_period **)ret, x.v))
      FAIL_COPY(ret);
    break;
  }
  case POSITION: {
    if (!x.v || !catala_copy_position((catala_code_position **)ret, x.v))
      FAIL_COPY(ret);
    break;
  }
  case ARRAY: {
    const catala_type* elts_typ = x.t.contents.tarray;
    const catala_array* v = (catala_array*)x.v;
    catala_array* arr;
    int size, i, j;
    void** elts;
    if (!v) FAIL_COPY(ret);
    size = v->size;
    if (!(v->elements) && size > 0) FAIL_COPY(ret);
    arr = (catala_array*)catala_malloc(sizeof(catala_array));
    if (!arr) FAIL_COPY(ret);
    elts = (void**)catala_malloc(sizeof(void*) * size);
    if (!elts && size > 0) {
      free(arr);
      FAIL_COPY(ret);
    }
    for (i = 0; i < size; i++) {
      int success = catala_deep_copy_void(&elts[i],embed(*elts_typ, v->elements[i]));
      if (!success) {
	for (j = 0; j < i; j++) {
	  catala_deep_free_internal(embed(*elts_typ, elts[j]));
	}
	free(elts);
	free(arr);
	FAIL_COPY(ret);
      }
    }
    arr->size = size;
    arr->elements = (const void **)elts;
    *ret = (void*)arr;
    break;
  }
  case TUPLE: {
    const int size = x.t.contents.ttuple.size;
    const tuple_element* v = (tuple_element*) x.v;
    const catala_type* elt_typ;
    tuple_element* tup;
    int i, j;
    if (!v) FAIL_COPY(ret);
    if (size < 0) FAIL_COPY(ret);
    tup = catala_malloc(size * sizeof(tuple_element));
    if (!tup && size > 0) FAIL_COPY(ret);
    for (i = 0; i < size; i++) {
      int success;
      void* content;
      elt_typ = x.t.contents.ttuple.elements[i];
      success = catala_deep_copy_void(&content,embed(*elt_typ, v[i].content));
      if (!success) {
        for (j = 0; j < i; j++) {
          elt_typ = x.t.contents.ttuple.elements[j];
          catala_deep_free_internal(embed(*elt_typ, tup[j].content));
        }
        free(tup);
        FAIL_COPY(ret);	
      }
      tup[i].content = content;
    }
    *ret = (void*)tup;
    break;
  }
  case STRUCT: {
    const int size = x.t.contents.tstruct.size;
    const void* const* v = x.v;
    void** str;
    int i, j;
    if (!v) FAIL_COPY(ret);
    str = (void**) catala_malloc(sizeof(void*) * size);
    if (!str && size > 0) FAIL_COPY(ret);
    for (i = 0; i < size; i++) {
      int success = catala_deep_copy_void(&str[i],embed(x.t.contents.tstruct.fields[i].ty, v[i]));
      if (!success) {
	for (j = 0; j < i; j++) {
	  catala_deep_free_internal(embed(x.t.contents.tstruct.fields[j].ty, str[j]));
	}
	free(str);
        FAIL_COPY(ret);
      }
    }
    *ret = str;
    break;
  }
  case ENUM: {
    const struct catala_enum* v = (struct catala_enum*)x.v; 
    struct catala_enum *e;
    if (!v) FAIL_COPY(ret);
    e = (struct catala_enum*)catala_malloc(sizeof(struct catala_enum));
    if (!e) FAIL_COPY(ret);
    e->code = v->code;
    if (
      !catala_deep_copy_void(
        &(e->payload),
        embed(x.t.contents.tenum.cases[v->code].ty, v->payload)
        )
      ) {
        free(e);
        FAIL_COPY(ret);
      }
    *ret = e;
    break;
  }
  case EXTERNAL: {
    int success;
    struct catala_texternal ext = x.t.contents.texternal;
    if (!x.v) FAIL_COPY(ret);
    success = catala_copy_ext((void**)ret, x.v, ext);
    if (!success) FAIL_COPY(ret);
    break;
  }
  case FUNCTION:
  case POLY:
  default: {
    *ret = NULL;
    break;
  }}
  return 1;
}

static int catala_deep_copy_type(catala_type* dst, const catala_type *src) {
  int i,j;
  if (!dst) return 0;
  switch (src->kind) {
  case ARRAY:
    dst->contents.tarray = catala_malloc(sizeof(catala_type));
    if (!dst->contents.tarray) return 0;
    if (!catala_deep_copy_type(dst->contents.tarray, src->contents.tarray)) { 
      free(dst->contents.tarray);
      return 0;
    }
    break;
  case TUPLE: {
    int size = src->contents.ttuple.size;
    const void** elts = catala_malloc(size * sizeof(void*));
    if (!elts && size > 0) return 0;
    dst->contents.ttuple.size = size;
    for (i = 0; i < size; i++) {
      catala_type* t = catala_malloc(sizeof(catala_type));
      if (!t || !catala_deep_copy_type(t, src->contents.ttuple.elements[i])) {
        free(t);
        for (j=0; j < i; j++) {
          catala_deep_free_type((catala_type*)elts[j]);
          free((catala_type*)elts[j]);
        }
        free(elts);
        return 0;
      }
      elts[i] = t;
    }
    dst->contents.ttuple.elements = elts;
    break;
  }
  case STRUCT: {
    int size;
    struct catala_label_type * fields;
    size = src->contents.tstruct.size;
    fields = catala_malloc(size * sizeof(struct catala_label_type));
    if (!fields) return 0;
    dst->contents.tstruct.size = size;
    dst->contents.tstruct.name = src->contents.tstruct.name;
    for(i = 0; i < size; i++) {
      fields[i].name = src->contents.tstruct.fields[i].name;
      if (!catala_deep_copy_type(&fields[i].ty, &src->contents.tstruct.fields[i].ty)) { 
        for (j = 0; j < i; j++)
          catala_deep_free_type(&fields[j].ty);
        free(fields);
        return 0;
      }
    }
    dst->contents.tstruct.fields = fields;
    break;
  }
  case ENUM: {
    int size;
    struct catala_label_type * cases;
    size = src->contents.tenum.size;
    cases = catala_malloc(size * sizeof(struct catala_label_type));
    if (!cases) return 0;
    dst->contents.tenum.size = size;
    dst->contents.tenum.name = src->contents.tenum.name;
    for(i = 0; i < size; i++) {
      cases[i].name = src->contents.tenum.cases[i].name;
      if (!catala_deep_copy_type(&cases[i].ty, &src->contents.tenum.cases[i].ty)) { 
        for (j = 0; j < i; j++)
          catala_deep_free_type(&cases[j].ty);
        free(cases);
        return 0;
      }
    }
    dst->contents.tenum.cases = cases;
    break;
  }
  default: {
    dst->contents = src->contents;
    break;
  }}
  dst->kind = src->kind;
  return 1;
}

static catala_value catala_deep_copy_internal(const catala_value x) {
  void* v;
  catala_value ret = {0};
  if (!catala_deep_copy_void(&v, x)) return ret;
  if (!catala_deep_copy_type(&ret.t, &x.t)) {
    catala_deep_free_internal(embed(x.t,v));
    return ret;
  }  
  ret.v = v;
  return ret;
}

catala_value catala_deep_copy(const catala_value x) {
  catala_value res;
  catala_set_persistent_malloc();
  res = catala_deep_copy_internal(x);
  catala_unset_persistent_malloc();
  return res;
}
