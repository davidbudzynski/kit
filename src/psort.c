/*
 * kit : Useful R Functions Implemented in C
 * Copyright (C) 2020-2025  Morgan Jacob
 * 
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 * 
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 * 
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

#include "kit.h"
#include <string.h>

#define KIT_PSORT_MAX_DEPTH 4096

static void *kit_psort_xmalloc(size_t n) {
  void *p = malloc(n);
  if (p == NULL && n > 0) error("Out of memory in 'psort/charToFact()'.");
  return p;
}
static void *kit_psort_xcalloc(size_t n, size_t sz) {
  void *p = calloc(n, sz);
  if (p == NULL && n > 0 && sz > 0) error("Out of memory in 'psort/charToFact()'.");
  return p;
}
#define KIT_PSORT_MALLOC(nbytes) kit_psort_xmalloc(nbytes)
#define KIT_PSORT_CALLOC(count, sz) kit_psort_xcalloc(count, sz)

static int kit_cmp_str_asc(const void *a, const void *b) {
  return strcmp(CHAR(*(const SEXP *) a), CHAR(*(const SEXP *) b));
}

static int kit_cmp_str_desc(const void *a, const void *b) {
  return strcmp(CHAR(*(const SEXP *) b), CHAR(*(const SEXP *) a));
}

#define HASHSTR(x) (HASH(((intptr_t) (x) & 0xffffffff), K))

#define STR_SORT   install("sort")
#define STR_ORDER  install("order")
#define STR_METHOD install("method")
#define STR_NALAST install("na.last")
#define STR_DECREA install("decreasing")
#define STR_FACTOR mkChar("factor")

static void recursiveRadix(const SEXP *restrict pans, const size_t k, size_t *restrict pos,
                           size_t *restrict incr, uint8_t *restrict test, SEXP tmp,
                           const SEXP *restrict ptmp, size_t start, size_t *restrict newpos,
                           bool rev) {
  if (k > KIT_PSORT_MAX_DEPTH) {
    size_t n = 0;
    for (uint16_t i = 0; i < 257; ++i) n += pos[i];
    qsort((SEXP *) pans + start, n, sizeof(SEXP), rev ? kit_cmp_str_desc : kit_cmp_str_asc);
    return;
  }
  for (int i = rev ? 256 : 1; rev ? i >= 1 : i <= 256; i += rev ? -1 : 1) {
    if (pos[i] ==  1) {
      start++; continue;
    }
    if (pos[i] > 1) {
      const size_t ct = pos[i];
      SEXP *npans = (SEXP*)pans + start;
      memset(incr, 0, 257*sizeof(size_t));
      for(size_t j = 0; j < ct; ++j) {
        test[j] = (uint8_t)(CHAR(npans[j])[k]);
        incr[++test[j]]++;
      }
      if (incr[1] == ct) {
        start += ct;
        continue;
      }
      if (rev) {
        newpos[256] = incr[256];
        for (int j = 255;  j >= 1; --j){
          newpos[j] = incr[j] + newpos[j+1];
        }
      } else {
        newpos[0] = incr[0];
        for (uint16_t j = 1;  j < 257; ++j){
          newpos[j] = incr[j] + newpos[j-1];
        }
      }
      for (size_t j = 0; j < ct; ++j){
        SET_STRING_ELT(tmp, --newpos[test[j]], npans[j]);
      }
      memcpy(npans, ptmp, ct*sizeof(SEXP));
      size_t maxLen=0;
      for (uint16_t j = 2; j < 257; ++j){
        if(incr[j] > maxLen) {
          maxLen = incr[j];
        }
      }
      if (maxLen > 1) {
        size_t *restrict secpos = (size_t*) KIT_PSORT_MALLOC(257*sizeof(size_t));
        recursiveRadix(pans, k+1, incr, newpos, test, tmp, ptmp, start, secpos, rev);
        free(secpos);
      }
      start += ct;
    }
  }
}

static SEXP rsort (SEXP x, bool rev) {
  const size_t len = XLENGTH(x);
  const SEXP *restrict px = STRING_PTR_RO(x);
  SEXP ans = PROTECT(allocVector(STRSXP, len));
  uint8_t nprotect = 1;

  uint8_t *restrict test = (uint8_t*) KIT_PSORT_MALLOC(len * sizeof(uint8_t));
  size_t *restrict pos = (size_t*) KIT_PSORT_CALLOC(257, sizeof(size_t));
  size_t *restrict incr = (size_t*) KIT_PSORT_MALLOC(257*sizeof(size_t));

  for (size_t i = 0; i < len; ++i){
    test[i] = (uint8_t)(CHAR(px[i])[0]);
    pos[++test[i]]++;
  }

  size_t maxLen=0;
  for (uint16_t i = 2; i < 257; ++i){
    if(pos[i] > maxLen) {
      maxLen = pos[i];
    }
  }

  if (rev) {
    incr[256] = pos[256];
    for (int i = 255; i >= 1 ; --i){
      incr[i] = pos[i] + incr[i+1];
    }
  } else {
    incr[0] = pos[0];
    for (uint16_t i = 1; i < 257 ; ++i){
      incr[i] = pos[i] + incr[i-1];
    }
  }

  for (size_t i = 0; i < len; ++i){
    SET_STRING_ELT(ans, --incr[test[i]], px[i]);
  }

  if (maxLen > 1) {
    SEXP tmp = PROTECT(allocVector(STRSXP, maxLen));
    nprotect++;
    size_t start = 0;
    size_t *restrict newpos = (size_t*) KIT_PSORT_MALLOC(257*sizeof(size_t));
    recursiveRadix(STRING_PTR_RO(ans), 1, pos, incr, test, tmp, STRING_PTR_RO(tmp), start, newpos, rev);
    free(newpos);
  }

  free(pos);
  free(test);
  free(incr);

  UNPROTECT(nprotect);
  return ans;
}

static SEXP dupVecSort(SEXP x) {
  const R_xlen_t n = xlength(x);
  int K = 8;
  size_t M = 256;
  size_t Mbase = 256;
  int Kbase = 8;
  const size_t n2 = 2U * (size_t) n;
  while (Mbase < n2) {
    Mbase *= 2;
    Kbase++;
  }
  R_xlen_t count = 0;
  size_t id = 0;
  int *restrict h = (int*)R_Calloc(M, int);
  int *restrict pans = (int*)R_Calloc(n, int);
  const SEXP *restrict px = STRING_PTR_RO(x);
  for (int i = 0; i < n; ++i) {
    id = HASHSTR(px[i]);
    while (h[id]) {
      if (px[h[id] - 1]==px[i]) {
        goto sbl;
      }
      id++;
      id %= M;
    }
    h[id] = (int) i + 1;
    pans[i]++;
    count++;
    KIT_GROW_STR();
    sbl:;
  }
  R_Free(h);
  SEXP indx = PROTECT(allocVector(STRSXP, count));
  R_xlen_t ct = 0;
  for (int i = 0; ct < count; ++i) {
    if (pans[i]) {
      SET_STRING_ELT(indx, ct++, px[i]);
    }
  }
  R_Free(pans);
  UNPROTECT(1);
  return indx;
}

static int *buildTable (SEXP x, size_t *Mout, int *Kout) {
  const R_xlen_t n = xlength(x);
  int K = 8;
  size_t M = 256;
  const size_t n2 = 2U * (size_t) n;
  while (M < n2) { M *= 2; K++;}
  *Mout = M;
  *Kout = K;
  size_t id = 0;
  int *h = (int*) KIT_PSORT_CALLOC(M, sizeof(int));
  const SEXP *restrict px = STRING_PTR_RO(x);
  for (int i = 0; i < n; ++i) {
    id = HASHSTR(px[i]);
    while (h[id]) {
      if (px[h[id] - 1]==px[i]) {
        goto bl; // # nocov
      }
      id++;
      id %= M;
    }
    h[id] = (int) i + 1;
    bl:;
  }
  return h;
}

/* Position of ptr in cmp via the hash table, or -1 when absent. Probing is
   bounded by the table size so a miss cannot loop forever; callers check
   for -1 outside any parallel region. */
static inline int kit_lookup_pos(SEXP ptr, const SEXP *restrict cmp, const int *lkpTbl,
                                 const size_t M, const int K) {
  size_t id = HASHSTR(ptr);
  for (size_t probe = 0; probe < M; ++probe) {
    const int slot = lkpTbl[id];
    if (slot == 0) return -1;
    if (cmp[slot - 1] == ptr) return slot - 1;
    id++; id %= M;
  }
  return -1;
}
#define LOOKUP_VAL(x) kit_lookup_pos((x), pvalSorted, lookupTable, tblM, tblK)

/* Evaluate in base so caller-defined sort()/order() cannot shadow these calls. */
static SEXP callToSort (SEXP x, const char* method) {
  SEXP call = PROTECT(allocVector(LANGSXP, 4));
  SETCAR(call, STR_SORT);
  
  SEXP s = CDR(call);
  SETCAR(s, x);
  SET_TAG(s, install("x"));
  
  s = CDR(s);
  SETCAR(s, PROTECT(mkString(method)));
  SET_TAG(s, STR_METHOD);
  
  s = CDR(s);
  SETCAR(s, ScalarLogical(0));
  SET_TAG(s, STR_NALAST);
  
  SEXP out = PROTECT(eval(call, R_BaseEnv));
  UNPROTECT(3);
  return out;
}

static SEXP callToSort2 (SEXP x, const char* method, const int desc, const int na) {
  SEXP call = PROTECT(allocVector(LANGSXP, 5));
  SETCAR(call, STR_SORT);
  
  SEXP s = CDR(call);
  SETCAR(s, x);
  SET_TAG(s, install("x"));
  
  s = CDR(s);
  SETCAR(s, PROTECT(mkString(method)));
  SET_TAG(s, STR_METHOD);
  
  s = CDR(s);
  SETCAR(s, ScalarLogical(na));
  SET_TAG(s, STR_NALAST);
  
  s = CDR(s);
  SETCAR(s, ScalarLogical(desc));
  SET_TAG(s, STR_DECREA);
  
  SEXP out = PROTECT(eval(call, R_BaseEnv));
  UNPROTECT(3);
  return out;
}

SEXP callToOrder (SEXP x, const char* method, bool desc, bool na) {
  SEXP call = PROTECT(allocVector(LANGSXP, 5));
  SETCAR(call, STR_ORDER);
  
  SEXP s = CDR(call);
  SETCAR(s, x);
  SET_TAG(s, install("..."));
  
  s = CDR(s);
  SETCAR(s, PROTECT(mkString(method)));
  SET_TAG(s, STR_METHOD);
  
  s = CDR(s);
  SETCAR(s, ScalarLogical(na));
  SET_TAG(s, STR_NALAST);
  
  s = CDR(s);
  SETCAR(s, ScalarLogical(desc));
  SET_TAG(s, STR_DECREA);
  
  SEXP out = PROTECT(eval(call, R_BaseEnv));
  UNPROTECT(3);
  return out;
}

/*
 *  Character sorting
 */

SEXP cpsortR (SEXP x, SEXP decreasing, SEXP nthread, SEXP nalast, SEXP env, SEXP index, SEXP clocale) {

  (void) env; // kept for the registered C API; internal calls use the base environment
  if (!IS_BOOL(decreasing)) {
    error("Argument 'decreasing' must be TRUE or FALSE.");
  }
  if (!IS_LOGICAL(nalast)) {
    error("Argument 'na.last' must be TRUE, FALSE or NA.");
  }
  if (!IS_BOOL(clocale)) {
    error("Argument 'c.locale' must be TRUE or FALSE.");
  }
  
  const int na_pos = asLogical(nalast);
  const int cindex = asLogical(index);
  const int dcr    = asLogical(decreasing);
  const int cl     = asLogical(clocale);
  if (XLENGTH(x) > INT_MAX) {
    error("Length of 'x' is too large. (Long vector not supported yet)"); // # nocov
  }
  const int xlen   = (int)XLENGTH(x);
  int xprotect = 0;
  SEXP uVals = PROTECT(dupVecSort(x));
  const int n = (int)XLENGTH(uVals);
  if (TYPEOF(x) == STRSXP && kit_strict_mixed_enc(uVals)) {
    /* Mixed encodings among the distinct values: restart on the UTF-8 copy
       (unless conversion changed no pointers, e.g. native+UTF-8 ASCII). */
    SEXP xc = PROTECT(kit_enc2utf8_copy(x));
    if (!kit_same_string_ptrs(x, xc)) {
      SEXP r = cpsortR(xc, decreasing, nthread, nalast, env, index, clocale);
      UNPROTECT(2 + xprotect);
      return r;
    }
    UNPROTECT(1);
  }
  
  const int early = xlen == n;
  SEXP valSorted = early ? (
    cindex ? PROTECT(callToOrder(uVals, "shell", dcr, na_pos)) :
             (cl ? PROTECT(rsort(uVals, dcr)) :
                   PROTECT(callToSort2(uVals, "quick", dcr, na_pos)))
  ) : ( cl ? PROTECT(rsort(uVals, FALSE)) : 
             PROTECT(callToSort(uVals, "quick")));

  
  SEXP *restrict pvalSorted = (SEXP*)STRING_PTR_RO(valSorted);
  const int nlen = (int)XLENGTH(valSorted);
  
  int NAidx = -1;
  for (int i = 0; i < nlen; ++i) {
    if (pvalSorted[i] == NA_STRING) {
      NAidx = i;
      break;
    }
  }
  /* NA goes to the front or back of the unique table. The counting path below
     maps a descending sort by reversing table positions, so "back" there is
     the table front. */
  const int na_front = (na_pos == 0) != (!early && dcr);
  if (NAidx >= 0 && NAidx != (na_front ? 0 : nlen-1)) {
    if (na_front) {
      memmove(pvalSorted+1, pvalSorted, NAidx*sizeof(SEXP));
      pvalSorted[0] = NA_STRING;
    } else {
      memmove(pvalSorted+NAidx, pvalSorted+NAidx+1, (nlen - (NAidx + 1))*sizeof(SEXP));
      pvalSorted[nlen-1] = NA_STRING;
    }
  }
  
  if (early) {
    if (na_pos == NA_LOGICAL && cl) {
      const SEXP *restrict pa = STRING_PTR_RO(valSorted); // already used pvalSorted
      int ct = 0;
      for (int i = nlen-1; i >= 0; --i) {
        if(pa[i] == NA_STRING) {
          ct++;
        } else {
          break;
        }
      }
      if (ct > 0) {
        valSorted = Rf_xlengthgets(valSorted, nlen-ct);
      }
    }
    UNPROTECT(2 + xprotect);
    return valSorted;
  }
  
  size_t tblM; int tblK;
  int *restrict lookupTable = buildTable(valSorted, &tblM, &tblK);
  const SEXP *restrict px = STRING_PTR_RO(x);
  int nth = asInteger(nthread);
  nth = nth > max_thread ? max_thread : (nth < min_thread ? min_thread : nth); //revisit this
  
  SEXP ans = PROTECT(allocVector(cindex ? INTSXP : STRSXP, xlen));
  if (!cindex) {
    copyMostAttrib(x, ans);
  }
  
  int *restrict pos = (int*)R_alloc(n, sizeof(int));
  memset(pos, 0, n*sizeof(int));
  int *restrict lv = (int*)R_alloc(xlen, sizeof(int));
  
  OMP_PARALLEL_FOR(nth)
  for (int j = 0; j < xlen; ++j) {
    lv[j] = LOOKUP_VAL(px[j]);
  }
  for (int j = 0; j < xlen; ++j) {
    if (lv[j] < 0) { free(lookupTable); error("Internal lookup failed in 'psort()'."); }
  }
  free(lookupTable);
  
  for (int j=0; j<xlen; ++j) {
    pos[lv[j]]++;
  }
  
  int cumul = 0, temp = 0;
  if (dcr) {
    for (int i=n-1; i>=0; --i) {
      temp = pos[i];
      pos[i] = cumul;
      cumul += temp; 
    }
  } else {
    for (int i=0; i<n; ++i) {
      temp = pos[i];
      pos[i] = cumul;
      cumul += temp; 
    }
  }
  
    for (int j = 0; j < xlen; ++j) {
      SET_STRING_ELT(ans, pos[lv[j]]++ , px[j]);
    }
    if (na_pos == NA_LOGICAL) {
      const SEXP *restrict pa = STRING_PTR_RO(ans);
      int ct = 0;
      for (int i = xlen-1; i >= 0; --i) {
        if(pa[i] == NA_STRING) {
          ct++;
        } else {
          break;
        }
      }
      if (ct > 0) {
        ans = Rf_xlengthgets(ans, xlen-ct);
        if (!cindex) {
          copyMostAttrib(x, ans);
        }
      }
    }
  UNPROTECT(3 + xprotect);
  return ans;
}

/*
 *  Character to factor conversion
 */

SEXP charToFactR (SEXP x, SEXP decreasing, SEXP nthread, SEXP nalast, SEXP env, SEXP addNA) {
  
  (void) env; // kept for the registered C API; internal calls use the base environment
  if (!IS_BOOL(decreasing)) {
    error("Argument 'decreasing' must be TRUE or FALSE.");
  }
  if (!IS_BOOL(addNA)) {
    error("Argument 'addNA' must be TRUE or FALSE.");
  }
  /*if (!IS_LOGICAL(nalast)) {
    error("Argument 'na.last' must be TRUE, FALSE or NA.");
  }*/
  if (TYPEOF(x) != STRSXP) {
    error("Argument 'x' must be of type character.");
  }
  const int na_pos = asLogical(nalast);
  const int dcr = asLogical(decreasing);
  const int addNAv = asLogical(addNA);
  if (XLENGTH(x) > INT_MAX) {
    error("Length of 'x' is too large. (Long vector not supported yet)"); // # nocov
  }
  const int xlen = (int)XLENGTH(x);
  int xprotect = 0;
  SEXP uVals = PROTECT(dupVecSort(x));
  const int n = (int)XLENGTH(uVals);
  if (kit_strict_mixed_enc(uVals)) {
    SEXP xc = PROTECT(kit_enc2utf8_copy(x));
    if (!kit_same_string_ptrs(x, xc)) {
      SEXP r = charToFactR(xc, decreasing, nthread, nalast, env, addNA);
      UNPROTECT(2 + xprotect);
      return r;
    }
    UNPROTECT(1);
  }
  SEXP valSorted = callToSort2(uVals, "quick", dcr, 1);
  PROTECT_INDEX vIdx;
  PROTECT_WITH_INDEX(valSorted, &vIdx);
  SEXP *restrict pvalSorted = (SEXP*)STRING_PTR_RO(valSorted);
  
  int NAidx = -1;
  for (int i = 0; i < n; ++i) {
    if (pvalSorted[i] == NA_STRING) {
      NAidx = i; break;
    }
  }

  if (addNAv != 0) {
    if ( ((na_pos != 0 && !dcr) || (na_pos == 0 && dcr)) && NAidx != n-1) {
      if (NAidx >= 0) {
        memmove(pvalSorted+NAidx, pvalSorted+NAidx+1, (n - ((NAidx + 1)))*sizeof(SEXP));
        pvalSorted[n-1] = NA_STRING;
      }
    } else if ( (na_pos == 0 && !dcr) || (na_pos != 0 && dcr) ){
      if (NAidx > 0 ) {
        memmove(pvalSorted+1, pvalSorted, NAidx*sizeof(SEXP));
        pvalSorted[0] = NA_STRING;
      }
    }
  } else if (NAidx >= 0) {
    // addNA = FALSE: sort(na.last = TRUE) puts NA last, so drop the final level.
    REPROTECT(valSorted = Rf_xlengthgets(valSorted, n - 1), vIdx);
  }

  size_t tblM; int tblK;
  int *restrict lookupTable = buildTable(valSorted, &tblM, &tblK);
  const SEXP *restrict px = STRING_PTR_RO(x);
  int nth = asInteger(nthread);
  nth = nth > max_thread ? max_thread : (nth < min_thread ? min_thread : nth); //revisit this
  
  SEXP ans = PROTECT(allocVector(INTSXP, xlen));
  int *restrict pans = INTEGER(ans);
  
  if (addNAv == 0) {
    OMP_PARALLEL_FOR(nth)
    for (int j=0; j<xlen; ++j) {
      pans[j] = px[j] == NA_STRING ? NA_INTEGER : LOOKUP_VAL(px[j]) + 1;
    }
  } else {
    OMP_PARALLEL_FOR(nth)
    for (int j=0; j<xlen; ++j) {
      pans[j] = LOOKUP_VAL(px[j]) + 1;
    }
  }
  for (int j=0; j<xlen; ++j) {
    if (pans[j] == 0) { free(lookupTable); error("Internal lookup failed in 'charToFact()'."); }
  }

  free(lookupTable);
  setAttrib(ans, R_LevelsSymbol, valSorted);
  SEXP classV = PROTECT(allocVector(STRSXP,1));
  SET_STRING_ELT(classV, 0, STR_FACTOR);
  classgets(ans, classV);

  UNPROTECT(4 + xprotect);
  return ans;
}
