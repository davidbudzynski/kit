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

/*
 *  Main Function
 */

SEXP dupR(SEXP x, SEXP uniq, SEXP fromLast) {
  if (isDataFrame(x)) {
    SEXP ans = PROTECT(dupDataFrameR(x, uniq, fromLast));
    UNPROTECT(1);
    return ans;
  }
  if (isMatrix(x)) {
    SEXP ans = PROTECT(dupMatrixR(x, uniq, FALSE, fromLast));
    UNPROTECT(1);
    return ans;
  }
  if (isArray(x)) {
    error("Arrays are not yet supported. (please raise a feature request if needed)");
  }
  SEXP ans = PROTECT(dupVecR(x, uniq, fromLast));
  UNPROTECT(1);
  return ans;
}

/*
 *  Data.Frame
 */

SEXP dupDataFrameR(SEXP x, SEXP uniq, SEXP fromLast) { // move to matrix if possible
  if(!IS_BOOL(fromLast)) {
    error("Argument 'fromLast' must be TRUE or FALSE and length 1.");
  }
  const bool pfromLast = asLogical(fromLast);
  const bool buniq = asLogical(uniq);
  const SEXP *restrict px = SEXPPTR_RO(x);
  const R_xlen_t len_x = xlength(x);
  if (len_x == 0) {
    const R_xlen_t n = kit_data_frame_nrows(x);
    if (buniq) {
      if (n == 0) return x;
      SEXP indx = PROTECT(ScalarInteger(1));
      SEXP output = PROTECT(subSetRowDataFrame(x, indx));
      UNPROTECT(2);
      return output;
    }
    SEXP ans = PROTECT(allocVector(LGLSXP, n));
    int *restrict pans = LOGICAL(ans);
    /* Every row is the empty tuple. Base R < 4.5 returns logical(0) here;
       newer base returns i > 0. */
    for (R_xlen_t i = 0; i < n; ++i) {
      pans[i] = i > 0;
    }
    UNPROTECT(1);
    return ans;
  }
  bool allT = true;
  const SEXPTYPE t0 = UTYPEOF(px[0]);
  for (int i = 1; i < len_x; ++i) {
    if (UTYPEOF(px[i]) != t0) {
      allT = false;
      break;
    }
  }
  if (allT) {
    SEXP output = buniq ? PROTECT(subSetRowDataFrame(x, PROTECT(dupMatrixR(PROTECT(dfToMatrix(x)), uniq, TRUE, fromLast)))) : PROTECT(dupMatrixR(PROTECT(dfToMatrix(x)), uniq, FALSE, fromLast));
    UNPROTECT(buniq ? 3 : 2);
    return output;
  }
  const R_xlen_t len_i = xlength(px[0]);
  if (len_i > INT_MAX || (len_x > 0 && len_i > INT_MAX / len_x)) { // the row ids h[id] = (int) i + 1 and the (int) casts in allocMatrix below truncate above INT_MAX
    error("Length of 'x' is too large. (Long vector not supported yet)");
  }
  kit_validate_df_columns(x);
  SEXP ans = buniq ? R_NilValue: PROTECT(allocVector(LGLSXP, len_i));
  SEXP mlv = PROTECT(allocMatrix(INTSXP, (int)len_i, (int)len_x));
  for (R_xlen_t i = 0; i < len_x; ++i) {
    memcpy(INTEGER(mlv)+i*len_i, INTEGER(PROTECT(dupVecIndexOnlyR(px[i]))), (size_t)len_i*sizeof(int));
  }
  UNPROTECT((int)len_x);
  size_t M = 256;
  int K = 8;
  size_t Mbase = 256;
  int Kbase = 8;
  const size_t n2 = 2U * (size_t) len_i;
  while (Mbase < n2) {
    Mbase *= 2;
    Kbase++;
  }
  kit_rows_presize(mlv, len_i, len_x, &M, &K, Mbase, Kbase);
  R_xlen_t count = 0;
  int *restrict h = (int*) R_Calloc(M, int);
  const int *restrict v = INTEGER(mlv);
  kit_row_grow_fn grow = kit_grow_rows_int_raw;
  kit_row_ctx rowctx = {v, len_i, len_x};
  int *restrict pans = buniq ? (int*) R_Calloc(len_i, int) : LOGICAL(ans);
  size_t id = 0;
  if (buniq) {
    if (pfromLast) {
      for (R_xlen_t i = len_i-1; i > -1; --i) {
        id = kit_hash_rows_int_raw(v, i, len_i, len_x, K);
        while (h[id]) {
          for (R_xlen_t j = 0; j < len_x; ++j) {
            if (v[h[id]-1+j*len_i] != v[i+j*len_i]) {
              goto label1t;
            }
          }
          goto label2t;
          label1t:;
          id++; id %= M;
        }
        h[id] = (int) i + 1;
        pans[i]++;
        count++;
        KIT_GROW_ROWS();
        label2t:;
      }
    } else {
      for (R_xlen_t i = 0; i < len_i; ++i) {
        id = kit_hash_rows_int_raw(v, i, len_i, len_x, K);
        while (h[id]) {
          for (R_xlen_t j = 0; j < len_x; ++j) {
            if (v[h[id]-1+j*len_i] != v[i+j*len_i]) {
              goto label1;
            }
          }
          goto label2;
          label1:;
          id++; id %= M;
        }
        h[id] = (int) i + 1;
        pans[i]++;
        count++;
        KIT_GROW_ROWS();
        label2:;
      }
    }
    R_Free(h);
    UNPROTECT(1);
    SEXP indx = PROTECT(allocVector(INTSXP, count));
    int ct = 0;
    int *restrict py = INTEGER(indx);
    for (int i = 0; ct < count; ++i) {
      if (pans[i]) {
        py[ct++] = i;
      }
    }
    SEXP output = PROTECT(subSetRowDataFrame(x, indx));
    R_Free(pans);
    UNPROTECT(2);
    return output;
  }
  if (pfromLast) {
    for (R_xlen_t i = len_i-1; i > -1; --i) {
      id = kit_hash_rows_int_raw(v, i, len_i, len_x, K);
      while (h[id]) {
        for (R_xlen_t j = 0; j < len_x; ++j) {
          if (v[h[id]-1+j*len_i] != v[i+j*len_i]) {
            goto label1bt;
          }
        }
        pans[i] = 1;
        goto label2bt;
        label1bt:;
        id++; id %= M;
      }
      h[id] = (int) i + 1;
      pans[i] = 0;
      count++;
      KIT_GROW_ROWS();
      label2bt:;
    }
  } else {
    for (R_xlen_t i = 0; i < len_i; ++i) {
      id = kit_hash_rows_int_raw(v, i, len_i, len_x, K);
      while (h[id]) {
        for (R_xlen_t j = 0; j < len_x; ++j) {
          if (v[h[id]-1+j*len_i] != v[i+j*len_i]) {
            goto label1b;
          }
        }
        pans[i] = 1;
        goto label2b;
        label1b:;
        id++; id %= M;
      }
      h[id] = (int) i + 1;
      pans[i] = 0;
      count++;
      KIT_GROW_ROWS();
      label2b:;
    }
  }
  R_Free(h);
  UNPROTECT(2);
  return ans;
}

/*
 *  Matrix
 */


/* Shared row-hash loop for dupMatrixR: one body for every element type,
   with the type's hash function and inequality test passed in. */
#define DUP_MATRIX_LOOPS(TAG, HASHFN, NEQ) do { \
  if (buniq) { \
    if (pfromLast) { \
      for (R_xlen_t i = len_i-1; i > -1; --i) { \
        id = HASHFN(px, i, len_i, len_x, K); \
        while (h[id]) { \
          for (R_xlen_t j = 0; j < len_x; ++j) { if (NEQ) goto l##TAG##1t; } \
          goto l##TAG##2t; \
          l##TAG##1t:; \
          id++; id %= M; \
        } \
        h[id] = (int) i + 1; pans[i]++; count++; KIT_GROW_ROWS(); \
        l##TAG##2t:; \
      } \
    } else { \
      for (R_xlen_t i = 0; i < len_i; ++i) { \
        id = HASHFN(px, i, len_i, len_x, K); \
        while (h[id]) { \
          for (R_xlen_t j = 0; j < len_x; ++j) { if (NEQ) goto l##TAG##1; } \
          goto l##TAG##2; \
          l##TAG##1:; \
          id++; id %= M; \
        } \
        h[id] = (int) i + 1; pans[i]++; count++; KIT_GROW_ROWS(); \
        l##TAG##2:; \
      } \
    } \
  } else { \
    if (pfromLast) { \
      for (R_xlen_t i = len_i-1; i > -1; --i) { \
        id = HASHFN(px, i, len_i, len_x, K); \
        while (h[id]) { \
          for (R_xlen_t j = 0; j < len_x; ++j) { if (NEQ) goto l##TAG##1bt; } \
          pans[i] = 1; \
          goto l##TAG##2bt; \
          l##TAG##1bt:; \
          id++; id %= M; \
        } \
        h[id] = (int) i + 1; pans[i] = 0; count++; KIT_GROW_ROWS(); \
        l##TAG##2bt:; \
      } \
    } else { \
      for (R_xlen_t i = 0; i < len_i; ++i) { \
        id = HASHFN(px, i, len_i, len_x, K); \
        while (h[id]) { \
          for (R_xlen_t j = 0; j < len_x; ++j) { if (NEQ) goto l##TAG##1b; } \
          pans[i] = 1; \
          goto l##TAG##2b; \
          l##TAG##1b:; \
          id++; id %= M; \
        } \
        h[id] = (int) i + 1; pans[i] = 0; count++; KIT_GROW_ROWS(); \
        l##TAG##2b:; \
      } \
    } \
  } \
} while (0)

SEXP dupMatrixR(SEXP x, SEXP uniq, bool idx, SEXP fromLast) {
  if(!IS_BOOL(fromLast)) {
    error("Argument 'fromLast' must be TRUE or FALSE and length 1.");
  }
  const bool pfromLast = asLogical(fromLast);
  int xprotect = 0;
  if (UTYPEOF(x) == STRSXP && isMixEnc(x)) { x = PROTECT(kit_enc2utf8_copy(x)); xprotect = 1; }
  const R_xlen_t len_x = ncols(x);
  const R_xlen_t len_i = nrows(x);
  const bool buniq = asLogical(uniq);
  SEXP ans = buniq ? R_NilValue : PROTECT(allocVector(LGLSXP, len_i));
  size_t M = 256;
  int K = 8;
  size_t Mbase = 256;
  int Kbase = 8;
  const size_t n2 = 2U * (size_t) len_i;
  while (Mbase < n2) {
    Mbase *= 2;
    Kbase++;
  }
  kit_rows_presize(x, len_i, len_x, &M, &K, Mbase, Kbase);
  R_xlen_t count = 0;
  int *restrict h = (int*) R_Calloc(M, int);
  int *restrict pans = buniq ? (int*) R_Calloc(len_i, int) : LOGICAL(ans);
  size_t id = 0;
  kit_row_grow_fn grow = NULL;
  kit_row_ctx rowctx = {NULL, len_i, len_x};
  switch(UTYPEOF(x)) {
  case LGLSXP : {
    const int *restrict px = LOGICAL(x);
    rowctx.px = px;
    grow = kit_grow_rows_lgl;
    DUP_MATRIX_LOOPS(lgl, kit_hash_rows_lgl, px[h[id]-1+j*len_i] != px[i+j*len_i]);
  } break;
  case INTSXP : {
    const int *restrict px = INTEGER(x);
    rowctx.px = px;
    grow = kit_grow_rows_int;
    DUP_MATRIX_LOOPS(int, kit_hash_rows_int, px[h[id]-1+j*len_i] != px[i+j*len_i]);
  } break;
  case REALSXP : {
    const double *restrict px = REAL(x);
    rowctx.px = px;
    grow = kit_grow_rows_real;
    DUP_MATRIX_LOOPS(dbl, kit_hash_rows_real, !REQUAL(px[h[id]-1+j*len_i], px[i+j*len_i]));
  } break;
  case CPLXSXP : {
    const Rcomplex *restrict px = COMPLEX(x);
    rowctx.px = px;
    grow = kit_grow_rows_cplx;
    DUP_MATRIX_LOOPS(cplx, kit_hash_rows_cplx, !CEQUAL(px[h[id]-1+j*len_i], px[i+j*len_i]));
  } break;
  case STRSXP : {
    const SEXP *restrict px = STRING_PTR_RO(x);
    rowctx.px = px;
    grow = kit_grow_rows_str;
    DUP_MATRIX_LOOPS(str, kit_hash_rows_str, px[h[id]-1+j*len_i] != px[i+j*len_i]);
  } break;
  default: {
    R_Free(h);
    if (buniq)
      R_Free(pans);
    error("Matrix of type %s are not supported.", type2char(UTYPEOF(x)));
  }
  }
  R_Free(h);
  if (buniq) {
    SEXP indx = PROTECT(allocVector(INTSXP, count));
    int ct = 0;
    int *restrict py = INTEGER(indx);
    for (int i = 0; ct < count; ++i) {
      if (pans[i]) {
        py[ct++] = i;
      }
    }
    R_Free(pans);
    if (idx) {
      UNPROTECT(1 + xprotect);
      return indx;
    }
    SEXP output = PROTECT(subSetRowMatrix(x, indx));
    UNPROTECT(2 + xprotect);
    return output;
  }
  UNPROTECT(1 + xprotect);
  return ans;
}

/*
 *  Vector
 */

SEXP dupVecR(SEXP x, SEXP uniq, SEXP fromLast) {
  const bool buniq = asLogical(uniq);
  if(!IS_BOOL(fromLast)) {
    error("Argument 'fromLast' must be TRUE or FALSE and length 1.");
  }
  const bool pfromLast = asLogical(fromLast);
  if (isFactor(x) && buniq) {
    const R_xlen_t len = XLENGTH(PROTECT(getAttrib(x, R_LevelsSymbol)));
    UNPROTECT(1);
    bool *restrict count = (bool*)R_Calloc(len+1,bool);
    const int *restrict px = INTEGER(x);
    const R_xlen_t xlen = XLENGTH(x);
    SEXP ans = PROTECT(allocVector(INTSXP, len+1));
    copyMostAttrib(x, ans);
    int *restrict pans = INTEGER(ans);
    if (pfromLast) {
      R_xlen_t j = len;
      for (R_xlen_t i = xlen-1; i >= 0; --i) {
        const int cs = ((unsigned)px[i] > (unsigned)len) ? 0 : px[i]; // one unsigned compare; 0, NA and out-of-range codes keep slot 0
        if (!count[cs]) {
          pans[j--] = (px[i] < 1 || px[i] > len) ? NA_INTEGER : px[i];
          if (j == -1)
            break;
          count[cs] = true;
        }
      }
      if (j != -1) {
        SEXP ans2 = PROTECT(allocVector(INTSXP, len-j));
        copyMostAttrib(x, ans2);
        memcpy(INTEGER(ans2),pans+j+1,(len-j)*sizeof(int));
        R_Free(count);
        UNPROTECT(2);
        return ans2;
      }
    } else {
      R_xlen_t j = 0;
      for (R_xlen_t i = 0; i < xlen; ++i) {
        const int cs = ((unsigned)px[i] > (unsigned)len) ? 0 : px[i];
        if (!count[cs]) {
          pans[j++] = (px[i] < 1 || px[i] > len) ? NA_INTEGER : px[i];
          if (j == len+1)
            break;
          count[cs] = true;
        }
      }
      if (j != len+1) {
        ans = Rf_xlengthgets(ans, j);
        copyMostAttrib(x, ans);
      }
    }
    R_Free(count);
    UNPROTECT(1);
    return ans;
  }
  if (isLogical(x) && buniq) {
    bool *restrict count = (bool*)R_Calloc(3,bool);
    const int *restrict px = LOGICAL(x);
    const R_xlen_t xlen = XLENGTH(x);
    SEXP ans = PROTECT(allocVector(LGLSXP, 3));
    copyMostAttrib(x, ans);
    int *restrict pans = LOGICAL(ans);
    if (pfromLast) {
      R_xlen_t j = 2;
      for (R_xlen_t i = xlen-1; i >= 0; --i) {
        const int cs = ((unsigned)px[i] > 1U) ? 2 : px[i];
        if (!count[cs]) {
          pans[j--] = cs == 2 ? NA_LOGICAL : px[i];
          if (j == -1)
            break;
          count[cs] = true;
        }
      }
      if (j != -1) {
        SEXP ans2 = PROTECT(allocVector(LGLSXP, 2-j));
        copyMostAttrib(x, ans2);
        memcpy(LOGICAL(ans2),pans+j+1,(2-j)*sizeof(int));
        R_Free(count);
        UNPROTECT(2);
        return ans2;
      }
    } else {
      R_xlen_t j = 0;
      for (R_xlen_t i = 0; i < xlen; ++i) {
        const int cs = ((unsigned)px[i] > 1U) ? 2 : px[i];
        if (!count[cs]) {
          pans[j++] = cs == 2 ? NA_LOGICAL : px[i];
          if (j == 3)
            break;
          count[cs] = true;
        }
      }
      if (j != 3) {
        ans = Rf_xlengthgets(ans, j);
        copyMostAttrib(x, ans);
      }
    }
    R_Free(count);
    UNPROTECT(1);
    return ans;
  }
  const R_xlen_t n = xlength(x);
  const SEXPTYPE tx = UTYPEOF(x);
  int xprotect = 0; /* set only by the STRSXP restart below */
  int K = 8;
  size_t M = 256;
  size_t Mbase = 256;
  int Kbase = 8;
  if (tx == INTSXP || tx == STRSXP || tx == REALSXP || tx == CPLXSXP ) {
    if(n >= 1073741824) {
      error("Length of 'x' is too large. (Long vector not supported yet)"); // # nocov
    }
    const size_t n2 = 2U * (size_t) n;
    while (Mbase < n2) {
      Mbase *= 2;
      Kbase++;
    }
  } else if (tx == LGLSXP) {
    if (n > INT_MAX) {
      error("Length of 'x' is too large. (Long vector not supported yet)"); // # nocov
    }
    M = 4;
    K = 2;
    Mbase = 4;
    Kbase = 2;
  } else {
    error("Type %s is not supported.", type2char(tx));
  }
  size_t count = 0;
  int *restrict h = (int*)R_Calloc(M, int);
  SEXP ans = buniq ? R_NilValue : PROTECT(allocVector(LGLSXP, n));
  int *restrict pans = buniq ? (int*)R_Calloc(n, int) : LOGICAL(ans);
  switch (tx) {
  case LGLSXP: {
    const int *restrict px = LOGICAL(x);
    size_t id = 0;
    if (pfromLast) {
      for (int i = n-1; i > -1; --i) {
        id = (px[i] == NA_LOGICAL) ? 2U : (size_t) px[i];
        while (h[id]) {
          if (px[h[id]-1]==px[i]) {
            pans[i]=1;
            goto lbldt;
          }
          id++; id %= M; // # nocov
        }
        h[id] = (int) i + 1;
        pans[i] = 0;
        count++;
        lbldt:;
      }
    } else {
      for (int i = 0; i < n; ++i) {
        id = (px[i] == NA_LOGICAL) ? 2U : (size_t) px[i];
        while (h[id]) {
          if (px[h[id]-1]==px[i]) {
            pans[i]=1;
            goto lbld;
          }
          id++; id %= M; // # nocov
        }
        h[id] = (int) i + 1;
        pans[i] = 0;
        count++;
        lbld:;
      }
    }
    R_Free(h);
  } break;
  case INTSXP: { // think about factor and levels number
    const int *restrict px = INTEGER(x);
    size_t id = 0;
    if (buniq) {
      if (pfromLast) {
        for (int i = n-1; i > -1; --i) {
          id = (px[i] == NA_INTEGER) ? 0 : HASH(px[i], K);
          while (h[id]) {
            if (px[h[id]-1]==px[i]) {
              goto iblt;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]++;
          count++;
          KIT_GROW_INT();
          iblt:;
        }
      } else {
        for (int i = 0; i < n; ++i) {
          id = (px[i] == NA_INTEGER) ? 0 : HASH(px[i], K);
          while (h[id]) {
            if (px[h[id]-1]==px[i]) {
              goto ibl;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]++;
          count++;
          KIT_GROW_INT();
          ibl:;
        }
      }
      R_Free(h);
      SEXP indx = PROTECT(allocVector(tx, count));
      size_t ct = 0;
      int *restrict py = INTEGER(indx);
      for (R_xlen_t i = 0; ct < count; ++i) {
        if (pans[i]) {
          py[ct++] = px[i];
        }
      }
      R_Free(pans);
      copyMostAttrib(x, indx);
      UNPROTECT(1 + xprotect);
      return indx;
    } else {
      if (pfromLast) {
        for (int i = n-1; i > -1; --i) {
          id = (px[i] == NA_INTEGER) ? 0 : HASH(px[i], K);
          while (h[id]) {
            if (px[h[id]-1]==px[i]) {
              pans[i]=1;
              goto ibldt;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i] = 0;
          count++;
          KIT_GROW_INT();
          ibldt:;
        }
      } else {
        for (int i = 0; i < n; ++i) {
          id = (px[i] == NA_INTEGER) ? 0 : HASH(px[i], K);
          while (h[id]) {
            if (px[h[id]-1]==px[i]) {
              pans[i]=1;
              goto ibld;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i] = 0;
          count++;
          KIT_GROW_INT();
          ibld:;
        }
      }
      R_Free(h);
    }
  } break;
  case REALSXP: {
    const double *restrict px = REAL(x);
    size_t id = 0;
    union uno tpv;
    if (buniq) {
      if (pfromLast) {
        for (int i = n-1; i > -1; --i) {
          tpv.u64 = kit_real_bits(px[i]);
          id = HASH(tpv.u[0] + tpv.u[1], K);
          while (h[id]) {
            if (REQUAL(px[h[id]-1], px[i])) {
              goto rblt;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]++;
          count++;
          KIT_GROW_REAL();
          rblt:;
        }
      } else {
        for (int i = 0; i < n; ++i) {
          tpv.u64 = kit_real_bits(px[i]);
          id = HASH(tpv.u[0] + tpv.u[1], K);
          while (h[id]) {
            if (REQUAL(px[h[id]-1], px[i])) {
              goto rbl;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]++;
          count++;
          KIT_GROW_REAL();
          rbl:;
        }
      }
      R_Free(h);
      SEXP indx = PROTECT(allocVector(tx, count));
      size_t ct = 0;
      double *restrict py = REAL(indx);
      for (R_xlen_t i = 0; ct < count; ++i) {
        if (pans[i]) {
          py[ct++] = px[i];
        }
      }
      R_Free(pans);
      copyMostAttrib(x, indx);
      UNPROTECT(1 + xprotect);
      return indx;
    } else {
      if (pfromLast) {
        for (int i = n-1; i > -1; --i) {
          tpv.u64 = kit_real_bits(px[i]);
          id = HASH(tpv.u[0] + tpv.u[1], K);
          while (h[id]) {
            if (REQUAL(px[h[id]-1], px[i])) {
              pans[i]=1;
              goto rbldt;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]=0;
          count++;
          KIT_GROW_REAL();
          rbldt:;
        }
      } else {
        for (int i = 0; i < n; ++i) {
          tpv.u64 = kit_real_bits(px[i]);
          id = HASH(tpv.u[0] + tpv.u[1], K);
          while (h[id]) {
            if (REQUAL(px[h[id]-1], px[i])) {
              pans[i]=1;
              goto rbld;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]=0;
          count++;
          KIT_GROW_REAL();
          rbld:;
        }
      }
      R_Free(h);
    }
  } break;
  case CPLXSXP: {
    const Rcomplex *restrict px = COMPLEX(x);
    size_t id = 0;
    unsigned int u;
    union uno tpv;
    Rcomplex tmp;
    if (buniq) {
      if (pfromLast) {
        for (int i = n-1; i > -1; --i) {
          tmp.r = (px[i].r == 0.0) ? 0.0 : px[i].r;
          tmp.i = (px[i].i == 0.0) ? 0.0 : px[i].i;
          if (C_IsNA(tmp)) {
            tmp.r = tmp.i = NA_REAL;
          } else if (C_IsNaN(tmp)) {
            tmp.r = tmp.i = R_NaN;
          }
          tpv.d = tmp.r;
          u = tpv.u[0] ^ tpv.u[1];
          tpv.d = tmp.i;
          u ^= tpv.u[0] ^ tpv.u[1];
          id = HASH(u, K);
          while (h[id]) {
            if (CEQUAL(px[h[id] - 1],px[i])) {
              goto cblt;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]++;
          count++;
          KIT_GROW_CPLX();
          cblt:;
        }
      } else {
        for (int i = 0; i < n; ++i) {
          tmp.r = (px[i].r == 0.0) ? 0.0 : px[i].r;
          tmp.i = (px[i].i == 0.0) ? 0.0 : px[i].i;
          if (C_IsNA(tmp)) {
            tmp.r = tmp.i = NA_REAL;
          } else if (C_IsNaN(tmp)) {
            tmp.r = tmp.i = R_NaN;
          }
          tpv.d = tmp.r;
          u = tpv.u[0] ^ tpv.u[1];
          tpv.d = tmp.i;
          u ^= tpv.u[0] ^ tpv.u[1];
          id = HASH(u, K);
          while (h[id]) {
            if (CEQUAL(px[h[id] - 1],px[i])) {
              goto cbl;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]++;
          count++;
          KIT_GROW_CPLX();
          cbl:;
        }
      }
      R_Free(h);
      SEXP indx = PROTECT(allocVector(tx, count));
      size_t ct = 0;
      Rcomplex *restrict py = COMPLEX(indx);
      for (int i = 0; ct < count; ++i) {
        if (pans[i]) {
          py[ct++] = px[i];
        }
      }
      R_Free(pans);
      copyMostAttrib(x, indx);
      UNPROTECT(1 + xprotect);
      return indx;
    } else {
      if (pfromLast) {
        for (int i = n-1; i > -1; --i) {
          tmp.r = (px[i].r == 0.0) ? 0.0 : px[i].r;
          tmp.i = (px[i].i == 0.0) ? 0.0 : px[i].i;
          if (C_IsNA(tmp)) {
            tmp.r = tmp.i = NA_REAL;
          } else if (C_IsNaN(tmp)) {
            tmp.r = tmp.i = R_NaN;
          }
          tpv.d = tmp.r;
          u = tpv.u[0] ^ tpv.u[1];
          tpv.d = tmp.i;
          u ^= tpv.u[0] ^ tpv.u[1];
          id = HASH(u, K);
          while (h[id]) {
            if (CEQUAL(px[h[id] - 1],px[i])) {
              pans[i]=1;
              goto cbldt;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]=0;
          count++;
          KIT_GROW_CPLX();
          cbldt:;
        }
      } else {
        for (int i = 0; i < n; ++i) {
          tmp.r = (px[i].r == 0.0) ? 0.0 : px[i].r;
          tmp.i = (px[i].i == 0.0) ? 0.0 : px[i].i;
          if (C_IsNA(tmp)) {
            tmp.r = tmp.i = NA_REAL;
          } else if (C_IsNaN(tmp)) {
            tmp.r = tmp.i = R_NaN;
          }
          tpv.d = tmp.r;
          u = tpv.u[0] ^ tpv.u[1];
          tpv.d = tmp.i;
          u ^= tpv.u[0] ^ tpv.u[1];
          id = HASH(u, K);
          while (h[id]) {
            if (CEQUAL(px[h[id] - 1],px[i])) {
              pans[i]=1;
              goto cbld;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]=0;
          count++;
          KIT_GROW_CPLX();
          cbld:;
        }
      }
      R_Free(h);
    }
  } break;
  case STRSXP: {
    const SEXP *restrict px = STRING_PTR_RO(x);
    size_t id = 0;
    int first_ce = -1; bool mixed_ce = false; /* set at insertion points below */
    if (buniq) {
      if (pfromLast) {
        for (int i = n-1; i > -1; --i) {
          id = HASH(((intptr_t) px[i] & 0xffffffff), K);
          while (h[id]) {
            if (px[h[id] - 1]==px[i]) {
              goto sblt;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]++;
          count++;
          if (first_ce < 0) first_ce = kit_ce_group(getCharCE(px[i]));
          else if (kit_ce_group(getCharCE(px[i])) != first_ce) mixed_ce = true;
          KIT_GROW_STR();
          sblt:;
        }
      } else {
        for (int i = 0; i < n; ++i) {
          id = HASH(((intptr_t) px[i] & 0xffffffff), K);
          while (h[id]) {
            if (px[h[id] - 1]==px[i]) {
              goto sbl;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]++;
          count++;
          if (first_ce < 0) first_ce = kit_ce_group(getCharCE(px[i]));
          else if (kit_ce_group(getCharCE(px[i])) != first_ce) mixed_ce = true;
          KIT_GROW_STR();
          sbl:;
        }
      }
      if (mixed_ce) {
        SEXP xc = PROTECT(kit_enc2utf8_copy(x));
        R_Free(h); R_Free(pans);
        SEXP r = dupVecR(xc, uniq, fromLast);
        UNPROTECT(1 + xprotect);
        return r;
      }
      R_Free(h);
      SEXP indx = PROTECT(allocVector(tx, count));
      size_t ct = 0;
      for (int i = 0; ct < count; ++i) {
        if (pans[i]) {
          SET_STRING_ELT(indx, ct++, px[i]);
        }
      }
      R_Free(pans);
      copyMostAttrib(x, indx);
      UNPROTECT(1 + xprotect);
      return indx;
    } else {
      if (pfromLast) {
        for (int i = n-1; i > -1; --i) {
          id = HASH(((intptr_t) px[i] & 0xffffffff), K);
          while (h[id]) {
            if (px[h[id] - 1]==px[i]) {
              pans[i]=1;
              goto sbldt;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]=0;
          count++;
          if (first_ce < 0) first_ce = kit_ce_group(getCharCE(px[i]));
          else if (kit_ce_group(getCharCE(px[i])) != first_ce) mixed_ce = true;
          KIT_GROW_STR();
          sbldt:;
        }
      } else {
        for (int i = 0; i < n; ++i) {
          id = HASH(((intptr_t) px[i] & 0xffffffff), K);
          while (h[id]) {
            if (px[h[id] - 1]==px[i]) {
              pans[i]=1;
              goto sbld;
            }
            id++; id %= M;
          }
          h[id] = (int) i + 1;
          pans[i]=0;
          count++;
          if (first_ce < 0) first_ce = kit_ce_group(getCharCE(px[i]));
          else if (kit_ce_group(getCharCE(px[i])) != first_ce) mixed_ce = true;
          KIT_GROW_STR();
          sbld:;
        }
      }
      if (mixed_ce) {
        SEXP xc = PROTECT(kit_enc2utf8_copy(x));
        R_Free(h);
        SEXP r = dupVecR(xc, uniq, fromLast);
        UNPROTECT(2 + xprotect);
        return r;
      }
      R_Free(h);
    }
  } break;
  }
  UNPROTECT(1 + xprotect);
  return ans;
}

/*
 * Vector Index Only
 */


/* Forward first-occurrence-index loop for dupVecIndexOnlyR. */
#define DUPIDX_LOOP(TAG, IDEXPR, EQEXPR, GROW) do { \
  for (int i = 0; i < n; ++i) { \
    id = IDEXPR; \
    while (h[id]) { \
      if (EQEXPR) { pans_i[i] = h[id]; goto l##TAG##1; } \
      id++; id %= M; \
    } \
    h[id] = (int) i + 1; \
    pans_i[i] = (int) i + 1; \
    count++; \
    GROW; \
    l##TAG##1:; \
  } \
} while (0)

SEXP dupVecIndexOnlyR(SEXP x) {
  const R_xlen_t n = xlength(x);
  const SEXPTYPE tx = UTYPEOF(x);
  int xprotect = 0;
  if (tx == STRSXP && isMixEnc(x)) { x = PROTECT(kit_enc2utf8_copy(x)); xprotect = 1; }
  int K = 8;
  size_t M = 256;
  size_t Mbase = 256;
  int Kbase = 8;
  if (tx == INTSXP || tx == STRSXP || tx == REALSXP || tx == CPLXSXP ) {
    if(n >= 1073741824) {
      error("Length of 'x' is too large. (Long vector not supported yet)"); // # nocov
    }
    const size_t n2 = 2U * (size_t) n;
    while (Mbase < n2) {
      Mbase *= 2;
      Kbase++;
    }
  } else if (tx == LGLSXP) {
    if (n > INT_MAX) {
      error("Length of 'x' is too large. (Long vector not supported yet)"); // # nocov
    }
    M = 4;
    K = 2;
    Mbase = 4;
    Kbase = 2;
  } else {
    error("Type %s is not supported.", type2char(tx)); // # nocov
  }
  kit_rows_presize(x, n, 1, &M, &K, Mbase, Kbase);
  size_t count = 0;
  int *restrict h = (int*)R_Calloc(M, int);
  SEXP ans_i = PROTECT(allocVector(INTSXP, n));
  int *restrict pans_i = INTEGER(ans_i);
  switch (tx) {
  case LGLSXP: {
    const int *restrict px = LOGICAL(x);
    size_t id = 0;
    DUPIDX_LOOP(lgl, (px[i] == NA_LOGICAL) ? 2U : (size_t) px[i], px[h[id]-1]==px[i], ((void)0));
  } break;
  case INTSXP: {
    const int *restrict px = INTEGER(x);
    size_t id = 0;
    DUPIDX_LOOP(int, (px[i] == NA_INTEGER) ? 0 : HASH(px[i], K), px[h[id]-1]==px[i], KIT_GROW_INT());
  } break;
  case REALSXP: {
    const double *restrict px = REAL(x);
    size_t id = 0;
    union uno tpv;
    for (int i = 0; i < n; ++i) { tpv.u64 = kit_real_bits(px[i]); id = HASH(tpv.u[0] + tpv.u[1], K); while (h[id]) { if (REQUAL(px[h[id]-1], px[i])) { pans_i[i] = h[id]; goto lr1; } id++; id %= M; } h[id] = (int) i + 1; pans_i[i] = (int) i + 1; count++; KIT_GROW_REAL(); lr1:; }
  } break;
  case CPLXSXP: {
    const Rcomplex *restrict px = COMPLEX(x);
    size_t id = 0;
    for (int i = 0; i < n; ++i) { unsigned int u; union uno tpv; Rcomplex tmp; tmp.r = (px[i].r == 0.0) ? 0.0 : px[i].r; tmp.i = (px[i].i == 0.0) ? 0.0 : px[i].i; if (C_IsNA(tmp)) { tmp.r = tmp.i = NA_REAL; } else if (C_IsNaN(tmp)) { tmp.r = tmp.i = R_NaN; } tpv.d = tmp.r; u = tpv.u[0] ^ tpv.u[1]; tpv.d = tmp.i; u ^= tpv.u[0] ^ tpv.u[1]; id = HASH(u, K); while (h[id]) { if (CEQUAL(px[h[id]-1],px[i])) { pans_i[i] = h[id]; goto lc1; } id++; id %= M; } h[id] = (int) i + 1; pans_i[i] = (int) i + 1; count++; KIT_GROW_CPLX(); lc1:; }
  } break;
  case STRSXP: {
    const SEXP *restrict px = STRING_PTR_RO(x);
    size_t id = 0;
    DUPIDX_LOOP(str, HASH(((intptr_t) px[i] & 0xffffffff), K), px[h[id] - 1]==px[i], KIT_GROW_STR());
  } break;
  }
  R_Free(h);
  UNPROTECT(1 + xprotect);
  return ans_i;
}
