#include <Rcpp.h>
#include <algorithm>
#include <climits>
#include <cstdint>
#include <cstring>
#include <string>
#include <unordered_map>
#include <vector>

using namespace Rcpp;

namespace {

inline int popcount64(uint64_t x) {
  x = x - ((x >> 1) & 0x5555555555555555ULL);
  x = (x & 0x3333333333333333ULL) + ((x >> 2) & 0x3333333333333333ULL);
  x = (x + (x >> 4)) & 0x0F0F0F0F0F0F0F0FULL;
  return static_cast<int>((x * 0x0101010101010101ULL) >> 56);
}

struct EncodedString {
  std::vector<uint32_t> tokens;
  uint64_t mask = 0ULL;
  bool ascii_only = true;
};

EncodedString encode_string(const char* s, size_t len, bool use_bytes) {
  EncodedString res;
  res.tokens.reserve(len);
  uint64_t mask = 0ULL;
  bool ascii = true;

  if (use_bytes) {
    for (size_t i = 0; i < len; ++i) {
      uint32_t c = static_cast<unsigned char>(s[i]);
      res.tokens.push_back(c);
      mask |= (1ULL << (c & 63U));
      if (c >= 128U) {
        ascii = false;
      }
    }
  } else {
    size_t i = 0;
    while (i < len) {
      unsigned char c0 = static_cast<unsigned char>(s[i]);
      uint32_t cp = c0;
      if (c0 < 0x80U) {
        i += 1;
      } else if ((c0 & 0xE0U) == 0xC0U && i + 1 < len) {
        unsigned char c1 = static_cast<unsigned char>(s[i + 1]);
        if ((c1 & 0xC0U) == 0x80U) {
          cp = ((c0 & 0x1FU) << 6) | (c1 & 0x3FU);
          i += 2;
        } else {
          i += 1;
        }
        ascii = false;
      } else if ((c0 & 0xF0U) == 0xE0U && i + 2 < len) {
        unsigned char c1 = static_cast<unsigned char>(s[i + 1]);
        unsigned char c2 = static_cast<unsigned char>(s[i + 2]);
        if ((c1 & 0xC0U) == 0x80U && (c2 & 0xC0U) == 0x80U) {
          cp = ((c0 & 0x0FU) << 12) | ((c1 & 0x3FU) << 6) | (c2 & 0x3FU);
          i += 3;
        } else {
          i += 1;
        }
        ascii = false;
      } else if ((c0 & 0xF8U) == 0xF0U && i + 3 < len) {
        unsigned char c1 = static_cast<unsigned char>(s[i + 1]);
        unsigned char c2 = static_cast<unsigned char>(s[i + 2]);
        unsigned char c3 = static_cast<unsigned char>(s[i + 3]);
        if ((c1 & 0xC0U) == 0x80U && (c2 & 0xC0U) == 0x80U && (c3 & 0xC0U) == 0x80U) {
          cp = ((c0 & 0x07U) << 18) | ((c1 & 0x3FU) << 12) |
               ((c2 & 0x3FU) << 6) | (c3 & 0x3FU);
          i += 4;
        } else {
          i += 1;
        }
        ascii = false;
      } else {
        i += 1;
        ascii = false;
      }
      res.tokens.push_back(cp);
      mask |= (1ULL << (cp & 63U));
    }
  }

  res.mask = mask;
  res.ascii_only = ascii;
  return res;
}

enum class EditMethod {
  OSA,
  LV,
  DL,
  HAMMING,
  LCS
};

struct DPWorkspace {
  std::vector<int> prev2;
  std::vector<int> prev1;
  std::vector<int> curr;
  std::vector<int> dl_mat;
};

int eval_hamming(const uint32_t* a, int m, const uint32_t* b, int n, int max_dist) {
  if (m != n) {
    return max_dist + 1;
  }
  int diff = 0;
  for (int i = 0; i < m; ++i) {
    if (a[i] != b[i]) {
      if (++diff > max_dist) {
        return diff;
      }
    }
  }
  return diff;
}

int eval_lv_banded(const uint32_t* a, int m, const uint32_t* b, int n,
                   int max_dist, DPWorkspace& ws) {
  const int inf = max_dist + 1;
  if (static_cast<int>(ws.prev1.size()) < n + 1) {
    ws.prev1.resize(n + 1);
    ws.curr.resize(n + 1);
  }
  int* prev = ws.prev1.data();
  int* curr = ws.curr.data();

  const int j_init_max = std::min(n, max_dist);
  for (int j = 0; j <= j_init_max; ++j) {
    prev[j] = j;
  }
  if (j_init_max + 1 <= n) {
    prev[j_init_max + 1] = inf;
  }

  for (int i = 1; i <= m; ++i) {
    const int j_lo = std::max(1, i - max_dist);
    const int j_hi = std::min(n, i + max_dist);
    curr[0] = i;
    if (j_lo > 1) {
      curr[j_lo - 1] = inf;
    }
    if (j_hi < n) {
      curr[j_hi + 1] = inf;
    }

    int row_min = inf;
    const uint32_t ca = a[i - 1];
    for (int j = j_lo; j <= j_hi; ++j) {
      const int cost = (ca == b[j - 1]) ? 0 : 1;
      int v = prev[j - 1] + cost;
      const int del = prev[j] + 1;
      if (del < v) v = del;
      const int ins = curr[j - 1] + 1;
      if (ins < v) v = ins;
      curr[j] = v;
      if (v < row_min) row_min = v;
    }

    if (row_min > max_dist) {
      return inf;
    }
    std::swap(prev, curr);
  }

  return prev[n];
}

int eval_lcs_banded(const uint32_t* a, int m, const uint32_t* b, int n,
                    int max_dist, DPWorkspace& ws) {
  const int inf = max_dist + 1;
  if (static_cast<int>(ws.prev1.size()) < n + 1) {
    ws.prev1.resize(n + 1);
    ws.curr.resize(n + 1);
  }
  int* prev = ws.prev1.data();
  int* curr = ws.curr.data();

  const int j_init_max = std::min(n, max_dist);
  for (int j = 0; j <= j_init_max; ++j) {
    prev[j] = j;
  }
  if (j_init_max + 1 <= n) {
    prev[j_init_max + 1] = inf;
  }

  for (int i = 1; i <= m; ++i) {
    const int j_lo = std::max(1, i - max_dist);
    const int j_hi = std::min(n, i + max_dist);
    curr[0] = i;
    if (j_lo > 1) {
      curr[j_lo - 1] = inf;
    }
    if (j_hi < n) {
      curr[j_hi + 1] = inf;
    }

    int row_min = inf;
    const uint32_t ca = a[i - 1];
    for (int j = j_lo; j <= j_hi; ++j) {
      int v;
      if (ca == b[j - 1]) {
        v = prev[j - 1];
      } else {
        v = prev[j] + 1;
        const int ins = curr[j - 1] + 1;
        if (ins < v) v = ins;
      }
      curr[j] = v;
      if (v < row_min) row_min = v;
    }

    if (row_min > max_dist) {
      return inf;
    }
    std::swap(prev, curr);
  }

  return prev[n];
}

int eval_osa_banded(const uint32_t* a, int m, const uint32_t* b, int n,
                    int max_dist, DPWorkspace& ws) {
  const int inf = max_dist + 1;
  if (static_cast<int>(ws.prev1.size()) < n + 1) {
    ws.prev2.resize(n + 1);
    ws.prev1.resize(n + 1);
    ws.curr.resize(n + 1);
  }
  int* prev2 = ws.prev2.data();
  int* prev1 = ws.prev1.data();
  int* curr = ws.curr.data();

  const int j_init_max = std::min(n, max_dist);
  for (int j = 0; j <= j_init_max; ++j) {
    prev1[j] = j;
  }
  if (j_init_max + 1 <= n) {
    prev1[j_init_max + 1] = inf;
  }

  int prev1_min = 0;
  for (int i = 1; i <= m; ++i) {
    const int j_lo = std::max(1, i - max_dist);
    const int j_hi = std::min(n, i + max_dist);
    curr[0] = i;
    if (j_lo > 1) {
      curr[j_lo - 1] = inf;
    }
    if (j_hi < n) {
      curr[j_hi + 1] = inf;
    }

    int row_min = inf;
    const uint32_t ca = a[i - 1];
    const bool can_transpose_i = (i > 1);
    const uint32_t ca_prev = can_transpose_i ? a[i - 2] : 0U;

    for (int j = j_lo; j <= j_hi; ++j) {
      const uint32_t cb = b[j - 1];
      const int cost = (ca == cb) ? 0 : 1;
      int v = prev1[j - 1] + cost;
      const int del = prev1[j] + 1;
      if (del < v) v = del;
      const int ins = curr[j - 1] + 1;
      if (ins < v) v = ins;
      if (can_transpose_i && j > 1 && ca == b[j - 2] && ca_prev == cb) {
        const int tr = prev2[j - 2] + 1;
        if (tr < v) v = tr;
      }
      curr[j] = v;
      if (v < row_min) row_min = v;
    }

    if (row_min > max_dist && prev1_min > max_dist) {
      return inf;
    }
    prev1_min = row_min;
    int* tmp = prev2;
    prev2 = prev1;
    prev1 = curr;
    curr = tmp;
  }

  return prev1[n];
}

int eval_dl_full(const uint32_t* a, int m, const uint32_t* b, int n,
                 bool ascii_only, DPWorkspace& ws) {
  const int stride = n + 2;
  const int need = (m + 2) * stride;
  if (static_cast<int>(ws.dl_mat.size()) < need) {
    ws.dl_mat.resize(need);
  }
  int* H = ws.dl_mat.data();
  const int maxd = m + n;

  H[0] = maxd;
  for (int i = 0; i <= m; ++i) {
    H[(i + 1) * stride + 0] = maxd;
    H[(i + 1) * stride + 1] = i;
  }
  for (int j = 0; j <= n; ++j) {
    H[0 * stride + (j + 1)] = maxd;
    H[1 * stride + (j + 1)] = j;
  }

  if (ascii_only) {
    int da[128];
    std::memset(da, 0, sizeof(da));
    for (int i = 1; i <= m; ++i) {
      int db = 0;
      const uint32_t ca = a[i - 1];
      for (int j = 1; j <= n; ++j) {
        const uint32_t cb = b[j - 1];
        const int i1 = da[cb];
        const int j1 = db;
        int cost = 1;
        if (ca == cb) {
          cost = 0;
          db = j;
        }
        int v = H[i * stride + j] + cost;
        const int del = H[(i + 1) * stride + j] + 1;
        if (del < v) v = del;
        const int ins = H[i * stride + (j + 1)] + 1;
        if (ins < v) v = ins;
        const int tr = H[i1 * stride + j1] + (i - i1 - 1) + 1 + (j - j1 - 1);
        if (tr < v) v = tr;
        H[(i + 1) * stride + (j + 1)] = v;
      }
      da[ca] = i;
    }
  } else {
    std::unordered_map<uint32_t, int> da;
    da.reserve(static_cast<size_t>(m + 1) * 2U);
    for (int i = 1; i <= m; ++i) {
      int db = 0;
      const uint32_t ca = a[i - 1];
      for (int j = 1; j <= n; ++j) {
        const uint32_t cb = b[j - 1];
        auto it = da.find(cb);
        const int i1 = (it != da.end()) ? it->second : 0;
        const int j1 = db;
        int cost = 1;
        if (ca == cb) {
          cost = 0;
          db = j;
        }
        int v = H[i * stride + j] + cost;
        const int del = H[(i + 1) * stride + j] + 1;
        if (del < v) v = del;
        const int ins = H[i * stride + (j + 1)] + 1;
        if (ins < v) v = ins;
        const int tr = H[i1 * stride + j1] + (i - i1 - 1) + 1 + (j - j1 - 1);
        if (tr < v) v = tr;
        H[(i + 1) * stride + (j + 1)] = v;
      }
      da[ca] = i;
    }
  }

  return H[(m + 1) * stride + (n + 1)];
}

int eval_edit_pair(const EncodedString& sx, const EncodedString& sy,
                   int max_dist, EditMethod method, DPWorkspace& ws) {
  const uint32_t* a = sx.tokens.data();
  const uint32_t* b = sy.tokens.data();
  int m = static_cast<int>(sx.tokens.size());
  int n = static_cast<int>(sy.tokens.size());

  if (method == EditMethod::HAMMING) {
    return eval_hamming(a, m, b, n, max_dist);
  }

  // Strip common prefix and suffix (exact for lv, osa, dl, lcs)
  int p = 0;
  const int min_len = std::min(m, n);
  while (p < min_len && a[p] == b[p]) {
    ++p;
  }
  while (m > p && n > p && a[m - 1] == b[n - 1]) {
    --m;
    --n;
  }

  const int la = m - p;
  const int lb = n - p;
  if (la == 0) return lb;
  if (lb == 0) return la;

  const uint32_t* pa = a + p;
  const uint32_t* pb = b + p;

  if (max_dist == 0) {
    return 1;
  }

  if (max_dist == 1) {
    if (method == EditMethod::LCS) {
      return 2;
    }
    if (la == 1 && lb == 1) {
      return 1;
    }
    if ((method == EditMethod::OSA || method == EditMethod::DL) &&
        la == 2 && lb == 2 && pa[0] == pb[1] && pa[1] == pb[0]) {
      return 1;
    }
    return 2;
  }

  switch (method) {
    case EditMethod::LV:
      return eval_lv_banded(pa, la, pb, lb, max_dist, ws);
    case EditMethod::LCS:
      return eval_lcs_banded(pa, la, pb, lb, max_dist, ws);
    case EditMethod::OSA:
      return eval_osa_banded(pa, la, pb, lb, max_dist, ws);
    case EditMethod::DL:
      return eval_dl_full(pa, la, pb, lb, sx.ascii_only && sy.ascii_only, ws);
    default:
      return max_dist + 1;
  }
}

} // namespace

// [[Rcpp::export(rng = false)]]
List expand_match_indices_cpp(const List& x_lists, const List& y_lists) {
  const int m = x_lists.size();
  if (m != y_lists.size()) {
    Rcpp::stop("`x_lists` and `y_lists` must have the same length.");
  }

  IntegerVector rep_counts(m);
  int64_t total = 0;

  for (int i = 0; i < m; ++i) {
    const int lx = Rf_length(x_lists[i]);
    const int ly = Rf_length(y_lists[i]);
    const int64_t prod = static_cast<int64_t>(lx) * static_cast<int64_t>(ly);
    if (prod > INT_MAX || total > INT_MAX - prod) {
      Rcpp::stop("The join result is too large to represent safely.");
    }
    rep_counts[i] = static_cast<int>(prod);
    total += prod;
  }

  const int total_size = static_cast<int>(total);
  IntegerVector x_rep(total_size);
  IntegerVector y_rep(total_size);

  if (total_size > 0) {
    int* px_out = INTEGER(x_rep);
    int* py_out = INTEGER(y_rep);
    int pos = 0;

    for (int i = 0; i < m; ++i) {
      SEXP xs = x_lists[i];
      SEXP ys = y_lists[i];
      const int lx = Rf_length(xs);
      const int ly = Rf_length(ys);
      if (lx == 0 || ly == 0) {
        continue;
      }
      const int* px = INTEGER(xs);
      const int* py = INTEGER(ys);

      for (int jy = 0; jy < ly; ++jy) {
        const int yv = py[jy];
        std::memcpy(px_out + pos, px, static_cast<size_t>(lx) * sizeof(int));
        for (int jx = 0; jx < lx; ++jx) {
          py_out[pos + jx] = yv;
        }
        pos += lx;
      }
    }
  }

  return List::create(
    Named("x") = x_rep,
    Named("y") = y_rep,
    Named("rep_counts") = rep_counts
  );
}

// [[Rcpp::export(rng = false)]]
List match_edit_dist_cpp(const CharacterVector& x_vals,
                         const CharacterVector& y_vals,
                         int max_dist,
                         const std::string& method,
                         bool use_bytes,
                         bool need_dist) {
  EditMethod em;
  if (method == "osa") {
    em = EditMethod::OSA;
  } else if (method == "lv") {
    em = EditMethod::LV;
  } else if (method == "dl") {
    em = EditMethod::DL;
  } else if (method == "hamming") {
    em = EditMethod::HAMMING;
  } else if (method == "lcs") {
    em = EditMethod::LCS;
  } else {
    Rcpp::stop("Unsupported method in match_edit_dist_cpp: " + method);
  }

  const int nx = x_vals.size();
  const int ny = y_vals.size();

  if (nx == 0 || ny == 0 || max_dist < 0) {
    return List::create(
      Named("gx") = IntegerVector(0),
      Named("gy") = IntegerVector(0),
      Named("dist") = NumericVector(0)
    );
  }

  std::vector<EncodedString> enc_x(nx);
  std::vector<EncodedString> enc_y(ny);

  int max_y_len = 0;
  for (int j = 0; j < ny; ++j) {
    SEXP s = STRING_ELT(y_vals, j);
    if (s != NA_STRING) {
      const char* cs = CHAR(s);
      enc_y[j] = encode_string(cs, static_cast<size_t>(Rf_length(s)), use_bytes);
      const int len = static_cast<int>(enc_y[j].tokens.size());
      if (len > max_y_len) max_y_len = len;
    }
  }

  std::vector<std::vector<int>> y_by_len(static_cast<size_t>(max_y_len) + 1U);
  for (int j = 0; j < ny; ++j) {
    if (STRING_ELT(y_vals, j) != NA_STRING) {
      y_by_len[enc_y[j].tokens.size()].push_back(j);
    }
  }

  for (int i = 0; i < nx; ++i) {
    SEXP s = STRING_ELT(x_vals, i);
    if (s != NA_STRING) {
      const char* cs = CHAR(s);
      enc_x[i] = encode_string(cs, static_cast<size_t>(Rf_length(s)), use_bytes);
    }
  }

  std::vector<int> out_gx;
  std::vector<int> out_gy;
  std::vector<double> out_dist;
  out_gx.reserve(static_cast<size_t>(std::min(nx, ny)));
  out_gy.reserve(static_cast<size_t>(std::min(nx, ny)));
  if (need_dist) {
    out_dist.reserve(static_cast<size_t>(std::min(nx, ny)));
  }

  DPWorkspace ws;

  for (int i = 0; i < nx; ++i) {
    if ((i & 255) == 0) {
      Rcpp::checkUserInterrupt();
    }
    if (STRING_ELT(x_vals, i) == NA_STRING) {
      continue;
    }

    const EncodedString& sx = enc_x[i];
    const int lx = static_cast<int>(sx.tokens.size());
    const uint64_t mx = sx.mask;

    int lo_len, hi_len;
    if (em == EditMethod::HAMMING) {
      lo_len = lx;
      hi_len = lx;
    } else {
      lo_len = std::max(0, lx - max_dist);
      hi_len = std::min(max_y_len, lx + max_dist);
    }

    if (lo_len > max_y_len || hi_len < 0) {
      continue;
    }

    for (int len_y = lo_len; len_y <= hi_len; ++len_y) {
      const std::vector<int>& bucket = y_by_len[static_cast<size_t>(len_y)];
      const size_t bsz = bucket.size();
      for (size_t bi = 0; bi < bsz; ++bi) {
        const int j = bucket[bi];
        const EncodedString& sy = enc_y[j];
        const uint64_t my = sy.mask;

        const int a_only = popcount64(mx & ~my);
        const int b_only = popcount64(my & ~mx);
        if (em == EditMethod::LCS) {
          if (a_only + b_only > max_dist) continue;
        } else {
          if (a_only > max_dist || b_only > max_dist) continue;
        }

        const int d = eval_edit_pair(sx, sy, max_dist, em, ws);
        if (d <= max_dist) {
          out_gx.push_back(i + 1);
          out_gy.push_back(j + 1);
          if (need_dist) {
            out_dist.push_back(static_cast<double>(d));
          }
        }
      }
    }
  }

  return List::create(
    Named("gx") = wrap(out_gx),
    Named("gy") = wrap(out_gy),
    Named("dist") = wrap(out_dist)
  );
}
