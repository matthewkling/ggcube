// Geometry for draping layers onto faces, in the (u, v, w) frame of
// R/drape.R: faces are rings in (u, v), each vertex with a height w along
// the draping axis.

#include <cpp11.hpp>
#include <vector>
#include <cmath>
#include "geometry.h"

using namespace cpp11;
using namespace ggcube;

namespace {

// Height of a face at a point inside it, by mean value coordinates (exact
// for flat faces, and linear along edges), as face_height() in R
double face_height_at(const double* u, const double* v, const double* w, int n,
                      double pu, double pv, double tol) {
      std::vector<double> su(n), sv(n), r(n);
      for (int i = 0; i < n; i++) {
            su[i] = u[i] - pu;
            sv[i] = v[i] - pv;
            r[i] = std::sqrt(su[i] * su[i] + sv[i] * sv[i]);
      }
      for (int i = 0; i < n; i++) if (r[i] <= tol) return w[i];
      std::vector<double> A(n), D(n);
      for (int i = 0; i < n; i++) {
            int k = (i + 1) % n;
            A[i] = su[i] * sv[k] - sv[i] * su[k];
            D[i] = su[i] * su[k] + sv[i] * sv[k];
      }
      for (int i = 0; i < n; i++) {
            int k = (i + 1) % n;
            if (std::fabs(A[i]) <= tol * (r[i] + r[k]) && D[i] < 0) {
                  return (r[k] * w[i] + r[i] * w[k]) / (r[i] + r[k]);
            }
      }
      std::vector<double> tan_half(n);
      for (int i = 0; i < n; i++) {
            int k = (i + 1) % n;
            // In line with an edge but beyond it: the edge subtends no angle
            tan_half[i] = A[i] == 0 ? 0 : (r[i] * r[k] - D[i]) / A[i];
      }
      double num = 0, den = 0;
      for (int i = 0; i < n; i++) {
            int p = (i + n - 1) % n;
            double wt = (tan_half[p] + tan_half[i]) / r[i];
            num += wt * w[i];
            den += wt;
      }
      return num / den;
}

} // namespace

// Heights of points on the faces they lie on
[[cpp11::register]]
doubles face_heights_cpp(doubles fu, doubles fv, doubles fw, integers fstart, integers face,
                         doubles pu, doubles pv, double tol) {
      R_xlen_t m = pu.size();
      const double *U = REAL(fu), *V = REAL(fv), *W = REAL(fw);
      writable::doubles out(m);
      for (R_xlen_t i = 0; i < m; i++) {
            int f = face[i] - 1;
            int s = fstart[f], n = fstart[f + 1] - fstart[f];
            out[i] = face_height_at(U + s, V + s, W + s, n, pu[i], pv[i], tol);
      }
      return out;
}

// A convex polygon clipped to each of a set of convex faces, with each
// piece's vertices' heights taken from its face. Pieces with no area are
// dropped, as are repeated vertices.
[[cpp11::register]]
list drape_clip_convex_cpp(doubles su, doubles sv, doubles fu, doubles fv, doubles fw,
                           integers fstart, integers cand, double tol) {
      const double *U = REAL(fu), *V = REAL(fv), *W = REAL(fw), *SU = REAL(su), *SV = REAL(sv);
      std::vector<double> ou, ov, ow;
      std::vector<int> oface, opiece;
      std::vector<double> cu, cv;
      int piece = 0;
      double min_area = tol * tol;
      for (R_xlen_t c = 0; c < cand.size(); c++) {
            int f = cand[c] - 1;
            int s = fstart[f], n = fstart[f + 1] - fstart[f];
            clip_convex(SU, SV, (int) su.size(), U + s, V + s, n, cu, cv);
            // Drop repeated vertices, including a closing copy of the first
            std::vector<double> pu, pv;
            for (size_t i = 0; i < cu.size(); i++) {
                  if (!pu.empty() && std::fabs(cu[i] - pu.back()) <= tol && std::fabs(cv[i] - pv.back()) <= tol) continue;
                  pu.push_back(cu[i]);
                  pv.push_back(cv[i]);
            }
            while (pu.size() > 1 && std::fabs(pu.front() - pu.back()) <= tol && std::fabs(pv.front() - pv.back()) <= tol) {
                  pu.pop_back();
                  pv.pop_back();
            }
            if (pu.size() < 3) continue;
            if (std::fabs(ring_area(pu.data(), pv.data(), (int) pu.size())) <= min_area) continue;
            piece++;
            for (size_t i = 0; i < pu.size(); i++) {
                  ou.push_back(pu[i]);
                  ov.push_back(pv[i]);
                  ow.push_back(face_height_at(U + s, V + s, W + s, n, pu[i], pv[i], tol));
                  oface.push_back(f + 1);
                  opiece.push_back(piece);
            }
      }
      writable::doubles ru(ou.begin(), ou.end()), rv(ov.begin(), ov.end()), rw(ow.begin(), ow.end());
      writable::integers rface(oface.begin(), oface.end()), rpiece(opiece.begin(), opiece.end());
      return writable::list({"u"_nm = ru, "v"_nm = rv, "w"_nm = rw, "face"_nm = rface, "piece"_nm = rpiece});
}

// Whether each of a set of rings is convex, the rings given end to end
[[cpp11::register]]
logicals rings_convex_cpp(doubles x, doubles y, integers start) {
      R_xlen_t k = start.size() - 1;
      writable::logicals out(k);
      for (R_xlen_t i = 0; i < k; i++) {
            int s = start[i], n = start[i + 1] - start[i];
            out[i] = ring_convex(REAL(x) + s, REAL(y) + s, n) ? TRUE : FALSE;
      }
      return out;
}
