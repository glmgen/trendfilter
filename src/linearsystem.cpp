#include <algorithm>
#include <cmath>
#include <stdexcept>
#include <tuple>
#include <Eigen/Dense>
#include <Eigen/Sparse>
#include <Rcpp.h>
#include <RcppEigen.h>
#include "utils.h"
#include "kf_utils.h"
#include "linearsystem.h"

// [[Rcpp::depends(RcppEigen)]]

typedef Eigen::COLAMDOrdering<int> Ord;

using Rcpp::NumericVector;
using Rcpp::IntegerVector;
using Eigen::SparseMatrix;
using Eigen::SparseQR;
using Eigen::ArrayXd;
using Eigen::VectorXd;
using Eigen::MatrixXd;
using Eigen::Map;

// An n x p matrix T with p > 0 makes the solvers (other than the Kalman
// filter) work with theta = T eta: they solve T' A T eta = T' v. Pass a
// matrix with no columns to turn this off.
void LinearSystem::set_elimination(const Eigen::SparseMatrix<double>& T) {
  Tm = T;
  elim = T.cols() > 0;
}

void LinearSystem::construct(const Eigen::VectorXd& y, const Eigen::ArrayXd& weights, 
    int k, double rho, const Eigen::SparseMatrix<double>& dk_mat_sq, 
    const Eigen::MatrixXd& Dseq, const Eigen::VectorXd& s_seq, int solver) {
  switch(solver) {
    case 0: [[fallthrough]];
    case 1: [[fallthrough]];
    case 3: {
      wy = (y.array() * weights).matrix();
      // Form Gram matrix and set up linear system for theta update
      A = rho * dk_mat_sq;
      A.diagonal().array() += weights;
      if (elim) {
        A = SparseMatrix<double>(Tm.transpose() * A * Tm);
        wy = Tm.transpose() * wy;
      }
      A.makeCompressed();
      break;
    }
    case 2: {
      int n = y.size();
      LinearSystem::kf_init(n, k, rho, Dseq, s_seq);
      break;
    }
  } 
}

void LinearSystem::compute(int solver) {
  switch(solver) {
    case 0: {
      std::tie(a, b, c) = extract_tridiag(A);
      cp = tridiag_forward(a, b, c);
      break;
    }
    case 1: {
      // Setting the pivot threshold to be negative forces SparseQR to be
      // maximally conservative in dropping columns, which is important when
      // the Gram matrix is ill-conditioned (which often is the case for
      // unequally spaced inputs.
      qr.setPivotThreshold(-1.0);
      qr.compute(A);
      break;
    }
    case 2:
      break;
    case 3: {
      cholesky.compute(A);
      break;
    }
  }
}

std::tuple<VectorXd,int> LinearSystem::solve(const Eigen::VectorXd& y, 
    const Eigen::ArrayXd& weights, const Eigen::VectorXd& adj_mean, int k, 
    Rcpp::NumericVector x, double rho, const Eigen::MatrixXd& Dseq, 
    const Eigen::VectorXd& s_seq, int solver, bool equal_space) {
  int info = 0;
  switch(solver) {
    case 0: {
      VectorXd v = Dktv(adj_mean, k, x);
      if (elim) v = Tm.transpose() * v;
      v = wy + rho * v;
      sol = tridiag_backsolve(a, b, cp, v);
      if (elim) sol = Tm * sol;
      break;
    }
    case 1: {
      VectorXd v = Dktv(adj_mean, k, x);
      if (elim) v = Tm.transpose() * v;
      v = wy + rho * v;
      sol = qr.solve(v);
      info = int(qr.info());
      if (elim) sol = Tm * sol;
      break;
    }
    case 2: {
      LinearSystem::kf_iter(y, weights, adj_mean, Dseq, s_seq, equal_space);
      break;
    }
    case 3: {
      VectorXd v = Dktv(adj_mean, k, x);
      if (elim) v = Tm.transpose() * v;
      v = wy + rho * v;
      sol = cholesky.solve(v);
      info = int(cholesky.info());
      if (elim) sol = Tm * sol;
      break;
    }
  }
  return std::make_tuple(sol, info);
}

// [[Rcpp::export]]
Eigen::VectorXd linear_single_solve_test(int linear_solver, const Eigen::VectorXd y, 
    const Eigen::ArrayXd weights, const Rcpp::NumericVector x, double rho, 
    const Eigen::VectorXd adj_mean) {
  int n = y.size();
  int k = n - adj_mean.size();
  SparseMatrix<double> dk_mat = get_dk_mat(k, x, false);
  SparseMatrix<double> dk_mat_sq = dk_mat.transpose() * dk_mat;
  // check if `x` is equally spaced
  bool equal_space = false;
  // configure `denseD` if using Kalman filter
  MatrixXd denseD;
  VectorXd s_seq;
  if (linear_solver == 2) {
    equal_space = is_equal_space(x, std::sqrt(Eigen::NumTraits<double>::epsilon()));
    denseD = MatrixXd::Zero(n - k, k + 1);
    s_seq = equal_space ? VectorXd::Zero(1) : VectorXd::Zero(n);
    configure_denseD(x, denseD, s_seq, dk_mat, k, equal_space);
  }

  VectorXd sol = VectorXd::Zero(n);
  LinearSystem linear_system;
  int info = 0;
  linear_system.construct(y, weights, k, rho, dk_mat_sq, denseD, s_seq, linear_solver);
  linear_system.compute(linear_solver);
  std::tie(sol, info) = linear_system.solve(y, weights, adj_mean, k, x, rho, denseD, 
    s_seq, linear_solver, equal_space);
  return sol;
}

void LinearSystem::kf_init(int n, int k, double rho, const Eigen::MatrixXd& Dseq, 
    const Eigen::VectorXd& s_seq) {
  // construct transition matrix A:
  T = MatrixXd::Zero(k, k);
  T.block(1, 0, k - 1, k - 1).diagonal() = VectorXd::Ones(k - 1);
  // other initialization: 
  a1 = VectorXd::Zero(k);
  at = MatrixXd::Zero(k, n + 1);
  P1 = MatrixXd::Zero(k, k);
  Pt = MatrixXd::Zero(k * k, n + 1);
  P1inf = MatrixXd::Identity(k, k);
  Pinf = MatrixXd::Zero(k * k, n + 1);
  Pinf.col(0) = Map<Eigen::VectorXd>(P1inf.data(), k * k);
  // forward: 
  d = 0;
  rankp = k;
  vt_b = 0.0;
  Ft_b = 0.0;
  Finf_b = 0.0;
  vt = VectorXd::Zero(n);
  Ft = VectorXd::Zero(n);
  Finf = VectorXd::Zero(n);
  Kt = MatrixXd::Zero(k, n);
  Kinf = MatrixXd::Zero(k, n);
  Kt_b = VectorXd::Zero(k);
  Kinf_b = VectorXd::Zero(k);
  RQR = s_seq.array().square().inverse();
  RQR *= 1 / rho; 
  T.row(0) = Dseq.row(0);
  // backward: 
  r = VectorXd::Zero(k);
  r1 = VectorXd::Zero(k);
  rtmp = VectorXd::Zero(k);
  L0 = MatrixXd::Zero(k, k);
  L1 = MatrixXd::Zero(k, k);
  Ptemp = MatrixXd::Zero(k, k);
}

void LinearSystem::kf_iter(const Eigen::VectorXd& y, const Eigen::ArrayXd& w, 
    const Eigen::VectorXd& c, const Eigen::MatrixXd& Dseq, 
    const Eigen::VectorXd& s_seq, bool equal_space) {
  int n = y.size();
  int k = a1.size();
  sol = VectorXd::Zero(n);
  // Leading observations with zero weight carry no information, and the
  // rows of D that involve them (rows 0, ..., f - 1) can always be satisfied
  // exactly by choosing those values. So filter from the first positive
  // weight, f, and fill in theta_{f-1}, ..., theta_0 afterwards by solving
  // (D theta)_j = c_j for theta_j. Otherwise the exact diffuse
  // initialization runs through all the leading zeros, and its covariances
  // grow polynomially in the number of steps, losing precision to
  // cancellation (errors of order 1 after ~30 leading zeros with k = 4).
  int f = 0;
  // (at most n - k, so the back-fill below stays in range even with fewer
  // than k + 1 positive weights, when the solution is not unique anyway)
  while (f < n - k && !(w(f) > 0)) f++;
  // initialize or reset iterator
  d = f;
  rankp = k;
  double rqr = RQR(0);
  double s = s_seq(0);
  // initialize or reset states and covariance matrices
  a1 = VectorXd::Zero(k);
  P1 = MatrixXd::Zero(k, k);
  P1inf = MatrixXd::Identity(k, k);
  Pinf.col(0) = Map<Eigen::VectorXd>(P1inf.data(), k * k);
  // the smoother recursions start from zero at the end of the series
  r.setZero();
  r1.setZero();
  // Step i is the transition into state i, which is row i - k of D (and
  // of c) for i >= k. The first k transitions start from the diffuse
  // initial state, so they carry no information, and any invertible
  // transition gives the same answer. Use a cyclic shift (orthogonal, no
  // noise): D's first row can have a tiny last coefficient (e.g., a large
  // first gap in x), and applying it k times shrinks the diffuse variance
  // below tolerance, so the diffuse phase never ends. The diffuse phase lasts
  // until k observations with positive weight have been seen, so with zero
  // weights it can end after d > k steps.
  MatrixXd T_init = MatrixXd::Zero(1, k);
  T_init(0, k - 1) = 1.0;
  auto set_row = [&](int i) {
    if (i - f < k) {
      T.row(0) = T_init;
      rqr = 0.0;
      return 0;
    }
    int j = i - k;
    if (!equal_space) {
      T.row(0) = Dseq.row(j);
      s = s_seq(j);
      rqr = RQR(j);
    } else {
      T.row(0) = Dseq.row(0);
      rqr = RQR(0);
    }
    return j;
  };
  while (rankp > 0 && d < n) {
    int j = set_row(d);
    double cd = d - f >= k ? c(j) / s : 0.0;
    df1step(y(d), cd, 1, 1 / w(d), T, rqr, a1, P1, P1inf, rankp, vt_b, Ft_b,
            Finf_b, Kt_b, Kinf_b);
    at.col(d + 1) = a1;
    vt(d) = vt_b;
    Ft(d) = Ft_b;
    Finf(d) = Finf_b;
    Kt.col(d) = Kt_b;
    Kinf.col(d) = Kinf_b;
    Pt.col(d + 1) = Map<VectorXd>(P1.data(), k * k);
    Pinf.col(d + 1) = Map<VectorXd>(P1inf.data(), k * k);
    d++;
  }
  for (int i = d; i < n; i++) {
    int j = set_row(i);
    f1step(y(i), c(j) / s, 1, 1 / w(i), T, rqr, a1, P1,
           vt_b, Ft_b, Kt_b);
    vt(i) = vt_b;
    Ft(i) = Ft_b;
    Kt.col(i) = Kt_b;
    at.col(i + 1) = a1;
    Pt.col(i + 1) = Map<VectorXd>(P1.data(), k * k);
  }
  for (int i = n - 1; i >= d; i--) {
    set_row(i);
    P1 = Map<MatrixXd>(Pt.col(i + 1).data(), k, k);
    sol(i) = at.col(i + 1)(0) - P1.row(0) * r;
    L0.col(0) = Kt.col(i) / Ft(i);
    r1 = r - L0.transpose() * r;
    r1(0) -=  vt(i) / Ft(i); 
    r = T.transpose() * r1;
  }
  for (int i = d - 1; i >= f; i--) {
    P1 = Map<MatrixXd>(Pt.col(i + 1).data(), k, k);
    P1inf = Map<MatrixXd>(Pinf.col(i + 1).data(), k, k);
    a1 = at.col(i + 1);
    sol(i) = a1(0) - P1.row(0) * r - P1inf.row(0) * r1;
    if (i > f) {
      set_row(i);
      if (Finf(i) > 0) {
        // simple version w/o mat multiplication:
        L0.col(0) = Kinf.col(i) / Finf(i);
        L1.col(0) = L0.col(0) * Ft(i) / Finf(i);
        L1.col(0) -= Kt.col(i) / Finf(i);
        rtmp = r1 - L0.transpose() * r1 + L1.transpose() * r;
        rtmp(0) -= vt(i) / Finf(i); 
        r1 = T.transpose() * rtmp;
        rtmp = r - L0.transpose() * r;
        r = T.transpose() * rtmp;
      } else {
        L1.col(0) = Kt.col(i) / Ft(i);
        rtmp = r - L1.transpose() * r;
        rtmp(0) -= vt(i) / Ft(i);
        r = T.transpose() * rtmp;
        rtmp = r1 - L1.transpose() * r1;
        r1 = T.transpose() * rtmp;
      }
    }
  }
  // Leading zero weights: row j of D gives
  //   theta_{j+k} = sum_m T_m theta_{j+k-1-m} + c_j / s_j,
  // so solve for theta_j (the m = k - 1 term).
  for (int j = f - 1; j >= 0; j--) {
    int row = equal_space ? 0 : j;
    double sj = s_seq(row);
    double acc = sol(j + k) - c(j) / sj;
    for (int m = 0; m < k - 1; m++) acc -= Dseq(row, m) * sol(j + k - 1 - m);
    sol(j) = acc / Dseq(row, k - 1);
  }
}
