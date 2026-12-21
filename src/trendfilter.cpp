#include <algorithm>
#include <cmath>
#include <vector>
#include <stdexcept>
#include <tuple>
#include <Eigen/Dense>
#include <Eigen/Sparse>
#include <Rcpp.h>
#include <RcppEigen.h>
#include <tvdenoising.h>
#include "utils.h"
#include "linearsystem.h"
#include "kf_utils.h"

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

LinearSystem linear_system;

double tf_gauss_loss(const VectorXd& y,
                     const VectorXd& theta,
                     const ArrayXd& weights) {
  return 0.5 * ((y - theta).array() * weights.sqrt()).matrix().squaredNorm();
}

double tf_penalty(const VectorXd& theta, const NumericVector& xd, double lam, int k) {
  Eigen::VectorXd Dv = Dkv(theta, k + 1, xd, true);
  return lam * Dv.lpNorm<1>();
}


// Gaussian only
double tf_objective(const VectorXd& y, const VectorXd& theta,
                    const NumericVector& xd,
                    const ArrayXd& weights, double lam, int k) {
  return tf_gauss_loss(y, theta, weights) + tf_penalty(theta, xd, lam, k);
}

// Matches initialization from package glmgen
// Not used in these ADMM updates (projection via Legendre polynomials is
// more stable, but left here as a reference implementation).
std::tuple<VectorXd,int> init_theta_nullspace(const VectorXd& y, const
    SparseMatrix<double>& penalty_mat) {
  SparseQR<SparseMatrix<double>, Ord> qr;
  qr.compute(penalty_mat.transpose());
  // Project y onto rowspace of C^{k+1}
  VectorXd beta = qr.solve(y);
  // Subtract residual off rowspace-projection to obtain nullspace projection.
  return std::make_tuple(y - (penalty_mat.transpose()) * beta, int(qr.info()));
}

VectorXd init_u(const VectorXd& residual, const NumericVector& xd, int k,
    const ArrayXd& weights) {
  // (Dk)^T u = y - \theta, from stationarity
  SparseQR<SparseMatrix<double>, Ord> qr;
  SparseMatrix<double> dk_mat = get_dk_mat(k, xd, false);
  qr.compute(dk_mat.transpose());
  return qr.solve((residual.array()*weights).matrix());
}

// Boundary constraints are imposed in the theta update by eliminating
// variables: theta = T eta. Near the left end, the first k + 1 values lie on
// a polynomial of degree m = left_degree, so the values at positions
// m + 1, ..., k are the Lagrange extrapolation of those at 0, ..., m, which
// stay free (likewise at the right end). Every other row of T is a column of
// the identity. T' A T keeps (nearly) the band structure of A, and the
// constraints hold exactly for every iterate. Returns a 0-column matrix when
// there are no constraints.
SparseMatrix<double> boundary_elimination_mat(const NumericVector& x, int k,
                                              int left_degree,
                                              int right_degree) {
  int n = x.size();
  bool cl = left_degree >= 0 && left_degree < k;
  bool cr = right_degree >= 0 && right_degree < k;
  if (!cl && !cr) return SparseMatrix<double>(n, 0);
  // eliminated[i] = true if theta_i is a function of the free values
  std::vector<bool> eliminated(n, false);
  if (cl) for (int j = left_degree + 1; j <= k; j++) eliminated[j] = true;
  if (cr) for (int j = n - 1 - k; j < n - 1 - right_degree; j++) eliminated[j] = true;
  std::vector<int> col(n, -1);
  int p = 0;
  for (int i = 0; i < n; i++) if (!eliminated[i]) col[i] = p++;
  std::vector<Eigen::Triplet<double>> trip;
  for (int i = 0; i < n; i++) if (!eliminated[i]) trip.emplace_back(i, col[i], 1.0);
  // theta_j = sum_i l_i(x_j) theta_i over the free nodes `nodes`
  auto add_lagrange = [&](int j, const std::vector<int>& nodes) {
    for (int i : nodes) {
      double li = 1.0;
      for (int l : nodes) {
        if (l != i) li *= (x[j] - x[l]) / (x[i] - x[l]);
      }
      trip.emplace_back(j, col[i], li);
    }
  };
  if (cl) {
    std::vector<int> nodes;
    for (int i = 0; i <= left_degree; i++) nodes.push_back(i);
    for (int j = left_degree + 1; j <= k; j++) add_lagrange(j, nodes);
  }
  if (cr) {
    std::vector<int> nodes;
    for (int i = n - 1 - right_degree; i < n; i++) nodes.push_back(i);
    for (int j = n - 1 - k; j < n - 1 - right_degree; j++) add_lagrange(j, nodes);
  }
  SparseMatrix<double> Tm(n, p);
  Tm.setFromTriplets(trip.begin(), trip.end());
  Tm.makeCompressed();
  return Tm;
}

// Rows of C: the boundary polynomial piece, through the first (last) k + 1
// points, has degree `left_degree` (`right_degree`). That is, the first
// (last) k - m discrete derivatives of order m + 1 vanish. Rows are scaled to
// unit norm. Returns a 0-row matrix when there are no constraints.
SparseMatrix<double> boundary_constraint_mat(const NumericVector& x, int k,
                                             int left_degree,
                                             int right_degree) {
  int n = x.size();
  int nl = (left_degree >= 0 && left_degree < k) ? k - left_degree : 0;
  int nr = (right_degree >= 0 && right_degree < k) ? k - right_degree : 0;
  SparseMatrix<double> cmat(nl + nr, n);
  std::vector<Eigen::Triplet<double>> trip;
  auto add_rows = [&](int m, int nrow, bool left, int offset) {
    SparseMatrix<double> D = get_dk_mat(m + 1, x, false);
    SparseMatrix<double, Eigen::RowMajor> Dr(D);
    int first = left ? 0 : Dr.rows() - nrow;
    for (int i = 0; i < nrow; i++) {
      double nrm = Dr.row(first + i).norm();
      for (SparseMatrix<double, Eigen::RowMajor>::InnerIterator it(Dr, first + i);
           it; ++it) {
        trip.emplace_back(offset + i, it.col(), it.value() / nrm);
      }
    }
  };
  if (nl > 0) add_rows(left_degree, nl, true, 0);
  if (nr > 0) add_rows(right_degree, nr, false, nl);
  cmat.setFromTriplets(trip.begin(), trip.end());
  return cmat;
}

void admm_single_lambda(int n, const Eigen::VectorXd& y, const NumericVector& xd,
  const Eigen::ArrayXd& weights, int k, Eigen::Ref<Eigen::VectorXd> theta,
  Eigen::Ref<Eigen::VectorXd> alpha, Eigen::Ref<Eigen::VectorXd> u, int& iter,
  double& obj_val, const Eigen::SparseMatrix<double>& dk_mat_sq,
  const Eigen::MatrixXd& denseD, const Eigen::VectorXd& s_seq, double lam,
  int max_iter, double rho_scale, double tol = 1e-5, int linear_solver = 2,
  bool equal_space = false,
  const SparseMatrix<double>& cmat = SparseMatrix<double>(0, 0)) {
  // Initialize internals
  VectorXd tmp(n-k);
  VectorXd Dth_tmp(alpha.size());
  VectorXd alpha_old(alpha);

  double rr, ss;
  double rho = lam * rho_scale;
  // With constraints, the theta update cannot simply return y, so keep the
  // linear system (barely) regularized as lambda -> 0.
  bool constrained = cmat.rows() > 0;
  double rho_ls = constrained ?
    std::max(rho, std::sqrt(Eigen::NumTraits<double>::epsilon())) : rho;
  bool use_ls = constrained || rho > Eigen::NumTraits<double>::epsilon();
  if (use_ls) {
    // LinearSystem linear_system;
    // Technically, can form one SparseQR object, analyze the pattern once,
    // and then re-use it.
    // So call analyzePattern once, and then factorize repeatedly.
    // https://eigen.tuxfamily.org/dox/classEigen_1_1SparseQR.html#aba8ae81fd3d4ce9139eccb6b7a0256b2
    linear_system.construct(y, weights, k, rho_ls, dk_mat_sq, denseD, s_seq, linear_solver);
    linear_system.compute(linear_solver);
  }

  // Perform ADMM updates
  int computation_info;
  iter = 0;
  // double best_objective = tf_objective(y, theta, xd, weights, lam, k);
  // VectorXd best_theta = theta;
  for (iter = 1; iter < max_iter; iter++) {
    if (iter % 1000 == 0) Rcpp::checkUserInterrupt(); // check if killed

    // theta update
    if (use_ls) {
      std::tie(theta, computation_info) = linear_system.solve(y, weights,
          alpha + u, k, xd, rho_ls, denseD, s_seq, linear_solver, equal_space);
    } else {
      theta = y;
    }
    // if (computation_info > 1) {
    //  std::cerr << "Eigen Sparse QR solve returned nonzero exit status.\n";
    // }
    Dth_tmp = Dkv(theta, k, xd);
    tmp = Dth_tmp - u;
    // alpha update
    alpha = tf_dp(tmp, 1 / rho_scale);
    // u update
    u += alpha - Dth_tmp;
    // double cur_objective = tf_objective(y, theta, xd, weights, lam, k);

    // Check for convergence
    rr = (Dth_tmp - alpha).norm() / alpha.size();
    ss = rho * Dktv(alpha - alpha_old, k, xd).norm() / dk_mat_sq.rows();
    alpha_old = alpha;
    if (rr < tol && ss < tol) break;
  }
  obj_val = tf_objective(y, theta, xd, weights, lam, k);
  // Rcpp::Rcout << iter << ": rr = " << rr << " ss = " << ss << std::endl;
}

// [[Rcpp::export]]
Rcpp::List admm_lambda_seq(
    NumericVector x,
    Eigen::VectorXd const y,
    Eigen::ArrayXd const weights,
    int k,
    Eigen::VectorXd lambda,
    int nlambda = 50,
    double lambda_max = -1.0,
    double lambda_min = -1.0,
    double lambda_min_ratio = 1e-5,
    int max_iter = 200,
    double rho_scale = 1.0,
    double tol = 1e-5,
    int linear_solver = 2,
    double space_tolerance_ratio = -1.0,
    int left_degree = -1,
    int right_degree = -1) {

  int n = x.size();
  // boundary constraints (none if the degree is negative or >= k)
  SparseMatrix<double> cmat = boundary_constraint_mat(
    x, k, left_degree, right_degree);
  bool constrained = cmat.rows() > 0;
  if (constrained && linear_solver == 2) {
    Rcpp::stop("Boundary constraints are not supported by the Kalman filter solver.");
  }
  // the theta update works in the free coordinates eta, theta = T eta
  linear_system.set_elimination(
    boundary_elimination_mat(x, k, left_degree, right_degree));
  // without constraints, the maximally smooth fit is a degree k polynomial,
  // otherwise it has the lower of the two boundary degrees
  int poly_degree = k;
  if (left_degree >= 0 && left_degree < poly_degree) poly_degree = left_degree;
  if (right_degree >= 0 && right_degree < poly_degree) poly_degree = right_degree;

  VectorXd dual_rhs;
  double cons_lambda_max = -1.0;
  if (constrained) {
    cons_lambda_max = get_lambda_max_constrained(
      x, y, weights, k, cmat, poly_degree, dual_rhs);
  }

  // A supplied `lambda` is used as is, otherwise it is all zeros on entry.
  if (!(lambda.maxCoeff() > 0)) {
    if (lambda_max < -tol) {
      lambda_max = constrained ?
        cons_lambda_max : get_lambda_max(x, y, weights, k);
    }
    get_lambda_seq(lambda, lambda_max, lambda_min, lambda_min_ratio, nlambda);
  }


  Eigen::MatrixXd theta(n, nlambda);
  Rcpp::NumericVector objective_val(nlambda);
  Rcpp::IntegerVector iters(nlambda);
  Rcpp::IntegerVector dof(nlambda);

  // Use DP solution for k=0.
  if (k == 0) {
    for (int i = 0; i < nlambda; i++) {
      theta.col(i) = tf_dp_weight(y, lambda[i], weights);
      objective_val[i] = tf_objective(y, theta.col(i), x, weights, lambda[i], k);
      dof[i] = calc_degrees_of_freedom(theta.col(i), k);
    }
    Rcpp::List out = Rcpp::List::create(
      Rcpp::Named("theta") = theta,
      Rcpp::Named("lambda") = lambda,
      Rcpp::Named("tf_objective") = objective_val,
      Rcpp::Named("iters") = iters
    );
    return out;
  }


  // Initialize difference matrices and other helper objects
  SparseMatrix<double> dk_mat = get_dk_mat(k, x, false);
  SparseMatrix<double> dk_mat_sq = dk_mat.transpose() * dk_mat;
  // Kalman filter objects
  bool equal_space = false;
  MatrixXd denseD;
  VectorXd s_seq;
  // configure `denseD` if using Kalman filter to contain the information in
  //  the first k nonzero columns in `dk_mat`. If evenly spaced, resize it to 1*k.
  if (linear_solver == 2) {
    // check if `x` is equally spaced
    equal_space = is_equal_space(x, space_tolerance_ratio < 0 ? std::sqrt(
      Eigen::NumTraits<double>::epsilon()) : space_tolerance_ratio);
    // initialize with the size of nonzero values in `dk_mat`
    denseD = MatrixXd::Zero(n - k, k + 1);
    // if using Kalman filter, save the rightmost nonzero value per row in
    //  `dk_mat` for unevenly space signals. For equally spaced signals,
    //  simplify it to one value.
    s_seq = equal_space ? VectorXd::Zero(1) : VectorXd::Zero(n);
    configure_denseD(x, denseD, s_seq, dk_mat, k, equal_space);
  }

  Eigen::MatrixXd alpha(n-k, nlambda);
  VectorXd u(n-k);

  // Initialize ADMM variables
  // Project onto Legendre polynomials to initialize for largest lambda.

  VectorXd poly_fit;
  VectorXd u_unit; // with constraints, the scaled dual of poly_fit times lambda
  if (constrained) {
    poly_fit = project_polynomials(x, y, weights, poly_degree);
    SparseQR<SparseMatrix<double>, Ord> qr;
    qr.compute(dk_mat.transpose());
    u_unit = qr.solve(-dual_rhs / rho_scale);
  }

  if (lambda_max > 0) {
    if (constrained) {
      theta.col(0) = poly_fit;
      u = u_unit / lambda[0];
    } else {
      theta.col(0) = project_polynomials(x, y, weights, k);
      u = init_u((theta.col(0) - y) / (lambda_max*rho_scale), x, k, weights);
    }
    alpha.col(0) = Dkv(theta.col(0), k, x);
  }

  for (int i = 0; i < nlambda; i++) {
    Rcpp::checkUserInterrupt();
    if (constrained && lambda[i] >= cons_lambda_max) {
      // The dual certifies that the polynomial fit is optimal here. ADMM
      // converges slowly for such large lambda, so use it directly.
      theta.col(i) = poly_fit;
      alpha.col(i) = Dkv(poly_fit, k, x);
      u = u_unit / lambda[i];
      iters[i] = 0;
      objective_val[i] = tf_objective(y, poly_fit, x, weights, lambda[i], k);
    } else {
      admm_single_lambda(n, y, x, weights, k,
        theta.col(i), alpha.col(i), u,
        iters[i], objective_val[i],
        dk_mat_sq, denseD, s_seq, lambda[i], max_iter, rho_scale,
        tol, linear_solver, equal_space, cmat);
    }
    dof[i] = calc_degrees_of_freedom(alpha.col(i), k);
    if (i + 1 < nlambda) {
      theta.col(i + 1) = theta.col(i);
      alpha.col(i + 1) = alpha.col(i);
      // u is the dual scaled by 1 / rho = 1 / (lambda * rho_scale)
      if (lambda[i + 1] > 0) u *= lambda[i] / lambda[i + 1];
    }
  }
  Rcpp::List out = Rcpp::List::create(
    Rcpp::Named("theta") = theta,
    Rcpp::Named("alpha") = alpha,
    Rcpp::Named("lambda") = lambda,
    Rcpp::Named("tf_objective") = objective_val,
    Rcpp::Named("iters") = iters,
    Rcpp::Named("dof") = dof
  );
  return out;
}

// The below is legacy code, currently unused.

// Rcpp::List admm_single_lambda_with_tracking(NumericVector x,
//     Eigen::VectorXd& y, const Eigen::ArrayXd& weights, int k,
//     double lam, int max_iter, double rho,
//     bool tridiag=false) {
//
//   int n = x.size();
//
//   // Initialize difference matrices and other helper objects
//   SparseMatrix<double> penalty_mat = get_penalty_mat(k+1, x);
//   SparseMatrix<double> dk_mat = get_dk_mat(k, x, false);
//   VectorXd wy = (y.array()*weights).matrix();
//
//   // Initialize theta, alpha, u
//   VectorXd theta = project_polynomials(x, y, weights, k);
//   VectorXd alpha = dk_mat * theta;
//   VectorXd u = init_u((theta-y)/rho, x, k, weights);
//   VectorXd tmp(n-k);
//
//   // Form Gram matrix and set up linear system for theta update
//   SparseMatrix<double> A = rho * (dk_mat.transpose() * dk_mat);
//   A.diagonal().array() += weights;
//   A.makeCompressed();
//
//   if (tridiag & (k != 1)) {
//     throw std::invalid_argument("`tridiag` can only be used with k=1.");
//   }
//   LinearSystem linear_system;
//   linear_system.compute(A, tridiag);
//
//   // Perform ADMM updates
//   int computation_info;
//   MatrixXd theta_mat(n, max_iter);
//   VectorXd objective_vec(max_iter);
//   int iter = 0;
//   theta_mat.col(iter) = theta;
//   objective_vec[iter] = tf_objective(y, theta, x, weights, lam, k);
//   VectorXd best_theta = theta;
//   double best_objective = objective_vec[iter];
//   for (iter = 1; iter < max_iter; iter++) {
//     // theta update
//     std::tie(theta, computation_info) = linear_system.solve(
//         wy + rho * (dk_mat.transpose() * (alpha + u)),
//         tridiag);
//     // if (computation_info > 1) {
//     //   std::cerr << "Eigen Sparse QR solve returned nonzero exit status.\n";
//     // }
//     tmp = dk_mat*theta - u;
//     // alpha update
//     alpha = tf_dp(tmp, lam/rho);
//     // u update
//     u += alpha - dk_mat*theta;
//     objective_vec[iter] = tf_objective(y, theta, x, weights, lam, k);
//     theta_mat.col(iter) = theta;
//     if (objective_vec[iter] < best_objective) {
//       best_objective = objective_vec[iter];
//       best_theta = theta;
//     }
//   }
//   // TODO: Implement stopping criterion
//   Rcpp::List return_list = Rcpp::List::create(
//       Rcpp::Named("theta") = best_theta,
//       Rcpp::Named("objective") = objective_vec,
//       Rcpp::Named("theta_mat") = theta_mat,
//       Rcpp::Named("computation_info") = computation_info);
//   return return_list;
// }

