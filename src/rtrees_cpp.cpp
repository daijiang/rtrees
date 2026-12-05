// rtrees_cpp.cpp — performance-critical helpers for rtrees
//
// bind_tip_core_cpp():
//   Replaces the multiple [.data.table passes inside bind_tip() with two
//   single C++ loops.  Handles the four grafting cases.
//
// gt_*() (GraftTree):
//   A mutable tree held in C++ behind an external pointer, used by
//   get_one_tree().  Each graft is O(1): rows are only appended and node
//   numbers are assigned once, in gt_export(), from two linked lists that
//   record where each new tip / internal node falls in ape's numbering.  The
//   export reproduces exactly the numbering that repeated bind_tip_core_cpp()
//   calls would give.  gt_internal_offspring() walks only the target clade.
//
// mrca_groups_cpp():
//   MRCA of many groups of tips in one pass (used by add_root_info()).

#include <Rcpp.h>
#include <string>
#include <unordered_map>
#include <vector>
#include <queue>
using namespace Rcpp;

// ---------------------------------------------------------------------------
// bind_tip_core_cpp
// ---------------------------------------------------------------------------
// Input vectors are the columns of the tree data.table (parent, node,
// branch.length, label, is_tip).  Returns a named list of five new vectors
// (same columns, extended by 1 or 2 rows) ready to be coerced back into a
// data.table/tibble without any R-level looping.
//
// sequential is always FALSE here (max_offspring = Ntip), which is safe
// because get_one_tree() rebuilds the phylo from the tibble at the end.

// [[Rcpp::export]]
List bind_tip_core_cpp(
    IntegerVector   parent,
    IntegerVector   node,
    NumericVector   branch_length,
    CharacterVector label,
    LogicalVector   is_tip,
    std::string     where,
    std::string     tip_label,
    std::string     node_label_str,
    double          frac,
    bool            new_node_above,
    double          node_height
) {
  const int n = parent.size();

  // --- locate target row ---
  int where_idx = -1;
  for (int i = 0; i < n; i++) {
    if ((std::string)label[i] == where) { where_idx = i; break; }
  }
  if (where_idx < 0) stop("'where' label not found in tree");

  const bool   w_is_tip  = (bool)is_tip[where_idx];
  const int    node_orig = node[where_idx];
  const int    par_orig  = parent[where_idx];
  const bool   at_root   = (par_orig == node_orig);
  const double bl_orig   = branch_length[where_idx];

  // Ntip = max_offspring (sequential = FALSE)
  int Ntip = 0;
  for (int i = 0; i < n; i++) if (is_tip[i]) Ntip++;

  // Determine output size
  const int n_extra = (w_is_tip || (new_node_above && !at_root)) ? 2 : 1;
  const int n_new   = n + n_extra;

  IntegerVector   r_parent(n_new);
  IntegerVector   r_node(n_new);
  NumericVector   r_bl(n_new);
  CharacterVector r_label(n_new);
  LogicalVector   r_is_tip(n_new, false);

  // -------------------------------------------------------------------------
  // Case 1: internal node, direct attach (NOT new_node_above, NOT at_root)
  //   all parents += 1
  //   internal nodes (> Ntip) += 1
  //   append: parent = node_orig+1, node = Ntip+1
  // -------------------------------------------------------------------------
  if (!w_is_tip && !at_root && !new_node_above) {
    for (int i = 0; i < n; i++) {
      r_parent[i] = parent[i] + 1;
      r_node[i]   = (node[i] > Ntip) ? node[i] + 1 : node[i];
      r_bl[i]     = branch_length[i];
      r_label[i]  = label[i];
      r_is_tip[i] = is_tip[i];
    }
    r_parent[n] = node_orig + 1;
    r_node[n]   = Ntip + 1;
    r_bl[n]     = node_height;
    r_label[n]  = tip_label;
    r_is_tip[n] = true;
  }

  // -------------------------------------------------------------------------
  // Case 2: root node
  //   all parents += 1, all nodes += 1
  //   new tip: node = 1 (lowest), parent = root_node+1
  // -------------------------------------------------------------------------
  else if (!w_is_tip && at_root) {
    for (int i = 0; i < n; i++) {
      r_parent[i] = parent[i] + 1;
      r_node[i]   = node[i] + 1;
      r_bl[i]     = branch_length[i];
      r_label[i]  = label[i];
      r_is_tip[i] = is_tip[i];
    }
    r_parent[n] = node_orig + 1;
    r_node[n]   = 1;
    r_bl[n]     = node_height;
    r_label[n]  = tip_label;
    r_is_tip[n] = true;
  }

  // -------------------------------------------------------------------------
  // Case 3: internal node, new_node_above = TRUE
  //   Pass 1: parent >= node_orig += 1; node >= node_orig += 1
  //   Insert new internal node at slot n (node = node_orig)
  //   Update where's parent = node_orig, bl = bl*(1-frac)
  //   Pass 2: all parents += 1; nodes > Ntip += 1
  //   Append tip: parent = node_orig+1, node = Ntip+1
  // -------------------------------------------------------------------------
  else if (!w_is_tip && new_node_above && !at_root) {
    // Pass 1
    for (int i = 0; i < n; i++) {
      r_parent[i] = (parent[i] >= node_orig) ? parent[i] + 1 : parent[i];
      r_node[i]   = (node[i] >= node_orig)   ? node[i] + 1   : node[i];
      r_bl[i]     = branch_length[i];
      r_label[i]  = label[i];
      r_is_tip[i] = is_tip[i];
    }
    // Override where's parent and bl
    r_parent[where_idx] = node_orig;
    r_bl[where_idx]     = bl_orig * (1.0 - frac);

    // New internal node
    r_parent[n] = par_orig;      // par_orig < node_orig, unchanged after pass 1
    r_node[n]   = node_orig;
    r_bl[n]     = bl_orig * frac;
    r_label[n]  = node_label_str;
    r_is_tip[n] = false;

    // Pass 2 over n+1 rows
    for (int i = 0; i < n + 1; i++) {
      r_parent[i]++;
      if (r_node[i] > Ntip) r_node[i]++;
    }

    // New tip
    r_parent[n + 1] = node_orig + 1;   // node_orig is internal (> Ntip), got +1 in pass2
    r_node[n + 1]   = Ntip + 1;
    r_bl[n + 1]     = bl_orig * (1.0 - frac) + node_height;
    r_label[n + 1]  = tip_label;
    r_is_tip[n + 1] = true;
  }

  // -------------------------------------------------------------------------
  // Case 4: target is a tip
  //   Pass 1: parent > par_orig += 1; node > par_orig += 1
  //   Override where's parent = par_orig+1, bl = bl*(1-frac)
  //   New internal node at slot n: parent=par_orig, node=par_orig+1
  //   Pass 2: all parents += 1; nodes > node_orig += 1
  //   Append tip: parent=par_orig+2, node=node_orig+1
  // -------------------------------------------------------------------------
  else {
    // Pass 1
    for (int i = 0; i < n; i++) {
      r_parent[i] = (parent[i] > par_orig) ? parent[i] + 1 : parent[i];
      r_node[i]   = (node[i] > par_orig)   ? node[i] + 1   : node[i];
      r_bl[i]     = branch_length[i];
      r_label[i]  = label[i];
      r_is_tip[i] = is_tip[i];
    }
    // Override where (tip): new parent = par_orig+1 (the new internal node)
    r_parent[where_idx] = par_orig + 1;
    r_bl[where_idx]     = bl_orig * (1.0 - frac);

    // New internal node
    r_parent[n] = par_orig;
    r_node[n]   = par_orig + 1;
    r_bl[n]     = bl_orig * frac;
    r_label[n]  = node_label_str;
    r_is_tip[n] = false;

    // Pass 2 over n+1 rows
    for (int i = 0; i < n + 1; i++) {
      r_parent[i]++;
      if (r_node[i] > node_orig) r_node[i]++;
    }

    // New tip
    r_parent[n + 1] = par_orig + 2;
    r_node[n + 1]   = node_orig + 1;
    r_bl[n + 1]     = bl_orig * (1.0 - frac);
    r_label[n + 1]  = tip_label;
    r_is_tip[n + 1] = true;
  }

  return List::create(
    Named("parent")        = r_parent,
    Named("node")          = r_node,
    Named("branch.length") = r_bl,
    Named("label")         = r_label,
    Named("is_tip")        = r_is_tip
  );
}

// ---------------------------------------------------------------------------
// GraftTree
// ---------------------------------------------------------------------------
// Rows are 0-based and never move: rows 0..n0-1 are the nodes of the input
// tree in ape order (row i = node i+1); grafted rows are appended.  Row ids
// therefore match the rows of phylo_to_vecs() and of the vectors that
// repeated bind_tip_core_cpp() calls would build, so children lists (kept in
// increasing row order) give the same BFS order, and the same random draws,
// as the former implementation.

struct GraftTree {
  std::vector<int>    parent;          // parent row, -1 for the root
  std::vector<double> bl;
  std::vector<std::string> label;
  std::vector<char>   is_tip;
  std::vector<char>   eligible;        // may receive a family-level graft
  std::vector<std::vector<int> > children;
  std::unordered_map<std::string, int> index;   // label -> row
  // ordering of tips / internal nodes in ape numbering (doubly linked lists)
  std::vector<int> next, prev;
  int tip_head, tip_tail, int_head, int_tail;
  int root;
  int n_tip;

  int add_row(int par, double b, const std::string& lab, bool tip) {
    int r = (int)parent.size();
    parent.push_back(par);
    bl.push_back(b);
    label.push_back(lab);
    is_tip.push_back(tip);
    eligible.push_back(!tip);   // new internal nodes are always eligible
    children.push_back(std::vector<int>());
    next.push_back(-1);
    prev.push_back(-1);
    index[lab] = r;
    if (par >= 0) children[par].push_back(r);
    return r;
  }
  void insert_after(int a, int r, int& tail) {   // r after a
    int b = next[a];
    next[a] = r; prev[r] = a; next[r] = b;
    if (b >= 0) prev[b] = r; else tail = r;
  }
  void insert_before(int a, int r, int& head) {  // r before a
    int b = prev[a];
    prev[a] = r; next[r] = a; prev[r] = b;
    if (b >= 0) next[b] = r; else head = r;
  }
  void detach_child(int par, int child) {
    std::vector<int>& ch = children[par];
    for (size_t k = 0; k < ch.size(); k++) {
      if (ch[k] == child) { ch.erase(ch.begin() + k); return; }
    }
  }
};

static GraftTree* gt_get(SEXP ptr) {
  XPtr<GraftTree> p(ptr);
  if (p.get() == NULL) stop("invalid graft tree pointer");
  return p.get();
}

static int gt_row_of(GraftTree* gt, const std::string& lab) {
  auto it = gt->index.find(lab);
  if (it == gt->index.end()) stop("label '%s' not found in tree", lab);
  return it->second;
}

// parent: node number of each node's parent (root: itself); node i is row i.
// [[Rcpp::export]]
SEXP gt_new(IntegerVector parent, NumericVector branch_length,
            CharacterVector label, int n_tip) {
  const int n = parent.size();
  if (branch_length.size() != n || label.size() != n)
    stop("parent, branch_length and label must have the same length");
  if (n_tip < 1 || n_tip >= n) stop("invalid number of tips");
  GraftTree* gt = new GraftTree();
  XPtr<GraftTree> ptr(gt, true);
  gt->parent.reserve(n); gt->bl.reserve(n); gt->label.reserve(n);
  gt->is_tip.reserve(n); gt->children.reserve(n);
  gt->next.reserve(n); gt->prev.reserve(n);
  gt->index.reserve(2 * n);
  gt->n_tip = n_tip;
  gt->root = n_tip;   // ape: root is node Ntip + 1
  for (int i = 0; i < n; i++) {
    int p = parent[i] - 1;
    if (p == i) p = -1;
    if (i == gt->root) {
      if (p != -1) stop("node Ntip + 1 is not the root");
    } else if (p < 0 || p >= n) {
      stop("invalid parent for node %d", i + 1);
    }
    double b = NumericVector::is_na(branch_length[i]) ? 0.0 : branch_length[i];
    gt->parent.push_back(p);
    gt->bl.push_back(b);
    gt->label.push_back(std::string(label[i]));
    gt->is_tip.push_back(i < n_tip);
    gt->eligible.push_back(0);
    gt->children.push_back(std::vector<int>());
    gt->next.push_back(-1);
    gt->prev.push_back(-1);
    gt->index[gt->label[i]] = i;   // last row wins for duplicated labels
  }
  for (int i = 0; i < n; i++) {
    if (gt->parent[i] >= 0) gt->children[gt->parent[i]].push_back(i);
  }
  for (int i = 0; i < n; i++) {
    int last = (i == n_tip - 1 || i == n - 1);
    gt->next[i] = last ? -1 : i + 1;
    gt->prev[i] = (i == 0 || i == n_tip) ? -1 : i - 1;
  }
  gt->tip_head = 0;       gt->tip_tail = n_tip - 1;
  gt->int_head = n_tip;   gt->int_tail = n - 1;
  return ptr;
}

// Same four cases (and results) as bind_tip_core_cpp(); returns the 1-based
// rows added (new internal node first, if any, then the new tip).
// [[Rcpp::export]]
IntegerVector gt_graft(SEXP ptr, std::string where, std::string tip_label,
                       std::string node_label, double frac,
                       bool new_node_above, double node_height) {
  GraftTree* gt = gt_get(ptr);
  const int w = gt_row_of(gt, where);
  const bool w_tip = gt->is_tip[w];
  const bool at_root = (w == gt->root);
  const double bl_w = gt->bl[w];

  if (!w_tip && (at_root || !new_node_above)) {
    // Cases 1 and 2: attach the tip to the node itself
    int t = gt->add_row(w, node_height, tip_label, true);
    if (at_root) gt->insert_before(gt->tip_head, t, gt->tip_head);
    else         gt->insert_after(gt->tip_tail, t, gt->tip_tail);
    gt->n_tip++;
    return IntegerVector::create(t + 1);
  }

  // Cases 3 and 4: new internal node m on the branch above w
  const int p = gt->parent[w];
  gt->detach_child(p, w);
  int m = gt->add_row(p, bl_w * frac, node_label, false);
  gt->parent[w] = m;
  gt->bl[w] = bl_w * (1.0 - frac);
  gt->children[m].push_back(w);
  int t;
  if (!w_tip) {   // Case 3: above an internal node
    t = gt->add_row(m, bl_w * (1.0 - frac) + node_height, tip_label, true);
    gt->insert_before(w, m, gt->int_head);
    gt->insert_after(gt->tip_tail, t, gt->tip_tail);
  } else {        // Case 4: on a tip's branch
    t = gt->add_row(m, bl_w * (1.0 - frac), tip_label, true);
    gt->insert_after(p, m, gt->int_tail);
    gt->insert_after(w, t, gt->tip_tail);
  }
  gt->n_tip++;
  return IntegerVector::create(m + 1, t + 1);
}

// 1-based row of a label (NA if absent)
// [[Rcpp::export]]
int gt_row(SEXP ptr, std::string label) {
  GraftTree* gt = gt_get(ptr);
  auto it = gt->index.find(label);
  return it == gt->index.end() ? NA_INTEGER : it->second + 1;
}

// branch length, label and parent label of a (1-based) row
// [[Rcpp::export]]
List gt_info(SEXP ptr, int row) {
  GraftTree* gt = gt_get(ptr);
  const int r = row - 1;
  if (r < 0 || r >= (int)gt->parent.size()) stop("row out of range");
  const int p = gt->parent[r];
  return List::create(
    Named("branch.length") = gt->bl[r],
    Named("label")         = gt->label[r],
    Named("parent_label")  = (p >= 0) ? gt->label[p] : gt->label[r]
  );
}

// Mark the nodes with these labels as eligible for family-level grafts
// (genus / family basal and root nodes). Unknown labels are ignored.
// [[Rcpp::export]]
void gt_set_eligible(SEXP ptr, CharacterVector labels) {
  GraftTree* gt = gt_get(ptr);
  for (int k = 0; k < labels.size(); k++) {
    if (labels[k] == NA_STRING) continue;
    auto it = gt->index.find(std::string(labels[k]));
    if (it != gt->index.end()) gt->eligible[it->second] = 1;
  }
}

// Labels and branch lengths of all internal descendants of `where`, in BFS
// order (children in increasing row order); with eligible_only, only those
// marked eligible (the BFS still walks the whole clade). n_internal is the
// number of internal descendants, eligible or not.
// [[Rcpp::export]]
List gt_internal_offspring(SEXP ptr, std::string where, bool eligible_only = false) {
  GraftTree* gt = gt_get(ptr);
  const int w = gt_row_of(gt, where);
  std::vector<int> out;
  int n_internal = 0;
  std::vector<int> queue(1, w);
  for (size_t q = 0; q < queue.size(); q++) {
    const std::vector<int>& ch = gt->children[queue[q]];
    for (size_t k = 0; k < ch.size(); k++) {
      if (!gt->is_tip[ch[k]]) {
        n_internal++;
        if (!eligible_only || gt->eligible[ch[k]]) out.push_back(ch[k]);
        queue.push_back(ch[k]);
      }
    }
  }
  const int m = (int)out.size();
  CharacterVector lab(m);
  NumericVector b(m);
  for (int k = 0; k < m; k++) {
    lab[k] = Rf_mkCharCE(gt->label[out[k]].c_str(), CE_UTF8);
    b[k] = gt->bl[out[k]];
  }
  return List::create(Named("label") = lab, Named("branch.length") = b,
                      Named("n_internal") = n_internal);
}

// Columns parent, node, branch.length, label, is_tip in node-number order
// (the root row has parent == node), as a tbl_tree sorted by node.
// [[Rcpp::export]]
List gt_export(SEXP ptr) {
  GraftTree* gt = gt_get(ptr);
  const int n = (int)gt->parent.size();
  std::vector<int> num(n, 0);
  std::vector<int> order;   // rows in node-number order
  order.reserve(n);
  for (int r = gt->tip_head; r >= 0; r = gt->next[r]) order.push_back(r);
  for (int r = gt->int_head; r >= 0; r = gt->next[r]) order.push_back(r);
  if ((int)order.size() != n) stop("internal error: corrupted node order");
  for (int k = 0; k < n; k++) num[order[k]] = k + 1;

  IntegerVector op(n), on(n);
  NumericVector ob(n);
  CharacterVector ol(n);
  LogicalVector ot(n);
  for (int k = 0; k < n; k++) {
    const int r = order[k];
    on[k] = k + 1;
    op[k] = gt->parent[r] >= 0 ? num[gt->parent[r]] : k + 1;
    ob[k] = gt->bl[r];
    ol[k] = Rf_mkCharCE(gt->label[r].c_str(), CE_UTF8);
    ot[k] = gt->is_tip[r];
  }
  return List::create(
    Named("parent")        = op,
    Named("node")          = on,
    Named("branch.length") = ob,
    Named("label")         = ol,
    Named("is_tip")        = ot
  );
}

// ---------------------------------------------------------------------------
// mrca_groups_cpp
// ---------------------------------------------------------------------------
// For each group of tip numbers (1-based), the node number of its MRCA and
// the number of tips below that MRCA.  Uses the fact that the MRCA of a set
// is the MRCA of its first and last members in preorder.  O(n) set-up, then
// O(group size + depth) per group.

// [[Rcpp::export]]
List mrca_groups_cpp(IntegerMatrix edge, int n_tip, int n_node, List groups) {
  const int n = n_tip + n_node;
  const int ne = edge.nrow();
  std::vector<int> par(n + 1, 0);
  std::vector<int> n_child(n + 2, 0);
  for (int e = 0; e < ne; e++) {
    int a = edge(e, 0), b = edge(e, 1);
    if (a < 1 || a > n || b < 1 || b > n) stop("invalid edge matrix");
    par[b] = a;
    n_child[a]++;
  }
  // CSR children
  std::vector<int> start(n + 2, 0);
  for (int v = 1; v <= n; v++) start[v + 1] = start[v] + n_child[v];
  std::vector<int> fill(start.begin(), start.end());
  std::vector<int> kids(ne);
  for (int e = 0; e < ne; e++) kids[fill[edge(e, 0)]++] = edge(e, 1);

  const int root = n_tip + 1;
  std::vector<int> pre(n + 1, -1), depth(n + 1, 0), ntips(n + 1, 0);
  std::vector<int> order;
  order.reserve(n);
  std::vector<int> stack(1, root);
  while (!stack.empty()) {
    int v = stack.back(); stack.pop_back();
    pre[v] = (int)order.size();
    order.push_back(v);
    for (int k = start[v + 1] - 1; k >= start[v]; k--) {
      int c = kids[k];
      depth[c] = depth[v] + 1;
      stack.push_back(c);
    }
  }
  if ((int)order.size() != n) stop("tree is not connected or not rooted at Ntip + 1");
  for (int k = n - 1; k >= 0; k--) {
    int v = order[k];
    if (v <= n_tip) ntips[v] = 1;
    if (v != root) ntips[par[v]] += ntips[v];
  }

  const int G = groups.size();
  IntegerVector mrca(G), below(G);
  for (int g = 0; g < G; g++) {
    IntegerVector tips = groups[g];
    int lo = -1, hi = -1;
    for (int k = 0; k < tips.size(); k++) {
      int t = tips[k];
      if (t == NA_INTEGER || t < 1 || t > n) continue;
      if (lo < 0 || pre[t] < pre[lo]) lo = t;
      if (hi < 0 || pre[t] > pre[hi]) hi = t;
    }
    if (lo < 0) { mrca[g] = NA_INTEGER; below[g] = NA_INTEGER; continue; }
    int a = lo, b = hi;
    while (depth[a] > depth[b]) a = par[a];
    while (depth[b] > depth[a]) b = par[b];
    while (a != b) { a = par[a]; b = par[b]; }
    mrca[g] = a;
    below[g] = ntips[a];
  }
  return List::create(Named("mrca") = mrca, Named("n_tips_below") = below);
}
