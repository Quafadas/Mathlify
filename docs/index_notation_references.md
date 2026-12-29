# Index notation: references

Where the notation used by Mathlify, such as `C_ik = sum_j A_ij B_jk`, comes from, and who else uses it.

Mathlify always writes the sum. A repeated index alone does not add anything up, so this is ordinary index notation rather than Einstein's.

## Start here

- **Michael Nielsen, *Neural Networks and Deep Learning*, chapter 2.** <https://neuralnetworksanddeeplearning.com/chap2.html>
  Writes a layer almost as we do, `a_j = σ(sum_k w_jk a_k + b_j)`, with the layer number as a superscript. Then gives the matrix form, so the two can be compared.

## Origins

- **G. Ricci and T. Levi-Civita, "Méthodes de calcul différentiel absolu et leurs applications", 1900.**
  The memoir that set out the calculus behind the notation. Described in this biography of Ricci-Curbastro: <https://mathshistory.st-andrews.ac.uk/DSB/Ricci-Curbastro.pdf>
- **A. Einstein, "The Foundation of the General Theory of Relativity", *Annalen der Physik*, 1916.**
  Introduced leaving out the Σ when an index is repeated. Overview: <https://en.wikipedia.org/wiki/Einstein_notation>

## Derivatives of tensor formulas

- **S. Laue, M. Mitterreiter and J. Giesen, "Computing Higher Order Derivatives of Matrix and Tensor Expressions", NeurIPS 2018.** <https://proceedings.neurips.cc/paper/2018/hash/0a1bf96b7165e962e90cb14648c9462d-Abstract.html>
  Differentiates formulas in Ricci notation, which has upper and lower indices. The results are again compact matrix and tensor expressions.
- **S. Laue, M. Mitterreiter and J. Giesen, "A Simple and Efficient Tensor Calculus for Machine Learning", 2020.** <https://arxiv.org/abs/2010.03313>
  The same with the simpler Einstein notation, which deep learning frameworks use. Probably the closest to what Mathlify does.

## Programming

- **A. Paszke et al., "Getting to the Point: Index Sets and Parallelism-Preserving Autodiff for Pointful Array Programming", ICFP 2021.** <https://arxiv.org/abs/2104.05372>
  Describes Dex, a language built around explicit indexing, with automatic differentiation.
- **NumPy, `einsum`.** <https://numpy.org/doc/stable/reference/generated/numpy.einsum.html>
  The same idea in a string: `einsum("ij,jk->ik", A, B)` is `C_ik = sum_j A_ij B_jk`. The part after the arrow has the role of our left side.

## An alternative

- **D. Chiang, A. M. Rush and B. Barak, "Named Tensor Notation", *Transactions on Machine Learning Research*, 2023.** <https://arxiv.org/abs/2102.13196>
  Gives axes whole names, such as `seq` and `key`, instead of single letters, so that their order doesn't matter.
