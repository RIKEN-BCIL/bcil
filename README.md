# BCIL
Brain Connectomics Imaging Libraries

## Installation
1. Requires FSL (>=6.0), WORKBENCH (>=2.0.0), FreeSurfer (>=6.0.0) , matlab (>=2022b), R (>=4.3.0)

* matlab toolbox: DSE decomposition (https://github.com/asoroosh/DVARS)
* R toolbox: ggplot2, qcc
* jq
* ImageMagick

2. Donwload zip file of bcil and unzip the file
3. Configure the setting file ([unzipped directory]/bcilconf/settings.sh) for your environments

Default settings are:
```
export CARET7DIR=/usr/local/workbench/
export HCPPIPEDIR=/mnt/pub/devel/HCPPipeline
export FREESURFER_HOME=/usr/local/freesurfer-v0.0.0
export FSLDIR=/usr/local/fsl
export DVARSDIR=/mnt/pub/devel/git/DVARS-master
```
Please edit the paths using *nano* (or whatever editor you like) for your environments. CARET7DIR is the path to Workbench, HCPPIPEDIR to HCP pipeline, FREESURFER_HOME  to FreeSurfer, and DVARSDIR to DSE decomposition.

4. Set path to [unzipped directory]/bin
```
export PATH=[unzipped directory]/bin:$PATH
```
5. Run commands in the directory, [unzipped directory]/bin

### Optional: run the QC plots without a MATLAB license (MATLAB Runtime)

`hcppipe_qc` renders two of its figures (motion/greyordinate/DVARS plot and the
time-series plot) with MATLAB. By default these run in a live MATLAB session,
which needs a MATLAB license at run time. Alternatively you can run them on the
free MATLAB Runtime (MCR) with prebuilt standalone binaries, so **no MATLAB
license is consumed** when running `hcppipe_qc`.

Prebuilt binaries for **Linux x86_64 / MCR R2022b (v9.13)** are shipped in
`bin/compiled/`. On that platform you can skip straight to step 2. To run on a
different OS or MCR version, rebuild first (step 1).

1. (Only if you need to (re)build — e.g. other OS/MCR version.) Needs MATLAB with
   **MATLAB Compiler** and **Statistics and Machine Learning Toolbox** at build
   time; the `mcc` version must match the MCR version you will run with
   (R2022b = v9.13):
   ```
   MATLABROOT=/usr/local/MATLAB/R2022b bin/compile_qc_matlab.sh
   ```
   This regenerates `bin/compiled/{bcil_tsplot,bcil_motiongreyplot}` and their
   `run_*.sh` launchers. (Building needs a Compiler + Statistics license;
   *running* the result needs only the free MCR.)

2. In `bcilconf/settings.sh` switch the mode and point to the Runtime:
   ```
   export MATLAB_MODE=runtime
   export MCRROOT=/usr/local/MATLAB/R2022b    # an installed MCR (e.g. .../MATLAB_Runtime/v913) or a matching full MATLAB root
   ```

Leave `MATLAB_MODE=matlab` (the default) to keep using a live MATLAB session;
the behaviour is identical in both modes.

Followings are useful for QCing an individual subject:
```
$ hcppipe_qc
```
, which generates images and brain MRI quality metrics (BQM), and for group-wise QC:
```
$ hcppipe_gqc
```
, which generates control charts for many BQM across subjects and sites (or protocols).

Note that confidence levels in each chart are currently created by a conventional Shewhart's method based on assumptions of normality (ordinary metrics) or Poisson distribution (count data). Fully non-parametric method is under development for future release!

### Group QC summary page

`hcppipe_gqc` writes a `summary/qc_summary.html` page that, for multi-site /
travelling-subjects studies, includes a Site/Project overview (scanner model,
coil, demographics, per-site subject/session counts), a cohort age distribution,
and an **inter-site connectivity matrix** — how many subjects were scanned at
each pair of Site/Projects. The connectivity matrix is shown as a 2-D heatmap and,
when the page is opened online, also as an **interactive 3-D chart** (bars =
shared-subject counts, colored by the blend of the two sites' scanner-model
colors; drag to rotate, scroll to zoom).

**▶ [Open the interactive 3-D view](https://riken-bcil.github.io/bcil/)** 

## Bayesian lesion-symptom mapping

`bcil_blsm.sh` compares lesion frequency between two patient groups (e.g. patients with
and without a symptom) at every vertex, grayordinate or voxel, and returns Bayes factors.
The file type is detected from the extension: metric (`.func.gii`, `.shape.gii`),
CIFTI (`.dscalar.nii`) or volume (`.nii`, `.nii.gz`). Requires only Workbench and awk.
```
$ bcil_blsm.sh AOS_freq.func.gii DYS_freq.func.gii 2 2 out --mask cortex.func.gii
```
Inputs are the lesion frequency maps of the two groups (proportions or counts) and the
number of patients in each group. Outputs are the two-sided (`BF10`) and one-sided
(`BFplus`: group A more often lesioned; `BFminus`: group B more often lesioned) Bayes
factors, their log10, and a descriptive concordance map. The model uses uniform Beta(1,1)
priors on each group's lesion probability, which is the default Gunel-Dickey Bayes factor
under independent multinomial sampling (Jamil et al. 2017). BF > 3 is conventionally read as
moderate evidence. A Bayes factor compares lesion frequency between groups; it is not the
probability that a function is located at an element. Run without arguments for details,
or with `--table-only` to print the Bayes factor for every combination of counts.

## References

If you use these tools, please cite:

- For the multi-site harmonization protocol (HARP) and travelling-subject design:
  Koike S, Tanaka SC, Okada T, Aso T, Yamashita A, Yamashita O, et al.
  Brain/MINDS beyond human brain MRI project: A protocol for multi-level
  harmonization across brain disorders throughout the lifespan.
  *NeuroImage: Clinical*. 2021;30:102600.
  doi:[10.1016/j.nicl.2021.102600](https://doi.org/10.1016/j.nicl.2021.102600)

- For the surface defect score (SDS) and automated cortical-surface QC:
  Oi Y, Hirose M, Togo H, Yoshinaga K, Akasaka T, Okada T, Aso T, Takahashi R,
  Glasser MF, Hayashi T, Hanakawa T. Identifying and reverting the adverse
  effects of white matter hyperintensities on cortical surface analyses.
  *NeuroImage*. 2023;281:120377.
  doi:[10.1016/j.neuroimage.2023.120377](https://doi.org/10.1016/j.neuroimage.2023.120377)

- For Bayesian lesion-symptom mapping (`bcil_blsm.sh`), the Bayes factor used:
  Jamil T, Ly A, Morey RD, Love J, Marsman M, Wagenmakers EJ. Default "Gunel and Dickey"
  Bayes factors for contingency tables. *Behavior Research Methods*. 2017;49:638-652.
  doi:[10.3758/s13428-016-0739-8](https://doi.org/10.3758/s13428-016-0739-8)

- For Bayesian lesion-deficit inference with Bayes factor mapping (the approach that
  `bcil_blsm.sh` applies to surface, CIFTI and volume data):
  Sperber C, Gallucci L, Smaczny S, Umarova R. Bayesian lesion-deficit inference with
  Bayes factor mapping: key advantages, limitations, and a toolbox. *NeuroImage*.
  2023;271:120008.
  doi:[10.1016/j.neuroimage.2023.120008](https://doi.org/10.1016/j.neuroimage.2023.120008)

## License

MIT License; see [LICENSE](LICENSE). Files whose header states a different license
(e.g. those containing material derived from the Human Connectome Project) are
distributed under that license.
