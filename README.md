```ascii
___________.__        __          
\_   _____/|__|____ _/  |_  ______
 |    __)  |  \__  \\   __\/  ___/
 |     \   |  |/ __ \|  |  \___ \ 
 \___  /   |__(____  /__| /____  >
     \/            \/          \/ 
```
Fiats: Functional inference and training for surrogates
=======================================================
Alternatively, _Fortran inference and training for science_.

[Overview](#overview) | [Getting Started](#getting-started) | [Documentation](#documentation) | [Publications](#publications)

Overview
--------
Fiats supports research on the training and deployment of neural-network surrogate models for computational science.
Fiats also provides a platform for exploring and advancing the native parallel programming features of Fortran 2023 in the context of deep learning.
The design of Fiats centers around functional programming patterns that facilitate concurrency, including loop-level parallelism via the `do concurrent` construct and Single-Program, Multiple Data (SMPD) parallelism via "multi-image" (e.g., multithreaded or multiprocess) execution.
Towards these ends,

* Most Fiats procedures are `pure` and thus satisfy a language requirement for invocation inside `do concurrent`,
* The network training procedure uses `do concurrent` to expose automatic parallelization opportunities to compilers, and
* Exploiting multi-image execution to speedup training is under investigation.

To broaden support for the native parallel features, the Fiats contributors also write compiler tests, bug reports, and patches; develop a parallel runtime library ([Caffeine]); participate in the language standardization process; and provide example inference and training code for exercising and evaluating compilers' automatic parallelization capabilities on processors and accelerators, including Graphics Processing Units (GPUs).

Available optimizers:

* Stochastic gradient descent and
* Adam (recommended).

Supported network types:

* Feed-forward networks and
* Residual networks (for inference only).

Supported activation functions:

* Sigmoid,
* RELU,
* GELU,
* Swish, and
* Step (for inference only).

Please submit a pull request or an issue to add or request other optimizers, network types, or activation functions.

Getting Started
---------------

### Examples and demonstration applications
The [example] subdirectory contains demonstrations of several relatively simple use cases.
We recommend reviewing the examples to see how to handle basic tasks such as configuring a network training run or reading a neural network and using it to perform inference.

The [demo] subdirectory contains demonstration applications that depend on Fiats but build separately due to requiring additional prerequisites such as [NetCDF] and [HDF5].
The demonstration applications
 - Train a cloud microphysics model surrogate for the Intermediate Complexity Atmospheric Research ([ICAR]) package,
 - Perform inference using a pretrained model for aerosol dynamics in the Energy Exascale Earth System ([E3SM]) package, and
 - Calculate ICAR cloud microphysics tensor component statistics that provide useful insights for training-data reduction.

### Building and Testing
Because this repository supports programming language research, the code exercises new language features in novel ways.
We recommend using any compiler's latest release or even building open-source compilers from source.
With the one of the compilers below and the Fortran Package Manager ([`fpm`]) installed and in your `PATH`, the commands in the table below will build and run the Fiats test suite.

Compiler |Example build/test commands
---------|------------------------------------------------------------------------------------------------
LLVM     |`fpm test --compiler flang --profile release`
GCC      |`fpm test --compiler gfortran --profile release`
Intel    |`fpm test --compiler ifx --flag "-fpp -O3 -coarray" --profile release`
LFortran |`fpm test --compiler lfortran --flag "--fast --cpp --realloc-lhs-arrays --separate-compilation"`
NAG      |`fpm test --compiler nagfor --profile release`

where `fpm` automatically downloads, builds, and links against the two Fiats dependencies:
[Julienne](https://go.lbl.gov/julienne) (automatically downloaded by `fpm`) and
[Assert](https://go.lbl.gov/assert) (automatically downloaded by `fpm`)

#### Known issues
1. With `fpm` versions older than 0.13.0, replace `flang` with `flang-new` above.
2. Testing with `ifx` reports one failure: a test that converts a neural network with varying-width hidden layers to and from JSON.

### Parallelism
#### Flang
With [LLVM] `flang`, one can automatically parallelize batch inferences on central processing units (CPUs).
For example, run [concurrent-inferences](./example/concurrent-inferences.f90) in parallel as follows:
```
fpm run \
  --example concurrent-inferences \
  --compiler flang
  --flag "-cpp -O3 -fopenmp -fdo-concurrent-to-openmp=host" \
  -- --network model.json
```
where `model.json` must be a neural network in the [JSON] format used by Fiats and the companion [nexport] package.
[Rouson et al. (June, 2025)](https://dx.doi.org/10.25344/S4VG6T) demonstrated that this approach achieves performance on par with using OpenMP compiler directives.
Work is under way to automatically parallelize training on CPUs and to offload inference and training to GPUs.

#### LFortran
With `lfortran`, one can run the Fiats test suite on GPUs using commands of the form
```
fpm test --compiler lfortran --flag "--fast --cpp --realloc-lhs-arrays --separate-compilation --gpu=<model>"`
```
after replacing `<model>` above with one of the following options according to your platform:
1. `cuda` for NVIDIA GPUs
2. `hip` for AMD GPUs
3. `metal` for Apple GPUs
3. `openmp` for CPUs

### Configuring a training run
Fiats imports hyperparameters and network configurations to and from JSON files.
To see the expected file format, run the [print-training-configuration] example as follows:
```
% fpm run --example print-training-configuration --compiler gfortran
```
which should produce output like the following:
```
Project is up to date
{
    "hyperparameters": {
        "mini-batches" : 10,
        "learning rate" : 1.5,
        "optimizer" : "adam"
    }
,
    "network configuration": {
        "skip connections" : false,
        "nodes per layer" : [2,72,2],
        "activation function" : "sigmoid"
    }
,
    "tensor names": {
        "inputs"  : ["pressure","temperature"],
        "outputs" : ["saturated mixing ratio"]
    },  
     "training data file names": {
         "path" : "fiats-training-data",
         "inputs prefix"  : "training_input-image-",
         "outputs prefix" : "training_output-image-",
         "infixes" : ["000001", "000002", "000003", "000004", "000005", "000006", "000007", "000008", "000009", "000010"]
     }   
}
```
The Fiats JSON file format is fragile: splitting or combining lines breaks the file reader.
It should be ok, however, to add or removed white space or to reordered whole objects such as placing the "network configuration" object above the  "hyperparameters" object.

### Training a neural network
Running the following command will train a neural network to learn the saturated mixing ratio function that is one component of the ICAR SB04 cloud microphysics model (see the [saturated_mixing_ratio_m] module for an implementation of the involved function):
```
 fpm run --example learn-saturated-mixing-ratio --compiler gfortran --profile release -- --output-file sat-mix-rat.json
```
The following is representative output after 3000 epochs:
```
 Initializing a new network
         Epoch | Cost Function| System_Clock | Nodes per Layer
         1000    0.79896E-04     4.8890      2,4,72,2,1
         2000    0.61259E-04     9.8345      2,4,72,2,1
         3000    0.45270E-04     14.864      2,4,72,2,1
```
The example program halts execution after reaching a cost-function threshold (which requires millions of epochs) or a maximum number of iterations or if the program detects a file named `stop` in the source-tree root directory.
Before halting, the program will print a table of expected and predicted saturated mixing ratio values across a range of input pressures and temperatures, wherein two the inputs have each been mapped to the unit interval [0,1].
The program also writes the neural network initial condition to `initial-network.json` and the final (trained) network to the file specified in the above command: `sat-mix-rat.json`.
Please see  [Rouson et al. (September, 2025)](https://dx.doi.org/10.25344/S4QS3J) for more background and details on this training example .

### Performing inference
Users with a PyTorch model may use [nexport] to export the model to JSON files that Fiats can read.
Examples of performing inference using a neural-network JSON file are in [example/concurrent-inferences].
Please see  [Rouson et al. (September, 2025)](https://dx.doi.org/10.25344/S4QS3J) for a detailed description of using Fiats to perform inference with an aerosol surrogate for [E3SM].

Documentation
-------------
### HTML
Please see our [GitHub Pages site] for Hypertext Markup Languge (HTML) documentation generated by [`ford`] or generate documentation locally by installing `ford` and executing `ford ford.md`.

### UML
Please see the [`doc/uml`](https://github.com/BerkeleyLab/fiats/blob/main/doc/uml) subdirectory for Unified Modeling Language (UML) diagrams such as a comprehensive Fiats [class diagram] with human-readable [Mermaid] source that renders graphically when opened by browsing to the document on GitHub.

Publications
------------

### Citing Fiats? Please use the following publication:

Damian Rouson, Dan Bonachea, Brad Richardson, Jordan A. Welsman, Jeremiah Bailey, Ethan D Gutmann, David Torres, Katherine Rasmussen, Baboucarr Dibba, Yunhao Zhang, Kareem Weaver, Zhe Bai, Tan Nguyen.    
"[Fiats: Functional inference and training for surrogates](https://dx.doi.org/10.21105/joss.08785)",    
The Journal of Open Source Software, 10(116):8785, Dec 2025.  [![DOI](https://joss.theoj.org/papers/10.21105/joss.08785/status.svg)](https://doi.org/10.21105/joss.08785)    
Paper: <https://dx.doi.org/10.21105/joss.08785>

### Additional Publications:

Damian Rouson, Zhe Bai, Dan Bonachea, Baboucarr Dibba, Ethan D Gutmann, Katherine Rasmussen, David Torres, Jordan A. Welsman, Yunhao Zhang.    
"[Cloud microphysics training and aerosol inference with the Fiats deep learning library](https://dx.doi.org/10.25344/S4QS3J)",    
Proceedings of the [Improving Scientific Software Conference (ISS25)](https://sea.ucar.edu/iss/2025/program/), Sep 2025.    
Paper: <https://dx.doi.org/10.25344/S4QS3J>

Damian Rouson, Zhe Bai, Dan Bonachea, Kareem Ergawy, Ethan Gutmann, Michael Klemm, Katherine Rasmussen, Brad Richardson, Sameer Shende, David Torres, Yunhao Zhang.     
"[Automatically parallelizing batch inference on deep neural networks using Fiats and Fortran 2023 `do concurrent`](https://doi.org/10.25344/S4VG6T)",     
Proceedings of the [Fifth International Workshop on Computational Aspects of Deep Learning (CADL)](https://sites.google.com/view/cadl2025/program), Jun 2025.     
Paper: <https://doi.org/10.25344/S4VG6T>

Acknowledgments
---------------

This material is based upon work supported by the U.S. Department of Energy,
Office of Science, Office of Advanced Scientific Computing Research and Office
of Nuclear Physics, Scientific Discovery through Advanced Computing (SciDAC)
Next-Generation Scientific Software Technologies (NGSST) programs under
Contract No. DE-AC02-05CH11231. This material is also based on work supported
by Laboratory Directed Research and Development (LDRD) funding from Lawrence
Berkeley National Laboratory, provided by the Director, Office of Science, of
the U.S. DOE under Contract No. DE-AC02-05CH11231. 

[Building and testing]: #building-and-testing
[Caffeine]: https://go.lbl.gov/caffeine
[class diagram]: https://github.com/BerkeleyLab/fiats/blob/main/doc/uml/class-diagram.md
[demo]: https://github.com/BerkeleyLab/fiats/blob/main/demo
[E3SM]: https://e3sm.org
[example]: https://github.com/BerkeleyLab/fiats/blob/main/example
[example/print-training-configuration.F90]: https://github.com/BerkeleyLab/fiats/blob/main/example/print-training-configuration.F90
[example/concurrent-inferences]: https://github.com/BerkeleyLab/fiats/blob/main/example/concurrent-inferences.f90
[`ford`]: https://github.com/Fortran-FOSS-Programmers/ford
[`fpm`]: https://github.com/fortran-lang/fpm
[GitHub Pages site]: https://berkeleylab.github.io/fiats/ 
[HDF5]: https://www.hdfgroup.org/solutions/hdf5/
[ICAR]: https://github.com/BerkeleyLab/icar/tree/neural-net
[JSON]: https://www.json.org/json-en.html
[LLVM]: https://github.com/llvm/llvm-project
[Mermaid]: https://mermaid.js.org
[NetCDF]: https://www.unidata.ucar.edu/software/netcdf/
[nexport]: https://go.lbl.gov/nexport
[saturated_mixing_ratio_m]: https://github.com/BerkeleyLab/fiats/blob/main/example/supporting-modules/saturated_mixing_ratio_m.f90
