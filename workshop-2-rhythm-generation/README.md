# Workshop 2 – Stochastic Rhythm Generation

**Language:** Spanish  
**Level:** Introductory  
**Programming language:** R  

## Description

This workshop explores how discrete and continuous probability distributions, the Law of Large Numbers, and continuous-time stochastic processes can be used to generate musical rhythms.

Participants experiment with different rhythmic probability assignments and continuous inter-arrival models to investigate how randomness shapes rhythmic patterns, silence/onset structures, and musical phrasing.

The workshop combines mathematical concepts, computational experiments, audio synthesis, and MIDI export through R.

## Contents

- `GAMBOA PEREZ M - Taller 2 - Stochastic models for algorithmic music composition slides.pdf`: Complete presentation slides used in the workshop.
- `guion_taller2_alumno.R`: Complete hands-on R script used by participants during the workshop.
- `../R/workshop2_rhythms.R`: Reusable R package functions supporting stochastic rhythm simulation, audio playback, and MIDI export.

## Topics

### Experiment 1. Discrete rhythmic distributions
- Musical figure durations and rhythmic subdivisions.
- Uniform rhythmic assignment.
- Weighted rhythmic profiles (pulse-driven and syncopated structures).
- Empirical convergence and the Law of Large Numbers in rhythmic patterns.

### Experiment 2. Continuous-time rhythmic processes
- Exponential distribution for continuous inter-onset intervals (IOIs).
- Memoryless property and rhythmic unpredictability.
- Homogeneous Poisson point processes in music.
- Comparison between grid-based (discrete) and free-time (continuous) rhythms.

## Requirements

- R (https://www.r-project.org/).
- RStudio (recommended).
- A MIDI-compatible music player or Digital Audio Workstation (DAW), such as Ableton Live.

## How to run

1. Download `guion_taller2_alumno.R` from this folder (or clone the main repository).
2. Open the script in RStudio.
3. Set the working directory to the folder containing the script, or open the corresponding RStudio Project.
4. Run the script step by step to synthesize audio waveforms and export rhythmic sequences as MIDI files.
5. Open the generated `.mid` files in your DAW or MIDI player to listen to and inspect the rhythms.

## Educational objectives

- Understand how discrete and continuous probability models can be applied to musical rhythm.
- Explore the effect of probability weights on rhythmic stability and syncopation.
- Observe the Law of Large Numbers through musical duration frequencies.
- Simulate continuous inter-arrival times using exponential distributions and Poisson processes.
- Generate, visualize, synthesize, and export stochastic rhythms to MIDI in R.

## Author

María Gamboa Pérez  
Department of Statistics and Data Science  
Faculty of Statistical Studies  
Complutense University of Madrid (UCM), Spain  
ORCID: [0000-0003-1184-1115](https://orcid.org/0000-0003-1184-1115)  
UCM Scientific Production Portal: [produccioncientifica.ucm.es](https://produccioncientifica.ucm.es/investigadores/187919/detalle)


## Citation

If you use or adapt this workshop, please acknowledge its author:

> Gamboa, M. (2026). *Stochastic Models for Algorithmic Music Composition*. Zenodo. https://doi.org/10.5281/zenodo.24368448

For full citation metadata, see the `CITATION.cff` file in the main repository.

## License

- **Educational materials and original creative resources:** Creative Commons Attribution 4.0 International (CC BY 4.0).
- **R source code and software:** MIT License.

See the main repository's `LICENSE` and `LICENSE-CODE` files for the applicable terms.  
These licenses apply to original contributions created for this project. Third-party materials remain subject to their respective copyright and licensing conditions.

## Main repository

[Stochastic Models for Algorithmic Music Composition](https://github.com/MGamboaNZP/mathematics-stochastics-music)
