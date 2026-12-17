# Workshop 3 – Discrete-Time Markov Chains (DTMC)

This workshop explores how discrete-time Markov chains can be used to introduce short-term memory (first-order dependence) into algorithmic music composition.

Through theoretical framing and computational experiments in R, participants study transition matrices, state classification (absorbing states, periodicity, irreducibility, and ergodicity), stationary distributions, and empirical transition matrix estimation from musical sequences.

---

## Materials in this Folder

* **`GAMBOA PEREZ M - Taller 3 - Cadenas de Markov slides.pdf`** — Complete presentation slides covering discrete-time Markov chains, transition matrices and diagrams, state classification, stationary distributions, empirical estimation, and the Christmas Composition Project guidelines (in Spanish).
* **`guion_taller3_alumno.R`** — Interactive hands-on R script for students using the `stochasticmusic` package, covering four guided experiments, direct audio playback in R (`reproducir_secuencia`), and MIDI export for DAWs such as Ableton Live.

---

## Related Package Functions

Reusable R functions supporting this workshop are available in the main package directory:

* [`R/workshop3_markov.R`](../R/workshop3_markov.R) — Functions for DTMC simulation, stationary distribution computation, empirical transition matrix estimation ($\hat{P}$), stepwise melodic weighting, and transition matrix visualization.

---

## How to Cite

Gamboa, M. (2026). *Stochastic Models for Algorithmic Music Composition*. Zenodo. https://doi.org/10.5281/zenodo.24368448
