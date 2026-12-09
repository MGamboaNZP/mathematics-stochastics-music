# Stochastic Models for Algorithmic Music Composition

**An open project exploring the connections between mathematics, probability, stochastic processes and music.**

*Stochastic Models for Algorithmic Music Composition* is an educational and computational project exploring how mathematical and stochastic models can be translated into musical structures.

Through computational experiments, generative algorithms and interactive applications, the project connects mathematical concepts with musical creation and experimentation.

## Project author

**María Gamboa Pérez**

Universidad Complutense de Madrid (UCM)

- ORCID: [0000-0003-1184-1115](https://orcid.org/0000-0003-1184-1115)
- UCM Research Portal: [Producción Científica UCM](https://produccioncientifica.ucm.es/investigadores/187919/detalle)

## Workshops

### Workshop 1 · Melody Generation

From probability distributions to musical melodies.

Explore how discrete probability distributions and classical probability models can generate different melodic patterns.

- Interactive application: [Launch Workshop 1](https://mgamboa.shinyapps.io/taller_1/)
- Source code and educational materials: [Workshop 1](workshop-1-melody-generation/)

### Workshop 2 · Rhythm Generation

An introduction to stochastic approaches to musical rhythm, non-uniform duration distributions, the Law of Large Numbers, and homogeneous Poisson processes.

- Educational materials and student script: [Workshop 2](workshop-2-rhythm-generation/)

## R Package Installation (`stochasticmusic`)

To run the computational experiments in R, install the companion package directly from GitHub:

```r
if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes")
}
remotes::install_github("MGamboaNZP/mathematics-stochastics-music")
library(stochasticmusic)
```

## Project objectives

- Explore mathematical structures underlying musical phenomena.
- Introduce probability distributions and stochastic simulation through music.
- Develop computational tools for generative music.
- Create interactive educational resources.
- Encourage interdisciplinary connections between mathematics, statistics, computing and music.

## Technologies

- R programming language
- Shiny
- MIDI
- Computational simulation
- Stochastic modelling

## Citation

To cite the project as a whole, regardless of the version used, please use the **Concept DOI** (which always resolves to the latest version):

**Gamboa Pérez, M. (2026).** *Stochastic Models for Algorithmic Music Composition*. Zenodo. https://doi.org/10.5281/zenodo.24368448

Previous versions:
- Version 1.0.0: https://doi.org/10.5281/zenodo.24368449

The citation metadata are also available in the `CITATION.cff` file.

## License

This project follows an open licensing policy:

- **Educational and creative materials**, including original presentations, documentation, MIDI files, musical sequences and generated audio: [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
- **Source code and software**: MIT License (see `LICENSE-CODE`).

These licenses apply to original contributions created for this project. Third-party materials remain subject to their respective licenses and copyright conditions.

When reusing or adapting original project materials, appropriate attribution to María Gamboa Pérez is required.

ORCID: [0000-0003-1184-1115](https://orcid.org/0000-0003-1184-1115)

## Contact and contributions

**María Gamboa Pérez**  
Universidad Complutense de Madrid (UCM)

Suggestions, collaborations and contributions are welcome.

For questions or collaboration proposals, please use the GitHub Issues section.

---

*Even within the apparent chaos of noise, there is an underlying order waiting to be discovered*

## Related Artistic Practice

**Stochastic Models for Algorithmic Music Composition** is also related to the independent artistic practice of **NonZero!**, which explores connections between mathematical structures, stochastic processes, sound experimentation and visual art.
