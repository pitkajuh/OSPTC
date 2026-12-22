# Photon transport Monte Carlo simulation

This program models photon transport by using Monte Carlo method and ENDF nuclear physics libraries.

## Theoretical basis

### Particle tracking algorithm

The program uses surface tracking algorithm.

### Scattering reactions

ENDF nuclear physics libraries are parsed for coherent scattering form factors (27502) and incoherent scattering functions (27504). Cumulative distribution functions are formed for both reactions from the parsed data. During the runtime of the simulation, values from the cumulative distribution are sampled and scattering angles are calculated by using rejection sampling method. Kahn's method (only for photons with energy less than 1.5 MeV) is used for sampling incoherent scattering angles, which are then accepted or rejected by rejection sampling.

### Pair production

Pair production in nuclear field (23517) and electron field (23516) are possible reactions when the photon energy is >1.022 MeV >2.044 MeV because ENDF nuclear physics libraries shows the cross section to be exactly zero at these energies. Pair production in electron field is not possible in this program because the energy required for the reaction to happen is larger than the energy limit of the program. Electrons and positrons generated during are not taken into account, instead it assumed that the positron reacts with an electron immediately at the same location where the incident photon hit, forming two new 511 keV photons.

### Photoelectric effect

Electrons ejected during photoelectric effect reaction (23534...) are not taken into account. Incident photon loses some of its energy during the collision. Is assumed that the incident photon continues to its original direction with smaller energy. If the ionization energy is larger than the energy of the incident photon, the photon will be absorbed and disappears.

### Theoretical limits

The program does not take into account the following

- electrons are completely ignored
- energies above 1.5 MeV are not supported
- probably something else but not listed here

## References

Below is a list of references which were used as a theoretical basis for this program.

1. Surface tracking algorithm https://serpent.vtt.fi/mediawiki/index.php/Delta-_and_surface-tracking
2. Kahn, Herman, Applications of Monte Carlo. Santa Monica, CA: RAND Corporation, 1956.
3. Persliden J. A Monte Carlo program for photon transport using analogue sampling of scattering angle in coherent and incoherent scattering processes. Comput Programs Biomed. 1983 Aug-Oct;17(1-2):115-28. doi: 10.1016/0010-468x(83)90032-6. PMID: 6689289.
4. Carter, L L and Cashwell, E D. "Particle-transport simulation with the Monte Carlo method." , Jan. 1975. https://doi.org/10.2172/4167844
5. Brown, David A.. "ENDF-6 Formats Manual - Data Formats and Procedures for the Evaluated Nuclear Data Files ENDF/B-VI, ENDF/B-VII and ENDF/B-VIII." , Sep. 2023. https://doi.org/10.2172/2007538


# Build instructions

Install the following packages

``` bash
sudo apt-get install gfortran cmake
```

build

``` bash
mkdir build
cd build/
cmake -DCMAKE_BUILD_TYPE=RELEASE ../
make

```

# Running the program

Download photonuclear ENDF libraries and extract them

``` bash
wget https://www.nndc.bnl.gov/endf-releases/releases/B-VIII.1/photoat/photoat-version.VIII.1.tar.gz
mkdir cross-sections
tar -zxvf photoat-version.VIII.1.tar.gz -C cross-sections --strip-components=1

```

Run the simulation

``` bash
./osptc run
```

Note that at the moment the only way to change the geometry is to edit the source code.

# User settings

User settings file "geometry.txt" is used user adjustable settings. If this file is not found in the working directory, the program will not run. Below is an example of a simple simulation settings

``` bash
10, 0
2, 1, 2
1, -0.05, 0.05, -0.05, 0.05, -0.05, 0.05, 26, 27060, 100
2 , 1.0, -1.0, 1.0, 0.0, 0.0, 0.0, 7, 0, 0

```

The first row contains simulation end time and seed separated by a comma. In this case the simulation is up to 10 seconds. The value must be given in seconds.

The seed value is set to 0. Value 0 means that a random seed will be selected. If any other value is provided, it will be used the seed value during the simulation. The used seed value is printed in the beginning of the simulation, in order to help reproducing the same results.

The second line contains the number of cells, the number of photon sources and the number of materials given in integers and separated by a comma. In the example, there are two cells, one photon source and two materials.

Third and fourth lines contain geometry information. The third line contains a cell of type 1 (3D box). Next are its dimensions (x0, x1), (y0, y1), (z0, z1), material id (26 Fe), photon source id (27060, Co-60) and finally the activity of the photon source (100 Bq).

The fourth contains a cell of type 2 (truncated cylinder along z axis). The first value the radius, the next two values are the depth and height of the cylinder and the next three values are the coordinates of the center of the cylinder. The last three values are the material id (7, nitrogen), photon source id and the activity. Last two values are 0, because the cell is not a photon source.

# Results

The program creates a directory called "results" in the working directory. Each time the program is ran, it creates a timestamped directory for each simulation.

## Limits
### Materials/elements
At the moment only the following elements are supported

- oxygen
- hydrogen
- nitrogen
- titanium
- sodium
- iodine
- iron/steel

Materials with multiple elements are not supported at the moment.

### Geometries

At the moment only the following geometries are supported

- 3D box
- truncated cylinder along z-axis

# Planned features

- more geometries
- more materials
- materials with multiple elements
