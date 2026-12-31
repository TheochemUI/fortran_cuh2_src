#include <algorithm>
#include <array>
#include <cmath>
#include <fstream>
#include <iostream>
#include <limits>
#include <string>

extern "C" void c_force_eam(const int* natms, int ndim, const double* box,
                            const double* r, double* f, double* u);

int main(int argc, char** argv)
{
    // Keep the reference. -O2 and --gc-sections drop a pure address compare.
    using Fn = void (*)(const int*, int, const double*, const double*,
                        double*, double*);
    volatile Fn fp = &c_force_eam;
    if (fp == nullptr || argc != 2)
        return 1;

    // Read the two species in the supplied tmp.con in the same order as main.f90.
    std::ifstream input(argv[1]);
    std::string line;
    double box[3];
    int counts[2];
    std::getline(input, line);
    std::getline(input, line);
    input >> box[0] >> box[1] >> box[2];
    // Finish the box line, then skip angles, flags, constraints and species count.
    for (int i = 0; i < 5; ++i)
        std::getline(input, line);
    if (!(input >> counts[0] >> counts[1]) || counts[0] != 216 || counts[1] != 2)
        return 2;
    std::getline(input, line);
    std::getline(input, line); // masses

    constexpr int ndim = 3 * (216 + 2);
    std::array<double, ndim> positions, forces;
    int offset = 0;
    for (int count : counts) {
        std::getline(input, line); // species
        std::getline(input, line); // component label
        for (int atom = 0; atom < count; ++atom) {
            for (int axis = 0; axis < 3; ++axis)
                if (!(input >> positions[offset++]))
                    return 3;
            std::getline(input, line); // constraint flag and atom index
        }
    }

    double energy = std::numeric_limits<double>::quiet_NaN();
    forces.fill(energy);
    fp(counts, ndim, box, positions.data(), forces.data(), &energy);

    double total[3] = {};
    for (int i = 0; i < ndim; ++i) {
        if (!std::isfinite(forces[i])) {
            std::cerr << "Invalid force component " << i << '\n';
            return 4;
        }
        total[i % 3] += forces[i];
    }
    for (double sum : total) {
        if (std::abs(sum) > 1e-10) {
            std::cerr << "Unbalanced forces: " << sum << '\n';
            return 5;
        }
    }
    // The reference driver reports the largest signed component.
    const double maximum = *std::max_element(forces.begin(), forces.end());
    if (!std::isfinite(energy) || std::abs(energy + 697.31345026617748) > 1e-10 ||
        std::abs(maximum - 0.20293019483774868) > 1e-12) {
        std::cerr << "Energy " << energy << ", max force " << maximum << '\n';
        return 6;
    }

    // Re-evaluating the same structure must reproduce every bit identically.
    double energy2 = std::numeric_limits<double>::quiet_NaN();
    std::array<double, ndim> forces2;
    forces2.fill(energy2);
    fp(counts, ndim, box, positions.data(), forces2.data(), &energy2);
    if (energy2 != energy || forces2 != forces) {
        std::cerr << "Repeated evaluation was not bit-reproducible\n";
        return 7;
    }
    return 0;
}
