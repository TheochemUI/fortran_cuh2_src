// Reference the bind(c) entry so the static archive is not dropped.
extern "C" void c_force_eam(const int* natms, const int* ndim, const double* box,
                            const double* r, double* f, double* u);

int main()
{
    // Keep the reference. -O2 and --gc-sections drop a pure address compare.
    using Fn = void (*)(const int*, const int*, const double*, const double*,
                        double*, double*);
    volatile Fn fp = &c_force_eam;
    return fp == nullptr;
}
