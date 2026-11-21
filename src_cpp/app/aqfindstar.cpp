
#include <aquila.h>
#include <buffer/buffer.hpp>
#include <cmath>
#include <io/fits.hpp>
#include <iomanip>
#include <iostream>

using namespace aquila;
using std::cout, std::cerr, std::endl;

int main(int argc, char **argv)
{

    if (argc != 2)
    {
        cout << "usage: aqfindstar <file_in>" << endl;
        exit(1);
    }

    try
    {
        auto buf = read_fits(argv[1]);

        std::int64_t nstar;
        const std::int64_t max_stars = 256;
        source_t src[max_stars];
        findstar_params_t param = default_findstar_params();
        error_status_t err;
        register_stars(c_buf(buf), src, max_stars, &param, &nstar, &err);
        if (err.status)
            throw std::runtime_error(err.message);
        cout << nstar << endl;
        for (std::int64_t i = 0; i < nstar; i++)
        {
            const auto &star = src[i];
            std::cout << std::fixed << std::setprecision(2) << std::setw(12) << star.ix
                      << std::setw(12) << star.iy << std::setw(12) << star.flux
                      << std::setw(12) << star.rms << std::setw(12) << star.asymmetry
                      << std::endl;
        }
    }
    catch (const std::runtime_error &e)
    {
        cerr << "error: " << e.what() << endl;
        exit(1);
    }
}
