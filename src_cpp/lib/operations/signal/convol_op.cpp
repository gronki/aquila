#include "convol_op.hpp"

namespace aquila::ops
{

REGISTER(ConvolOp);
ValuePtr ConvolOp::run(const values::BufferValue &buf,
    const values::BufferValue &krn,
    const std::string &edges) const
{
    error_status_t err;
    Buffer<real_buf_t> result(buf.buffer.cols(), buf.buffer.rows());
    conv2d_smallkernel(
        c_buf(buf.buffer), c_buf(krn.buffer), edges.c_str(), c_buf(result), true, &err);
    if (err.status)
        throw std::runtime_error(std::string("Convolution failed: ") + err.message);
    return std::make_unique<values::BufferValue>(std::move(result), buf.info);
}

const ArgManifest &ConvolOp::arg_manifest() const
{
    static const ArgManifest manifest{
        ArgSpec{.name = "buffer"},
        ArgSpec{.name = "kernel"},
        ArgSpec{.name = "edges", .default_str = "e", .help = "How to fix edges?"},
    };
    return manifest;
}

REGISTER(DeconvOp);

ValuePtr DeconvOp::run(const values::BufferValue &buf,
    const values::BufferValue &krn,
    const Real &strength,
    const Real &niter) const
{
    error_status_t err;
    Buffer<real_buf_t> result(buf.buffer.cols(), buf.buffer.rows());
    deconvol_lr(c_buf(buf.buffer),
        c_buf(krn.buffer),
        strength,
        (int)niter,
        c_buf(result),
        true,
        &err);
    if (err.status)
        throw std::runtime_error(std::string("Deconvolution failed: ") + err.message);
    return std::make_unique<values::BufferValue>(std::move(result), buf.info);
}

const ArgManifest &DeconvOp::arg_manifest() const
{
    static const ArgManifest manifest{
        ArgSpec{.name = "buffer"},
        ArgSpec{.name = "kernel"},
        ArgSpec{.name = "strength",
            .default_real = 0.5,
            .help = "How much of deconvolution apply each step?"},
        ArgSpec{.name = "niter", .default_real = 32, .help = "Number of iterations"},
    };
    return manifest;
}

} // namespace aquila::ops
