#pragma once

#include "buffer.hpp"

namespace aquila
{

template <typename F, typename T, typename... To>
inline auto apply(F f, const View<T> &one, const View<To> &...others)
{
    std::int64_t nx = one.cols();
    std::int64_t ny = one.rows();

    using U = decltype(f(std::declval<T>(), std::declval<To>()...));
    Buffer<U> result(nx, ny);

    if (((others.cols() != nx) || ...))
        throw std::runtime_error("buffer sizes don't match");

    if (((others.rows() != ny) || ...))
        throw std::runtime_error("buffer sizes don't match");

    if (one.is_contiguous() && (others.is_contiguous() && ...))
    {
        U *result_data = result.data();
        for (std::int64_t i = 0; i < result.size(); i++)
        {
            result_data[i] = f(one.data()[i], others.data()[i]...);
        }
        return result;
    }

    for (std::int64_t ivec = 0; ivec < one.vecs(); ivec++)
    {
        U *__restrict result_vec = result.vec(ivec);
        for (std::int64_t lvec = 0; lvec < one.nvec(); lvec++)
        {
            result_vec[lvec] = f(one.vec(ivec)[lvec], others.vec(ivec)[lvec]...);
        }
    }
    return result;
}

} // namespace aquila
