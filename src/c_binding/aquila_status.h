#ifndef AQUILA_STATUS_H
#define AQUILA_STATUS_H

/*
 * Status codes stored in error_status_t.status.
 *
 * This file is the single place where the numbers are defined. It is included
 * by C and C++ through aquila.h, and by the Fortran module aquila_c_binding.
 * gfortran runs it through the traditional C preprocessor, so keep it to
 * #define lines with integer literals.
 */

/* success */
#define AQ_STATUS_OK 0

/* anything not covered below; the message says what happened */
#define AQ_STATUS_ERROR 1

/* the call is wrong whatever the data is: bad parameter, mismatched shapes */
#define AQ_STATUS_INVALID_ARGUMENT 2

/* the call is fine, but the data cannot support a result: too few stars,
   everything rejected, an empty frame. A batch may skip this frame. */
#define AQ_STATUS_INSUFFICIENT_DATA 3

#endif
