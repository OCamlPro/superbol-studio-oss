#2 "src/tramabol/ezlibcob/libcob_stubs_trailer.c"
/**************************************************************************/
/*                                                                        */
/*                        SuperBOL OSS Studio                             */
/*                                                                        */
/*  Copyright (c) 2022-2026 OCamlPro SAS                                  */
/*                                                                        */
/* All rights reserved.                                                   */
/* This source code is licensed under the GNU Affero General Public       */
/* License version 3 found in the LICENSE.md file in the root directory   */
/* of this source tree.                                                   */
/*                                                                        */
/**************************************************************************/

/* Sign of a decimal number (-1, 0, or 1); libcob has no such function, and
   mpz_sgn is a macro. */
value ml_cob_decimal_sign (value d_v)
{
	cob_decimal *d = (cob_decimal *)Ptr_val (d_v);
	return Val_int (mpz_sgn (d->value));
}
