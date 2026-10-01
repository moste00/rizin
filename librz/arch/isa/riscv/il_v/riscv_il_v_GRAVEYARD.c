// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

/*
 * GRAVEYARD VERDICT
 *
 * This is confusing bad code. It was moved out of riscv_il_v.c solely to make
 * the vector-to-vector and configuration refactor manageable. Much of it uses
 * the old API style of directly parsing the encoded instruction format instead
 * of consuming Capstone's decoded operands.
 *
 * The excluded implementation is preserved below without spending any work on
 * refactoring it. It is intentionally commented out, is not part of the build,
 * and is intended to move back to riscv_il_v.c one instruction family at a
 * time, only after each family has been understood and refactored.
 *
 * Every line below is the verbatim pre-move source line prefixed with `// ` so
 * the archived implementation remains inert.
 */

// // SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// // SPDX-License-Identifier: BSD-3-Clause
//
// #include "riscv_il_v.h"
//
// #include "analysis_private.h"
// #include "capstone.h"
// #include "riscv_il_base.h"
// #include "riscv_il_float_reg_names.h"
//
// #include <rz_il/rz_il_opbuilder_begin.h>
//
// #include <stdio.h>
// #include <string.h>
//
// /* The register profile fixes VLEN at 512.  Eight physical registers are kept in
//  * one statically sorted container, which is the largest architectural group. */
// #define RVV_VLEN       512
// #define RVV_GROUP_BITS (8 * RVV_VLEN)
// #define RVV_MAX_FIELDS 8
//
// static const char *const rvv_vnames[32] = {
// 	"v0", "v1", "v2", "v3", "v4", "v5", "v6", "v7",
// 	"v8", "v9", "v10", "v11", "v12", "v13", "v14", "v15",
// 	"v16", "v17", "v18", "v19", "v20", "v21", "v22", "v23",
// 	"v24", "v25", "v26", "v27", "v28", "v29", "v30", "v31"
// };
//
// static int rvv_encoded_vreg(const cs_insn *insn, unsigned shift) {
// 	return (rz_read_le32(insn->bytes) >> shift) & 0x1f;
// }
//
// static RzILOpBitVector *rvv_group(int base) {
// 	RzILOpBitVector *value = base >= 0 && base < 32 ? VARG(rvv_vnames[base]) : UN(RVV_VLEN, 0);
// 	for (int j = 1; j < 8; j++) {
// 		RzILOpBitVector *high = base + j >= 0 && base + j < 32 ? VARG(rvv_vnames[base + j]) : UN(RVV_VLEN, 0);
// 		value = APPEND(high, value);
// 	}
// 	return value;
// }
//
// static RzILOpBitVector *rvv_wide(RzILOpBitVector *value) {
// 	return UNSIGNED(RVV_GROUP_BITS, value);
// }
//
// static RzILOpBitVector *rvv_swide(RzILOpBitVector *value) {
// 	return SIGNED(RVV_GROUP_BITS, value);
// }
//
// static RzILOpBitVector *rvv_const(ut64 value) {
// 	return UN(RVV_GROUP_BITS, value);
// }
//
// static RzILOpBool *rvv_or(RzILOpBool *a, RzILOpBool *b) {
// 	return a ? OR(a, b) : b;
// }
//
// static bool rvv_vm(const cs_insn *insn) {
// 	return (rz_read_le32(insn->bytes) & (1U << 25)) != 0;
// }
//
// static RzILOpBitVector *rvv_vsew(ut32 xlen) {
// 	return CAST(3, IL_FALSE, SHIFTR0(VARG("vtype"), UN(xlen, 3)));
// }
//
// static RzILOpBitVector *rvv_vlmul(void) {
// 	return CAST(3, IL_FALSE, VARG("vtype"));
// }
//
// static RzILOpBitVector *rvv_sew(ut32 xlen) {
// 	return SHIFTL0(rvv_const(8), rvv_wide(rvv_vsew(xlen)));
// }
//
// static RzILOpBitVector *rvv_scaled_eew(const char *sew_name, int shift) {
// 	if (shift > 0) {
// 		return SHIFTL0(VARL(sew_name), rvv_const(shift));
// 	}
// 	if (shift < 0) {
// 		return SHIFTR0(VARL(sew_name), rvv_const(-shift));
// 	}
// 	return VARL(sew_name);
// }
//
// static RzILOpBitVector *rvv_low_mask(RzILOpBitVector *width) {
// 	return SHIFTR0(LOGNOT(rvv_const(0)), SUB(rvv_const(RVV_GROUP_BITS), width));
// }
//
// static RzILOpBitVector *rvv_extract(const char *group, RzILOpBitVector *index, RzILOpBitVector *width) {
// 	return LOGAND(SHIFTR0(VARL(group), MUL(index, DUP(width))), rvv_low_mask(width));
// }
//
// static RzILOpBitVector *rvv_extract_at(const char *group, RzILOpBitVector *offset, RzILOpBitVector *width) {
// 	return LOGAND(SHIFTR0(VARL(group), offset), rvv_low_mask(width));
// }
//
// static RzILOpBitVector *rvv_sign_extend(RzILOpBitVector *value, RzILOpBitVector *width) {
// 	RzILOpBitVector *mask = rvv_low_mask(DUP(width));
// 	RzILOpBitVector *sign = SHIFTL0(rvv_const(1), SUB(width, rvv_const(1)));
// 	return ITE(NON_ZERO(LOGAND(DUP(value), sign)), LOGOR(DUP(value), LOGNOT(DUP(mask))), LOGAND(value, mask));
// }
//
// static RzILOpBitVector *rvv_deposit(const char *destination, RzILOpBitVector *value,
// 	RzILOpBitVector *offset, RzILOpBitVector *width) {
// 	RzILOpBitVector *mask = SHIFTL0(rvv_low_mask(DUP(width)), DUP(offset));
// 	return LOGOR(LOGAND(VARL(destination), LOGNOT(DUP(mask))),
// 		LOGAND(SHIFTL0(LOGAND(value, rvv_low_mask(width)), offset), mask));
// }
//
// static RzILOpEffect *rvv_commit_group(int base, const char *local, RzILOpBitVector *register_count) {
// 	RzILOpEffect *result = NOP();
// 	for (int j = 0; j < 8 && base + j < 32; j++) {
// 		RzILOpBitVector *piece = CAST(RVV_VLEN, IL_FALSE,
// 			SHIFTR0(VARL(local), rvv_const((ut64)j * RVV_VLEN)));
// 		result = SEQ2(result, BRANCH(UGT(DUP(register_count), rvv_const(j)), SETG(rvv_vnames[base + j], piece), NOP()));
// 	}
// 	rz_il_op_pure_free(register_count);
// 	return result;
// }
//
// static int rvv_lmul_exp(unsigned enc) {
// 	static const int exps[8] = { 0, 1, 2, 3, 99, -3, -2, -1 };
// 	return exps[enc & 7];
// }
//
// static int rvv_regs_for_exp(int exp) {
// 	return exp <= 0 ? 1 : 1 << exp;
// }
//
// static bool rvv_group_ok(int base, int exp) {
// 	if (base < 0 || exp < -3 || exp > 3) {
// 		return false;
// 	}
// 	int regs = rvv_regs_for_exp(exp);
// 	return !(base & (regs - 1)) && base + regs <= 32;
// }
//
// typedef struct {
// 	int base;
// 	int eew_shift;
// } RvvLayoutOperand;
//
// /* Generate a runtime LMUL predicate after checking every static alignment,
//  * range and overlap rule for each of the seven legal vlmul encodings. */
// static RzILOpBool *rvv_layout_legal(ut32 xlen, int dbase, int dshift,
// 	const RvvLayoutOperand *sources, size_t source_count, bool masked, bool mask_result) {
// 	RzILOpBool *choices = NULL;
// 	for (unsigned enc = 0; enc < 8; enc++) {
// 		int lexp = rvv_lmul_exp(enc);
// 		if (lexp == 99 || !rvv_group_ok(dbase, lexp + dshift)) {
// 			continue;
// 		}
// 		int dexp = lexp + dshift;
// 		int dregs = rvv_regs_for_exp(dexp);
// 		bool ok = true;
// 		for (size_t k = 0; k < source_count && ok; k++) {
// 			int sexp = lexp + sources[k].eew_shift;
// 			if (!rvv_group_ok(sources[k].base, sexp)) {
// 				ok = false;
// 				break;
// 			}
// 			int sregs = rvv_regs_for_exp(sexp);
// 			bool overlap = dbase < sources[k].base + sregs && sources[k].base < dbase + dregs;
// 			if (!overlap || dshift == sources[k].eew_shift) {
// 				continue;
// 			}
// 			if (dshift < sources[k].eew_shift) {
// 				ok = dbase == sources[k].base; /* narrow destination: low part */
// 			} else {
// 				ok = sexp >= 0 && sources[k].base + sregs == dbase + dregs; /* wide destination: high part */
// 			}
// 		}
// 		if (masked && !mask_result && dbase == 0) {
// 			ok = false;
// 		}
// 		if (ok) {
// 			choices = rvv_or(choices, EQ(rvv_vlmul(), UN(3, enc)));
// 		}
// 	}
// 	if (!choices) {
// 		choices = IL_FALSE;
// 	}
// 	RzILOpBool *vtype_ok = AND(INV(MSB(VARG("vtype"))), ULT(rvv_vsew(xlen), UN(3, 4)));
// 	/* Every operand's actual EEW must remain in [8,128].  128 is used only as
// 	 * the result/source of integer widening; individual instruction helpers
// 	 * impose the tighter FP and memory limits. */
// 	RzILOpBool *width_ok = IL_TRUE;
// 	int min_shift = dshift, max_shift = dshift;
// 	for (size_t k = 0; k < source_count; k++) {
// 		min_shift = RZ_MIN(min_shift, sources[k].eew_shift);
// 		max_shift = RZ_MAX(max_shift, sources[k].eew_shift);
// 	}
// 	if (min_shift < 0) {
// 		width_ok = AND(width_ok, UGE(rvv_vsew(xlen), UN(3, -min_shift)));
// 	}
// 	if (max_shift > 0) {
// 		width_ok = AND(width_ok, ULE(rvv_vsew(xlen), UN(3, 4 - max_shift)));
// 	}
// 	return AND(vtype_ok, AND(width_ok, choices));
// }
//
// static RzILOpBool *rvv_mask_layout_legal(ut32 xlen, const RvvLayoutOperand *sources, size_t source_count) {
// 	RzILOpBool *choices = NULL;
// 	for (unsigned enc = 0; enc < 8; enc++) {
// 		int lexp = rvv_lmul_exp(enc);
// 		bool ok = lexp != 99;
// 		for (size_t k = 0; k < source_count && ok; k++) {
// 			ok = rvv_group_ok(sources[k].base, lexp + sources[k].eew_shift);
// 		}
// 		if (ok) {
// 			choices = rvv_or(choices, EQ(rvv_vlmul(), UN(3, enc)));
// 		}
// 	}
// 	RzILOpBool *width_ok = IL_TRUE;
// 	for (size_t k = 0; k < source_count; k++) {
// 		if (sources[k].eew_shift < 0) {
// 			width_ok = AND(width_ok, UGE(rvv_vsew(xlen), UN(3, -sources[k].eew_shift)));
// 		} else if (sources[k].eew_shift > 0) {
// 			width_ok = AND(width_ok, ULE(rvv_vsew(xlen), UN(3, 4 - sources[k].eew_shift)));
// 		}
// 	}
// 	return AND(AND(INV(MSB(VARG("vtype"))), ULT(rvv_vsew(xlen), UN(3, 4))),
// 		AND(width_ok, choices ? choices : IL_FALSE));
// }
//
// static RzILOpBitVector *rvv_group_register_count(int eew_shift) {
// 	RzILOpBitVector *result = rvv_const(1);
// 	for (unsigned enc = 0; enc < 8; enc++) {
// 		int exp = rvv_lmul_exp(enc);
// 		if (exp == 99 || exp + eew_shift < -3 || exp + eew_shift > 3) {
// 			continue;
// 		}
// 		result = ITE(EQ(rvv_vlmul(), UN(3, enc)), rvv_const(rvv_regs_for_exp(exp + eew_shift)), result);
// 	}
// 	return result;
// }
//
// static RzILOpBitVector *rvv_memory_register_count(ut32 xlen, unsigned eew) {
// 	RzILOpBitVector *result = rvv_const(1);
// 	unsigned elog = eew == 8 ? 0 : eew == 16 ? 1
// 		: eew == 32                      ? 2
// 						 : 3;
// 	for (unsigned sewlog = 0; sewlog < 4; sewlog++) {
// 		for (unsigned enc = 0; enc < 8; enc++) {
// 			int exp = rvv_lmul_exp(enc);
// 			int effective = exp == 99 ? 99 : exp + (int)elog - (int)sewlog;
// 			if (effective < -3 || effective > 3) {
// 				continue;
// 			}
// 			RzILOpBool *match = AND(EQ(rvv_vsew(xlen), UN(3, sewlog)), EQ(rvv_vlmul(), UN(3, enc)));
// 			result = ITE(match, rvv_const(rvv_regs_for_exp(effective)), result);
// 		}
// 	}
// 	return result;
// }
//
// typedef enum {
// 	RVV_I_ADD,
// 	RVV_I_SUB,
// 	RVV_I_RSUB,
// 	RVV_I_AND,
// 	RVV_I_OR,
// 	RVV_I_XOR,
// 	RVV_I_SLL,
// 	RVV_I_SRL,
// 	RVV_I_SRA,
// 	RVV_I_MINU,
// 	RVV_I_MIN,
// 	RVV_I_MAXU,
// 	RVV_I_MAX,
// 	RVV_I_MUL,
// 	RVV_I_MULH,
// 	RVV_I_MULHU,
// 	RVV_I_MULHSU,
// 	RVV_I_DIVU,
// 	RVV_I_DIV,
// 	RVV_I_REMU,
// 	RVV_I_REM,
// 	RVV_I_MACC,
// 	RVV_I_NMSAC,
// 	RVV_I_MADD,
// 	RVV_I_NMSUB,
// 	RVV_I_WADDU,
// 	RVV_I_WADD,
// 	RVV_I_WSUBU,
// 	RVV_I_WSUB,
// 	RVV_I_WMUL,
// 	RVV_I_WMULU,
// 	RVV_I_WMULSU,
// 	RVV_I_WMACC,
// 	RVV_I_WMACCU,
// 	RVV_I_WMACCSU,
// 	RVV_I_WMACCUS,
// 	RVV_I_ADC,
// 	RVV_I_SBC,
// 	RVV_I_MADC,
// 	RVV_I_MSBC,
// 	RVV_I_EQ,
// 	RVV_I_NE,
// 	RVV_I_LTU,
// 	RVV_I_LT,
// 	RVV_I_LEU,
// 	RVV_I_LE,
// 	RVV_I_GTU,
// 	RVV_I_GT,
// 	RVV_I_MERGE,
// 	RVV_I_MOVE,
// 	RVV_I_SADDU,
// 	RVV_I_SADD,
// 	RVV_I_SSUBU,
// 	RVV_I_SSUB,
// 	RVV_I_AADDU,
// 	RVV_I_AADD,
// 	RVV_I_ASUBU,
// 	RVV_I_ASUB,
// 	RVV_I_SMUL,
// 	RVV_I_SSRL,
// 	RVV_I_SSRA,
// 	RVV_I_CLIPU,
// 	RVV_I_CLIP
// } RvvIntegerOperation;
//
// typedef enum { RVV_SRC_VECTOR,
// 	RVV_SRC_GPR,
// 	RVV_SRC_IMMEDIATE } RvvSourceKind;
//
// typedef struct {
// 	RvvIntegerOperation operation;
// 	RvvSourceKind source_kind;
// 	int destination_shift;
// 	int source2_shift;
// 	int source1_shift;
// 	bool mask_result;
// 	bool carry_input;
// 	bool selector_mask;
// 	bool accumulator;
// } RvvIntegerDesc;
//
// static RzILOpBitVector *rvv_round_increment(RzILOpBitVector *value, RzILOpBitVector *distance) {
// 	RzILOpBitVector *one = rvv_const(1);
// 	RzILOpBitVector *discard_mask = SUB(SHIFTL0(DUP(one), DUP(distance)), DUP(one));
// 	RzILOpBitVector *discarded = LOGAND(DUP(value), discard_mask);
// 	RzILOpBitVector *half = SHIFTL0(DUP(one), SUB(DUP(distance), DUP(one)));
// 	RzILOpBool *half_bit = NON_ZERO(LOGAND(DUP(value), DUP(half)));
// 	RzILOpBool *lower = NON_ZERO(LOGAND(DUP(value), SUB(half, one)));
// 	RzILOpBool *kept_lsb = NON_ZERO(LOGAND(SHIFTR0(value, DUP(distance)), rvv_const(1)));
// 	RzILOpBool *any = NON_ZERO(discarded);
// 	RzILOpBitVector *mode = CAST(2, IL_FALSE, SHIFTR0(VARG("vcsr"), rvv_const(1)));
// 	RzILOpBitVector *inc = ITE(EQ(DUP(mode), UN(2, 0)), ITE(DUP(half_bit), rvv_const(1), rvv_const(0)),
// 		ITE(EQ(DUP(mode), UN(2, 1)), ITE(AND(half_bit, OR(lower, DUP(kept_lsb))), rvv_const(1), rvv_const(0)),
// 			ITE(EQ(mode, UN(2, 3)), ITE(AND(INV(kept_lsb), any), rvv_const(1), rvv_const(0)), rvv_const(0))));
// 	return ITE(IS_ZERO(distance), rvv_const(0), inc);
// }
//
// static RzILOpBitVector *rvv_round_shift(RzILOpBitVector *value, RzILOpBitVector *distance, bool sign) {
// 	RzILOpBitVector *inc = rvv_round_increment(DUP(value), DUP(distance));
// 	RzILOpBitVector *shifted = sign ? SHIFTRA(value, distance) : SHIFTR0(value, distance);
// 	return ADD(shifted, inc);
// }
//
// static RzILOpBitVector *rvv_integer_result(const RvvIntegerDesc *d,
// 	RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *old,
// 	RzILOpBitVector *src_width, RzILOpBitVector *b_width, RzILOpBitVector *dst_width) {
// 	RzILOpBitVector *smask = rvv_low_mask(DUP(src_width));
// 	RzILOpBitVector *dmask = rvv_low_mask(DUP(dst_width));
// 	RzILOpBitVector *sa = rvv_sign_extend(DUP(a), DUP(src_width));
// 	RzILOpBitVector *sb = rvv_sign_extend(DUP(b), b_width);
// 	RzILOpBitVector *result = NULL;
// 	switch (d->operation) {
// 	case RVV_I_ADD: result = ADD(a, b); break;
// 	case RVV_I_SUB: result = SUB(a, b); break;
// 	case RVV_I_RSUB: result = SUB(b, a); break;
// 	case RVV_I_AND: result = LOGAND(a, b); break;
// 	case RVV_I_OR: result = LOGOR(a, b); break;
// 	case RVV_I_XOR: result = LOGXOR(a, b); break;
// 	case RVV_I_SLL: result = SHIFTL0(a, LOGAND(b, SUB(DUP(src_width), rvv_const(1)))); break;
// 	case RVV_I_SRL: result = SHIFTR0(a, LOGAND(b, SUB(DUP(src_width), rvv_const(1)))); break;
// 	case RVV_I_SRA: result = SHIFTRA(sa, LOGAND(b, SUB(DUP(src_width), rvv_const(1)))); break;
// 	case RVV_I_MINU: result = ITE(ULT(DUP(a), DUP(b)), a, b); break;
// 	case RVV_I_MAXU: result = ITE(UGT(DUP(a), DUP(b)), a, b); break;
// 	case RVV_I_MIN: result = ITE(SLT(DUP(sa), DUP(sb)), sa, sb); break;
// 	case RVV_I_MAX: result = ITE(SGT(DUP(sa), DUP(sb)), sa, sb); break;
// 	case RVV_I_MUL: result = MUL(sa, sb); break;
// 	case RVV_I_MULH: result = SHIFTRA(MUL(sa, sb), src_width); break;
// 	case RVV_I_MULHU: result = SHIFTR0(MUL(a, b), src_width); break;
// 	case RVV_I_MULHSU: result = SHIFTRA(MUL(sa, b), src_width); break;
// 	case RVV_I_DIVU:
// 		result = ITE(IS_ZERO(DUP(b)), dmask, DIV(a, b));
// 		dmask = rvv_low_mask(DUP(dst_width));
// 		break;
// 	case RVV_I_DIV:
// 		result = ITE(IS_ZERO(DUP(b)), dmask, SDIV(sa, sb));
// 		dmask = rvv_low_mask(DUP(dst_width));
// 		break;
// 	case RVV_I_REMU: result = ITE(IS_ZERO(DUP(b)), a, MOD(DUP(a), b)); break;
// 	case RVV_I_REM: result = ITE(IS_ZERO(DUP(b)), a, SMOD(DUP(sa), sb)); break;
// 	case RVV_I_MACC: result = ADD(MUL(sa, sb), old); break;
// 	case RVV_I_NMSAC: result = SUB(old, MUL(sa, sb)); break;
// 	case RVV_I_MADD: result = ADD(MUL(sb, rvv_sign_extend(old, DUP(dst_width))), a); break;
// 	case RVV_I_NMSUB: result = SUB(a, MUL(sb, rvv_sign_extend(old, DUP(dst_width)))); break;
// 	case RVV_I_WADDU: result = ADD(a, b); break;
// 	case RVV_I_WADD: result = ADD(sa, sb); break;
// 	case RVV_I_WSUBU: result = SUB(a, b); break;
// 	case RVV_I_WSUB: result = SUB(sa, sb); break;
// 	case RVV_I_WMUL: result = MUL(sa, sb); break;
// 	case RVV_I_WMULU: result = MUL(a, b); break;
// 	case RVV_I_WMULSU: result = MUL(sa, b); break;
// 	case RVV_I_WMACC: result = ADD(MUL(sa, sb), old); break;
// 	case RVV_I_WMACCU: result = ADD(MUL(a, b), old); break;
// 	case RVV_I_WMACCSU: result = ADD(MUL(sb, a), old); break;
// 	case RVV_I_WMACCUS: result = ADD(MUL(b, sa), old); break;
// 	case RVV_I_ADC: result = ADD(ADD(a, b), VARL("_rvv_carry")); break;
// 	case RVV_I_SBC: result = SUB(SUB(a, b), VARL("_rvv_carry")); break;
// 	case RVV_I_MADC: {
// 		RzILOpBitVector *sum = ADD(ADD(a, b), VARL("_rvv_carry"));
// 		result = ITE(NON_ZERO(SHIFTR0(sum, src_width)), rvv_const(1), rvv_const(0));
// 		break;
// 	}
// 	case RVV_I_MSBC: {
// 		RzILOpBitVector *rhs = ADD(b, VARL("_rvv_carry"));
// 		result = ITE(ULT(a, rhs), rvv_const(1), rvv_const(0));
// 		break;
// 	}
// 	case RVV_I_EQ: result = ITE(EQ(a, b), rvv_const(1), rvv_const(0)); break;
// 	case RVV_I_NE: result = ITE(NE(a, b), rvv_const(1), rvv_const(0)); break;
// 	case RVV_I_LTU: result = ITE(ULT(a, b), rvv_const(1), rvv_const(0)); break;
// 	case RVV_I_LT: result = ITE(SLT(sa, sb), rvv_const(1), rvv_const(0)); break;
// 	case RVV_I_LEU: result = ITE(ULE(a, b), rvv_const(1), rvv_const(0)); break;
// 	case RVV_I_LE: result = ITE(SLE(sa, sb), rvv_const(1), rvv_const(0)); break;
// 	case RVV_I_GTU: result = ITE(UGT(a, b), rvv_const(1), rvv_const(0)); break;
// 	case RVV_I_GT: result = ITE(SGT(sa, sb), rvv_const(1), rvv_const(0)); break;
// 	case RVV_I_MERGE: result = ITE(NON_ZERO(VARL("_rvv_carry")), b, a); break;
// 	case RVV_I_MOVE: result = b; break;
// 	case RVV_I_SADDU: {
// 		RzILOpBitVector *sum = ADD(a, b);
// 		result = ITE(UGT(DUP(sum), DUP(dmask)), DUP(dmask), sum);
// 		break;
// 	}
// 	case RVV_I_SSUBU: result = ITE(ULT(DUP(a), DUP(b)), rvv_const(0), SUB(a, b)); break;
// 	case RVV_I_SADD:
// 	case RVV_I_SSUB: {
// 		bool sub = d->operation == RVV_I_SSUB;
// 		RzILOpBitVector *raw = sub ? SUB(DUP(sa), DUP(sb)) : ADD(DUP(sa), DUP(sb));
// 		RzILOpBitVector *trunc = LOGAND(DUP(raw), DUP(dmask));
// 		RzILOpBitVector *extended = rvv_sign_extend(DUP(trunc), DUP(dst_width));
// 		RzILOpBitVector *signbit = SHIFTL0(rvv_const(1), SUB(DUP(dst_width), rvv_const(1)));
// 		RzILOpBitVector *max = SUB(DUP(signbit), rvv_const(1));
// 		RzILOpBitVector *min = signbit;
// 		result = ITE(EQ(raw, extended), trunc, ITE(SLT(sa, rvv_const(0)), min, max));
// 		break;
// 	}
// 	case RVV_I_AADDU: result = rvv_round_shift(ADD(a, b), rvv_const(1), false); break;
// 	case RVV_I_AADD: result = rvv_round_shift(ADD(sa, sb), rvv_const(1), true); break;
// 	case RVV_I_ASUBU: result = rvv_round_shift(SUB(a, b), rvv_const(1), false); break;
// 	case RVV_I_ASUB: result = rvv_round_shift(SUB(sa, sb), rvv_const(1), true); break;
// 	case RVV_I_SMUL: {
// 		RzILOpBitVector *minimum = SHIFTL0(rvv_const(1), SUB(DUP(src_width), rvv_const(1)));
// 		RzILOpBitVector *maximum = SUB(DUP(minimum), rvv_const(1));
// 		result = ITE(AND(EQ(DUP(a), DUP(minimum)), EQ(DUP(b), minimum)), maximum,
// 			rvv_round_shift(MUL(sa, sb), SUB(src_width, rvv_const(1)), true));
// 		break;
// 	}
// 	case RVV_I_SSRL: result = rvv_round_shift(a, LOGAND(b, SUB(DUP(src_width), rvv_const(1))), false); break;
// 	case RVV_I_SSRA: result = rvv_round_shift(sa, LOGAND(b, SUB(DUP(src_width), rvv_const(1))), true); break;
// 	case RVV_I_CLIPU: {
// 		RzILOpBitVector *rounded = rvv_round_shift(a, LOGAND(b, SUB(DUP(src_width), rvv_const(1))), false);
// 		result = ITE(UGT(DUP(rounded), DUP(dmask)), DUP(dmask), rounded);
// 		break;
// 	}
// 	case RVV_I_CLIP: {
// 		RzILOpBitVector *rounded = rvv_round_shift(sa, LOGAND(b, SUB(DUP(src_width), rvv_const(1))), true);
// 		RzILOpBitVector *signbit = SHIFTL0(rvv_const(1), SUB(DUP(dst_width), rvv_const(1)));
// 		RzILOpBitVector *max = SUB(DUP(signbit), rvv_const(1));
// 		RzILOpBitVector *minext = rvv_sign_extend(signbit, DUP(dst_width));
// 		result = ITE(SGT(DUP(rounded), rvv_sign_extend(DUP(max), DUP(dst_width))), max,
// 			ITE(SLT(DUP(rounded), minext), SHIFTL0(rvv_const(1), SUB(dst_width, rvv_const(1))), rounded));
// 		break;
// 	}
// 	default: result = rvv_const(0); break;
// 	}
// 	rz_il_op_pure_free(smask);
// 	return LOGAND(result, dmask);
// }
//
// static bool rvv_saturating_operation(RvvIntegerOperation op) {
// 	return (op >= RVV_I_SADDU && op <= RVV_I_SSUB) || op == RVV_I_SMUL || op == RVV_I_CLIPU || op == RVV_I_CLIP;
// }
//
// static RzILOpBool *rvv_saturation_condition(const RvvIntegerDesc *d,
// 	RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *src_width, RzILOpBitVector *dst_width) {
// 	RzILOpBitVector *dmask = rvv_low_mask(DUP(dst_width));
// 	if (d->operation == RVV_I_SADDU) {
// 		return UGT(ADD(a, b), dmask);
// 	}
// 	if (d->operation == RVV_I_SSUBU) {
// 		return ULT(a, b);
// 	}
// 	if (d->operation == RVV_I_SMUL) {
// 		RzILOpBitVector *minimum = SHIFTL0(rvv_const(1), SUB(src_width, rvv_const(1)));
// 		return AND(EQ(a, DUP(minimum)), EQ(b, minimum));
// 	}
// 	if (d->operation == RVV_I_SADD || d->operation == RVV_I_SSUB) {
// 		RzILOpBitVector *sa = rvv_sign_extend(a, DUP(src_width));
// 		RzILOpBitVector *sb = rvv_sign_extend(b, src_width);
// 		RzILOpBitVector *raw = d->operation == RVV_I_SSUB ? SUB(sa, sb) : ADD(sa, sb);
// 		RzILOpBitVector *trunc = LOGAND(DUP(raw), dmask);
// 		return NE(raw, rvv_sign_extend(trunc, dst_width));
// 	}
// 	RzILOpBitVector *distance = LOGAND(b, SUB(DUP(src_width), rvv_const(1)));
// 	RzILOpBitVector *rounded = rvv_round_shift(d->operation == RVV_I_CLIP ? rvv_sign_extend(a, src_width) : a,
// 		distance, d->operation == RVV_I_CLIP);
// 	if (d->operation == RVV_I_CLIPU) {
// 		return UGT(rounded, dmask);
// 	}
// 	RzILOpBitVector *signbit = SHIFTL0(rvv_const(1), SUB(DUP(dst_width), rvv_const(1)));
// 	RzILOpBitVector *max = SUB(DUP(signbit), rvv_const(1));
// 	RzILOpBitVector *min = rvv_sign_extend(signbit, DUP(dst_width));
// 	return OR(SGT(DUP(rounded), rvv_sign_extend(max, dst_width)), SLT(rounded, min));
// }
//
// static RzILOpEffect *rvv_lift_integer(RzAnalysis *analysis, cs_insn *insn, const RvvIntegerDesc *d) {
// 	cs_riscv *ri = &insn->detail->riscv;
// 	if (ri->op_count < 2 || ri->operands[0].type != RISCV_OP_REG || ri->operands[1].type != RISCV_OP_REG) {
// 		return NULL;
// 	}
// 	bool ternary = (d->operation >= RVV_I_MACC && d->operation <= RVV_I_NMSUB) ||
// 		(d->operation >= RVV_I_WMACC && d->operation <= RVV_I_WMACCUS);
// 	unsigned source1_pos = ternary ? 1 : 2;
// 	int vd = rvv_encoded_vreg(insn, 7);
// 	int vs2 = rvv_encoded_vreg(insn, 20);
// 	if (vd < 0 || vs2 < 0) {
// 		return NULL;
// 	}
// 	int vs1 = -1;
// 	RzILOpBitVector *scalar = NULL;
// 	if (d->source_kind == RVV_SRC_VECTOR) {
// 		if (ri->op_count < 3) {
// 			return NULL;
// 		}
// 		vs1 = rvv_encoded_vreg(insn, 15);
// 	} else if (d->source_kind == RVV_SRC_GPR) {
// 		if (ri->op_count < 3 || ri->operands[source1_pos].type != RISCV_OP_REG) {
// 			return NULL;
// 		}
// 		scalar = rvv_swide(riscv_il_get_reg(analysis->bits, ri->operands[source1_pos].reg));
// 	} else {
// 		if (ri->op_count < 3 || ri->operands[source1_pos].type != RISCV_OP_IMM) {
// 			return NULL;
// 		}
// 		scalar = SN(RVV_GROUP_BITS, ri->operands[source1_pos].imm);
// 	}
// 	RvvLayoutOperand sources[2] = { { vs2, d->source2_shift }, { vs1, d->source1_shift } };
// 	size_t source_count = d->source_kind == RVV_SRC_VECTOR ? 2 : 1;
// 	bool ordinary_mask = !d->selector_mask && d->operation != RVV_I_ADC && d->operation != RVV_I_SBC &&
// 		d->operation != RVV_I_MADC && d->operation != RVV_I_MSBC;
// 	bool masked = ordinary_mask && !rvv_vm(insn);
// 	RzILOpBool *legal = d->mask_result
// 		? rvv_mask_layout_legal(analysis->bits, sources, source_count)
// 		: rvv_layout_legal(analysis->bits, vd, d->destination_shift, sources, source_count, masked, false);
//
// 	RzILOpBitVector *srcw = rvv_scaled_eew("_rvv_sew", d->source2_shift);
// 	RzILOpBitVector *bwidth = rvv_scaled_eew("_rvv_sew", d->source1_shift);
// 	RzILOpBitVector *dstw = d->mask_result ? rvv_const(1) : rvv_scaled_eew("_rvv_sew", d->destination_shift);
// 	RzILOpBitVector *a = rvv_extract("_rvv_vs2", VARL("_rvv_i"), DUP(srcw));
// 	RzILOpBitVector *b = d->source_kind == RVV_SRC_VECTOR
// 		? rvv_extract("_rvv_vs1", VARL("_rvv_i"), rvv_scaled_eew("_rvv_sew", d->source1_shift))
// 		: LOGAND(VARL("_rvv_scalar"), rvv_low_mask(rvv_scaled_eew("_rvv_sew", d->source1_shift)));
// 	RzILOpBitVector *doff = d->mask_result ? VARL("_rvv_i") : MUL(VARL("_rvv_i"), DUP(dstw));
// 	RzILOpBitVector *old = rvv_extract_at("_rvv_dst", DUP(doff), DUP(dstw));
// 	RzILOpBool *saturated = rvv_saturating_operation(d->operation)
// 		? rvv_saturation_condition(d, DUP(a), DUP(b), DUP(srcw), DUP(dstw))
// 		: NULL;
// 	RzILOpBitVector *computed = rvv_integer_result(d, a, b, old, srcw, bwidth, DUP(dstw));
// 	RzILOpEffect *update = SETL("_rvv_dst", rvv_deposit("_rvv_dst", computed, doff, dstw));
// 	if (saturated) {
// 		update = SEQ2(update, BRANCH(saturated, SETG("vcsr", LOGOR(VARG("vcsr"), UN(analysis->bits, 1))), NOP()));
// 	}
// 	RzILOpBitVector *maskbit = LOGAND(SHIFTR0(VARL("_rvv_mask"), VARL("_rvv_i")), rvv_const(1));
// 	RzILOpEffect *set_carry = SETL("_rvv_carry", d->carry_input || d->selector_mask ? maskbit : rvv_const(0));
// 	RzILOpBool *enabled = ordinary_mask && !rvv_vm(insn)
// 		? NON_ZERO(LOGAND(SHIFTR0(VARL("_rvv_mask"), VARL("_rvv_i")), rvv_const(1)))
// 		: IL_TRUE;
// 	RzILOpEffect *body = SEQ3(set_carry, BRANCH(enabled, update, NOP()),
// 		SETL("_rvv_i", ADD(VARL("_rvv_i"), rvv_const(1))));
// 	RzILOpEffect *init = SEQ6(
// 		SETL("_rvv_vs2", rvv_group(vs2)),
// 		SETL("_rvv_vs1", vs1 >= 0 ? rvv_group(vs1) : rvv_const(0)),
// 		SETL("_rvv_scalar", scalar ? scalar : rvv_const(0)),
// 		SETL("_rvv_mask", rvv_group(0)),
// 		SETL("_rvv_dst", rvv_group(vd)),
// 		SETL("_rvv_sew", rvv_sew(analysis->bits)));
// 	RzILOpEffect *execute = SEQ4(init,
// 		SETL("_rvv_i", rvv_wide(VARG("vstart"))),
// 		REPEAT(ULT(VARL("_rvv_i"), rvv_wide(VARG("vl"))), body),
// 		SEQ2(rvv_commit_group(vd, "_rvv_dst", d->mask_result ? rvv_const(1) : rvv_group_register_count(d->destination_shift)),
// 			SETG("vstart", UN(analysis->bits, 0))));
// 	return BRANCH(legal, execute, NOP());
// }
//
// #define IDESC(OP, KIND, DS, S2, S1) \
// 	*d = (RvvIntegerDesc){ RVV_I_##OP, RVV_SRC_##KIND, DS, S2, S1, false, false, false, false }; \
// 	return true
// #define IMASK(OP, KIND, CARRY) \
// 	*d = (RvvIntegerDesc){ RVV_I_##OP, RVV_SRC_##KIND, 0, 0, 0, true, CARRY, false, false }; \
// 	return true
//
// static bool rvv_integer_desc(unsigned id, RvvIntegerDesc *d) {
// 	switch (id) {
// 	case RISCV_INS_VADD_VV: IDESC(ADD, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VADD_VX: IDESC(ADD, GPR, 0, 0, 0);
// 	case RISCV_INS_VADD_VI: IDESC(ADD, IMMEDIATE, 0, 0, 0);
// 	case RISCV_INS_VSUB_VV: IDESC(SUB, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VSUB_VX: IDESC(SUB, GPR, 0, 0, 0);
// 	case RISCV_INS_VRSUB_VX: IDESC(RSUB, GPR, 0, 0, 0);
// 	case RISCV_INS_VRSUB_VI: IDESC(RSUB, IMMEDIATE, 0, 0, 0);
// 	case RISCV_INS_VAND_VV: IDESC(AND, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VAND_VX: IDESC(AND, GPR, 0, 0, 0);
// 	case RISCV_INS_VAND_VI: IDESC(AND, IMMEDIATE, 0, 0, 0);
// 	case RISCV_INS_VOR_VV: IDESC(OR, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VOR_VX: IDESC(OR, GPR, 0, 0, 0);
// 	case RISCV_INS_VOR_VI: IDESC(OR, IMMEDIATE, 0, 0, 0);
// 	case RISCV_INS_VXOR_VV: IDESC(XOR, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VXOR_VX: IDESC(XOR, GPR, 0, 0, 0);
// 	case RISCV_INS_VXOR_VI: IDESC(XOR, IMMEDIATE, 0, 0, 0);
// 	case RISCV_INS_VSLL_VV: IDESC(SLL, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VSLL_VX: IDESC(SLL, GPR, 0, 0, 0);
// 	case RISCV_INS_VSLL_VI: IDESC(SLL, IMMEDIATE, 0, 0, 0);
// 	case RISCV_INS_VSRL_VV: IDESC(SRL, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VSRL_VX: IDESC(SRL, GPR, 0, 0, 0);
// 	case RISCV_INS_VSRL_VI: IDESC(SRL, IMMEDIATE, 0, 0, 0);
// 	case RISCV_INS_VSRA_VV: IDESC(SRA, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VSRA_VX: IDESC(SRA, GPR, 0, 0, 0);
// 	case RISCV_INS_VSRA_VI: IDESC(SRA, IMMEDIATE, 0, 0, 0);
// 	case RISCV_INS_VNSRL_WV: IDESC(SRL, VECTOR, 0, 1, 0);
// 	case RISCV_INS_VNSRL_WX: IDESC(SRL, GPR, 0, 1, 0);
// 	case RISCV_INS_VNSRL_WI: IDESC(SRL, IMMEDIATE, 0, 1, 0);
// 	case RISCV_INS_VNSRA_WV: IDESC(SRA, VECTOR, 0, 1, 0);
// 	case RISCV_INS_VNSRA_WX: IDESC(SRA, GPR, 0, 1, 0);
// 	case RISCV_INS_VNSRA_WI: IDESC(SRA, IMMEDIATE, 0, 1, 0);
// 	case RISCV_INS_VMINU_VV: IDESC(MINU, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VMINU_VX: IDESC(MINU, GPR, 0, 0, 0);
// 	case RISCV_INS_VMIN_VV: IDESC(MIN, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VMIN_VX: IDESC(MIN, GPR, 0, 0, 0);
// 	case RISCV_INS_VMAXU_VV: IDESC(MAXU, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VMAXU_VX: IDESC(MAXU, GPR, 0, 0, 0);
// 	case RISCV_INS_VMAX_VV: IDESC(MAX, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VMAX_VX: IDESC(MAX, GPR, 0, 0, 0);
// 	case RISCV_INS_VMUL_VV: IDESC(MUL, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VMUL_VX: IDESC(MUL, GPR, 0, 0, 0);
// 	case RISCV_INS_VMULH_VV: IDESC(MULH, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VMULH_VX: IDESC(MULH, GPR, 0, 0, 0);
// 	case RISCV_INS_VMULHU_VV: IDESC(MULHU, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VMULHU_VX: IDESC(MULHU, GPR, 0, 0, 0);
// 	case RISCV_INS_VMULHSU_VV: IDESC(MULHSU, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VMULHSU_VX: IDESC(MULHSU, GPR, 0, 0, 0);
// 	case RISCV_INS_VDIVU_VV: IDESC(DIVU, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VDIVU_VX: IDESC(DIVU, GPR, 0, 0, 0);
// 	case RISCV_INS_VDIV_VV: IDESC(DIV, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VDIV_VX: IDESC(DIV, GPR, 0, 0, 0);
// 	case RISCV_INS_VREMU_VV: IDESC(REMU, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VREMU_VX: IDESC(REMU, GPR, 0, 0, 0);
// 	case RISCV_INS_VREM_VV: IDESC(REM, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VREM_VX: IDESC(REM, GPR, 0, 0, 0);
// 	case RISCV_INS_VMACC_VV: IDESC(MACC, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VMACC_VX: IDESC(MACC, GPR, 0, 0, 0);
// 	case RISCV_INS_VNMSAC_VV: IDESC(NMSAC, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VNMSAC_VX: IDESC(NMSAC, GPR, 0, 0, 0);
// 	case RISCV_INS_VMADD_VV: IDESC(MADD, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VMADD_VX: IDESC(MADD, GPR, 0, 0, 0);
// 	case RISCV_INS_VNMSUB_VV: IDESC(NMSUB, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VNMSUB_VX: IDESC(NMSUB, GPR, 0, 0, 0);
//
// 	case RISCV_INS_VWADDU_VV: IDESC(WADDU, VECTOR, 1, 0, 0);
// 	case RISCV_INS_VWADDU_VX: IDESC(WADDU, GPR, 1, 0, 0);
// 	case RISCV_INS_VWADD_VV: IDESC(WADD, VECTOR, 1, 0, 0);
// 	case RISCV_INS_VWADD_VX: IDESC(WADD, GPR, 1, 0, 0);
// 	case RISCV_INS_VWSUBU_VV: IDESC(WSUBU, VECTOR, 1, 0, 0);
// 	case RISCV_INS_VWSUBU_VX: IDESC(WSUBU, GPR, 1, 0, 0);
// 	case RISCV_INS_VWSUB_VV: IDESC(WSUB, VECTOR, 1, 0, 0);
// 	case RISCV_INS_VWSUB_VX: IDESC(WSUB, GPR, 1, 0, 0);
// 	case RISCV_INS_VWADDU_WV: IDESC(WADDU, VECTOR, 1, 1, 0);
// 	case RISCV_INS_VWADDU_WX: IDESC(WADDU, GPR, 1, 1, 0);
// 	case RISCV_INS_VWADD_WV: IDESC(WADD, VECTOR, 1, 1, 0);
// 	case RISCV_INS_VWADD_WX: IDESC(WADD, GPR, 1, 1, 0);
// 	case RISCV_INS_VWSUBU_WV: IDESC(WSUBU, VECTOR, 1, 1, 0);
// 	case RISCV_INS_VWSUBU_WX: IDESC(WSUBU, GPR, 1, 1, 0);
// 	case RISCV_INS_VWSUB_WV: IDESC(WSUB, VECTOR, 1, 1, 0);
// 	case RISCV_INS_VWSUB_WX: IDESC(WSUB, GPR, 1, 1, 0);
// 	case RISCV_INS_VWMUL_VV: IDESC(WMUL, VECTOR, 1, 0, 0);
// 	case RISCV_INS_VWMUL_VX: IDESC(WMUL, GPR, 1, 0, 0);
// 	case RISCV_INS_VWMULU_VV: IDESC(WMULU, VECTOR, 1, 0, 0);
// 	case RISCV_INS_VWMULU_VX: IDESC(WMULU, GPR, 1, 0, 0);
// 	case RISCV_INS_VWMULSU_VV: IDESC(WMULSU, VECTOR, 1, 0, 0);
// 	case RISCV_INS_VWMULSU_VX: IDESC(WMULSU, GPR, 1, 0, 0);
// 	case RISCV_INS_VWMACC_VV: IDESC(WMACC, VECTOR, 1, 0, 0);
// 	case RISCV_INS_VWMACC_VX: IDESC(WMACC, GPR, 1, 0, 0);
// 	case RISCV_INS_VWMACCU_VV: IDESC(WMACCU, VECTOR, 1, 0, 0);
// 	case RISCV_INS_VWMACCU_VX: IDESC(WMACCU, GPR, 1, 0, 0);
// 	case RISCV_INS_VWMACCSU_VV: IDESC(WMACCSU, VECTOR, 1, 0, 0);
// 	case RISCV_INS_VWMACCSU_VX: IDESC(WMACCSU, GPR, 1, 0, 0);
// 	case RISCV_INS_VWMACCUS_VX: IDESC(WMACCUS, GPR, 1, 0, 0);
//
// 	case RISCV_INS_VADC_VVM: *d = (RvvIntegerDesc){ RVV_I_ADC, RVV_SRC_VECTOR, 0, 0, 0, false, true, false, false }; return true;
// 	case RISCV_INS_VADC_VXM: *d = (RvvIntegerDesc){ RVV_I_ADC, RVV_SRC_GPR, 0, 0, 0, false, true, false, false }; return true;
// 	case RISCV_INS_VADC_VIM: *d = (RvvIntegerDesc){ RVV_I_ADC, RVV_SRC_IMMEDIATE, 0, 0, 0, false, true, false, false }; return true;
// 	case RISCV_INS_VSBC_VVM: *d = (RvvIntegerDesc){ RVV_I_SBC, RVV_SRC_VECTOR, 0, 0, 0, false, true, false, false }; return true;
// 	case RISCV_INS_VSBC_VXM: *d = (RvvIntegerDesc){ RVV_I_SBC, RVV_SRC_GPR, 0, 0, 0, false, true, false, false }; return true;
// 	case RISCV_INS_VMADC_VV: IMASK(MADC, VECTOR, false);
// 	case RISCV_INS_VMADC_VX: IMASK(MADC, GPR, false);
// 	case RISCV_INS_VMADC_VI: IMASK(MADC, IMMEDIATE, false);
// 	case RISCV_INS_VMADC_VVM: IMASK(MADC, VECTOR, true);
// 	case RISCV_INS_VMADC_VXM: IMASK(MADC, GPR, true);
// 	case RISCV_INS_VMADC_VIM: IMASK(MADC, IMMEDIATE, true);
// 	case RISCV_INS_VMSBC_VV: IMASK(MSBC, VECTOR, false);
// 	case RISCV_INS_VMSBC_VX: IMASK(MSBC, GPR, false);
// 	case RISCV_INS_VMSBC_VVM: IMASK(MSBC, VECTOR, true);
// 	case RISCV_INS_VMSBC_VXM: IMASK(MSBC, GPR, true);
//
// 	case RISCV_INS_VMSEQ_VV: IMASK(EQ, VECTOR, false);
// 	case RISCV_INS_VMSEQ_VX: IMASK(EQ, GPR, false);
// 	case RISCV_INS_VMSEQ_VI: IMASK(EQ, IMMEDIATE, false);
// 	case RISCV_INS_VMSNE_VV: IMASK(NE, VECTOR, false);
// 	case RISCV_INS_VMSNE_VX: IMASK(NE, GPR, false);
// 	case RISCV_INS_VMSNE_VI: IMASK(NE, IMMEDIATE, false);
// 	case RISCV_INS_VMSLTU_VV: IMASK(LTU, VECTOR, false);
// 	case RISCV_INS_VMSLTU_VX: IMASK(LTU, GPR, false);
// 	case RISCV_INS_VMSLT_VV: IMASK(LT, VECTOR, false);
// 	case RISCV_INS_VMSLT_VX: IMASK(LT, GPR, false);
// 	case RISCV_INS_VMSLEU_VV: IMASK(LEU, VECTOR, false);
// 	case RISCV_INS_VMSLEU_VX: IMASK(LEU, GPR, false);
// 	case RISCV_INS_VMSLEU_VI: IMASK(LEU, IMMEDIATE, false);
// 	case RISCV_INS_VMSLE_VV: IMASK(LE, VECTOR, false);
// 	case RISCV_INS_VMSLE_VX: IMASK(LE, GPR, false);
// 	case RISCV_INS_VMSLE_VI: IMASK(LE, IMMEDIATE, false);
// 	case RISCV_INS_VMSGTU_VX: IMASK(GTU, GPR, false);
// 	case RISCV_INS_VMSGTU_VI: IMASK(GTU, IMMEDIATE, false);
// 	case RISCV_INS_VMSGT_VX: IMASK(GT, GPR, false);
// 	case RISCV_INS_VMSGT_VI: IMASK(GT, IMMEDIATE, false);
//
// 	case RISCV_INS_VMERGE_VVM: *d = (RvvIntegerDesc){ RVV_I_MERGE, RVV_SRC_VECTOR, 0, 0, 0, false, false, true, false }; return true;
// 	case RISCV_INS_VMERGE_VXM: *d = (RvvIntegerDesc){ RVV_I_MERGE, RVV_SRC_GPR, 0, 0, 0, false, false, true, false }; return true;
// 	case RISCV_INS_VMERGE_VIM: *d = (RvvIntegerDesc){ RVV_I_MERGE, RVV_SRC_IMMEDIATE, 0, 0, 0, false, false, true, false }; return true;
//
// 	case RISCV_INS_VSADDU_VV: IDESC(SADDU, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VSADDU_VX: IDESC(SADDU, GPR, 0, 0, 0);
// 	case RISCV_INS_VSADDU_VI: IDESC(SADDU, IMMEDIATE, 0, 0, 0);
// 	case RISCV_INS_VSADD_VV: IDESC(SADD, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VSADD_VX: IDESC(SADD, GPR, 0, 0, 0);
// 	case RISCV_INS_VSADD_VI: IDESC(SADD, IMMEDIATE, 0, 0, 0);
// 	case RISCV_INS_VSSUBU_VV: IDESC(SSUBU, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VSSUBU_VX: IDESC(SSUBU, GPR, 0, 0, 0);
// 	case RISCV_INS_VSSUB_VV: IDESC(SSUB, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VSSUB_VX: IDESC(SSUB, GPR, 0, 0, 0);
// 	case RISCV_INS_VAADDU_VV: IDESC(AADDU, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VAADDU_VX: IDESC(AADDU, GPR, 0, 0, 0);
// 	case RISCV_INS_VAADD_VV: IDESC(AADD, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VAADD_VX: IDESC(AADD, GPR, 0, 0, 0);
// 	case RISCV_INS_VASUBU_VV: IDESC(ASUBU, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VASUBU_VX: IDESC(ASUBU, GPR, 0, 0, 0);
// 	case RISCV_INS_VASUB_VV: IDESC(ASUB, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VASUB_VX: IDESC(ASUB, GPR, 0, 0, 0);
// 	case RISCV_INS_VSMUL_VV: IDESC(SMUL, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VSMUL_VX: IDESC(SMUL, GPR, 0, 0, 0);
// 	case RISCV_INS_VSSRL_VV: IDESC(SSRL, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VSSRL_VX: IDESC(SSRL, GPR, 0, 0, 0);
// 	case RISCV_INS_VSSRL_VI: IDESC(SSRL, IMMEDIATE, 0, 0, 0);
// 	case RISCV_INS_VSSRA_VV: IDESC(SSRA, VECTOR, 0, 0, 0);
// 	case RISCV_INS_VSSRA_VX: IDESC(SSRA, GPR, 0, 0, 0);
// 	case RISCV_INS_VSSRA_VI: IDESC(SSRA, IMMEDIATE, 0, 0, 0);
// 	case RISCV_INS_VNCLIPU_WV: IDESC(CLIPU, VECTOR, 0, 1, 0);
// 	case RISCV_INS_VNCLIPU_WX: IDESC(CLIPU, GPR, 0, 1, 0);
// 	case RISCV_INS_VNCLIPU_WI: IDESC(CLIPU, IMMEDIATE, 0, 1, 0);
// 	case RISCV_INS_VNCLIP_WV: IDESC(CLIP, VECTOR, 0, 1, 0);
// 	case RISCV_INS_VNCLIP_WX: IDESC(CLIP, GPR, 0, 1, 0);
// 	case RISCV_INS_VNCLIP_WI: IDESC(CLIP, IMMEDIATE, 0, 1, 0);
// 	default: return false;
// 	}
// }
//
// #undef IDESC
// #undef IMASK
//
// static RzILOpEffect *rvv_lift_integer_extend(RzAnalysis *analysis, cs_insn *insn, unsigned factor, bool sign_extend) {
// 	cs_riscv *ri = &insn->detail->riscv;
// 	if (ri->op_count < 2 || ri->operands[0].type != RISCV_OP_REG || ri->operands[1].type != RISCV_OP_REG) {
// 		return NULL;
// 	}
// 	int vd = rvv_encoded_vreg(insn, 7);
// 	int vs2 = rvv_encoded_vreg(insn, 20);
// 	int shift = factor == 2 ? 1 : factor == 4 ? 2
// 						  : 3;
// 	RvvLayoutOperand source = { vs2, -shift };
// 	bool masked = !rvv_vm(insn);
// 	RzILOpBool *legal = rvv_layout_legal(analysis->bits, vd, 0, &source, 1, masked, false);
// 	RzILOpBitVector *src_width = SHIFTR0(VARL("_rvv_sew"), rvv_const(shift));
// 	RzILOpBitVector *source_element = rvv_extract("_rvv_vs2", VARL("_rvv_i"), sign_extend ? DUP(src_width) : src_width);
// 	RzILOpBitVector *result = sign_extend
// 		? rvv_sign_extend(source_element, src_width)
// 		: source_element;
// 	RzILOpEffect *update = SETL("_rvv_dst", rvv_deposit("_rvv_dst", result, MUL(VARL("_rvv_i"), VARL("_rvv_sew")), VARL("_rvv_sew")));
// 	RzILOpBool *enabled = masked
// 		? NON_ZERO(LOGAND(SHIFTR0(VARL("_rvv_mask"), VARL("_rvv_i")), rvv_const(1)))
// 		: IL_TRUE;
// 	RzILOpEffect *body = SEQ2(BRANCH(enabled, update, NOP()),
// 		SETL("_rvv_i", ADD(VARL("_rvv_i"), rvv_const(1))));
// 	RzILOpEffect *execute = SEQ6(
// 		SETL("_rvv_vs2", rvv_group(vs2)),
// 		SETL("_rvv_mask", rvv_group(0)),
// 		SETL("_rvv_dst", rvv_group(vd)),
// 		SETL("_rvv_sew", rvv_sew(analysis->bits)),
// 		SETL("_rvv_i", rvv_wide(VARG("vstart"))),
// 		SEQ3(REPEAT(ULT(VARL("_rvv_i"), rvv_wide(VARG("vl"))), body),
// 			rvv_commit_group(vd, "_rvv_dst", rvv_group_register_count(0)),
// 			SETG("vstart", UN(analysis->bits, 0))));
// 	return BRANCH(legal, execute, NOP());
// }
//
// static RzILOpEffect *rvv_lift_element_move(RzAnalysis *analysis, cs_insn *insn, bool vector_source) {
// 	cs_riscv *ri = &insn->detail->riscv;
// 	if (ri->op_count < 2 || ri->operands[0].type != RISCV_OP_REG) {
// 		return NULL;
// 	}
// 	int vd = rvv_encoded_vreg(insn, 7);
// 	int source = vector_source ? rvv_encoded_vreg(insn, 15) : -1;
// 	if (vd < 0 || (vector_source && source < 0)) {
// 		return NULL;
// 	}
// 	RzILOpBitVector *scalar;
// 	if (vector_source) {
// 		scalar = rvv_const(0);
// 	} else if (ri->operands[1].type == RISCV_OP_REG) {
// 		scalar = rvv_swide(riscv_il_get_reg(analysis->bits, ri->operands[1].reg));
// 	} else if (ri->operands[1].type == RISCV_OP_IMM) {
// 		scalar = SN(RVV_GROUP_BITS, ri->operands[1].imm);
// 	} else {
// 		return NULL;
// 	}
// 	RvvLayoutOperand src = { source, 0 };
// 	RzILOpBool *legal = rvv_layout_legal(analysis->bits, vd, 0, vector_source ? &src : NULL,
// 		vector_source ? 1 : 0, false, false);
// 	RzILOpBitVector *value = vector_source
// 		? rvv_extract("_rvv_vs2", VARL("_rvv_i"), VARL("_rvv_sew"))
// 		: LOGAND(VARL("_rvv_scalar"), rvv_low_mask(VARL("_rvv_sew")));
// 	RzILOpBitVector *offset = MUL(VARL("_rvv_i"), VARL("_rvv_sew"));
// 	RzILOpEffect *body = SEQ2(
// 		SETL("_rvv_dst", rvv_deposit("_rvv_dst", value, offset, VARL("_rvv_sew"))),
// 		SETL("_rvv_i", ADD(VARL("_rvv_i"), rvv_const(1))));
// 	RzILOpEffect *execute = SEQ8(
// 		SETL("_rvv_vs2", vector_source ? rvv_group(source) : rvv_const(0)),
// 		SETL("_rvv_scalar", scalar),
// 		SETL("_rvv_mask", rvv_group(0)),
// 		SETL("_rvv_dst", rvv_group(vd)),
// 		SETL("_rvv_sew", rvv_sew(analysis->bits)),
// 		SETL("_rvv_i", rvv_wide(VARG("vstart"))),
// 		REPEAT(ULT(VARL("_rvv_i"), rvv_wide(VARG("vl"))), body),
// 		SEQ2(rvv_commit_group(vd, "_rvv_dst", rvv_group_register_count(0)), SETG("vstart", UN(analysis->bits, 0))));
// 	RzILOpBool *encoding_ok = AND(rvv_vm(insn) ? IL_TRUE : IL_FALSE,
// 		EQ(UN(5, rvv_encoded_vreg(insn, 20)), UN(5, 0)));
// 	return BRANCH(AND(encoding_ok, legal), execute, NOP());
// }
//
// static RzILOpEffect *rvv_lift_vmv_x_s(RzAnalysis *analysis, cs_insn *insn) {
// 	cs_riscv *ri = &insn->detail->riscv;
// 	if (ri->op_count < 2 || ri->operands[0].type != RISCV_OP_REG) {
// 		return NULL;
// 	}
// 	int source = rvv_encoded_vreg(insn, 20);
// 	if (source < 0) {
// 		return NULL;
// 	}
// 	RzILOpBitVector *element = LOGAND(rvv_group(source), rvv_low_mask(rvv_sew(analysis->bits)));
// 	RzILOpBitVector *result = CAST(analysis->bits, IL_FALSE,
// 		rvv_sign_extend(element, rvv_sew(analysis->bits)));
// 	RzILOpBool *legal = AND(AND(INV(MSB(VARG("vtype"))), ULT(rvv_vsew(analysis->bits), UN(3, 4))),
// 		AND(rvv_vm(insn) ? IL_TRUE : IL_FALSE, EQ(UN(5, rvv_encoded_vreg(insn, 15)), UN(5, 0))));
// 	return BRANCH(legal, SEQ2(riscv_il_set_reg(ri->operands[0].reg, result), SETG("vstart", UN(analysis->bits, 0))), NOP());
// }
//
// static RzILOpEffect *rvv_lift_vmv_s_x(RzAnalysis *analysis, cs_insn *insn) {
// 	cs_riscv *ri = &insn->detail->riscv;
// 	if (ri->op_count < 2) {
// 		return NULL;
// 	}
// 	int vd = rvv_encoded_vreg(insn, 7);
// 	if (vd < 0) {
// 		return NULL;
// 	}
// 	RzILOpBitVector *value = rvv_swide(riscv_il_get_reg(analysis->bits, ri->operands[1].reg));
// 	RzILOpEffect *write = SETG(rvv_vnames[vd], CAST(RVV_VLEN, IL_FALSE, rvv_deposit("_rvv_dst", VARL("_rvv_scalar"), rvv_const(0), VARL("_rvv_sew"))));
// 	RzILOpBool *active0 = AND(IS_ZERO(VARG("vstart")), NON_ZERO(VARG("vl")));
// 	RzILOpEffect *execute = SEQ5(SETL("_rvv_dst", rvv_group(vd)), SETL("_rvv_scalar", value),
// 		SETL("_rvv_sew", rvv_sew(analysis->bits)), BRANCH(active0, write, NOP()), SETG("vstart", UN(analysis->bits, 0)));
// 	RzILOpBool *legal = AND(AND(INV(MSB(VARG("vtype"))), ULT(rvv_vsew(analysis->bits), UN(3, 4))),
// 		AND(rvv_vm(insn) ? IL_TRUE : IL_FALSE, EQ(UN(5, rvv_encoded_vreg(insn, 20)), UN(5, 0))));
// 	return BRANCH(legal, execute, NOP());
// }
//
// static RzILOpEffect *rvv_lift_whole_move(RzAnalysis *analysis, cs_insn *insn, unsigned nregs) {
// 	cs_riscv *ri = &insn->detail->riscv;
// 	if (ri->op_count < 2) {
// 		return NULL;
// 	}
// 	int vd = rvv_encoded_vreg(insn, 7);
// 	int vs2 = rvv_encoded_vreg(insn, 20);
// 	if (!rvv_group_ok(vd, nregs == 1 ? 0 : nregs == 2 ? 1
// 			    : nregs == 4                  ? 2
// 							  : 3) ||
// 		!rvv_group_ok(vs2, nregs == 1 ? 0 : nregs == 2 ? 1
// 				: nregs == 4                   ? 2
// 							       : 3)) {
// 		return NOP();
// 	}
// 	RzILOpBitVector *width = rvv_sew(analysis->bits);
// 	RzILOpBitVector *offset = MUL(VARL("_rvv_i"), VARL("_rvv_sew"));
// 	RzILOpBitVector *value = rvv_extract_at("_rvv_vs2", DUP(offset), VARL("_rvv_sew"));
// 	RzILOpEffect *body = SEQ2(SETL("_rvv_dst", rvv_deposit("_rvv_dst", value, offset, VARL("_rvv_sew"))),
// 		SETL("_rvv_i", ADD(VARL("_rvv_i"), rvv_const(1))));
// 	RzILOpEffect *execute = SEQ7(SETL("_rvv_vs2", rvv_group(vs2)), SETL("_rvv_dst", rvv_group(vd)),
// 		SETL("_rvv_sew", width), SETL("_rvv_i", rvv_wide(VARG("vstart"))),
// 		SETL("_rvv_evl", DIV(rvv_const((ut64)nregs * RVV_VLEN), VARL("_rvv_sew"))),
// 		REPEAT(ULT(VARL("_rvv_i"), VARL("_rvv_evl")), body),
// 		SEQ2(rvv_commit_group(vd, "_rvv_dst", rvv_const(nregs)), SETG("vstart", UN(analysis->bits, 0))));
// 	/* vtype-independent at vstart=0.  For a software-written nonzero vstart,
// 	 * the low vsew bits define the architecturally required element boundary. */
// 	return BRANCH(IS_ZERO(VARG("vstart")), SEQ3(SETL("_rvv_dst", rvv_group(vs2)), rvv_commit_group(vd, "_rvv_dst", rvv_const(nregs)), SETG("vstart", UN(analysis->bits, 0))), execute);
// }
//
// static RzILOpBitVector *rvv_vlmax(ut32 xlen, RzILOpBitVector *vtype) {
// 	RzILOpBitVector *lmul = CAST(3, IL_FALSE, DUP(vtype));
// 	RzILOpBitVector *base = ITE(EQ(DUP(lmul), UN(3, 1)), UN(xlen, 128),
// 		ITE(EQ(DUP(lmul), UN(3, 2)), UN(xlen, 256), ITE(EQ(DUP(lmul), UN(3, 3)), UN(xlen, 512), ITE(EQ(DUP(lmul), UN(3, 5)), UN(xlen, 8), ITE(EQ(DUP(lmul), UN(3, 6)), UN(xlen, 16), ITE(EQ(lmul, UN(3, 7)), UN(xlen, 32), UN(xlen, 64)))))));
// 	return SHIFTR0(base, CAST(xlen, IL_FALSE, SHIFTR0(vtype, UN(xlen, 3))));
// }
//
// static RzILOpEffect *rvv_set_config(RzAnalysis *analysis, uint32_t rd,
// 	RzILOpBitVector *avl, RzILOpBitVector *vtype, RzILOpBool *extra_legal) {
// 	RzILOpBool *combination = NULL;
// 	for (unsigned sewlog = 0; sewlog < 4; sewlog++) {
// 		for (unsigned enc = 0; enc < 8; enc++) {
// 			int exp = rvv_lmul_exp(enc);
// 			if (exp != 99 && (int)sewlog <= exp + 3) {
// 				combination = rvv_or(combination, AND(EQ(CAST(3, IL_FALSE, SHIFTR0(DUP(vtype), UN(analysis->bits, 3))), UN(3, sewlog)), EQ(CAST(3, IL_FALSE, DUP(vtype)), UN(3, enc))));
// 			}
// 		}
// 	}
// 	RzILOpBool *legal = AND(EQ(SHIFTR0(DUP(vtype), UN(analysis->bits, 8)), UN(analysis->bits, 0)),
// 		AND(combination, extra_legal));
// 	RzILOpBitVector *vlmax = rvv_vlmax(analysis->bits, DUP(vtype));
// 	RzILOpBitVector *vl = ITE(ULE(DUP(avl), DUP(vlmax)), avl, vlmax);
// 	RzILOpBitVector *vill = UN(analysis->bits, analysis->bits == 64 ? (1ULL << 63) : (1ULL << 31));
// 	/* Project policy (LIFTING_VEC_RVV.md): configuration does not clear vstart. */
// 	return BRANCH(legal,
// 		SEQ3(riscv_il_set_reg(rd, DUP(vl)), SETG("vl", vl), SETG("vtype", vtype)),
// 		SEQ3(riscv_il_set_reg(rd, UN(analysis->bits, 0)), SETG("vl", UN(analysis->bits, 0)), SETG("vtype", vill)));
// }
//
// static RzILOpEffect *rvv_lift_config(RzAnalysis *analysis, cs_insn *insn) {
// 	cs_riscv *ri = &insn->detail->riscv;
// 	if (ri->op_count != 3) {
// 		return NULL;
// 	}
// 	unsigned rd_num = rvv_encoded_vreg(insn, 7);
// 	unsigned rs1_num = rvv_encoded_vreg(insn, 15);
// 	RzILOpBitVector *vtype = insn->id == RISCV_INS_VSETVL
// 		? riscv_il_get_reg(analysis->bits, ri->operands[2].reg)
// 		: UN(analysis->bits, ri->operands[2].imm);
// 	RzILOpBitVector *avl;
// 	RzILOpBool *extra_legal = IL_TRUE;
// 	if (insn->id == RISCV_INS_VSETIVLI) {
// 		avl = UN(analysis->bits, ri->operands[1].imm & 0x1f);
// 	} else if (rs1_num != 0) {
// 		avl = riscv_il_get_reg(analysis->bits, ri->operands[1].reg);
// 	} else if (rd_num != 0) {
// 		avl = UN(analysis->bits, UT64_MAX);
// 	} else {
// 		avl = VARG("vl");
// 		extra_legal = EQ(rvv_vlmax(analysis->bits, DUP(vtype)), rvv_vlmax(analysis->bits, VARG("vtype")));
// 	}
// 	return rvv_set_config(analysis, ri->operands[0].reg, avl, vtype, extra_legal);
// }
//
// typedef enum { RVV_MEM_UNIT,
// 	RVV_MEM_STRIDED,
// 	RVV_MEM_INDEXED } RvvMemoryMode;
// typedef struct {
// 	bool valid;
// 	bool load;
// 	bool fault_first;
// 	bool mask_transfer;
// 	bool whole;
// 	RvvMemoryMode mode;
// 	unsigned data_eew;
// 	unsigned index_eew;
// 	unsigned fields;
// 	unsigned whole_regs;
// } RvvMemoryDesc;
//
// static RvvMemoryDesc rvv_memory_desc(const char *m) {
// 	RvvMemoryDesc d = { 0 };
// 	unsigned n = 0, w = 0;
// 	if (sscanf(m, "vl%ure%u.v", &n, &w) == 2 && (n == 1 || n == 2 || n == 4 || n == 8)) {
// 		d = (RvvMemoryDesc){ true, true, false, false, true, RVV_MEM_UNIT, w, 0, 1, n };
// 	} else if (sscanf(m, "vs%ur.v", &n) == 1 && (n == 1 || n == 2 || n == 4 || n == 8)) {
// 		d = (RvvMemoryDesc){ true, false, false, false, true, RVV_MEM_UNIT, 8, 0, 1, n };
// 	} else if (!strcmp(m, "vlm.v")) {
// 		d = (RvvMemoryDesc){ true, true, false, true, false, RVV_MEM_UNIT, 8, 0, 1, 0 };
// 	} else if (!strcmp(m, "vsm.v")) {
// 		d = (RvvMemoryDesc){ true, false, false, true, false, RVV_MEM_UNIT, 8, 0, 1, 0 };
// 	} else if (sscanf(m, "vluxseg%uei%u.v", &n, &w) == 2 || sscanf(m, "vloxseg%uei%u.v", &n, &w) == 2) {
// 		d = (RvvMemoryDesc){ true, true, false, false, false, RVV_MEM_INDEXED, 0, w, n, 0 };
// 	} else if (sscanf(m, "vsuxseg%uei%u.v", &n, &w) == 2 || sscanf(m, "vsoxseg%uei%u.v", &n, &w) == 2) {
// 		d = (RvvMemoryDesc){ true, false, false, false, false, RVV_MEM_INDEXED, 0, w, n, 0 };
// 	} else if (sscanf(m, "vlsseg%ue%u.v", &n, &w) == 2) {
// 		d = (RvvMemoryDesc){ true, true, false, false, false, RVV_MEM_STRIDED, w, 0, n, 0 };
// 	} else if (sscanf(m, "vssseg%ue%u.v", &n, &w) == 2) {
// 		d = (RvvMemoryDesc){ true, false, false, false, false, RVV_MEM_STRIDED, w, 0, n, 0 };
// 	} else if (sscanf(m, "vlseg%ue%uff.v", &n, &w) == 2) {
// 		d = (RvvMemoryDesc){ true, true, true, false, false, RVV_MEM_UNIT, w, 0, n, 0 };
// 	} else if (sscanf(m, "vlseg%ue%u.v", &n, &w) == 2) {
// 		d = (RvvMemoryDesc){ true, true, false, false, false, RVV_MEM_UNIT, w, 0, n, 0 };
// 	} else if (sscanf(m, "vsseg%ue%u.v", &n, &w) == 2) {
// 		d = (RvvMemoryDesc){ true, false, false, false, false, RVV_MEM_UNIT, w, 0, n, 0 };
// 	} else if (sscanf(m, "vluxei%u.v", &w) == 1 || sscanf(m, "vloxei%u.v", &w) == 1) {
// 		d = (RvvMemoryDesc){ true, true, false, false, false, RVV_MEM_INDEXED, 0, w, 1, 0 };
// 	} else if (sscanf(m, "vsuxei%u.v", &w) == 1 || sscanf(m, "vsoxei%u.v", &w) == 1) {
// 		d = (RvvMemoryDesc){ true, false, false, false, false, RVV_MEM_INDEXED, 0, w, 1, 0 };
// 	} else if (sscanf(m, "vlse%u.v", &w) == 1) {
// 		d = (RvvMemoryDesc){ true, true, false, false, false, RVV_MEM_STRIDED, w, 0, 1, 0 };
// 	} else if (sscanf(m, "vsse%u.v", &w) == 1) {
// 		d = (RvvMemoryDesc){ true, false, false, false, false, RVV_MEM_STRIDED, w, 0, 1, 0 };
// 	} else if (sscanf(m, "vle%uff.v", &w) == 1) {
// 		d = (RvvMemoryDesc){ true, true, true, false, false, RVV_MEM_UNIT, w, 0, 1, 0 };
// 	} else if (sscanf(m, "vle%u.v", &w) == 1) {
// 		d = (RvvMemoryDesc){ true, true, false, false, false, RVV_MEM_UNIT, w, 0, 1, 0 };
// 	} else if (sscanf(m, "vse%u.v", &w) == 1) {
// 		d = (RvvMemoryDesc){ true, false, false, false, false, RVV_MEM_UNIT, w, 0, 1, 0 };
// 	}
// 	if (d.fields < 1 || d.fields > 8 || (d.data_eew && d.data_eew != 8 && d.data_eew != 16 && d.data_eew != 32 && d.data_eew != 64) ||
// 		(d.index_eew && d.index_eew != 8 && d.index_eew != 16 && d.index_eew != 32 && d.index_eew != 64)) {
// 		d.valid = false;
// 	}
// 	return d;
// }
//
// static RzILOpBool *rvv_memory_legal(ut32 xlen, const RvvMemoryDesc *d, int data_base, int index_base, bool masked) {
// 	RzILOpBool *choice = NULL;
// 	for (unsigned sewlog = 0; sewlog < 4; sewlog++) {
// 		unsigned sew = 8U << sewlog;
// 		for (unsigned enc = 0; enc < 8; enc++) {
// 			int lexp = rvv_lmul_exp(enc);
// 			if (lexp == 99) {
// 				continue;
// 			}
// 			unsigned data_eew = d->data_eew ? d->data_eew : sew;
// 			int data_shift = (data_eew == 8 ? 0 : data_eew == 16 ? 1
// 							 : data_eew == 32    ? 2
// 									     : 3) -
// 				(int)sewlog;
// 			int dexp = lexp + data_shift;
// 			int dregs = rvv_regs_for_exp(dexp);
// 			bool ok = dexp >= -3 && dexp <= 3 && rvv_group_ok(data_base, dexp) &&
// 				data_base + (int)d->fields * dregs <= 32 && d->fields * dregs <= 8;
// 			if (masked && d->load && data_base == 0) {
// 				ok = false;
// 			}
// 			if (d->mode == RVV_MEM_INDEXED) {
// 				int ilog = d->index_eew == 8 ? 0 : d->index_eew == 16 ? 1
// 					: d->index_eew == 32                          ? 2
// 										      : 3;
// 				int iexp = lexp + ilog - (int)sewlog;
// 				ok = ok && iexp >= -3 && iexp <= 3 && rvv_group_ok(index_base, iexp);
// 				if (ok && d->load) {
// 					int iregs = rvv_regs_for_exp(iexp);
// 					ok = !(data_base < index_base + iregs && index_base < data_base + (int)d->fields * dregs);
// 				}
// 			}
// 			if (ok) {
// 				choice = rvv_or(choice, AND(EQ(rvv_vsew(xlen), UN(3, sewlog)), EQ(rvv_vlmul(), UN(3, enc))));
// 			}
// 		}
// 	}
// 	return AND(INV(MSB(VARG("vtype"))), choice ? choice : IL_FALSE);
// }
//
// static RzILOpBitVector *rvv_memory_address(const RvvMemoryDesc *d, ut32 xlen, unsigned eew, unsigned field) {
// 	RzILOpBitVector *address = VARL("_rvv_base");
// 	if (d->mode == RVV_MEM_UNIT) {
// 		RzILOpBitVector *linear = ADD(MUL(VARL("_rvv_i"), rvv_const(d->fields)), rvv_const(field));
// 		return ADD(address, CAST(xlen, IL_FALSE, MUL(linear, rvv_const(eew / 8))));
// 	}
// 	if (d->mode == RVV_MEM_STRIDED) {
// 		return ADD(address, ADD(MUL(CAST(xlen, IL_FALSE, VARL("_rvv_i")), VARL("_rvv_stride")), UN(xlen, field * (eew / 8))));
// 	}
// 	RzILOpBitVector *index = rvv_extract("_rvv_index", VARL("_rvv_i"), rvv_const(d->index_eew));
// 	return ADD(address, ADD(CAST(xlen, IL_FALSE, index), UN(xlen, field * (eew / 8))));
// }
//
// static RzILOpEffect *rvv_memory_transfer(RzAnalysis *analysis, const RvvMemoryDesc *d,
// 	int data_base, unsigned eew, bool unmasked) {
// 	RzILOpEffect *accesses = NOP();
// 	for (unsigned field = 0; field < d->fields; field++) {
// 		RzILOpBitVector *field_base = MUL(MUL(rvv_const(field), VARL("_rvv_regs")), rvv_const(RVV_VLEN));
// 		RzILOpBitVector *offset = ADD(field_base, MUL(VARL("_rvv_i"), rvv_const(eew)));
// 		RzILOpBitVector *address = rvv_memory_address(d, analysis->bits, eew, field);
// 		RzILOpEffect *access;
// 		if (d->load) {
// 			access = SETL("_rvv_data", rvv_deposit("_rvv_data", rvv_wide(LOADW(eew, address)), offset, rvv_const(eew)));
// 		} else {
// 			RzILOpBitVector *value = CAST(eew, IL_FALSE, rvv_extract_at("_rvv_data", offset, rvv_const(eew)));
// 			access = STOREW(address, value);
// 		}
// 		accesses = SEQ2(accesses, access);
// 	}
// 	RzILOpBool *enabled = unmasked ? IL_TRUE
// 				       : NON_ZERO(LOGAND(SHIFTR0(VARL("_rvv_mask"), VARL("_rvv_i")), rvv_const(1)));
// 	RzILOpEffect *body = SEQ2(BRANCH(enabled, accesses, NOP()),
// 		SETL("_rvv_i", ADD(VARL("_rvv_i"), rvv_const(1))));
// 	RzILOpEffect *finish = d->load
// 		? rvv_commit_group(data_base, "_rvv_data", MUL(rvv_const(d->fields), VARL("_rvv_regs")))
// 		: NOP();
// 	return SEQ2(REPEAT(ULT(VARL("_rvv_i"), rvv_wide(VARG("vl"))), body),
// 		SEQ2(finish, SETG("vstart", UN(analysis->bits, 0))));
// }
//
// static RzILOpEffect *rvv_lift_mask_memory(RzAnalysis *analysis, const RvvMemoryDesc *d, int data_base, uint32_t base_reg) {
// 	RzILOpBitVector *address = riscv_il_get_reg(analysis->bits, base_reg);
// 	RzILOpBitVector *offset = MUL(VARL("_rvv_i"), rvv_const(8));
// 	RzILOpEffect *access = d->load
// 		? SETL("_rvv_data", rvv_deposit("_rvv_data", rvv_wide(LOADW(8, ADD(VARL("_rvv_base"), CAST(analysis->bits, IL_FALSE, VARL("_rvv_i"))))), offset, rvv_const(8)))
// 		: STOREW(ADD(VARL("_rvv_base"), CAST(analysis->bits, IL_FALSE, VARL("_rvv_i"))),
// 			  CAST(8, IL_FALSE, rvv_extract_at("_rvv_data", offset, rvv_const(8))));
// 	RzILOpEffect *body = SEQ2(access, SETL("_rvv_i", ADD(VARL("_rvv_i"), rvv_const(1))));
// 	RzILOpEffect *finish = d->load ? rvv_commit_group(data_base, "_rvv_data", rvv_const(1)) : NOP();
// 	return SEQ7(SETL("_rvv_base", address), SETL("_rvv_data", rvv_group(data_base)),
// 		SETL("_rvv_i", rvv_wide(VARG("vstart"))),
// 		SETL("_rvv_evl", DIV(ADD(rvv_wide(VARG("vl")), rvv_const(7)), rvv_const(8))),
// 		REPEAT(ULT(VARL("_rvv_i"), VARL("_rvv_evl")), body), finish, SETG("vstart", UN(analysis->bits, 0)));
// }
//
// static RzILOpEffect *rvv_lift_whole_memory(RzAnalysis *analysis, const RvvMemoryDesc *d, int data_base, uint32_t base_reg) {
// 	if (!rvv_group_ok(data_base, d->whole_regs == 1 ? 0 : d->whole_regs == 2 ? 1
// 			    : d->whole_regs == 4                                 ? 2
// 										 : 3)) {
// 		return NOP();
// 	}
// 	RzILOpBitVector *address = ADD(VARL("_rvv_base"),
// 		CAST(analysis->bits, IL_FALSE, MUL(VARL("_rvv_i"), rvv_const(d->data_eew / 8))));
// 	RzILOpBitVector *offset = MUL(VARL("_rvv_i"), rvv_const(d->data_eew));
// 	RzILOpEffect *access = d->load
// 		? SETL("_rvv_data", rvv_deposit("_rvv_data", rvv_wide(LOADW(d->data_eew, address)), offset, rvv_const(d->data_eew)))
// 		: STOREW(address, CAST(d->data_eew, IL_FALSE, rvv_extract_at("_rvv_data", offset, rvv_const(d->data_eew))));
// 	RzILOpEffect *body = SEQ2(access, SETL("_rvv_i", ADD(VARL("_rvv_i"), rvv_const(1))));
// 	RzILOpEffect *finish = d->load ? rvv_commit_group(data_base, "_rvv_data", rvv_const(d->whole_regs)) : NOP();
// 	return SEQ7(SETL("_rvv_base", riscv_il_get_reg(analysis->bits, base_reg)),
// 		SETL("_rvv_data", rvv_group(data_base)), SETL("_rvv_i", rvv_wide(VARG("vstart"))),
// 		SETL("_rvv_evl", rvv_const((ut64)d->whole_regs * RVV_VLEN / d->data_eew)),
// 		REPEAT(ULT(VARL("_rvv_i"), VARL("_rvv_evl")), body), finish, SETG("vstart", UN(analysis->bits, 0)));
// }
//
// static RzILOpEffect *rvv_lift_memory(RzAnalysis *analysis, cs_insn *insn, const RvvMemoryDesc *d) {
// 	cs_riscv *ri = &insn->detail->riscv;
// 	if (ri->op_count < 2 || ri->operands[0].type != RISCV_OP_REG || ri->operands[1].type != RISCV_OP_MEM) {
// 		return NULL;
// 	}
// 	int data_base = rvv_encoded_vreg(insn, 7);
// 	if (data_base < 0) {
// 		return NULL;
// 	}
// 	uint32_t base_reg = ri->operands[1].mem.base;
// 	if (d->whole) {
// 		return rvv_lift_whole_memory(analysis, d, data_base, base_reg);
// 	}
// 	if (d->mask_transfer) {
// 		return rvv_lift_mask_memory(analysis, d, data_base, base_reg);
// 	}
// 	int index_base = -1;
// 	RzILOpBitVector *stride = UN(analysis->bits, 0);
// 	if (d->mode == RVV_MEM_INDEXED) {
// 		if (ri->op_count < 3) {
// 			return NULL;
// 		}
// 		index_base = rvv_encoded_vreg(insn, 20);
// 	} else if (d->mode == RVV_MEM_STRIDED) {
// 		if (ri->op_count < 3 || ri->operands[2].type != RISCV_OP_REG) {
// 			return NULL;
// 		}
// 		stride = riscv_il_get_reg(analysis->bits, ri->operands[2].reg);
// 	}
// 	bool unmasked = rvv_vm(insn);
// 	RzILOpBool *legal = rvv_memory_legal(analysis->bits, d, data_base, index_base, !unmasked);
// 	RzILOpBitVector *regs = d->data_eew ? rvv_memory_register_count(analysis->bits, d->data_eew) : rvv_group_register_count(0);
// 	RzILOpEffect *init = SEQ7(SETL("_rvv_base", riscv_il_get_reg(analysis->bits, base_reg)),
// 		SETL("_rvv_stride", stride), SETL("_rvv_index", index_base >= 0 ? rvv_group(index_base) : rvv_const(0)),
// 		SETL("_rvv_mask", rvv_group(0)), SETL("_rvv_data", rvv_group(data_base)), SETL("_rvv_regs", regs),
// 		SETL("_rvv_i", rvv_wide(VARG("vstart"))));
// 	RzILOpEffect *transfer;
// 	if (d->data_eew) {
// 		transfer = rvv_memory_transfer(analysis, d, data_base, d->data_eew, unmasked);
// 	} else {
// 		transfer = BRANCH(EQ(rvv_vsew(analysis->bits), UN(3, 0)), rvv_memory_transfer(analysis, d, data_base, 8, unmasked),
// 			BRANCH(EQ(rvv_vsew(analysis->bits), UN(3, 1)), rvv_memory_transfer(analysis, d, data_base, 16, unmasked),
// 				BRANCH(EQ(rvv_vsew(analysis->bits), UN(3, 2)), rvv_memory_transfer(analysis, d, data_base, 32, unmasked),
// 					rvv_memory_transfer(analysis, d, data_base, 64, unmasked))));
// 	}
// 	/* RzIL LOADW/STOREW currently has no precise per-element fault effect.  FOF
// 	 * therefore has ordinary-load data semantics; vl trimming and partial
// 	 * commits cannot be represented until memory exceptions become effects. */
// 	return BRANCH(legal, SEQ2(init, transfer), NOP());
// }
//
// typedef enum {
// 	RVV_F_ADD,
// 	RVV_F_SUB,
// 	RVV_F_RSUB,
// 	RVV_F_MUL,
// 	RVV_F_DIV,
// 	RVV_F_RDIV,
// 	RVV_F_MACC,
// 	RVV_F_NMACC,
// 	RVV_F_MSAC,
// 	RVV_F_NMSAC,
// 	RVV_F_MADD,
// 	RVV_F_NMADD,
// 	RVV_F_MSUB,
// 	RVV_F_NMSUB,
// 	RVV_F_MIN,
// 	RVV_F_MAX,
// 	RVV_F_SGNJ,
// 	RVV_F_SGNJN,
// 	RVV_F_SGNJX,
// 	RVV_F_EQ,
// 	RVV_F_NE,
// 	RVV_F_LT,
// 	RVV_F_LE,
// 	RVV_F_GT,
// 	RVV_F_GE,
// 	RVV_F_MERGE,
// 	RVV_F_MOVE
// } RvvFloatOperation;
//
// typedef struct {
// 	RvvFloatOperation operation;
// 	bool scalar;
// 	int destination_shift;
// 	int source2_shift;
// 	int source1_shift;
// 	bool mask_result;
// 	bool selector;
// } RvvFloatDesc;
//
// #define FDESC(OP, SC, DS, S2, S1) \
// 	*d = (RvvFloatDesc){ RVV_F_##OP, SC, DS, S2, S1, false, false }; \
// 	return true
// #define FCMP(OP, SC) \
// 	*d = (RvvFloatDesc){ RVV_F_##OP, SC, 0, 0, 0, true, false }; \
// 	return true
//
// static bool rvv_float_desc(unsigned id, RvvFloatDesc *d) {
// 	switch (id) {
// 	case RISCV_INS_VFADD_VV: FDESC(ADD, false, 0, 0, 0);
// 	case RISCV_INS_VFADD_VF: FDESC(ADD, true, 0, 0, 0);
// 	case RISCV_INS_VFSUB_VV: FDESC(SUB, false, 0, 0, 0);
// 	case RISCV_INS_VFSUB_VF: FDESC(SUB, true, 0, 0, 0);
// 	case RISCV_INS_VFRSUB_VF: FDESC(RSUB, true, 0, 0, 0);
// 	case RISCV_INS_VFMUL_VV: FDESC(MUL, false, 0, 0, 0);
// 	case RISCV_INS_VFMUL_VF: FDESC(MUL, true, 0, 0, 0);
// 	case RISCV_INS_VFDIV_VV: FDESC(DIV, false, 0, 0, 0);
// 	case RISCV_INS_VFDIV_VF: FDESC(DIV, true, 0, 0, 0);
// 	case RISCV_INS_VFRDIV_VF: FDESC(RDIV, true, 0, 0, 0);
// 	case RISCV_INS_VFWADD_VV: FDESC(ADD, false, 1, 0, 0);
// 	case RISCV_INS_VFWADD_VF: FDESC(ADD, true, 1, 0, 0);
// 	case RISCV_INS_VFWSUB_VV: FDESC(SUB, false, 1, 0, 0);
// 	case RISCV_INS_VFWSUB_VF: FDESC(SUB, true, 1, 0, 0);
// 	case RISCV_INS_VFWADD_WV: FDESC(ADD, false, 1, 1, 0);
// 	case RISCV_INS_VFWADD_WF: FDESC(ADD, true, 1, 1, 0);
// 	case RISCV_INS_VFWSUB_WV: FDESC(SUB, false, 1, 1, 0);
// 	case RISCV_INS_VFWSUB_WF: FDESC(SUB, true, 1, 1, 0);
// 	case RISCV_INS_VFWMUL_VV: FDESC(MUL, false, 1, 0, 0);
// 	case RISCV_INS_VFWMUL_VF: FDESC(MUL, true, 1, 0, 0);
// 	case RISCV_INS_VFMACC_VV: FDESC(MACC, false, 0, 0, 0);
// 	case RISCV_INS_VFMACC_VF: FDESC(MACC, true, 0, 0, 0);
// 	case RISCV_INS_VFNMACC_VV: FDESC(NMACC, false, 0, 0, 0);
// 	case RISCV_INS_VFNMACC_VF: FDESC(NMACC, true, 0, 0, 0);
// 	case RISCV_INS_VFMSAC_VV: FDESC(MSAC, false, 0, 0, 0);
// 	case RISCV_INS_VFMSAC_VF: FDESC(MSAC, true, 0, 0, 0);
// 	case RISCV_INS_VFNMSAC_VV: FDESC(NMSAC, false, 0, 0, 0);
// 	case RISCV_INS_VFNMSAC_VF: FDESC(NMSAC, true, 0, 0, 0);
// 	case RISCV_INS_VFMADD_VV: FDESC(MADD, false, 0, 0, 0);
// 	case RISCV_INS_VFMADD_VF: FDESC(MADD, true, 0, 0, 0);
// 	case RISCV_INS_VFNMADD_VV: FDESC(NMADD, false, 0, 0, 0);
// 	case RISCV_INS_VFNMADD_VF: FDESC(NMADD, true, 0, 0, 0);
// 	case RISCV_INS_VFMSUB_VV: FDESC(MSUB, false, 0, 0, 0);
// 	case RISCV_INS_VFMSUB_VF: FDESC(MSUB, true, 0, 0, 0);
// 	case RISCV_INS_VFNMSUB_VV: FDESC(NMSUB, false, 0, 0, 0);
// 	case RISCV_INS_VFNMSUB_VF: FDESC(NMSUB, true, 0, 0, 0);
// 	case RISCV_INS_VFWMACC_VV: FDESC(MACC, false, 1, 0, 0);
// 	case RISCV_INS_VFWMACC_VF: FDESC(MACC, true, 1, 0, 0);
// 	case RISCV_INS_VFWNMACC_VV: FDESC(NMACC, false, 1, 0, 0);
// 	case RISCV_INS_VFWNMACC_VF: FDESC(NMACC, true, 1, 0, 0);
// 	case RISCV_INS_VFWMSAC_VV: FDESC(MSAC, false, 1, 0, 0);
// 	case RISCV_INS_VFWMSAC_VF: FDESC(MSAC, true, 1, 0, 0);
// 	case RISCV_INS_VFWNMSAC_VV: FDESC(NMSAC, false, 1, 0, 0);
// 	case RISCV_INS_VFWNMSAC_VF: FDESC(NMSAC, true, 1, 0, 0);
// 	case RISCV_INS_VFMIN_VV: FDESC(MIN, false, 0, 0, 0);
// 	case RISCV_INS_VFMIN_VF: FDESC(MIN, true, 0, 0, 0);
// 	case RISCV_INS_VFMAX_VV: FDESC(MAX, false, 0, 0, 0);
// 	case RISCV_INS_VFMAX_VF: FDESC(MAX, true, 0, 0, 0);
// 	case RISCV_INS_VFSGNJ_VV: FDESC(SGNJ, false, 0, 0, 0);
// 	case RISCV_INS_VFSGNJ_VF: FDESC(SGNJ, true, 0, 0, 0);
// 	case RISCV_INS_VFSGNJN_VV: FDESC(SGNJN, false, 0, 0, 0);
// 	case RISCV_INS_VFSGNJN_VF: FDESC(SGNJN, true, 0, 0, 0);
// 	case RISCV_INS_VFSGNJX_VV: FDESC(SGNJX, false, 0, 0, 0);
// 	case RISCV_INS_VFSGNJX_VF: FDESC(SGNJX, true, 0, 0, 0);
// 	case RISCV_INS_VMFEQ_VV: FCMP(EQ, false);
// 	case RISCV_INS_VMFEQ_VF: FCMP(EQ, true);
// 	case RISCV_INS_VMFNE_VV: FCMP(NE, false);
// 	case RISCV_INS_VMFNE_VF: FCMP(NE, true);
// 	case RISCV_INS_VMFLT_VV: FCMP(LT, false);
// 	case RISCV_INS_VMFLT_VF: FCMP(LT, true);
// 	case RISCV_INS_VMFLE_VV: FCMP(LE, false);
// 	case RISCV_INS_VMFLE_VF: FCMP(LE, true);
// 	case RISCV_INS_VMFGT_VF: FCMP(GT, true);
// 	case RISCV_INS_VMFGE_VF: FCMP(GE, true);
// 	case RISCV_INS_VFMERGE_VFM: *d = (RvvFloatDesc){ RVV_F_MERGE, true, 0, 0, 0, false, true }; return true;
// 	case RISCV_INS_VFMV_V_F: FDESC(MOVE, true, 0, 0, 0);
// 	default: return false;
// 	}
// }
// #undef FDESC
// #undef FCMP
//
// static RzFloatFormat rvv_float_format(unsigned width) {
// 	return width == 16 ? RZ_FLOAT_IEEE754_BIN_16 : width == 32 ? RZ_FLOAT_IEEE754_BIN_32
// 								   : RZ_FLOAT_IEEE754_BIN_64;
// }
//
// static RzILOpFloat *rvv_bv_float(unsigned width, RzILOpBitVector *value) {
// 	return BV2F(rvv_float_format(width), value);
// }
//
// static RzILOpBitVector *rvv_fscalar_bits(uint32_t reg, unsigned width, bool arithmetic) {
// 	const char *name = riscv_freg_name(reg);
// 	if (!name) {
// 		return UN(width, 0);
// 	}
// 	RzILOpBitVector *value = VARG(name);
// 	if (width == 64) {
// 		return value;
// 	}
// 	RzILOpBitVector *low = CAST(width, IL_FALSE, DUP(value));
// 	if (!arithmetic) {
// 		rz_il_op_pure_free(value);
// 		return low;
// 	}
// 	ut64 qnan = width == 16 ? 0x7e00 : 0x7fc00000;
// 	RzILOpBool *boxed = EQ(SHIFTR0(value, UN(64, width)), UN(64, width == 16 ? 0xffffffffffffULL : 0xffffffffULL));
// 	return ITE(boxed, low, UN(width, qnan));
// }
//
// static RzILOpBitVector *rvv_dynamic_rmode(ut32 xlen) {
// 	RzILOpBitVector *frm = CAST(3, IL_FALSE, SHIFTR0(VARG("fcsr"), UN(xlen, 5)));
// 	return ITE(EQ(DUP(frm), UN(3, 0)), UN(32, RZ_FLOAT_RMODE_RNE),
// 		ITE(EQ(DUP(frm), UN(3, 1)), UN(32, RZ_FLOAT_RMODE_RTZ),
// 			ITE(EQ(DUP(frm), UN(3, 2)), UN(32, RZ_FLOAT_RMODE_RTN),
// 				ITE(EQ(DUP(frm), UN(3, 3)), UN(32, RZ_FLOAT_RMODE_RTP),
// 					ITE(EQ(frm, UN(3, 4)), UN(32, RZ_FLOAT_RMODE_RNA), UN(32, RZ_FLOAT_RMODE_RNE))))));
// }
//
// static RzILOpEffect *rvv_update_fflags(ut32 xlen, const char *result) {
// 	RzILOpBitVector *flags = VARG("fcsr");
// 	flags = LOGOR(flags, ITE(FEXCEPT(RZ_FLOAT_E_INEXACT, VARL(result)), UN(xlen, 1), UN(xlen, 0)));
// 	flags = LOGOR(flags, ITE(FEXCEPT(RZ_FLOAT_E_UNDERFLOW, VARL(result)), UN(xlen, 2), UN(xlen, 0)));
// 	flags = LOGOR(flags, ITE(FEXCEPT(RZ_FLOAT_E_OVERFLOW, VARL(result)), UN(xlen, 4), UN(xlen, 0)));
// 	flags = LOGOR(flags, ITE(FEXCEPT(RZ_FLOAT_E_DIV_ZERO, VARL(result)), UN(xlen, 8), UN(xlen, 0)));
// 	flags = LOGOR(flags, ITE(FEXCEPT(RZ_FLOAT_E_INVALID_OP, VARL(result)), UN(xlen, 16), UN(xlen, 0)));
// 	return SETG("fcsr", flags);
// }
//
// static RzILOpFloat *rvv_float_arithmetic(const RvvFloatDesc *d, unsigned src_width, unsigned b_width,
// 	unsigned dst_width, RzILOpBitVector *abits, RzILOpBitVector *bbits, RzILOpBitVector *oldbits) {
// 	RzILOpFloat *a = rvv_bv_float(src_width, abits);
// 	RzILOpFloat *b = rvv_bv_float(b_width, bbits);
// 	if (src_width != dst_width) {
// 		a = FCONVERT(rvv_float_format(dst_width), RZ_FLOAT_RMODE_RNE, a);
// 	}
// 	if (b_width != dst_width) {
// 		b = FCONVERT(rvv_float_format(dst_width), RZ_FLOAT_RMODE_RNE, b);
// 	}
// 	RzILOpFloat *old = rvv_bv_float(dst_width, oldbits);
// 	RzILOpBitVector *rm = VARL("_rvv_rmode");
// 	switch (d->operation) {
// 	case RVV_F_ADD: rz_il_op_pure_free(old); return FADD_DYN_RMODE(rm, a, b);
// 	case RVV_F_SUB: rz_il_op_pure_free(old); return FSUB_DYN_RMODE(rm, a, b);
// 	case RVV_F_RSUB: rz_il_op_pure_free(old); return FSUB_DYN_RMODE(rm, b, a);
// 	case RVV_F_MUL: rz_il_op_pure_free(old); return FMUL_DYN_RMODE(rm, a, b);
// 	case RVV_F_DIV: rz_il_op_pure_free(old); return FDIV_DYN_RMODE(rm, a, b);
// 	case RVV_F_RDIV: rz_il_op_pure_free(old); return FDIV_DYN_RMODE(rm, b, a);
// 	case RVV_F_MACC: return FMAD_DYN_RMODE(rm, a, b, old);
// 	case RVV_F_NMACC: return FNEG(FMAD_DYN_RMODE(rm, a, b, old));
// 	case RVV_F_MSAC: return FMAD_DYN_RMODE(rm, a, b, FNEG(old));
// 	case RVV_F_NMSAC: return FMAD_DYN_RMODE(rm, FNEG(a), b, old);
// 	case RVV_F_MADD: return FMAD_DYN_RMODE(rm, b, old, a);
// 	case RVV_F_NMADD: return FNEG(FMAD_DYN_RMODE(rm, b, old, a));
// 	case RVV_F_MSUB: return FMAD_DYN_RMODE(rm, b, old, FNEG(a));
// 	case RVV_F_NMSUB: return FMAD_DYN_RMODE(rm, FNEG(b), old, a);
// 	default:
// 		rz_il_op_pure_free(a);
// 		rz_il_op_pure_free(b);
// 		return old;
// 	}
// }
//
// static RzILOpBool *rvv_fp_is_nan(unsigned width, RzILOpBitVector *bits) {
// 	unsigned mantissa = width == 16 ? 10 : width == 32 ? 23
// 							   : 52;
// 	unsigned exponent = width == 16 ? 5 : width == 32 ? 8
// 							  : 11;
// 	ut64 emask = exponent == 11 ? 0x7ff : (1ULL << exponent) - 1;
// 	ut64 mmask = mantissa == 52 ? 0xfffffffffffffULL : (1ULL << mantissa) - 1;
// 	return AND(EQ(LOGAND(SHIFTR0(DUP(bits), UN(width, mantissa)), UN(width, emask)), UN(width, emask)),
// 		NON_ZERO(LOGAND(bits, UN(width, mmask))));
// }
//
// static RzILOpBool *rvv_fp_is_snan(unsigned width, RzILOpBitVector *bits) {
// 	unsigned quiet = (width == 16 ? 10 : width == 32 ? 23
// 							 : 52) -
// 		1;
// 	return AND(rvv_fp_is_nan(width, DUP(bits)), IS_ZERO(LOGAND(bits, UN(width, 1ULL << quiet))));
// }
//
// static RzILOpEffect *rvv_float_case(RzAnalysis *analysis, const RvvFloatDesc *d,
// 	int vd, int vs2, unsigned sew, bool unmasked) {
// 	unsigned src_width = sew << d->source2_shift;
// 	unsigned b_width = sew << d->source1_shift;
// 	unsigned dst_width = sew << d->destination_shift;
// 	RzILOpBitVector *a = CAST(src_width, IL_FALSE, SHIFTR0(VARL("_rvv_vs2"), MUL(VARL("_rvv_i"), rvv_const(src_width))));
// 	RzILOpBitVector *b = d->scalar ? CAST(b_width, IL_FALSE, VARL("_rvv_scalar"))
// 				       : CAST(b_width, IL_FALSE, SHIFTR0(VARL("_rvv_vs1"), MUL(VARL("_rvv_i"), rvv_const(b_width))));
// 	RzILOpBitVector *doff = d->mask_result ? VARL("_rvv_i") : MUL(VARL("_rvv_i"), rvv_const(dst_width));
// 	RzILOpBitVector *old = CAST(dst_width, IL_FALSE, SHIFTR0(VARL("_rvv_dst"), DUP(doff)));
// 	RzILOpEffect *update;
// 	if (d->operation == RVV_F_SGNJ || d->operation == RVV_F_SGNJN || d->operation == RVV_F_SGNJX) {
// 		RzILOpBitVector *sign = UN(src_width, (ut64)1 << (src_width - 1));
// 		RzILOpBitVector *bsign = LOGAND(DUP(b), DUP(sign));
// 		if (d->operation == RVV_F_SGNJN)
// 			bsign = LOGXOR(bsign, DUP(sign));
// 		if (d->operation == RVV_F_SGNJX)
// 			bsign = LOGAND(LOGXOR(DUP(a), b), sign);
// 		RzILOpBitVector *bits = LOGOR(LOGAND(a, LOGNOT(UN(src_width, (ut64)1 << (src_width - 1)))), bsign);
// 		update = SETL("_rvv_dst", rvv_deposit("_rvv_dst", rvv_wide(bits), doff, rvv_const(dst_width)));
// 	} else if (d->operation == RVV_F_MIN || d->operation == RVV_F_MAX) {
// 		RzILOpBool *an = rvv_fp_is_nan(src_width, DUP(a));
// 		RzILOpBool *bn = rvv_fp_is_nan(src_width, DUP(b));
// 		RzILOpBool *az = IS_FZERO(rvv_bv_float(src_width, DUP(a)));
// 		RzILOpBool *bz = IS_FZERO(rvv_bv_float(src_width, DUP(b)));
// 		RzILOpBool *take_a = d->operation == RVV_F_MIN
// 			? FLT(rvv_bv_float(src_width, DUP(a)), rvv_bv_float(src_width, DUP(b)))
// 			: FGT(rvv_bv_float(src_width, DUP(a)), rvv_bv_float(src_width, DUP(b)));
// 		ut64 canonical = src_width == 16 ? 0x7e00 : src_width == 32 ? 0x7fc00000
// 									    : 0x7ff8000000000000ULL;
// 		RzILOpBitVector *zero_choice = d->operation == RVV_F_MIN ? LOGOR(DUP(a), DUP(b)) : LOGAND(DUP(a), DUP(b));
// 		RzILOpBitVector *bits = ITE(AND(DUP(an), DUP(bn)), UN(src_width, canonical),
// 			ITE(an, DUP(b), ITE(bn, DUP(a), ITE(AND(az, bz), zero_choice, ITE(take_a, a, b)))));
// 		RzILOpEffect *write = SETL("_rvv_dst", rvv_deposit("_rvv_dst", rvv_wide(bits), doff, rvv_const(dst_width)));
// 		RzILOpBool *invalid = OR(rvv_fp_is_snan(src_width, CAST(src_width, IL_FALSE, SHIFTR0(VARL("_rvv_vs2"), MUL(VARL("_rvv_i"), rvv_const(src_width))))),
// 			rvv_fp_is_snan(src_width, d->scalar ? CAST(src_width, IL_FALSE, VARL("_rvv_scalar")) : CAST(src_width, IL_FALSE, SHIFTR0(VARL("_rvv_vs1"), MUL(VARL("_rvv_i"), rvv_const(src_width))))));
// 		update = SEQ2(write, BRANCH(invalid, SETG("fcsr", LOGOR(VARG("fcsr"), UN(analysis->bits, 16))), NOP()));
// 	} else if (d->mask_result) {
// 		RzILOpFloat *af = rvv_bv_float(src_width, a), *bf = rvv_bv_float(src_width, b);
// 		RzILOpBool *condition = d->operation == RVV_F_EQ ? FEQ(af, bf) : d->operation == RVV_F_NE ? FNE(af, bf)
// 			: d->operation == RVV_F_LT                                                        ? FLT(af, bf)
// 			: d->operation == RVV_F_LE                                                        ? FLE(af, bf)
// 			: d->operation == RVV_F_GT                                                        ? FGT(af, bf)
// 													  : FGE(af, bf);
// 		RzILOpEffect *write = SETL("_rvv_dst", rvv_deposit("_rvv_dst", ITE(condition, rvv_const(1), rvv_const(0)), doff, rvv_const(1)));
// 		RzILOpBitVector *aa = CAST(src_width, IL_FALSE, SHIFTR0(VARL("_rvv_vs2"), MUL(VARL("_rvv_i"), rvv_const(src_width))));
// 		RzILOpBitVector *bb = d->scalar ? CAST(src_width, IL_FALSE, VARL("_rvv_scalar"))
// 						: CAST(src_width, IL_FALSE, SHIFTR0(VARL("_rvv_vs1"), MUL(VARL("_rvv_i"), rvv_const(src_width))));
// 		bool quiet = d->operation == RVV_F_EQ || d->operation == RVV_F_NE;
// 		RzILOpBool *invalid = quiet ? OR(rvv_fp_is_snan(src_width, aa), rvv_fp_is_snan(src_width, bb))
// 					    : OR(rvv_fp_is_nan(src_width, aa), rvv_fp_is_nan(src_width, bb));
// 		update = SEQ2(write, BRANCH(invalid, SETG("fcsr", LOGOR(VARG("fcsr"), UN(analysis->bits, 16))), NOP()));
// 	} else if (d->operation == RVV_F_MERGE || d->operation == RVV_F_MOVE) {
// 		RzILOpBitVector *selected = d->operation == RVV_F_MERGE
// 			? ITE(NON_ZERO(LOGAND(SHIFTR0(VARL("_rvv_mask"), VARL("_rvv_i")), rvv_const(1))), rvv_wide(b), rvv_wide(a))
// 			: rvv_wide(b);
// 		update = SETL("_rvv_dst", rvv_deposit("_rvv_dst", selected, doff, rvv_const(dst_width)));
// 	} else {
// 		char result_name[32];
// 		snprintf(result_name, sizeof(result_name), "_rvv_fr%u", dst_width);
// 		RzILOpFloat *result = rvv_float_arithmetic(d, src_width, b_width, dst_width, a, b, old);
// 		update = SEQ3(SETL(result_name, result),
// 			SETL("_rvv_dst", rvv_deposit("_rvv_dst", rvv_wide(F2BV(VARL(result_name))), doff, rvv_const(dst_width))),
// 			rvv_update_fflags(analysis->bits, result_name));
// 	}
// 	RzILOpBool *enabled = unmasked || d->selector ? IL_TRUE
// 						      : NON_ZERO(LOGAND(SHIFTR0(VARL("_rvv_mask"), VARL("_rvv_i")), rvv_const(1)));
// 	RzILOpEffect *body = SEQ2(BRANCH(enabled, update, NOP()), SETL("_rvv_i", ADD(VARL("_rvv_i"), rvv_const(1))));
// 	return SEQ2(REPEAT(ULT(VARL("_rvv_i"), rvv_wide(VARG("vl"))), body),
// 		SEQ2(rvv_commit_group(vd, "_rvv_dst", d->mask_result ? rvv_const(1) : rvv_group_register_count(d->destination_shift)),
// 			SETG("vstart", UN(analysis->bits, 0))));
// }
//
// static RzILOpEffect *rvv_lift_float(RzAnalysis *analysis, cs_insn *insn, const RvvFloatDesc *d) {
// 	cs_riscv *ri = &insn->detail->riscv;
// 	if (ri->op_count < 3 && d->operation != RVV_F_MOVE) {
// 		return NULL;
// 	}
// 	bool ternary = d->operation >= RVV_F_MACC && d->operation <= RVV_F_NMSUB;
// 	unsigned source1_pos = ternary ? 1 : 2;
// 	int vd = rvv_encoded_vreg(insn, 7);
// 	int vs2 = d->operation == RVV_F_MOVE ? -1 : rvv_encoded_vreg(insn, 20);
// 	int vs1 = !d->scalar ? rvv_encoded_vreg(insn, 15) : -1;
// 	uint32_t freg = d->scalar ? ri->operands[d->operation == RVV_F_MOVE ? 1 : source1_pos].reg : RISCV_REG_INVALID;
// 	if (vd < 0 || (d->operation != RVV_F_MOVE && vs2 < 0) || (!d->scalar && vs1 < 0)) {
// 		return NULL;
// 	}
// 	RvvLayoutOperand sources[2] = { { vs2, d->source2_shift }, { vs1, d->source1_shift } };
// 	size_t source_count = d->operation == RVV_F_MOVE ? 0 : d->scalar ? 1
// 									 : 2;
// 	RzILOpBool *legal = d->mask_result
// 		? rvv_mask_layout_legal(analysis->bits, sources, source_count)
// 		: rvv_layout_legal(analysis->bits, vd, d->destination_shift, sources, source_count,
// 			  !rvv_vm(insn) && !d->selector, false);
// 	bool uses_rounding = d->operation != RVV_F_SGNJ && d->operation != RVV_F_SGNJN && d->operation != RVV_F_SGNJX &&
// 		d->operation != RVV_F_MIN && d->operation != RVV_F_MAX && d->operation != RVV_F_EQ &&
// 		d->operation != RVV_F_NE && d->operation != RVV_F_LT && d->operation != RVV_F_LE &&
// 		d->operation != RVV_F_GT && d->operation != RVV_F_GE && d->operation != RVV_F_MERGE &&
// 		d->operation != RVV_F_MOVE;
// 	if (uses_rounding) {
// 		RzILOpBitVector *frm = CAST(3, IL_FALSE, SHIFTR0(VARG("fcsr"), UN(analysis->bits, 5)));
// 		legal = AND(legal, ULT(frm, UN(3, 5)));
// 	}
// 	if (d->operation == RVV_F_MOVE) {
// 		legal = AND(legal, AND(rvv_vm(insn) ? IL_TRUE : IL_FALSE, EQ(UN(5, rvv_encoded_vreg(insn, 20)), UN(5, 0))));
// 	} else if (d->operation == RVV_F_MERGE) {
// 		legal = AND(legal, rvv_vm(insn) ? IL_FALSE : IL_TRUE);
// 	}
// 	RzILOpEffect *init = SEQ7(SETL("_rvv_vs2", vs2 >= 0 ? rvv_group(vs2) : rvv_const(0)),
// 		SETL("_rvv_vs1", vs1 >= 0 ? rvv_group(vs1) : rvv_const(0)), SETL("_rvv_mask", rvv_group(0)),
// 		SETL("_rvv_dst", rvv_group(vd)), SETL("_rvv_i", rvv_wide(VARG("vstart"))),
// 		SETL("_rvv_rmode", rvv_dynamic_rmode(analysis->bits)), SETL("_rvv_scalar", rvv_const(0)));
// 	RzILOpEffect *cases = BRANCH(EQ(rvv_vsew(analysis->bits), UN(3, 1)),
// 		SEQ2(SETL("_rvv_scalar", d->scalar ? rvv_wide(rvv_fscalar_bits(freg, 16, d->operation != RVV_F_MOVE)) : rvv_const(0)),
// 			rvv_float_case(analysis, d, vd, vs2, 16, rvv_vm(insn))),
// 		BRANCH(EQ(rvv_vsew(analysis->bits), UN(3, 2)),
// 			SEQ2(SETL("_rvv_scalar", d->scalar ? rvv_wide(rvv_fscalar_bits(freg, 32, d->operation != RVV_F_MOVE)) : rvv_const(0)),
// 				rvv_float_case(analysis, d, vd, vs2, 32, rvv_vm(insn))),
// 			SEQ2(SETL("_rvv_scalar", d->scalar ? rvv_wide(rvv_fscalar_bits(freg, 64, d->operation != RVV_F_MOVE)) : rvv_const(0)),
// 				rvv_float_case(analysis, d, vd, vs2, 64, rvv_vm(insn)))));
// 	RzILOpBool *format_ok = d->destination_shift ? OR(EQ(rvv_vsew(analysis->bits), UN(3, 1)), EQ(rvv_vsew(analysis->bits), UN(3, 2)))
// 						     : UGE(rvv_vsew(analysis->bits), UN(3, 1));
// 	return BRANCH(AND(legal, format_ok), SEQ2(init, cases), NOP());
// }
//
// static RzILOpEffect *rvv_set_freg_bits(uint32_t reg, unsigned width, RzILOpBitVector *value) {
// 	const char *name = riscv_freg_name(reg);
// 	if (!name) {
// 		rz_il_op_pure_free(value);
// 		return NOP();
// 	}
// 	if (width < 64) {
// 		value = APPEND(UN(64 - width, UT64_MAX), value);
// 	}
// 	return SETG(name, value);
// }
//
// static RzILOpEffect *rvv_lift_vfmv_f_s(RzAnalysis *analysis, cs_insn *insn) {
// 	cs_riscv *ri = &insn->detail->riscv;
// 	if (ri->op_count < 2)
// 		return NULL;
// 	int vs2 = rvv_encoded_vreg(insn, 20);
// 	if (vs2 < 0 || !riscv_freg_name(ri->operands[0].reg))
// 		return NULL;
// 	RzILOpBitVector *source = rvv_group(vs2);
// 	RzILOpEffect *write = BRANCH(EQ(rvv_vsew(analysis->bits), UN(3, 1)),
// 		rvv_set_freg_bits(ri->operands[0].reg, 16, CAST(16, IL_FALSE, DUP(source))),
// 		BRANCH(EQ(rvv_vsew(analysis->bits), UN(3, 2)),
// 			rvv_set_freg_bits(ri->operands[0].reg, 32, CAST(32, IL_FALSE, DUP(source))),
// 			rvv_set_freg_bits(ri->operands[0].reg, 64, CAST(64, IL_FALSE, source))));
// 	RzILOpBool *encoding_ok = AND(rvv_vm(insn) ? IL_TRUE : IL_FALSE,
// 		EQ(UN(5, rvv_encoded_vreg(insn, 15)), UN(5, 0)));
// 	return BRANCH(AND(encoding_ok, AND(INV(MSB(VARG("vtype"))), AND(UGE(rvv_vsew(analysis->bits), UN(3, 1)), ULE(rvv_vsew(analysis->bits), UN(3, 3))))),
// 		SEQ2(write, SETG("vstart", UN(analysis->bits, 0))), NOP());
// }
//
// static RzILOpEffect *rvv_lift_vfmv_s_f(RzAnalysis *analysis, cs_insn *insn) {
// 	cs_riscv *ri = &insn->detail->riscv;
// 	if (ri->op_count < 2)
// 		return NULL;
// 	int vd = rvv_encoded_vreg(insn, 7);
// 	if (vd < 0 || !riscv_freg_name(ri->operands[1].reg))
// 		return NULL;
// 	RzILOpEffect *write16 = SETG(rvv_vnames[vd], CAST(RVV_VLEN, IL_FALSE, rvv_deposit("_rvv_dst", rvv_wide(rvv_fscalar_bits(ri->operands[1].reg, 16, false)), rvv_const(0), rvv_const(16))));
// 	RzILOpEffect *write32 = SETG(rvv_vnames[vd], CAST(RVV_VLEN, IL_FALSE, rvv_deposit("_rvv_dst", rvv_wide(rvv_fscalar_bits(ri->operands[1].reg, 32, false)), rvv_const(0), rvv_const(32))));
// 	RzILOpEffect *write64 = SETG(rvv_vnames[vd], CAST(RVV_VLEN, IL_FALSE, rvv_deposit("_rvv_dst", rvv_wide(rvv_fscalar_bits(ri->operands[1].reg, 64, false)), rvv_const(0), rvv_const(64))));
// 	RzILOpEffect *write = BRANCH(EQ(rvv_vsew(analysis->bits), UN(3, 1)), write16,
// 		BRANCH(EQ(rvv_vsew(analysis->bits), UN(3, 2)), write32, write64));
// 	RzILOpEffect *execute = SEQ3(SETL("_rvv_dst", rvv_group(vd)),
// 		BRANCH(AND(IS_ZERO(VARG("vstart")), NON_ZERO(VARG("vl"))), write, NOP()), SETG("vstart", UN(analysis->bits, 0)));
// 	RzILOpBool *encoding_ok = AND(rvv_vm(insn) ? IL_TRUE : IL_FALSE,
// 		EQ(UN(5, rvv_encoded_vreg(insn, 20)), UN(5, 0)));
// 	return BRANCH(AND(encoding_ok, AND(INV(MSB(VARG("vtype"))), AND(UGE(rvv_vsew(analysis->bits), UN(3, 1)), ULE(rvv_vsew(analysis->bits), UN(3, 3))))), execute, NOP());
// }
//
// RzILOpEffect *rz_riscv_lift_vector(RzAnalysis *analysis, RzAnalysisOp *op,
// 	cs_insn *insn, ut64 current_addr, size_t size) {
// 	RvvIntegerDesc integer;
// 	if (rvv_integer_desc(insn->id, &integer)) {
// 		return rvv_lift_integer(analysis, insn, &integer);
// 	}
// 	RvvFloatDesc floating;
// 	if (rvv_float_desc(insn->id, &floating)) {
// 		return rvv_lift_float(analysis, insn, &floating);
// 	}
// 	RvvMemoryDesc memory = rvv_memory_desc(insn->mnemonic);
// 	if (memory.valid) {
// 		return rvv_lift_memory(analysis, insn, &memory);
// 	}
// 	switch (insn->id) {
// 	case RISCV_INS_VZEXT_VF2: return rvv_lift_integer_extend(analysis, insn, 2, false);
// 	case RISCV_INS_VZEXT_VF4: return rvv_lift_integer_extend(analysis, insn, 4, false);
// 	case RISCV_INS_VZEXT_VF8: return rvv_lift_integer_extend(analysis, insn, 8, false);
// 	case RISCV_INS_VSEXT_VF2: return rvv_lift_integer_extend(analysis, insn, 2, true);
// 	case RISCV_INS_VSEXT_VF4: return rvv_lift_integer_extend(analysis, insn, 4, true);
// 	case RISCV_INS_VSEXT_VF8: return rvv_lift_integer_extend(analysis, insn, 8, true);
// 	case RISCV_INS_VSETVLI:
// 	case RISCV_INS_VSETIVLI:
// 	case RISCV_INS_VSETVL:
// 		return rvv_lift_config(analysis, insn);
// 	case RISCV_INS_VMV_V_V: return rvv_lift_element_move(analysis, insn, true);
// 	case RISCV_INS_VMV_V_X:
// 	case RISCV_INS_VMV_V_I: return rvv_lift_element_move(analysis, insn, false);
// 	case RISCV_INS_VMV_X_S: return rvv_lift_vmv_x_s(analysis, insn);
// 	case RISCV_INS_VMV_S_X: return rvv_lift_vmv_s_x(analysis, insn);
// 	case RISCV_INS_VMV1R_V: return rvv_lift_whole_move(analysis, insn, 1);
// 	case RISCV_INS_VMV2R_V: return rvv_lift_whole_move(analysis, insn, 2);
// 	case RISCV_INS_VMV4R_V: return rvv_lift_whole_move(analysis, insn, 4);
// 	case RISCV_INS_VMV8R_V: return rvv_lift_whole_move(analysis, insn, 8);
// 	case RISCV_INS_VFMV_F_S: return rvv_lift_vfmv_f_s(analysis, insn);
// 	case RISCV_INS_VFMV_S_F: return rvv_lift_vfmv_s_f(analysis, insn);
// 	default: return NULL;
// 	}
// }
