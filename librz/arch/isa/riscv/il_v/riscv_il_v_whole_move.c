// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

#include "riscv_il_v.h"
#include "riscv_il_v_base.h"
#include "riscv_il_v_elem_ops.h"

#include "analysis_private.h"
#include "capstone.h"

#include <rz_il/rz_il_opbuilder_begin.h>

static const char *const RVV_BIT_OFFSET = "_rvv_bit_offset";
static const char *const RVV_CHUNK = "_rvv_chunk";
static const char *const RVV_CHUNK_BEGIN = "_rvv_chunk_begin";
static const char *const RVV_CHUNK_END = "_rvv_chunk_end";
static const char *const RVV_DST = "_rvv_dst";
static const char *const RVV_ELEMENTS = "_rvv_elements";
static const char *const RVV_EVL = "_rvv_evl";
static const char *const RVV_I = "_rvv_i";
static const char *const RVV_LOCAL_LANE = "_rvv_local_lane";
static const char *const RVV_SEW = "_rvv_sew";
static const char *const RVV_VS2 = "_rvv_vs2";

static RzILOpBitVector *rvv_chunk_offset(void) {
	return VARL(RVV_BIT_OFFSET);
}

static RzILOpEffect *rvv_copy_whole_registers(int vd, int vs2, unsigned nregs) {
	RzILOpEffect *result = SETG(rvv_vreg_name(vd), VARG(rvv_vreg_name(vs2)));
	for (unsigned j = 1; j < nregs; j++) {
		result = SEQ2(result, SETG(rvv_vreg_name(vd + j), VARG(rvv_vreg_name(vs2 + j))));
	}
	return result;
}

static RzILOpEffect *rvv_copy_remaining_whole_registers(int vd, int vs2, unsigned nregs, ut32 xlen) {
	RzILOpEffect *result = NOP();
	for (unsigned chunk = 1; chunk < nregs; chunk++) {
		result = SEQ2(result, BRANCH(ULT(VARL(RVV_CHUNK), UN(xlen, chunk)), SETG(rvv_vreg_name(vd + chunk), VARG(rvv_vreg_name(vs2 + chunk))), NOP()));
	}
	return result;
}

static RzILOpEffect *rvv_lift_whole_move(RzAnalysis *analysis, cs_insn *insn, unsigned nregs) {
	cs_riscv *ri = &insn->detail->riscv;

	int vd = rvv_vreg_index(ri->operands[0].reg);
	int vs2 = rvv_vreg_index(ri->operands[1].reg);

	unsigned log2_nregs = nregs == 1 ? 0 : nregs == 2 ? 1
		: nregs == 4                              ? 2
							  : 3;
	if (!is_valid_base_for_group(vd, log2_nregs) || !is_valid_base_for_group(vs2, log2_nregs)) {
		return NOP();
	}
	RzILOpBitVector *width = CAST(RVV_VLEN, IL_FALSE, VARL(RVV_SEW));
	RzILOpBitVector *value = rz_riscv_rvv_extract_element(RVV_VS2, rvv_chunk_offset(), DUP(width));
	RzILOpEffect *update = SETL(RVV_DST, rz_riscv_rvv_deposit_element(RVV_DST, value, rvv_chunk_offset(), CAST(RVV_VLEN, IL_FALSE, VARL(RVV_SEW))));
	RzILOpEffect *body = SEQ4(
		SETL(RVV_LOCAL_LANE, SUB(VARL(RVV_I), VARL(RVV_CHUNK_BEGIN))),
		SETL(RVV_BIT_OFFSET, MUL(CAST(RVV_VLEN, IL_FALSE, VARL(RVV_LOCAL_LANE)), CAST(RVV_VLEN, IL_FALSE, VARL(RVV_SEW)))),
		update,
		SETL(RVV_I, ADD(VARL(RVV_I), UN(analysis->bits, 1))));
	RzILOpEffect *execute = SEQN(13,
		SETL(RVV_SEW, rvv_sew_xlen(analysis->bits)),
		SETL(RVV_ELEMENTS, DIV(UN(analysis->bits, RVV_VLEN), VARL(RVV_SEW))),
		SETL(RVV_EVL, MUL(UN(analysis->bits, nregs), VARL(RVV_ELEMENTS))),
		SETL(RVV_CHUNK, DIV(VARG("vstart"), VARL(RVV_ELEMENTS))),
		SETL(RVV_CHUNK_BEGIN, MUL(VARL(RVV_CHUNK), VARL(RVV_ELEMENTS))),
		SETL(RVV_CHUNK_END, ADD(VARL(RVV_CHUNK_BEGIN), VARL(RVV_ELEMENTS))),
		SETL(RVV_I, VARG("vstart")),
		SETL(RVV_VS2, rvv_select_physical_register(vs2, nregs, RVV_CHUNK, analysis->bits)),
		SETL(RVV_DST, rvv_select_physical_register(vd, nregs, RVV_CHUNK, analysis->bits)),
		REPEAT(AND(ULT(VARL(RVV_I), VARL(RVV_EVL)), ULT(VARL(RVV_I), VARL(RVV_CHUNK_END))), body),
		BRANCH(ULT(VARG("vstart"), VARL(RVV_EVL)),
			rvv_commit_physical_register(vd, nregs, RVV_CHUNK, RVV_DST, analysis->bits), NOP()),
		rvv_copy_remaining_whole_registers(vd, vs2, nregs, analysis->bits),
		SETG("vstart", UN(analysis->bits, 0)));
	/* At vstart=0 this is a vtype-independent whole-register copy.  A nonzero
	 * vstart selects one partial SEW chunk; all later physical registers copy whole. */
	return BRANCH(IS_ZERO(VARG("vstart")),
		SEQ2(rvv_copy_whole_registers(vd, vs2, nregs), SETG("vstart", UN(analysis->bits, 0))),
		execute);
}

DEFINE_RVV_LIFTER(vmv1r_v, rvv_lift_whole_move(analysis, insn, 1))
DEFINE_RVV_LIFTER(vmv2r_v, rvv_lift_whole_move(analysis, insn, 2))
DEFINE_RVV_LIFTER(vmv4r_v, rvv_lift_whole_move(analysis, insn, 4))
DEFINE_RVV_LIFTER(vmv8r_v, rvv_lift_whole_move(analysis, insn, 8))
