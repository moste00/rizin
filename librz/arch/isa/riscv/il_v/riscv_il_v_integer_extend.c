// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

#include "riscv_il_v.h"
#include "riscv_il_v_base.h"
#include "riscv_il_v_elem_ops.h"
#include "riscv_il_lanewise.h"

#include "analysis_private.h"
#include "capstone.h"

#include <rz_il/rz_il_opbuilder_begin.h>

static RzILOpEffect *rvv_lift_integer_extend(RzAnalysis *analysis, cs_insn *insn, unsigned factor, bool sign_extend) {
	cs_riscv *ri = &insn->detail->riscv;

	bool masked = rvv_has_mask_operand(ri, 2);

	int vd = rvv_vreg_index(ri->operands[0].reg);
	int vs2 = rvv_vreg_index(ri->operands[1].reg);

	int shift = factor == 2 ? 1 : factor == 4 ? 2
						  : 3;

	RvvOperandLayout layout = {
		.xlen = analysis->bits,
		.destination_base = vd,
		.source1_base = vs2,
		.source1_eew_shift = -shift,
		.source2_base = -1,
		.masked = masked,
	};
	RzILOpBool *legal = rvv_layout_legal(&layout);
	RzILOpBitVector *src_width = CAST(RVV_VLEN, IL_FALSE, VARL(RVV_SMALL_EEW));
	RzILOpBitVector *source_element = rz_riscv_rvv_extract_element(RVV_SRC1_PHYREG,
		VARL(RVV_SMALL_EEW_BIT_OFFSET), sign_extend ? DUP(src_width) : src_width);
	RzILOpBitVector *result = sign_extend
		? rz_riscv_rvv_element_sign_extend(source_element, src_width)
		: source_element;
	RzILOpEffect *update = SETL(RVV_DST_PHYREG,
		rz_riscv_rvv_deposit_element(RVV_DST_PHYREG, result, VARL(RVV_LARGE_EEW_BIT_OFFSET),
			CAST(RVV_VLEN, IL_FALSE, VARL(RVV_LARGE_EEW))));
	RvvOperandsEEWInfo eew_info = {
		.relative_size = OPERANDS_EEW_SMALL_AND_LARGE,
		.small_and_large = {
			.small_eew_operands = { RVV_OPERAND_SRC1, RVV_OPERAND_NONE },
			.large_eew_operands = { RVV_OPERAND_DST, RVV_OPERAND_NONE },
			.small_eew = rvv_eew_for_shift(analysis->bits, -shift),
			.large_eew = rvv_eew_for_shift(analysis->bits, 0),
		},
	};
	return BRANCH(legal,
		foreach_vec_element_lanewise(analysis, vd, vs2, -1, eew_info,
			RVV_LANEWISE_EFFECT_ONE_ELEMENT, masked, update),
		NOP());
}

DEFINE_RVV_LIFTER(vzext_vf2, rvv_lift_integer_extend(analysis, insn, 2, false))
DEFINE_RVV_LIFTER(vzext_vf4, rvv_lift_integer_extend(analysis, insn, 4, false))
DEFINE_RVV_LIFTER(vzext_vf8, rvv_lift_integer_extend(analysis, insn, 8, false))
DEFINE_RVV_LIFTER(vsext_vf2, rvv_lift_integer_extend(analysis, insn, 2, true))
DEFINE_RVV_LIFTER(vsext_vf4, rvv_lift_integer_extend(analysis, insn, 4, true))
DEFINE_RVV_LIFTER(vsext_vf8, rvv_lift_integer_extend(analysis, insn, 8, true))
