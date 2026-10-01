// SPDX-FileCopyrightText: 2021 GustavoLCR <gugulcr@gmail.com>
// SPDX-License-Identifier: LGPL-3.0-only

#include <rz_analysis.h>
#include <rz_core.h>
#include "minunit.h"
#include "test_config.h"

#define SWITCH_TO_ARCH_BITS(arch, bits) \
	do { \
		mu_assert_true(rz_analysis_use(analysis, arch), "select " arch); \
		mu_assert_true(rz_analysis_set_bits(analysis, bits), "set " arch " bits"); \
	} while (0)

bool test_rz_analysis_op_val() {
	RzAnalysis *analysis = rz_analysis_new(NULL);
	RzAnalysisOp op;
	SWITCH_TO_ARCH_BITS("x86", 64);
	// mov rax, [rbx+rcx+4]
	rz_analysis_op_init(&op);
	int len = rz_analysis_op(analysis, &op, 0, (const ut8 *)"\x48\x8b\x44\x0b\x04", 5, RZ_ANALYSIS_OP_MASK_VAL);
	mu_assert_eq(len, 5, "Op is of size 5");
	mu_assert_eq(op.dst->type, RZ_ANALYSIS_VAL_REG, "Destination should be reg");
	mu_assert_streq(op.dst->reg->name, "rax", "Dst reg should be rax");
	mu_assert_eq(op.src[0]->type, RZ_ANALYSIS_VAL_MEM, "Source should be mem");
	mu_assert_streq(op.src[0]->reg->name, "rbx", "Source reg base should be rbx");
	mu_assert_streq(op.src[0]->regdelta->name, "rcx", "Source reg delta should be rcx");
	mu_assert_eq(op.src[0]->delta, 4, "Source delta should be 4");
	rz_analysis_op_fini(&op);

	rz_analysis_op_init(&op);
	len = rz_analysis_op(analysis, &op, 0, (const ut8 *)"\x48\xc7\xc0\x04\x00\x00\x00", 7, RZ_ANALYSIS_OP_MASK_VAL);
	mu_assert_eq(len, 7, "Op is of size 7");
	mu_assert_eq(op.dst->type, RZ_ANALYSIS_VAL_REG, "Destination should be reg");
	mu_assert_eq(op.src[0]->type, RZ_ANALYSIS_VAL_IMM, "Source should be imm");
	mu_assert_eq(op.src[0]->imm, 4, "Source imm should be 4");
	rz_analysis_op_fini(&op);

	SWITCH_TO_ARCH_BITS("arm", 64);
	// ldr x1, [x2, x3]
	rz_analysis_op_init(&op);
	len = rz_analysis_op(analysis, &op, 0, (const ut8 *)"\x41\x68\x63\xf8", 4, RZ_ANALYSIS_OP_MASK_VAL);
	mu_assert_eq(len, 4, "Op is of size 4");
	mu_assert_eq(op.dst->type, RZ_ANALYSIS_VAL_REG, "Destination should be reg");
	mu_assert_streq(op.dst->reg->name, "x1", "Dst reg should be x1");
	mu_assert_eq(op.src[0]->type, RZ_ANALYSIS_VAL_MEM, "Source should be mem");
	mu_assert_streq(op.src[0]->reg->name, "x2", "Source reg base should be x2");
	mu_assert_streq(op.src[0]->regdelta->name, "x3", "Source reg base should be x3");
	rz_analysis_op_fini(&op);
	// mov x1, 400
	rz_analysis_op_init(&op);
	len = rz_analysis_op(analysis, &op, 0, (const ut8 *)"\x01\x32\x80\xd2", 4, RZ_ANALYSIS_OP_MASK_VAL);
	mu_assert_eq(len, 4, "Op is of size 4");
	mu_assert_eq(op.dst->type, RZ_ANALYSIS_VAL_REG, "Destination should be reg");
	mu_assert_streq(op.dst->reg->name, "x1", "Dst reg should be x1");
	mu_assert_eq(op.src[0]->type, RZ_ANALYSIS_VAL_IMM, "Source should be imm");
	mu_assert_eq(op.src[0]->imm, 400, "Source imm should be 400");
	rz_analysis_op_fini(&op);

	SWITCH_TO_ARCH_BITS("arm", 32);
	// ldr r1, [ r2, r3 ]
	rz_analysis_op_init(&op);
	len = rz_analysis_op(analysis, &op, 0, (const ut8 *)"\x03\x10\x92\xe7", 4, RZ_ANALYSIS_OP_MASK_VAL);
	mu_assert_eq(len, 4, "Op is of size 4");
	mu_assert_eq(op.dst->type, RZ_ANALYSIS_VAL_REG, "Destination should be reg");
	mu_assert_streq(op.dst->reg->name, "r1", "Dst reg should be r1");
	mu_assert_eq(op.src[0]->type, RZ_ANALYSIS_VAL_MEM, "Source should be mem");
	mu_assert_streq(op.src[0]->reg->name, "r2", "Source reg base should be r2");
	mu_assert_streq(op.src[0]->regdelta->name, "r3", "Source reg base should be r3");
	rz_analysis_op_fini(&op);

	SWITCH_TO_ARCH_BITS("arm", 16);
	// ldr r1, [ r2, r3 ]
	rz_analysis_op_init(&op);
	len = rz_analysis_op(analysis, &op, 0, (const ut8 *)"\xd1\x58", 2, RZ_ANALYSIS_OP_MASK_VAL);
	mu_assert_eq(len, 2, "Op is of size 2");
	mu_assert_eq(op.dst->type, RZ_ANALYSIS_VAL_REG, "Destination should be reg");
	mu_assert_streq(op.dst->reg->name, "r1", "Dst reg should be r1");
	mu_assert_eq(op.src[0]->type, RZ_ANALYSIS_VAL_MEM, "Source should be mem");
	mu_assert_streq(op.src[0]->reg->name, "r2", "Source reg base should be r2");
	mu_assert_streq(op.src[0]->regdelta->name, "r3", "Source reg base should be r3");
	rz_analysis_op_fini(&op);

#if TEST_HAVE_RISCV_CS
	SWITCH_TO_ARCH_BITS("riscv", 32);
	rz_analysis_set_cpu(analysis, "rv32i2p0_c2p0");
	// lw s10, 64(sp)
	rz_analysis_op_init(&op);
	len = rz_analysis_op(analysis, &op, 0, (const ut8 *)"\x06\x4d", 2, RZ_ANALYSIS_OP_MASK_VAL);
	mu_assert_eq(len, 2, "Op is of size 2");
	mu_assert_eq(op.dst->type, RZ_ANALYSIS_VAL_REG, "Destination should be reg");
	mu_assert_streq(op.dst->reg->name, "s10", "Dst reg should be s10");
	mu_assert_eq(op.src[0]->type, RZ_ANALYSIS_VAL_MEM, "Source should be mem");
	mu_assert_streq(op.src[0]->reg->name, "sp", "Source reg base should be sp");
	mu_assert_eq(op.src[0]->delta, 64, "Source delta should be 64");
	rz_analysis_op_fini(&op);
	// sw s0, 136(sp)
	rz_analysis_op_init(&op);
	len = rz_analysis_op(analysis, &op, 0, (const ut8 *)"\x22\xc5", 2, RZ_ANALYSIS_OP_MASK_VAL);
	mu_assert_eq(len, 2, "Op is of size 2");
	mu_assert_eq(op.dst->type, RZ_ANALYSIS_VAL_MEM, "Destination should be mem");
	mu_assert_streq(op.dst->reg->name, "sp", "Dst reg should be s10");
	mu_assert_eq(op.dst->delta, 136, "Source delta should be 64");
	mu_assert_eq(op.src[0]->type, RZ_ANALYSIS_VAL_REG, "Source should be reg");
	mu_assert_streq(op.src[0]->reg->name, "s0", "Source reg base should be s0");
	rz_analysis_op_fini(&op);
#endif

	rz_analysis_free(analysis);
	mu_end;
}

static bool eval_riscv_rvv_instruction_group(const ut8 instruction[4], int bits,
	ut64 vtype, ut64 vl, ut64 vstart, ut64 mask, ut64 destination,
	ut64 source, ut64 source_next, ut64 scalar, ut64 *result,
	ut64 *result_next, ut64 *final_vstart, ut64 initial_vcsr, ut64 *final_vcsr) {
	RzAnalysis *analysis = rz_analysis_new(NULL);
	if (!analysis || !rz_analysis_use(analysis, "riscv")) {
		rz_analysis_free(analysis);
		return false;
	}
	rz_analysis_set_bits(analysis, bits);
	RzAnalysisOp op;
	rz_analysis_op_init(&op);
	if (rz_analysis_op(analysis, &op, 0, instruction, 4, RZ_ANALYSIS_OP_MASK_IL) != 4 || !op.il_op) {
		rz_analysis_op_fini(&op);
		rz_analysis_free(analysis);
		return false;
	}
	RzILVM *vm = rz_il_vm_new(0, bits, false, RZ_IL_EVENT_EXC_NONE);
	if (!vm) {
		rz_analysis_op_fini(&op);
		rz_analysis_free(analysis);
		return false;
	}
	char vector_name[4];
	for (unsigned i = 0; i < 32; i++) {
		rz_snprintf(vector_name, sizeof(vector_name), "v%u", i);
		rz_il_vm_create_global_var(vm, vector_name, rz_il_sort_pure_bv(512));
		rz_il_vm_set_global_var(vm, vector_name,
			rz_il_value_new_bitv(rz_bv_new_from_ut64(512, 0)));
	}
	rz_il_vm_create_global_var(vm, "a2", rz_il_sort_pure_bv(bits));
	rz_il_vm_create_global_var(vm, "vtype", rz_il_sort_pure_bv(bits));
	rz_il_vm_create_global_var(vm, "vl", rz_il_sort_pure_bv(bits));
	rz_il_vm_create_global_var(vm, "vstart", rz_il_sort_pure_bv(bits));
	rz_il_vm_create_global_var(vm, "vcsr", rz_il_sort_pure_bv(bits));
	rz_il_vm_set_global_var(vm, "v0", rz_il_value_new_bitv(rz_bv_new_from_ut64(512, mask)));
	rz_il_vm_set_global_var(vm, "v2", rz_il_value_new_bitv(rz_bv_new_from_ut64(512, destination)));
	rz_il_vm_set_global_var(vm, "v4", rz_il_value_new_bitv(rz_bv_new_from_ut64(512, source)));
	rz_il_vm_set_global_var(vm, "v5", rz_il_value_new_bitv(rz_bv_new_from_ut64(512, source_next)));
	rz_il_vm_set_global_var(vm, "a2", rz_il_value_new_bitv(rz_bv_new_from_ut64(bits, scalar)));
	rz_il_vm_set_global_var(vm, "vtype", rz_il_value_new_bitv(rz_bv_new_from_ut64(bits, vtype)));
	rz_il_vm_set_global_var(vm, "vl", rz_il_value_new_bitv(rz_bv_new_from_ut64(bits, vl)));
	rz_il_vm_set_global_var(vm, "vstart", rz_il_value_new_bitv(rz_bv_new_from_ut64(bits, vstart)));
	rz_il_vm_set_global_var(vm, "vcsr", rz_il_value_new_bitv(rz_bv_new_from_ut64(bits, initial_vcsr)));
	bool success = rz_il_vm_step(vm, op.il_op, 4);
	RzILVal *value = rz_il_vm_get_var_value(vm, RZ_IL_VAR_KIND_GLOBAL, "v2");
	RzILVal *next = result_next
		? rz_il_vm_get_var_value(vm, RZ_IL_VAR_KIND_GLOBAL, "v3")
		: NULL;
	RzILVal *start = rz_il_vm_get_var_value(vm, RZ_IL_VAR_KIND_GLOBAL, "vstart");
	RzILVal *vcsr = final_vcsr
		? rz_il_vm_get_var_value(vm, RZ_IL_VAR_KIND_GLOBAL, "vcsr")
		: NULL;
	if (success && value && start && (!result_next || next) && (!final_vcsr || vcsr)) {
		*result = rz_bv_to_ut64(value->data.bv);
		if (result_next) {
			*result_next = rz_bv_to_ut64(next->data.bv);
		}
		*final_vstart = rz_bv_to_ut64(start->data.bv);
		if (final_vcsr) {
			*final_vcsr = rz_bv_to_ut64(vcsr->data.bv);
		}
	} else {
		success = false;
	}
	rz_il_vm_free(vm);
	rz_analysis_op_fini(&op);
	rz_analysis_free(analysis);
	return success;
}

static bool eval_riscv_rvv_instruction(const ut8 instruction[4], int bits,
	ut64 vtype, ut64 vl, ut64 vstart, ut64 mask, ut64 destination,
	ut64 source, ut64 scalar, ut64 *result, ut64 *final_vstart) {
	return eval_riscv_rvv_instruction_group(instruction, bits, vtype, vl,
		vstart, mask, destination, source, 0, scalar, result, NULL, final_vstart, 0, NULL);
}

static bool eval_riscv_rvv_instruction_with_vcsr(const ut8 instruction[4], int bits,
	ut64 vtype, ut64 vl, ut64 vstart, ut64 mask, ut64 destination,
	ut64 source, ut64 scalar, ut64 initial_vcsr, ut64 *result,
	ut64 *final_vstart, ut64 *final_vcsr) {
	return eval_riscv_rvv_instruction_group(instruction, bits, vtype, vl,
		vstart, mask, destination, source, 0, scalar, result, NULL, final_vstart,
		initial_vcsr, final_vcsr);
}

bool test_riscv_rvv_config_semantics() {
	static const ut8 vsetivli_e64_m1_tama[] = { 0xd7, 0xf2, 0x83, 0xcd };
	static const int widths[] = { 32, 64 };

	for (size_t i = 0; i < RZ_ARRAY_SIZE(widths); i++) {
		int bits = widths[i];
		RzAnalysis *analysis = rz_analysis_new(NULL);
		mu_assert_notnull(analysis, "create analysis");
		mu_assert_true(rz_analysis_use(analysis, "riscv"), "select RISC-V analysis plugin");
		rz_analysis_set_bits(analysis, bits);

		RzAnalysisOp op;
		rz_analysis_op_init(&op);
		mu_assert_eq(rz_analysis_op(analysis, &op, 0, vsetivli_e64_m1_tama,
			4, RZ_ANALYSIS_OP_MASK_IL), 4, "vsetivli instruction size");
		mu_assert_notnull(op.il_op, "vsetivli has RzIL");

		RzILVM *vm = rz_il_vm_new(0, bits, false, RZ_IL_EVENT_EXC_NONE);
		mu_assert_notnull(vm, "create RzIL VM");
		rz_il_vm_create_global_var(vm, "t0", rz_il_sort_pure_bv(bits));
		rz_il_vm_create_global_var(vm, "vl", rz_il_sort_pure_bv(bits));
		rz_il_vm_create_global_var(vm, "vtype", rz_il_sort_pure_bv(bits));
		rz_il_vm_create_global_var(vm, "vstart", rz_il_sort_pure_bv(bits));
		rz_il_vm_set_global_var(vm, "t0", rz_il_value_new_bitv(rz_bv_new_from_ut64(bits, 0)));
		rz_il_vm_set_global_var(vm, "vl", rz_il_value_new_bitv(rz_bv_new_from_ut64(bits, 0)));
		rz_il_vm_set_global_var(vm, "vtype", rz_il_value_new_bitv(rz_bv_new_from_ut64(bits, 0)));
		rz_il_vm_set_global_var(vm, "vstart", rz_il_value_new_bitv(rz_bv_new_from_ut64(bits, 3)));
		mu_assert_true(rz_il_vm_step(vm, op.il_op, 4), "execute vsetivli");

		RzILVal *t0 = rz_il_vm_get_var_value(vm, RZ_IL_VAR_KIND_GLOBAL, "t0");
		RzILVal *vl = rz_il_vm_get_var_value(vm, RZ_IL_VAR_KIND_GLOBAL, "vl");
		RzILVal *vtype = rz_il_vm_get_var_value(vm, RZ_IL_VAR_KIND_GLOBAL, "vtype");
		RzILVal *vstart = rz_il_vm_get_var_value(vm, RZ_IL_VAR_KIND_GLOBAL, "vstart");
		mu_assert_notnull(t0, "read t0");
		mu_assert_notnull(vl, "read vl");
		mu_assert_notnull(vtype, "read vtype");
		mu_assert_notnull(vstart, "read vstart");
		mu_assert_eq(rz_bv_to_ut64(t0->data.bv), 7, "vsetivli returns AVL when it is below VLMAX");
		mu_assert_eq(rz_bv_to_ut64(vl->data.bv), 7, "vsetivli sets vl from the correct VLMAX");
		mu_assert_eq(rz_bv_to_ut64(vtype->data.bv), 0xd8, "vsetivli preserves vta and vma in vtype");
		mu_assert_eq(rz_bv_to_ut64(vstart->data.bv), 0, "vsetivli resets vstart");

		rz_il_vm_free(vm);
		rz_analysis_op_fini(&op);
		rz_analysis_free(analysis);
	}
	mu_end;
}

bool test_riscv_rvv_scalar_semantics() {
	ut64 result = 0;
	ut64 result_next = 0;
	ut64 vstart = 0;
	static const ut8 vadd_vx_a2[] = { 0x57, 0x41, 0x46, 0x02 };
	static const ut8 vadd_vi_neg16[] = { 0x57, 0x31, 0x48, 0x02 };
	static const ut8 vadd_vi_neg1[] = { 0x57, 0xb1, 0x4f, 0x02 };
	static const ut8 vadd_vi_zero[] = { 0x57, 0x31, 0x40, 0x02 };
	static const ut8 vadd_vi_15[] = { 0x57, 0xb1, 0x47, 0x02 };
	static const ut8 vsll_vi_0[] = { 0x57, 0x31, 0x40, 0x96 };
	static const ut8 vsll_vi_7[] = { 0x57, 0xb1, 0x43, 0x96 };
	static const ut8 vsll_vi_8[] = { 0x57, 0x31, 0x44, 0x96 };
	static const ut8 vsll_vi_9[] = { 0x57, 0xb1, 0x44, 0x96 };
	static const ut8 vadd_vx_zero[] = { 0x57, 0x41, 0x40, 0x02 };
	static const ut8 vminu_vx_a2[] = { 0x57, 0x41, 0x46, 0x12 };
	static const ut8 vmin_vx_a2[] = { 0x57, 0x41, 0x46, 0x16 };
	static const ut8 vrsub_vx_a2[] = { 0x57, 0x41, 0x46, 0x0e };
	static const ut8 vmadd_vx_a2[] = { 0x57, 0x61, 0x46, 0xa6 };
	static const ut8 vwaddu_vx_a2[] = { 0x57, 0x61, 0x46, 0xc2 };
	static const ut8 vwmaccsu_vx_a2[] = { 0x57, 0x61, 0x46, 0xfe };
	static const ut8 vwmaccus_vx_a2[] = { 0x57, 0x61, 0x46, 0xfa };
	static const ut8 vnsrl_wi_1[] = { 0x57, 0xb1, 0x40, 0xb2 };
	static const ut8 vadd_vx_a2_masked[] = { 0x57, 0x41, 0x46, 0x00 };
	static const ut8 vmv_v_x_a2[] = { 0x57, 0x41, 0x06, 0x5e };
	static const ut8 vmv_v_i_neg16[] = { 0x57, 0x31, 0x08, 0x5e };

	/* RV32 scalar -2 must sign-extend into an e64 element. */
	mu_assert_true(eval_riscv_rvv_instruction(vadd_vx_a2, 32, 3 << 3, 1, 0,
			       0, 0, 5, UINT32_MAX - 1, &result, &vstart),
		"evaluate RV32 e64 vadd.vx");
	mu_assert_eq(result, 3, "RV32 x operand sign extension to e64");
	mu_assert_eq(vstart, 0, "successful scalar operation clears vstart");

	/* RV64 scalar bits above e8 must not participate in the operation. */
	mu_assert_true(eval_riscv_rvv_instruction(vadd_vx_a2, 64, 0, 4, 0,
			       0, 0, 0x04030201, 0x1ff, &result, &vstart),
		"evaluate RV64 e8 vadd.vx");
	mu_assert_eq(result, 0x03020100, "RV64 x operand truncation to e8");

	mu_assert_true(eval_riscv_rvv_instruction(vadd_vx_a2, 64, 1 << 3, 1, 0,
			       0, 0, 2, 0x10001, &result, &vstart),
		"evaluate RV64 e16 vadd.vx");
	mu_assert_eq(result, 3, "RV64 x operand truncation to e16");
	mu_assert_true(eval_riscv_rvv_instruction(vadd_vx_a2, 64, 2 << 3, 1, 0,
			       0, 0, 2, 0x100000001, &result, &vstart),
		"evaluate RV64 e32 vadd.vx");
	mu_assert_eq(result, 3, "RV64 x operand truncation to e32");

	static const struct {
		const ut8 *instruction;
		ut64 expected;
	} signed_immediates[] = {
		{ vadd_vi_neg16, 0xf1 },
		{ vadd_vi_neg1, 0 },
		{ vadd_vi_zero, 1 },
		{ vadd_vi_15, 0x10 },
	};
	for (size_t i = 0; i < RZ_ARRAY_SIZE(signed_immediates); i++) {
		mu_assert_true(eval_riscv_rvv_instruction(signed_immediates[i].instruction,
				       64, 0, 1, 0, 0, 0, 1, 0, &result, &vstart),
			"evaluate signed simm5 boundary");
		mu_assert_eq(result, signed_immediates[i].expected, "signed simm5 boundary result");
	}

	static const struct {
		const ut8 *instruction;
		ut64 expected;
	} shift_immediates[] = {
		{ vsll_vi_0, 1 },
		{ vsll_vi_7, 0x80 },
		{ vsll_vi_8, 1 },
		{ vsll_vi_9, 2 },
	};
	for (size_t i = 0; i < RZ_ARRAY_SIZE(shift_immediates); i++) {
		mu_assert_true(eval_riscv_rvv_instruction(shift_immediates[i].instruction,
				       64, 0, 1, 0, 0, 0, 1, 0, &result, &vstart),
			"evaluate unsigned shift immediate");
		mu_assert_eq(result, shift_immediates[i].expected, "shift count is masked by SEW");
	}

	mu_assert_true(eval_riscv_rvv_instruction(vadd_vx_zero, 64, 0, 1, 0,
			       0, 0, 0x42, UT64_MAX, &result, &vstart),
		"evaluate x0 scalar source");
	mu_assert_eq(result, 0x42, "x0 supplies zero");

	mu_assert_true(eval_riscv_rvv_instruction(vminu_vx_a2, 64, 0, 1, 0,
			       0, 0, 0xff, 0x100, &result, &vstart),
		"evaluate unsigned operation with truncated scalar");
	mu_assert_eq(result, 0, "unsigned comparison cannot see bits above EEW");

	mu_assert_true(eval_riscv_rvv_instruction(vmin_vx_a2, 32, 3 << 3, 1, 0,
			       0, 0, 1, UINT32_MAX - 1, &result, &vstart),
		"evaluate signed RV32 e64 operation");
	mu_assert_eq(result, UT64_MAX - 1, "signed comparison sees sign-extended x operand");

	mu_assert_true(eval_riscv_rvv_instruction(vrsub_vx_a2, 64, 0, 1, 0,
			       0, 0, 3, 10, &result, &vstart),
		"evaluate reverse subtraction");
	mu_assert_eq(result, 7, "vrsub operand ordering");

	/* vmadd.vx vd, rs1, vs2 computes (rs1 * old-vd) + vs2. */
	mu_assert_true(eval_riscv_rvv_instruction(vmadd_vx_a2, 64, 0, 1, 0,
			       0, 4, 3, 2, &result, &vstart),
		"evaluate MAC scalar operand ordering");
	mu_assert_eq(result, 11, "vmadd scalar/vector/destination ordering");

	mu_assert_true(eval_riscv_rvv_instruction(vwaddu_vx_a2, 64, 0, 1, 0,
			       0, 0, 0xff, 1, &result, &vstart),
		"evaluate widening vector-scalar add");
	mu_assert_eq(result, 0x100, "widening scalar result");

	mu_assert_true(eval_riscv_rvv_instruction(vwmaccsu_vx_a2, 64, 0, 1, 0,
			       0, 10, 3, 0xfe, &result, &vstart),
		"evaluate signed-scalar widening MAC");
	mu_assert_eq(result, 4, "vwmaccsu scalar/vector signedness and ordering");
	mu_assert_true(eval_riscv_rvv_instruction(vwmaccus_vx_a2, 64, 0, 1, 0,
			       0, 10, 0xfd, 4, &result, &vstart),
		"evaluate unsigned-scalar widening MAC");
	mu_assert_eq(result, 0xfffe, "vwmaccus scalar/vector signedness and ordering");

	mu_assert_true(eval_riscv_rvv_instruction(vnsrl_wi_1, 64, 0, 1, 0,
			       0, 0, 0x100, 0, &result, &vstart),
		"evaluate narrowing immediate shift");
	mu_assert_eq(result, 0x80, "narrowing immediate uses the wide vector source");

	/* Start at lane 1 and update only mask-enabled lane 2. */
	mu_assert_true(eval_riscv_rvv_instruction(vadd_vx_a2_masked, 64, 0, 4, 1,
			       1 << 2, 0x44332211, 0x04030201, 1, &result, &vstart),
		"evaluate masked vstart");
	mu_assert_eq(result, 0x44042211, "masking and nonzero vstart");
	mu_assert_eq(vstart, 0, "masked scalar operation clears vstart");

	/* LMUL=2 crosses from source v4 to v5 and destination v2 to v3 at lane 64. */
	mu_assert_true(eval_riscv_rvv_instruction_group(vadd_vx_a2, 64, 1, 65, 64,
			       0, 0, 0, 5, 1, &result, &result_next, &vstart, 0, NULL),
		"evaluate LMUL register transition");
	mu_assert_eq(result_next, 6, "scalar remains invariant across physical registers");
	mu_assert_eq(vstart, 0, "LMUL transition clears vstart");

	/* vmv.v.x broadcasts the normalized scalar to each active element. */
	mu_assert_true(eval_riscv_rvv_instruction(vmv_v_x_a2, 64, 0, 4, 1,
			       0, 0x8877665544332211, 0, 0x1ff, &result, &vstart),
		"evaluate vmv.v.x broadcast");
	mu_assert_eq(result, 0x88776655ffffff11, "vmv.v.x truncation, broadcast, and vstart");
	mu_assert_eq(vstart, 0, "vmv.v.x clears vstart");

	/* A negative simm5 is sign-extended independently into every element. */
	mu_assert_true(eval_riscv_rvv_instruction(vmv_v_i_neg16, 64, 0, 4, 0,
			       0, 0x8877665544332211, 0, 0, &result, &vstart),
		"evaluate vmv.v.i broadcast");
	mu_assert_eq(result, 0x88776655f0f0f0f0, "vmv.v.i signed broadcast");
	mu_assert_eq(vstart, 0, "vmv.v.i clears vstart");

	mu_assert_true(eval_riscv_rvv_instruction(vadd_vx_a2, 64, 0, 0, 3,
			       0, 0x8877665544332211, 0, 1, &result, &vstart),
		"evaluate vl=0");
	mu_assert_eq(result, 0x8877665544332211, "vl=0 leaves destination unchanged");
	mu_assert_eq(vstart, 0, "vl=0 clears vstart");
	mu_end;
}

bool test_riscv_rvv_saturating_semantics() {
	ut64 result = 0;
	ut64 vstart = 0;
	ut64 vcsr = 0;
	static const ut8 vsaddu_vv[] = { 0x57, 0x01, 0x42, 0x82 };
	static const ut8 vsadd_vv[] = { 0x57, 0x01, 0x42, 0x86 };
	static const ut8 vssubu_vx[] = { 0x57, 0x41, 0x46, 0x8a };
	static const ut8 vssub_vx[] = { 0x57, 0x41, 0x46, 0x8e };
	static const ut8 vsmul_vx[] = { 0x57, 0x41, 0x46, 0x9e };
	static const ut8 vsaddu_vi[] = { 0x57, 0xb1, 0x47, 0x82 };
	static const ut8 vsadd_vi[] = { 0x57, 0xb1, 0x47, 0x86 };
	static const ut8 vsaddu_vx_masked[] = { 0x57, 0x41, 0x46, 0x80 };

	mu_assert_true(eval_riscv_rvv_instruction_with_vcsr(vsaddu_vv, 64, 0, 4, 0,
			       0, 0, 0x01807fff, 0, 0, &result, &vstart, &vcsr),
		"evaluate vsaddu.vv");
	mu_assert_eq(result, 0x02fffeff, "unsigned saturating addition result");
	mu_assert_eq(vcsr, 1, "vsaddu sets vxsat");

	mu_assert_true(eval_riscv_rvv_instruction_with_vcsr(vsadd_vv, 64, 0, 4, 0,
			       0, 0, 0x01807fff, 0, 0, &result, &vstart, &vcsr),
		"evaluate vsadd.vv");
	mu_assert_eq(result, 0x02807ffe, "signed saturating addition result");
	mu_assert_eq(vcsr, 1, "vsadd sets vxsat");

	mu_assert_true(eval_riscv_rvv_instruction_with_vcsr(vssubu_vx, 64, 0, 4, 0,
			       0, 0, 0x1000ff80, 1, 0, &result, &vstart, &vcsr),
		"evaluate vssubu.vx");
	mu_assert_eq(result, 0x0f00fe7f, "unsigned saturating subtraction result");
	mu_assert_eq(vcsr, 1, "vssubu sets vxsat");

	mu_assert_true(eval_riscv_rvv_instruction_with_vcsr(vssub_vx, 64, 0, 4, 0,
			       0, 0, 0x807f00ff, 1, 0, &result, &vstart, &vcsr),
		"evaluate vssub.vx");
	mu_assert_eq(result, 0x807efffe, "signed saturating subtraction result");
	mu_assert_eq(vcsr, 1, "vssub sets vxsat");

	mu_assert_true(eval_riscv_rvv_instruction_with_vcsr(vsmul_vx, 64, 0, 4, 0,
			       0, 0, 0x7fc04080, 0x80, 2, &result, &vstart, &vcsr),
		"evaluate vsmul.vx");
	mu_assert_eq(result, 0x8140c07f, "signed fractional saturating multiplication result");
	mu_assert_eq(vcsr, 3, "vsmul preserves vxrm and sets vxsat");

	mu_assert_true(eval_riscv_rvv_instruction_with_vcsr(vsaddu_vi, 64, 0, 2, 0,
			       0, 0, 0xfaf0, 0, 0, &result, &vstart, &vcsr),
		"evaluate vsaddu.vi");
	mu_assert_eq(result, 0xffff, "unsigned immediate saturation result");
	mu_assert_eq(vcsr, 1, "vsaddu.vi sets vxsat");

	mu_assert_true(eval_riscv_rvv_instruction_with_vcsr(vsadd_vi, 64, 0, 2, 0,
			       0, 0, 0x7870, 0, 0, &result, &vstart, &vcsr),
		"evaluate vsadd.vi");
	mu_assert_eq(result, 0x7f7f, "signed immediate saturation result");
	mu_assert_eq(vcsr, 1, "vsadd.vi sets vxsat");

	/* A masked-off overflowing lane must neither write vd nor set vxsat. */
	mu_assert_true(eval_riscv_rvv_instruction_with_vcsr(vsaddu_vx_masked, 64, 0, 1, 0,
			       0, 0x55, 0xff, 1, 4, &result, &vstart, &vcsr),
		"evaluate masked-off saturation");
	mu_assert_eq(result, 0x55, "masked-off saturating lane preserves destination");
	mu_assert_eq(vcsr, 4, "masked-off saturation preserves vcsr");
	mu_assert_eq(vstart, 0, "saturating operations clear vstart");
	mu_end;
}

bool test_riscv_rvv_il_presence() {
	static const ut8 instructions[][4] = {
		{ 0x57, 0x01, 0x43, 0x02 }, // vadd.vv v2, v4, v6
		{ 0x57, 0x01, 0x43, 0x00 }, // vadd.vv v2, v4, v6, v0.t
		{ 0x57, 0x21, 0x62, 0xb6 }, // vmacc.vv v2, v4, v6
		{ 0x57, 0x21, 0x62, 0xbe }, // vnmsac.vv v2, v4, v6
		{ 0x57, 0x21, 0x62, 0xa6 }, // vmadd.vv v2, v4, v6
		{ 0x57, 0x21, 0x62, 0xae }, // vnmsub.vv v2, v4, v6
		{ 0x57, 0xa2, 0x21, 0x22 }, // vaaddu.vv v4, v2, v3
		{ 0x57, 0xa2, 0x21, 0x26 }, // vaadd.vv v4, v2, v3
		{ 0x57, 0xa2, 0x21, 0x2a }, // vasubu.vv v4, v2, v3
		{ 0x57, 0xa2, 0x21, 0x2e }, // vasub.vv v4, v2, v3
		{ 0x57, 0x82, 0x21, 0xaa }, // vssrl.vv v4, v2, v3
		{ 0x57, 0x82, 0x21, 0xae }, // vssra.vv v4, v2, v3
		{ 0x57, 0xb1, 0x40, 0x9e }, // vmv2r.v v2, v4
		{ 0x57, 0xa1, 0x43, 0x4a }, // vsext.vf2 v2, v4
		{ 0x57, 0x21, 0x43, 0xc2 }, // vwaddu.vv v2, v4, v6
		{ 0x57, 0x21, 0x43, 0xc6 }, // vwadd.vv v2, v4, v6
		{ 0x57, 0x21, 0x43, 0xca }, // vwsubu.vv v2, v4, v6
		{ 0x57, 0x21, 0x43, 0xce }, // vwsub.vv v2, v4, v6
		{ 0x57, 0x21, 0x43, 0xd2 }, // vwaddu.wv v2, v4, v6
		{ 0x57, 0x21, 0x43, 0xd6 }, // vwadd.wv v2, v4, v6
		{ 0x57, 0x21, 0x43, 0xda }, // vwsubu.wv v2, v4, v6
		{ 0x57, 0x21, 0x43, 0xde }, // vwsub.wv v2, v4, v6
		{ 0x57, 0x21, 0x43, 0xe2 }, // vwmulu.vv v2, v4, v6
		{ 0x57, 0x21, 0x43, 0xee }, // vwmul.vv v2, v4, v6
		{ 0x57, 0x21, 0x43, 0xea }, // vwmulsu.vv v2, v4, v6
		{ 0x57, 0x21, 0x62, 0xf2 }, // vwmaccu.vv v2, v4, v6
		{ 0x57, 0x21, 0x62, 0xf6 }, // vwmacc.vv v2, v4, v6
		{ 0x57, 0x21, 0x62, 0xfe }, // vwmaccsu.vv v2, v4, v6
		{ 0x57, 0x01, 0x43, 0xb2 }, // vnsrl.wv v2, v4, v6
		{ 0x57, 0x01, 0x43, 0xb6 }, // vnsra.wv v2, v4, v6
		{ 0x57, 0x41, 0x46, 0x02 }, // vadd.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0x0a }, // vsub.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0x0e }, // vrsub.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0x26 }, // vand.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0x2a }, // vor.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0x2e }, // vxor.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0x96 }, // vsll.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0xa2 }, // vsrl.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0xa6 }, // vsra.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0x12 }, // vminu.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0x16 }, // vmin.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0x1a }, // vmaxu.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0x1e }, // vmax.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0x96 }, // vmul.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0x9e }, // vmulh.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0x92 }, // vmulhu.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0x9a }, // vmulhsu.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0x82 }, // vdivu.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0x86 }, // vdiv.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0x8a }, // vremu.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0x8e }, // vrem.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0x22 }, // vaaddu.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0x26 }, // vaadd.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0x2a }, // vasubu.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0x2e }, // vasub.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0xaa }, // vssrl.vx v2, v4, a2
		{ 0x57, 0x41, 0x46, 0xae }, // vssra.vx v2, v4, a2
		{ 0x57, 0x31, 0x48, 0x02 }, // vadd.vi v2, v4, -16
		{ 0x57, 0x31, 0x48, 0x0e }, // vrsub.vi v2, v4, -16
		{ 0x57, 0x31, 0x48, 0x26 }, // vand.vi v2, v4, -16
		{ 0x57, 0x31, 0x48, 0x2a }, // vor.vi v2, v4, -16
		{ 0x57, 0x31, 0x48, 0x2e }, // vxor.vi v2, v4, -16
		{ 0x57, 0xb1, 0x47, 0x96 }, // vsll.vi v2, v4, 15
		{ 0x57, 0xb1, 0x47, 0xa2 }, // vsrl.vi v2, v4, 15
		{ 0x57, 0xb1, 0x47, 0xa6 }, // vsra.vi v2, v4, 15
		{ 0x57, 0xb1, 0x47, 0xaa }, // vssrl.vi v2, v4, 15
		{ 0x57, 0xb1, 0x47, 0xae }, // vssra.vi v2, v4, 15
		{ 0x57, 0x01, 0x42, 0x82 }, // vsaddu.vv v2, v4, v4
		{ 0x57, 0x41, 0x46, 0x82 }, // vsaddu.vx v2, v4, a2
		{ 0x57, 0xb1, 0x47, 0x82 }, // vsaddu.vi v2, v4, 15
		{ 0x57, 0x01, 0x42, 0x86 }, // vsadd.vv v2, v4, v4
		{ 0x57, 0x41, 0x46, 0x86 }, // vsadd.vx v2, v4, a2
		{ 0x57, 0xb1, 0x47, 0x86 }, // vsadd.vi v2, v4, 15
		{ 0x57, 0x01, 0x42, 0x8a }, // vssubu.vv v2, v4, v4
		{ 0x57, 0x41, 0x46, 0x8a }, // vssubu.vx v2, v4, a2
		{ 0x57, 0x01, 0x42, 0x8e }, // vssub.vv v2, v4, v4
		{ 0x57, 0x41, 0x46, 0x8e }, // vssub.vx v2, v4, a2
		{ 0x57, 0x01, 0x42, 0x9e }, // vsmul.vv v2, v4, v4
		{ 0x57, 0x41, 0x46, 0x9e }, // vsmul.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0xb6 }, // vmacc.vx v2, a2, v4
		{ 0x57, 0x61, 0x46, 0xbe }, // vnmsac.vx v2, a2, v4
		{ 0x57, 0x61, 0x46, 0xa6 }, // vmadd.vx v2, a2, v4
		{ 0x57, 0x61, 0x46, 0xae }, // vnmsub.vx v2, a2, v4
		{ 0x57, 0x61, 0x46, 0xc2 }, // vwaddu.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0xd2 }, // vwaddu.wx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0xc6 }, // vwadd.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0xd6 }, // vwadd.wx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0xca }, // vwsubu.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0xda }, // vwsubu.wx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0xce }, // vwsub.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0xde }, // vwsub.wx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0xe2 }, // vwmulu.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0xee }, // vwmul.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0xea }, // vwmulsu.vx v2, v4, a2
		{ 0x57, 0x61, 0x46, 0xf2 }, // vwmaccu.vx v2, a2, v4
		{ 0x57, 0x61, 0x46, 0xf6 }, // vwmacc.vx v2, a2, v4
		{ 0x57, 0x61, 0x46, 0xfe }, // vwmaccsu.vx v2, a2, v4
		{ 0x57, 0x61, 0x46, 0xfa }, // vwmaccus.vx v2, a2, v4
		{ 0x57, 0x41, 0x46, 0xb2 }, // vnsrl.wx v2, v4, a2
		{ 0x57, 0xb1, 0x47, 0xb2 }, // vnsrl.wi v2, v4, 15
		{ 0x57, 0x41, 0x46, 0xb6 }, // vnsra.wx v2, v4, a2
		{ 0x57, 0xb1, 0x47, 0xb6 }, // vnsra.wi v2, v4, 15
		{ 0x57, 0x41, 0x06, 0x5e }, // vmv.v.x v2, a2
		{ 0x57, 0x31, 0x08, 0x5e }, // vmv.v.i v2, -16
		{ 0x57, 0xf5, 0x05, 0x0d }, // vsetvli a0, a1, e32, m1, ta, ma
	};
	RzAnalysis *analysis = rz_analysis_new(NULL);
	mu_assert_true(rz_analysis_use(analysis, "riscv"), "select RISC-V analysis plugin");
	static const int widths[] = { 32, 64 };
	for (size_t width = 0; width < RZ_ARRAY_SIZE(widths); width++) {
		rz_analysis_set_bits(analysis, widths[width]);
		for (size_t i = 0; i < RZ_ARRAY_SIZE(instructions); i++) {
			RzAnalysisOp op;
			rz_analysis_op_init(&op);
			int len = rz_analysis_op(analysis, &op, 0, instructions[i], sizeof(instructions[i]), RZ_ANALYSIS_OP_MASK_IL);
			mu_assert_eq(len, 4, "RVV instruction size");
			mu_assert_notnull(op.il_op, "representative RVV instruction has RzIL");
			rz_analysis_op_fini(&op);
		}
	}
	rz_analysis_free(analysis);
	mu_end;
}

bool test_rz_core_analysis_bytes() {
	RzCore *core = rz_core_new();
	rz_core_arch_configure(core, "x86", 64, NULL, NULL, NULL);

	ut8 buf[128];
	int len = rz_hex_str2bin("554889e5897dfc", buf);
	RzIterator iter = (RzIterator){ 0 };
	mu_assert_true(rz_core_analysis_bytes(core, core->offset, buf, len, 0, &iter), "rz_core_analysis_bytes failed");

	RzCoreDecodedBytes *ab = rz_iterator_next(&iter);
	mu_assert_streq(ab->opcode, "push rbp", "rz_core_analysis_bytes opcode");

	ab = rz_iterator_next(&iter);
	mu_assert_streq(ab->opcode, "mov rbp, rsp", "rz_core_analysis_bytes opcode");
	mu_assert_streq(ab->pseudo, "rbp = rsp", "rz_core_analysis_bytes pseudo");

	ab = rz_iterator_next(&iter);
	mu_assert_streq(ab->opcode, "mov dword [rbp-0x04], edi", "rz_core_analysis_bytes opcode");
	mu_assert_streq(ab->pseudo, "dword [rbp-0x04] = edi", "rz_core_analysis_bytes pseudo");

	rz_iterator_fini(&iter);
	rz_core_free(core);
	mu_end;
}

bool test_rz_core_analysis_bytes_respect_buffer_len() {
	RzCore *core = rz_core_new();
	rz_core_arch_configure(core, "x86", 64, NULL, NULL, NULL);

	// 7 bytes = 3 ops: push rbp; mov rbp, rsp; mov dword [rbp-0x04], edi
	ut8 buf[128];
	int len = rz_hex_str2bin("554889e5897dfc", buf);

	// max_ops larger than the number of ops fitting in the buffer must not
	// make the iterator decode past the end of the provided buffer.
	RzIterator iter = (RzIterator){ 0 };
	mu_assert_true(rz_core_analysis_bytes(core, core->offset, buf, len, 100, &iter), "rz_core_analysis_bytes failed");
	int count = 0;
	RzCoreDecodedBytes *ab;
	while ((ab = rz_iterator_next(&iter))) {
		count++;
		mu_assert_true(ab->an_op.addr >= core->offset && ab->an_op.addr < (ut64)core->offset + len, "op addr must be inside the provided buffer");
	}
	mu_assert_eq(count, 3, "the iterator must stop at the end of the buffer even when max_ops is not reached");
	rz_iterator_fini(&iter);

	// max_ops smaller than the ops fitting in the buffer still wins
	RzIterator iter2 = (RzIterator){ 0 };
	mu_assert_true(rz_core_analysis_bytes(core, core->offset, buf, len, 2, &iter2), "rz_core_analysis_bytes failed");
	count = 0;
	while ((ab = rz_iterator_next(&iter2))) {
		count++;
	}
	mu_assert_eq(count, 2, "max_ops must still be honored");
	rz_iterator_fini(&iter2);

	rz_core_free(core);
	mu_end;
}

bool test_rz_core_analysis_bytes_short_tail() {
	// ARM64 decodes a 4-byte op from the short tail, MIPS rejects it as invalid
	static const struct {
		const char *arch;
		int bits;
	} archs[] = { { "arm", 64 }, { "mips", 32 } };
	// only the first byte belongs to the range, the rest must never leak into the op
	const ut8 buf[] = { 0x00, 0xaa, 0xbb, 0xcc };

	for (size_t i = 0; i < RZ_ARRAY_SIZE(archs); i++) {
		RzCore *core = rz_core_new();
		rz_core_arch_configure(core, archs[i].arch, archs[i].bits, NULL, NULL, NULL);
		RzIterator iter = (RzIterator){ 0 };
		mu_assert_true(rz_core_analysis_bytes(core, 0, buf, 1, 1, &iter), "rz_core_analysis_bytes failed");
		RzCoreDecodedBytes *ab = rz_iterator_next(&iter);
		mu_assert_notnull(ab, "a 1-byte range must still yield an op");
		mu_assert_streq(ab->opcode, "invalid", "a truncated op is invalid");
		mu_assert_streq(ab->bytes, "00", "the op bytes must not go past the range");
		mu_assert_null(rz_iterator_next(&iter), "max_ops must be honored");
		rz_iterator_fini(&iter);
		rz_core_free(core);
	}
	mu_end;
}

bool test_rz_core_analysis_bytes_from_io() {
	RzCore *core = rz_core_new();
	rz_io_open_at(core->io, "malloc://0x1000", RZ_PERM_RWX, 0644, 0, NULL);
	rz_core_arch_configure(core, "x86", 64, NULL, NULL, NULL);
	// more ops than one io window holds, so the iterator has to refill it
	ut8 nops[0x600];
	memset(nops, 0x90, sizeof(nops));
	mu_assert_true(rz_io_write_at(core->io, 0, nops, sizeof(nops)), "write the ops");

	RzIterator iter = (RzIterator){ 0 };
	mu_assert_true(rz_core_analysis_bytes(core, 0, NULL, 0, sizeof(nops), &iter), "rz_core_analysis_bytes from io");
	ut64 count = 0;
	RzCoreDecodedBytes *ab;
	while ((ab = rz_iterator_next(&iter))) {
		mu_assert_eq(ab->an_op.addr, count, "op address");
		mu_assert_streq(ab->opcode, "nop", "op read from io");
		count++;
	}
	mu_assert_eq(count, sizeof(nops), "max_ops is the only limit");
	rz_iterator_fini(&iter);

	mu_assert_true(rz_core_analysis_bytes(core, 0, NULL, 3, 0, &iter), "rz_core_analysis_bytes from io, byte limit");
	count = 0;
	while (rz_iterator_next(&iter)) {
		count++;
	}
	mu_assert_eq(count, 3, "n_bytes is the only limit");
	rz_iterator_fini(&iter);

	mu_assert_false(rz_core_analysis_bytes(core, 0, NULL, 0, 0, &iter), "no limit at all");
	rz_core_free(core);
	mu_end;
}

bool test_rz_core_print_disasm() {
	RzCore *core = rz_core_new();
	rz_io_open_at(core->io, "malloc://0x100", RZ_PERM_RX, 0644, 0, NULL); // needed to get arrow info (is_valid_offset checks)
	rz_core_arch_configure(core, "x86", 64, NULL, NULL, NULL);

	rz_config_set_b(core->config, "asm.lines", false); // arrow info in struct, but not in textual disasm
	ut8 buf[128];
	int len = rz_hex_str2bin("554889e5897dfcebf8", buf);
	RzPVector *vec = rz_pvector_new((RzPVectorFree)rz_analysis_disasm_text_free);
	RzCoreDisasmOptions options = {
		.vec = vec,
		.cbytes = 1,
	};
	mu_assert_notnull(vec, "rz_core_print_disasm vec not null");
	rz_core_print_disasm(core, 0, buf, len, len, NULL, &options);

	mu_assert_eq(rz_pvector_len(vec), 4, "rz_core_print_disasm len");
	RzAnalysisDisasmText *t = rz_pvector_at(vec, 0);
	mu_assert_eq(t->offset, 0, "rz_core_print_disasm offset");
	mu_assert_eq(t->arrow, UT64_MAX, "rz_core_print_disasm arrow");
	mu_assert_streq_free(rz_str_trim_dup(t->text),
		"\x1b[32m\x1b[7m0x00000000\x1b[0m      \x1b[35mpush\x1b[0m\x1b[37m  \x1b[0m\x1b[36mrbp\x1b[0m\x1b[0m\x1b[0m",
		"rz_core_print_disasm text");

	t = rz_pvector_at(vec, 1);
	mu_assert_eq(t->offset, 1, "rz_core_print_disasm offset");
	mu_assert_eq(t->arrow, UT64_MAX, "rz_core_print_disasm arrow");
	mu_assert_streq_free(rz_str_trim_dup(t->text),
		"\x1b[32m0x00000001\x1b[0m      \x1b[37mmov\x1b[0m\x1b[37m   \x1b[0m\x1b[36mrbp\x1b[0m\x1b[37m, \x1b[0m\x1b[36mrsp\x1b[0m\x1b[0m\x1b[0m",
		"rz_core_print_disasm text");

	t = rz_pvector_at(vec, 2);
	mu_assert_eq(t->offset, 4, "rz_core_print_disasm offset");
	mu_assert_eq(t->arrow, UT64_MAX, "rz_core_print_disasm arrow");
	mu_assert_streq_free(rz_str_trim_dup(t->text),
		"\x1b[32m0x00000004\x1b[0m      \x1b[37mmov\x1b[0m\x1b[37m   \x1b[0m\x1b[37mdword\x1b[0m\x1b[37m [\x1b[0m\x1b[36mrbp\x1b[0m\x1b[37m-\x1b[0m\x1b[33m0x04\x1b[0m\x1b[37m], \x1b[0m\x1b[36medi\x1b[0m\x1b[0m\x1b[0m",
		"rz_core_print_disasm text");

	t = rz_pvector_at(vec, 3);
	mu_assert_eq(t->offset, 7, "rz_core_print_disasm offset");
	mu_assert_eq(t->arrow, 1, "rz_core_print_disasm arrow");
	mu_assert_streq_free(rz_str_trim_dup(t->text),
		"\x1b[32m0x00000007\x1b[0m      \x1b[32mjmp\x1b[0m\x1b[37m   \x1b[0m\x1b[33m0x1\x1b[0m\x1b[0m\x1b[0m",
		"rz_core_print_disasm text");

	rz_core_free(core);
	rz_pvector_free(vec);
	mu_end;
}

static int decode_refline_op(void *user, ut64 addr, RzAnalysisOp *op) {
	RzCore *core = user;
	ut8 buf[4];
	if (!rz_io_read_at_mapped(core->io, addr, buf, sizeof(buf))) {
		return 0;
	}
	return rz_analysis_op(core->analysis, op, addr, buf, sizeof(buf), RZ_ANALYSIS_OP_MASK_BASIC);
}

static bool test_counted_refline_range(void) {
	RzCore *core = rz_core_new();
	mu_assert_notnull(core, "core");
	ut64 base = 0x100000000ULL;
	mu_assert_notnull(rz_io_open_at(core->io, "malloc://256", RZ_PERM_RWX, 0644, base, NULL), "map");
	mu_assert_true(rz_core_arch_configure(core, "x86", 64, NULL, NULL, NULL), "x86");
	const ut8 code[] = { 0xeb, 1, 0x90, 0xeb, 0xfb };
	mu_assert_true(rz_io_write_at(core->io, base + 128, code, sizeof(code)), "two short jumps");
	mu_assert_true(rz_meta_set(core->analysis, RZ_META_TYPE_HIDE, base, 128, NULL), "hidden first row");
	RzPVector *refs = rz_analysis_reflines_get_count(core->analysis, base, 3, false, false, decode_refline_op, core);
	mu_assert_notnull(refs, "three-row listing");
	mu_assert_eq(rz_pvector_len(refs), 0, "the jump destination is the first byte after the listing");
	rz_pvector_free(refs);
	refs = rz_analysis_reflines_get_count(core->analysis, base, 4, false, false, decode_refline_op, core);
	mu_assert_notnull(refs, "four-row listing");
	mu_assert_eq(rz_pvector_len(refs), 2, "both jump destinations are now visible");
	RzAnalysisRefline *jump = rz_pvector_at(refs, 0);
	mu_assert_eq(jump->from, base + 128, "first jump");
	mu_assert_eq(jump->to, base + 131, "forward destination");
	jump = rz_pvector_at(refs, 1);
	mu_assert_eq(jump->to, base + 128, "backward destination");
	rz_pvector_free(refs);

	rz_analysis_set_max_reflines(core->analysis, 1);
	const ut8 capped[] = { 0xeb, 0x7e, 0xeb, 0x7c, 0x90, 0xeb, 0xfb, 0x90 };
	ut64 addr = base + 200;
	mu_assert_true(rz_io_write_at(core->io, addr, capped, sizeof(capped)), "two external jumps before an internal jump");
	refs = rz_analysis_reflines_get_count(core->analysis, addr, 5, false, false, decode_refline_op, core);
	mu_assert_notnull(refs, "counted listing with a one-line budget");
	mu_assert_eq(rz_pvector_len(refs), 1, "only visible targets consume the budget");
	jump = rz_pvector_at(refs, 0);
	mu_assert_eq(jump->from, addr + 5, "source after both external jumps");
	mu_assert_eq(jump->to, addr + 2, "visible backward target");
	rz_pvector_free(refs);
	refs = rz_analysis_reflines_get(core->analysis, addr, capped, sizeof(capped), -1, false, false);
	mu_assert_notnull(refs, "byte-bounded listing");
	mu_assert_eq(rz_pvector_len(refs), 1, "same budget for a byte range");
	jump = rz_pvector_at(refs, 0);
	mu_assert_eq(jump->to, addr + 2, "same backward target");
	rz_pvector_free(refs);
	refs = rz_analysis_reflines_get_count(core->analysis, addr, 5, true, false, decode_refline_op, core);
	mu_assert_notnull(refs, "external lines enabled");
	mu_assert_eq(rz_pvector_len(refs), 1, "strict cap includes external lines");
	jump = rz_pvector_at(refs, 0);
	mu_assert_eq(jump->to, addr + 128, "first external target");
	rz_pvector_free(refs);
	refs = rz_analysis_reflines_get_count(core->analysis, base, 4, false, false, decode_refline_op, core);
	mu_assert_notnull(refs, "forward jump after a metadata row");
	mu_assert_eq(rz_pvector_len(refs), 1, "later visible edges respect the budget");
	jump = rz_pvector_at(refs, 0);
	mu_assert_eq(jump->to, base + 131, "first target lies on the last row");
	rz_pvector_free(refs);
	rz_core_free(core);
	mu_end;
}

static bool test_disasm_borrowed_prefix(void) {
	RzCore *core = rz_core_new();
	mu_assert_notnull(core, "core");
	mu_assert_notnull(rz_io_open_at(core->io, "malloc://256", RZ_PERM_RWX, 0644, 0, NULL), "map");
	mu_assert_true(rz_core_arch_configure(core, "x86", 64, NULL, NULL, NULL), "x86");
	ut8 prefix[] = { 0x90, 0x48 };
	const ut8 mapped[] = { 0xcc, 0xcc, 0x89, 0xe5, 0xc3 };
	mu_assert_true(rz_io_write_at(core->io, 0, mapped, sizeof(mapped)), "mapped tail");
	RzPVector *rows = rz_pvector_new((RzPVectorFree)rz_analysis_disasm_text_free);
	mu_assert_notnull(rows, "output");
	RzCoreDisasmOptions options = { .vec = rows };
	int consumed = rz_core_print_disasm(core, 0, prefix, sizeof(prefix), 3, NULL, &options);
	mu_assert_eq(consumed, 5, "nop, mov and ret across the supplied prefix");
	mu_assert_eq(rz_pvector_len(rows), 3, "instruction count");
	RzAnalysisDisasmText *row = rz_pvector_at(rows, 2);
	mu_assert_eq(row->offset, 4, "ret address");
	rz_pvector_clear(rows);
	options.cbytes = true;
	consumed = rz_core_print_disasm(core, 0, prefix, 1, 3, NULL, &options);
	mu_assert_eq(consumed, 1, "explicit byte limit");
	mu_assert_eq(rz_pvector_len(rows), 1, "bounded row count");
	rz_pvector_free(rows);
	rz_core_free(core);
	mu_end;
}

static bool test_avr_op_input_size(void) {
	RzCore *core = rz_core_new();
	mu_assert_notnull(core, "core");
	mu_assert_true(rz_core_arch_configure(core, "avr", 8, NULL, NULL, NULL), "avr");
	const ut8 code[] = { 0x00, 0x10, 0x0c, 0x94, 0x05, 0x00 }; // cpse r0, r0; jmp 0xa
	RzAnalysisOp op;
	int size = rz_analysis_op(core->analysis, &op, 0, code, 2, RZ_ANALYSIS_OP_MASK_IL | RZ_ANALYSIS_OP_MASK_ESIL);
	mu_assert_eq(size, 2, "a skip is a complete two-byte instruction");
	mu_assert_eq(op.fail, 2, "fallthrough is known without lookahead");
	mu_assert_eq(op.jump, UT64_MAX, "the skipped instruction is unavailable");
	mu_assert_null(op.il_op, "unknown skip target");
	mu_assert_streq(rz_strbuf_get(&op.esil), "", "no fabricated ESIL jump");
	rz_analysis_op_fini(&op);
	size = rz_analysis_op(core->analysis, &op, 0, code, 3, RZ_ANALYSIS_OP_MASK_INPUT_SIZE);
	mu_assert_eq(size, -4, "the following opcode word is incomplete");
	rz_analysis_op_fini(&op);
	size = rz_analysis_op(core->analysis, &op, 0, code, 4, RZ_ANALYSIS_OP_MASK_INPUT_SIZE);
	mu_assert_eq(size, 2, "the skipped operand is unnecessary");
	mu_assert_eq(op.jump, 6, "skip a four-byte jump");
	rz_analysis_op_fini(&op);
	size = rz_analysis_op(core->analysis, &op, 2, code + 2, 2, RZ_ANALYSIS_OP_MASK_INPUT_SIZE);
	mu_assert_eq(size, -4, "decoding the jump itself needs its operand");
	rz_analysis_op_fini(&op);
	rz_core_free(core);
	mu_end;
}

static bool test_wasm_op_input_size(void) {
	RzCore *core = rz_core_new();
	mu_assert_notnull(core, "core");
	mu_assert_true(rz_core_arch_configure(core, "wasm", 32, NULL, NULL, NULL), "wasm");
	const ut8 table[] = { 0x0e, 2, 0, 0x80, 1, 0 };
	RzAnalysisOp op;
	int size = rz_analysis_op(core->analysis, &op, 0, table, 2, RZ_ANALYSIS_OP_MASK_BASIC);
	rz_analysis_op_fini(&op);
	mu_assert_eq(size, -1, "legacy result for incomplete input");
	size = rz_analysis_op(core->analysis, &op, 0, table, 2, RZ_ANALYSIS_OP_MASK_INPUT_SIZE);
	rz_analysis_op_fini(&op);
	mu_assert_eq(size, -5, "two labels and a default require at least three more bytes");
	size = rz_analysis_op(core->analysis, &op, 0, table, sizeof(table), RZ_ANALYSIS_OP_MASK_INPUT_SIZE);
	rz_analysis_op_fini(&op);
	mu_assert_eq(size, sizeof(table), "complete table ends at the last input byte");
	rz_core_free(core);
	mu_end;
}

bool test_rz_core_print_disasm_resolve_aav_symbols() {
	RzCore *core = rz_core_new();
	mu_assert_notnull(core, "rz_core_new failed");
	RzIODesc *io_desc = rz_io_open_at(core->io, "malloc://0x200000", RZ_PERM_RWX, 0644, 0, NULL);
	mu_assert_notnull(io_desc, "io open failed");
	bool arch_configured = rz_core_arch_configure(core, "x86", 32, NULL, NULL, NULL);
	mu_assert_true(arch_configured, "rz_core_arch_configure failed");
	bool analysis_arch_set = rz_analysis_use(core->analysis, "x86");
	mu_assert_true(analysis_arch_set, "rz_analysis_use failed");
	bool analysis_bits_set = rz_analysis_set_bits(core->analysis, 32);
	mu_assert_true(analysis_bits_set, "rz_analysis_set_bits failed");
	rz_config_set_i(core->config, "scr.color", 0);
	rz_config_set_b(core->config, "asm.sub.names", true);
	rz_config_set_b(core->config, "asm.sub.rel", true);
	rz_config_set_i(core->config, "asm.sub.varmin", 0);

	ut8 code[] = { 0xa1, 0x20, 0x00, 0x10, 0x00 }; // mov eax, dword [0x100020]
	ut8 ptr[] = { 0x40, 0x00, 0x10, 0x00 }; // *(0x100020) = 0x100040
	rz_io_write_at(core->io, 0x100020, ptr, sizeof(ptr));

	rz_flag_space_set(core->flags, "symbols");
	rz_flag_set(core->flags, "aav.0x00100020", 0x100020, 4);
	rz_flag_set(core->flags, "obj.__stack_chk_guard", 0x100040, 4);

	RzPVector *vec = rz_pvector_new((RzPVectorFree)rz_analysis_disasm_text_free);
	mu_assert_notnull(vec, "rz_core_print_disasm vec not null");
	RzCoreDisasmOptions options = {
		.vec = vec,
		.cbytes = 1,
	};
	rz_core_print_disasm(core, 0, code, sizeof(code), sizeof(code), NULL, &options);

	size_t line_count = rz_pvector_len(vec);
	mu_assert_true(line_count >= 1, "rz_core_print_disasm should produce at least one line");
	RzAnalysisDisasmText *t = rz_pvector_at(vec, 0);
	mu_assert_notnull(t, "first disasm line");
	char *insn = rz_str_dup(t->text);
	mu_assert_notnull(insn, "instruction line copy");
	char *comment = strchr(insn, ';');
	if (comment) {
		*comment = '\0';
	}
	mu_assert_strcontains(insn, "obj.__stack_chk_guard", "aav.aav symbol should be resolved to preferred symbol");
	char *aav_symbol = strstr(insn, "aav.aav.");
	mu_assert_null(aav_symbol, "aav.aav symbol should not be present in instruction operand");
	free(insn);

	rz_core_free(core);
	rz_pvector_free(vec);
	mu_end;
}

bool test_rz_core_il_print_rzil() {
	RzCore *core = rz_core_new();
	rz_io_open_at(core->io, "malloc://0x100", RZ_PERM_RX, 0644, 0, NULL); // needed to get arrow info (is_valid_offset checks)
	rz_core_arch_configure(core, "x86", 64, NULL, NULL, NULL);
	rz_config_set(core->config, "scr.color", "1");
	ut8 buf[128];
	int len = rz_hex_str2bin("554889e5897dfcebf8", buf);
	RzPVector *vec = rz_pvector_new((RzPVectorFree)rz_analysis_disasm_text_free);
	RzCoreILPrintOptions options = { .cbytes = 1, .pretty = 0, .colorize = 1, .unicode = 1, .vec = vec };
	mu_assert_notnull(vec, "rz_core_il_print_rzil vec not null");
	rz_core_il_print_rzil(core, 0, buf, len, len, &options);

	mu_assert_eq(rz_pvector_len(vec), 4, "rz_core_il_print_rzil len");
	RzAnalysisDisasmText *t = rz_pvector_at(vec, 0);
	mu_assert_eq(t->offset, 0, "rz_core_il_print_rzil offset");
	mu_assert_eq(t->arrow, UT64_MAX, "rz_core_il_print_rzil arrow");
	mu_assert_streq_free(rz_str_trim_dup(t->text),
		"\x1B[36m0x0\x1B[0m \x1B[90m((\x1B[0m\x1B[31mfinal\x1B[0m \x1B[36m\xE2\x86\x90\x1B[0m \x1B[90m(\x1B[0m\x1B[31mrsp\x1B[0m \x1B[36m-\x1B[0m \x1B[33m0x8\xE2\x82\x86\xE2\x82\x84\x1B[0m\x1B[90m))\x1B[0m\n    \x1B[90m(\x1B[0m\x1B[36m\xEA\x9C\xB1\xE1\xB4\x9B\xE2\x82\x80\x1B[0m \x1B[90m(\x1B[0m\x1B[31mrbp\x1B[0m \x1B[36m\xE2\x89\x88\xE2\x82\x86\xE2\x82\x84\x1B[0m \x1B[36m\xE2\x8A\xA5\x1B[0m\x1B[90m)\x1B[0m \x1B[31mfinal\x1B[0m\x1B[90m)\x1B[0m \x1B[90m(\x1B[0m\x1B[31mrsp\x1B[0m \x1B[36m\xE2\x86\x90\x1B[0m \x1B[31mfinal\x1B[0m\x1B[90m))\x1B[0m",
		"rz_core_il_print_rzil text");

	t = rz_pvector_at(vec, 1);
	mu_assert_eq(t->offset, 1, "rz_core_il_print_rzil offset");
	mu_assert_eq(t->arrow, UT64_MAX, "rz_core_il_print_rzil arrow");
	mu_assert_streq_free(rz_str_trim_dup(t->text),
		"\x1B[36m0x1\x1B[0m \x1B[90m(\x1B[0m\x1B[31mrbp\x1B[0m \x1B[36m\xE2\x86\x90\x1B[0m \x1B[31mrsp\x1B[0m\x1B[90m)\x1B[0m",
		"rz_core_il_print_rzil text");

	t = rz_pvector_at(vec, 2);
	mu_assert_eq(t->offset, 4, "rz_core_il_print_rzil offset");
	mu_assert_eq(t->arrow, UT64_MAX, "rz_core_il_print_rzil arrow");
	mu_assert_streq_free(rz_str_trim_dup(t->text),
		"\x1B[36m0x4\x1B[0m \x1B[90m(\x1B[0m\x1B[36m\xEA\x9C\xB1\xE1\xB4\x9B\xE2\x82\x80\x1B[0m \x1B[90m(\x1B[0m\x1B[31mrdi\x1B[0m \x1B[36m\xE2\x89\x88\xE2\x82\x83\xE2\x82\x82\x1B[0m \x1B[36m\xE2\x8A\xA5\x1B[0m\x1B[90m)\x1B[0m \x1B[90m(\x1B[0m\x1B[31mrbp\x1B[0m \x1B[36m+\x1B[0m \x1B[33m0xfffffffffffffffc\xE2\x82\x86\xE2\x82\x84\x1B[0m\x1B[90m))\x1B[0m",
		"rz_core_il_print_rzil text");

	t = rz_pvector_at(vec, 3);
	mu_assert_eq(t->offset, 7, "rz_core_il_print_rzil offset");
	mu_assert_eq(t->arrow, 1, "rz_core_il_print_rzil arrow");
	mu_assert_streq_free(rz_str_trim_dup(t->text),
		"\x1B[36m0x7\x1B[0m \x1B[36m\xE2\x86\xB7\x1B[0m \x1B[90m(\x1B[0m\x1B[33m0x1\xE2\x82\x86\xE2\x82\x84\x1B[0m \x1B[36m\xE2\x89\x88\xE2\x82\x86\xE2\x82\x84\x1B[0m \x1B[36m\xE2\x8A\xA5\x1B[0m\x1B[90m)\x1B[0m",
		"rz_core_il_print_rzil text");

	rz_core_free(core);
	rz_pvector_free(vec);
	mu_end;
}

static bool test_analysis_read_cache() {
	RzCore *core = rz_core_new();
	mu_assert_notnull(core, "core");
	mu_assert_notnull(rz_io_open_at(core->io, "malloc://2", RZ_PERM_RWX,
				  0644, 0x1000, NULL),
		"first mapping");
	mu_assert_notnull(rz_io_open_at(core->io, "malloc://2", RZ_PERM_RWX,
				  0644, 0x1004, NULL),
		"second mapping");
	const ut8 bytes[] = { 1, 2, 3, 4, 5, 6, 7, 8 };
	mu_assert_true(rz_io_write_at(core->io, 0x1000, bytes, 2), "write first map");
	mu_assert_true(rz_io_write_at(core->io, 0x1004, bytes + 4, 2), "write second map");
	rz_config_set_b(core->config, "io.cache", true);
	mu_assert_true(rz_io_write_at(core->io, 0x1002, bytes + 2, 2), "cache in map gap");
	mu_assert_true(rz_io_write_at(core->io, 0x1006, bytes + 6, 2), "cache after map");

	// RzIL instruction fetches must see cached patches, including unmapped bytes.
	RzAnalysisCallbacks *cb = rz_analysis_get_callbacks(core->analysis);
	ut8 actual[sizeof(bytes)] = { 0 };
	mu_assert_true(cb->read_at(core->analysis, 0x1000, actual, sizeof(actual)),
		"analysis read spanning maps and cache");
	mu_assert_memeq(actual, bytes, sizeof(bytes), "cached bytes across map boundaries");
	mu_assert_true(cb->read_at(core->analysis, 0x1006, actual, 2),
		"analysis read entirely in cache");
	mu_assert_memeq(actual, bytes + 6, 2, "unmapped cached bytes");
	rz_core_free(core);
	mu_end;
}

static bool test_dalvik_switch_offsets() {
	static const struct {
		ut8 opcode;
		ut64 addr;
		ut32 payload_offset;
		const char *payload;
		ut64 first_target;
		ut64 last_target;
		st64 first_key;
		st64 last_key;
	} cases[] = {
		{ 0x2b, 0x100000020, 0xfffffff0, "00010200ffffffffffffffff05000000",
			0x10000001e, 0x10000002a, -1, 0 },
		{ 0x2c, 0x100000020, 0xfffffff0, "00020200f6ffffffffffff7fffffffff05000000",
			0x10000001e, 0x10000002a, -10, ST32_MAX },
		{ 0x2b, 0x200000000, 0x80000000, "000102000000008000000080ffffff7f",
			0x100000000, 0x2fffffffe, ST32_MIN, ST32_MIN + 1 },
		{ 0x2c, 2, 0x7fffffff, "0002020000000080ffffff7f00000000ffffff7f",
			2, 0x100000000, ST32_MIN, ST32_MAX },
	};
	RzCore *core = rz_core_new();
	mu_assert_notnull(core, "core");
	rz_core_arch_configure(core, "dalvik", 32, NULL, NULL, NULL);
	mu_assert_notnull(rz_io_open_at(core->io, "malloc://32", RZ_PERM_RWX, 0644,
				  0x100000000, NULL),
		"payload mapping");
	for (size_t i = 0; i < RZ_ARRAY_SIZE(cases); i++) {
		ut8 payload[32];
		int size = rz_hex_str2bin(cases[i].payload, payload);
		mu_assert_true(rz_io_write_at(core->io, 0x100000000, payload, size), "write payload");
		ut8 bytes[6] = { cases[i].opcode, 0 };
		rz_write_le32(bytes + 2, cases[i].payload_offset);
		RzAnalysisOp op;
		mu_assert_eq(rz_analysis_op(core->analysis, &op, cases[i].addr, bytes,
				     sizeof(bytes), RZ_ANALYSIS_OP_MASK_BASIC),
			6, "switch size");
		mu_assert_eq(op.type, RZ_ANALYSIS_OP_TYPE_SWITCH, "switch type");
		mu_assert_eq(op.fail, cases[i].addr + 6, "default fall-through");
		mu_assert_true(op.eob, "switch terminates its block");
		mu_assert_notnull(op.switch_op, "signed payload offset");
		mu_assert_eq(op.switch_op->min_val, (ut64)cases[i].first_key, "first key");
		mu_assert_eq(op.switch_op->max_val, (ut64)cases[i].last_key, "last key");
		mu_assert_eq(op.switch_op->def_val, op.fail, "default address");
		mu_assert_eq(rz_list_length(op.switch_op->cases), 2, "case count");
		RzAnalysisCaseOp *first = rz_list_get_n(op.switch_op->cases, 0);
		RzAnalysisCaseOp *last = rz_list_get_n(op.switch_op->cases, 1);
		mu_assert_eq(first->value, (ut64)cases[i].first_key, "first case value");
		mu_assert_eq(last->value, (ut64)cases[i].last_key, "last case value");
		mu_assert_eq(first->jump, cases[i].first_target, "first signed target");
		mu_assert_eq(last->jump, cases[i].last_target, "last signed target");
		rz_analysis_op_fini(&op);
	}
	rz_core_free(core);
	mu_end;
}

static bool test_dalvik_switch_payload_bounds() {
	static const struct {
		ut8 opcode;
		const char *payload;
	} cases[] = {
		{ 0x2b, "000102" },
		{ 0x2b, "0001010000000000" },
		{ 0x2b, "00010200ffffff7f0400000005000000" },
		{ 0x2b, "0001000000000000" },
		{ 0x2b, "000201000000000004000000" },
		{ 0x2c, "000201" },
		{ 0x2c, "00020200000000000100000004000000" },
		{ 0x2c, "00020000" },
		{ 0x2c, "000101000000000004000000" },
	};
	RzCore *core = rz_core_new();
	mu_assert_notnull(core, "core");
	rz_core_arch_configure(core, "dalvik", 32, NULL, NULL, NULL);
	for (size_t i = 0; i < RZ_ARRAY_SIZE(cases); i++) {
		ut8 payload[32];
		int size = rz_hex_str2bin(cases[i].payload, payload);
		ut64 addr = 0x100 + i * 0x40;
		char uri[32];
		rz_strf(uri, "malloc://%d", size);
		mu_assert_notnull(rz_io_open_at(core->io, uri, RZ_PERM_RWX, 0644,
					  addr + 0x10, NULL),
			"short payload mapping");
		mu_assert_true(rz_io_write_at(core->io, addr + 0x10, payload, size), "write payload");
		ut8 bytes[] = { cases[i].opcode, 0, 8, 0, 0, 0 };
		RzAnalysisOp op;
		mu_assert_eq(rz_analysis_op(core->analysis, &op, addr, bytes, sizeof(bytes),
				     RZ_ANALYSIS_OP_MASK_BASIC),
			6, "switch size");
		mu_assert_null(op.switch_op, "no cases from invalid or empty payload");
		mu_assert_eq(op.fail, addr + 6, "default survives missing cases");
		rz_analysis_op_fini(&op);
	}
	// A payload may cross adjacent maps; only actual gaps should reject it.
	mu_assert_notnull(rz_io_open_at(core->io, "malloc://2", RZ_PERM_RWX,
				  0644, 0x1000, NULL),
		"payload first map");
	mu_assert_notnull(rz_io_open_at(core->io, "malloc://10", RZ_PERM_RWX,
				  0644, 0x1002, NULL),
		"payload second map");
	const ut8 payload[] = { 0, 1, 1, 0, 0, 0, 0, 0, 4, 0, 0, 0 };
	mu_assert_true(rz_io_write_at(core->io, 0x1000, payload, sizeof(payload)), "write split payload");
	const ut8 bytes[] = { 0x2b, 0, 8, 0, 0, 0 };
	RzAnalysisOp op;
	mu_assert_eq(rz_analysis_op(core->analysis, &op, 0xff0, bytes, sizeof(bytes),
			     RZ_ANALYSIS_OP_MASK_BASIC),
		6, "switch size");
	mu_assert_notnull(op.switch_op, "payload spanning adjacent maps");
	mu_assert_eq(rz_list_length(op.switch_op->cases), 1, "split payload case count");
	rz_analysis_op_fini(&op);
	// The same payload with its size in a gap: padding must not become a size.
	mu_assert_notnull(rz_io_open_at(core->io, "malloc://2", RZ_PERM_RWX,
				  0644, 0x2000, NULL),
		"payload before gap");
	mu_assert_notnull(rz_io_open_at(core->io, "malloc://8", RZ_PERM_RWX,
				  0644, 0x2004, NULL),
		"payload after gap");
	mu_assert_true(rz_io_write_at(core->io, 0x2000, payload, 2), "write ident");
	mu_assert_true(rz_io_write_at(core->io, 0x2004, payload + 4, 8), "write key and target");
	mu_assert_eq(rz_analysis_op(core->analysis, &op, 0x1ff0, bytes, sizeof(bytes),
			     RZ_ANALYSIS_OP_MASK_BASIC),
		6, "gapped switch size");
	mu_assert_null(op.switch_op, "payload with a gap");
	rz_analysis_op_fini(&op);
	// Cached edits inside mapped payloads remain visible to the counted read.
	rz_config_set_b(core->config, "io.cache", true);
	const ut8 target[] = { 5, 0, 0, 0 };
	mu_assert_true(rz_io_write_at(core->io, 0x1008, target, sizeof(target)), "cache target");
	mu_assert_eq(rz_analysis_op(core->analysis, &op, 0xff0, bytes, sizeof(bytes),
			     RZ_ANALYSIS_OP_MASK_BASIC),
		6, "cached switch size");
	mu_assert_notnull(op.switch_op, "cached payload");
	RzAnalysisCaseOp *caseop = rz_list_get_n(op.switch_op->cases, 0);
	mu_assert_eq(caseop->jump, 0xffa, "cached case target");
	rz_analysis_op_fini(&op);
	// Keep supporting clients that only supply an analysis read callback.
	rz_analysis_get_io_bind(core->analysis)->nread_at = NULL;
	mu_assert_eq(rz_analysis_op(core->analysis, &op, 0xff0, bytes, sizeof(bytes),
			     RZ_ANALYSIS_OP_MASK_BASIC),
		6, "callback switch size");
	mu_assert_notnull(op.switch_op, "callback payload");
	caseop = rz_list_get_n(op.switch_op->cases, 0);
	mu_assert_eq(caseop->jump, 0xffa, "callback case target");
	rz_analysis_op_fini(&op);
	rz_core_free(core);
	mu_end;
}

static bool test_dalvik_switch_blocks() {
	const ut64 base = 0x100000000;
	for (ut8 opcode = 0x2b; opcode <= 0x2c; opcode++) {
		RzCore *core = rz_core_new();
		mu_assert_notnull(core, "core");
		rz_core_arch_configure(core, "dalvik", 32, NULL, NULL, NULL);
		mu_assert_notnull(rz_io_open_at(core->io, "malloc://128", RZ_PERM_RWX,
					  0644, base, NULL),
			"method mapping");
		ut8 bytes[128] = { 0 };
		// Enter the switch after two case blocks, which share one of their targets.
		rz_hex_str2bin("280812100f0012200f00", bytes);
		rz_hex_str2bin("2b001000000012300f00", bytes + 0x10);
		bytes[0x10] = opcode;
		const char *payload = opcode == 0x2b
			? "00010300fffffffff9fffffffbfffffffbffffff"
			: "00020300ffffffff0000000001000000f9fffffffbfffffffbffffff";
		rz_hex_str2bin(payload, bytes + 0x30);
		mu_assert_true(rz_io_write_at(core->io, base, bytes, sizeof(bytes)), "write method");
		mu_assert_true(rz_core_analysis_fcn(core, base, UT64_MAX,
				       RZ_ANALYSIS_XREF_TYPE_NULL, 5),
			"analyze method");
		RzAnalysisFunction *fcn = rz_analysis_get_function_at(core->analysis, base);
		mu_assert_notnull(fcn, "function");
		mu_assert_eq(rz_pvector_len(fcn->bbs), 5, "entry, switch, two cases and default");
		RzAnalysisBlock *block = rz_analysis_get_block_at(core->analysis, base + 0x10);
		mu_assert_notnull(block, "switch block");
		mu_assert_eq(block->size, 6, "switch ends the block");
		mu_assert_eq(block->fail, base + 0x16, "default successor");
		mu_assert_notnull(block->switch_op, "retained switch metadata");
		mu_assert_eq(rz_list_length(block->switch_op->cases), 3, "shared cases retained");
		const ut64 targets[] = { base + 2, base + 6, base + 0x16 };
		for (size_t i = 0; i < RZ_ARRAY_SIZE(targets); i++) {
			block = rz_analysis_get_block_at(core->analysis, targets[i]);
			mu_assert_notnull(block, "case/default block");
			mu_assert_true(rz_list_contains(block->fcns, fcn), "case belongs to function");
			mu_assert_eq(block->size, 4, "case includes its return");
			RzList *xrefs = rz_analysis_xrefs_get_to(core->analysis, targets[i]);
			mu_assert_notnull(xrefs, "case/default xrefs");
			mu_assert_eq(rz_list_length(xrefs), 1, "shared target has one xref");
			RzAnalysisXRef *xref = rz_list_get_n(xrefs, 0);
			mu_assert_eq(xref->from, base + 0x10, "xref originates at switch");
			mu_assert_eq(xref->type, RZ_ANALYSIS_XREF_TYPE_CODE, "code xref");
			rz_list_free(xrefs);
		}
		rz_core_free(core);
	}
	mu_end;
}

static bool test_alpha_branch_values(void) {
	RzAnalysis *analysis = rz_analysis_new(NULL);
	mu_assert_notnull(analysis, "analysis");
	if (!rz_analysis_use(analysis, "alpha")) {
		rz_analysis_free(analysis);
		mu_ignore;
	}
	rz_analysis_set_bits(analysis, 64);

	const struct {
		ut8 bytes[4];
		const char *link;
	} cases[] = {
		{ { 0xfe, 0xff, 0x5f, 0xd3 }, "r26" }, // bsr $26
		{ { 0xfe, 0xff, 0x3f, 0xc0 }, "r1" }, // br $1
		{ { 0xfe, 0xff, 0xff, 0xc3 }, NULL }, // br $31
	};
	for (size_t i = 0; i < RZ_ARRAY_SIZE(cases); i++) {
		RzAnalysisOp op;
		mu_assert_eq(rz_analysis_op(analysis, &op, 0x100000000, cases[i].bytes, sizeof(cases[i].bytes), RZ_ANALYSIS_OP_MASK_VAL), sizeof(cases[i].bytes), "branch size");
		mu_assert_notnull(op.src[0], "branch target");
		mu_assert_eq(op.src[0]->type, RZ_ANALYSIS_VAL_IMM, "immediate target");
		mu_assert_eq(op.src[0]->imm, 0xfffffffc, "branch target address");
		if (cases[i].link) {
			mu_assert_notnull(op.dst, "link destination");
			mu_assert_notnull(op.dst->reg, "link register");
			mu_assert_streq(op.dst->reg->name, cases[i].link, "encoded link register");
			mu_assert_eq(op.dst->access, RZ_ANALYSIS_ACC_W, "link register access");
		} else {
			mu_assert_null(op.dst, "r31 discards the link");
		}
		rz_analysis_op_fini(&op);
	}
	rz_analysis_free(analysis);
	mu_end;
}

static bool test_dalvik_short_buffer_bounds(void) {
	RzAsm *a = rz_asm_new();
	mu_assert_notnull(a, "asm");
	mu_assert_true(rz_asm_use(a, "dalvik"), "dalvik asm");
	rz_asm_set_bits(a, 32);

	// 2-byte exact heap buffers for packed-switch (0x01), sparse-switch (0x02),
	// and fill-array-data (0x03) pseudo-opcodes must not read past len.
	const ut8 short_payloads[][2] = {
		{ 0x00, 0x01 },
		{ 0x00, 0x02 },
		{ 0x00, 0x03 },
	};
	for (size_t i = 0; i < RZ_ARRAY_SIZE(short_payloads); i++) {
		ut8 *buf = malloc(2);
		mu_assert_notnull(buf, "alloc 2-byte dalvik payload");
		memcpy(buf, short_payloads[i], 2);
		RzAsmOp aop = { 0 };
		int ret = rz_asm_disassemble(a, &aop, buf, 2);
		mu_assert_eq(ret, 0, "truncated dalvik payload must fail disassembly");
		mu_assert_streq(rz_asm_op_get_asm(&aop), "invalid", "truncated dalvik payload mnemonic");
		rz_asm_op_fini(&aop);
		free(buf);
	}

	// Valid packed-switch-payload (8 bytes, high bit set in first_key) and sparse-switch-payload (4 bytes).
	const ut8 valid_packed[8] = { 0x00, 0x01, 0x01, 0x00, 0x00, 0x00, 0x00, 0x80 };
	RzAsmOp aop = { 0 };
	mu_assert_eq(rz_asm_disassemble(a, &aop, valid_packed, sizeof(valid_packed)), 8, "valid packed-switch-payload");
	rz_asm_op_fini(&aop);

	const ut8 valid_sparse[4] = { 0x00, 0x02, 0x02, 0x00 };
	mu_assert_eq(rz_asm_disassemble(a, &aop, valid_sparse, sizeof(valid_sparse)), 4, "valid sparse-switch-payload");
	rz_asm_op_fini(&aop);
	rz_asm_free(a);

	// 5-byte exact heap buffer on analysis_dalvik const ops (previously read data[2..5] when len > 4).
	RzAnalysis *analysis = rz_analysis_new(NULL);
	mu_assert_notnull(analysis, "analysis");
	SWITCH_TO_ARCH_BITS("dalvik", 32);
	const ut8 five_byte_ops[][5] = {
		{ 0x12, 0x10, 0x00, 0x00, 0x00 }, // const/4 (sz=2)
		{ 0x15, 0x00, 0x20, 0x41, 0x00 }, // const/high16 (sz=4)
	};
	for (size_t i = 0; i < RZ_ARRAY_SIZE(five_byte_ops); i++) {
		ut8 *buf = malloc(5);
		mu_assert_notnull(buf, "alloc 5-byte dalvik op");
		memcpy(buf, five_byte_ops[i], 5);
		RzAnalysisOp op = { 0 };
		int sz = rz_analysis_op(analysis, &op, 0, buf, 5, RZ_ANALYSIS_OP_MASK_BASIC);
		mu_assert_true(sz > 0, "5-byte dalvik op decoded");
		mu_assert_eq(op.val, 0x22, "short len < 6 must not read 4 bytes at data+2");
		rz_analysis_op_fini(&op);
		free(buf);
	}
	rz_analysis_free(analysis);
	mu_end;
}

static bool test_8051_short_buffer_bounds(void) {
	RzAnalysis *analysis = rz_analysis_new(NULL);
	mu_assert_notnull(analysis, "analysis");
	SWITCH_TO_ARCH_BITS("8051", 8);

	// 1-byte exact heap buffers for 2-byte and 3-byte 8051 opcodes with RZ_ANALYSIS_OP_MASK_IL.
	const ut8 truncated_1byte[] = {
		0x01, // ajmp (2)
		0x02, // ljmp (3)
		0x05, // inc direct (2)
		0x10, // jbc (3)
		0x12, // lcall (3)
		0x43, // orl direct, #imm (3)
		0x75, // mov direct, #imm (3)
		0x90, // mov dptr, #imm16 (3)
		0xb4, // cjne a, #imm, rel (3)
		0xc0, // push direct (2)
	};
	for (size_t i = 0; i < RZ_ARRAY_SIZE(truncated_1byte); i++) {
		ut8 *buf = malloc(1);
		mu_assert_notnull(buf, "alloc 1-byte 8051 op");
		buf[0] = truncated_1byte[i];
		RzAnalysisOp op = { 0 };
		int sz = rz_analysis_op(analysis, &op, 0, buf, 1, RZ_ANALYSIS_OP_MASK_ALL);
		mu_assert_eq(sz, -1, "1-byte truncated 8051 op returns -1");
		mu_assert_null(op.il_op, "truncated 8051 op must not lift IL");
		rz_analysis_op_fini(&op);
		free(buf);
	}

	// 2-byte exact heap buffer for a 3-byte 8051 opcode (ljmp).
	ut8 *buf2 = malloc(2);
	mu_assert_notnull(buf2, "alloc 2-byte 8051 op");
	buf2[0] = 0x02;
	buf2[1] = 0x12;
	RzAnalysisOp op = { 0 };
	mu_assert_eq(rz_analysis_op(analysis, &op, 0, buf2, 2, RZ_ANALYSIS_OP_MASK_IL), -1, "2-byte ljmp returns -1");
	mu_assert_null(op.il_op, "2-byte ljmp has no IL");
	rz_analysis_op_fini(&op);
	free(buf2);

	// Undefined opcode 0xa5 must not lift IL or warn.
	ut8 *undef = malloc(1);
	mu_assert_notnull(undef, "alloc 1-byte undefined 8051 op");
	undef[0] = 0xa5;
	mu_assert_eq(rz_analysis_op(analysis, &op, 0, undef, 1, RZ_ANALYSIS_OP_MASK_IL), 0, "undefined 8051 op size");
	mu_assert_null(op.il_op, "undefined 8051 op has no IL");
	rz_analysis_op_fini(&op);
	free(undef);

	// Valid 3-byte ljmp still lifts IL cleanly.
	const ut8 valid_ljmp[3] = { 0x02, 0x12, 0x34 };
	mu_assert_eq(rz_analysis_op(analysis, &op, 0, valid_ljmp, sizeof(valid_ljmp), RZ_ANALYSIS_OP_MASK_IL), 3, "valid ljmp size");
	mu_assert_notnull(op.il_op, "valid ljmp lifts IL");
	rz_analysis_op_fini(&op);

	rz_analysis_free(analysis);
	mu_end;
}

static bool test_analysis_optype_names(void) {
	const struct {
		int type;
		const char *name;
	} cases[] = {
		{ RZ_ANALYSIS_OP_TYPE_ABS, "abs" },
		{ RZ_ANALYSIS_OP_TYPE_BCNT, "bcnt" },
		{ RZ_ANALYSIS_OP_TYPE_REV, "rev" },
	};
	for (size_t i = 0; i < RZ_ARRAY_SIZE(cases); i++) {
		mu_assert_streq(rz_analysis_optype_to_string(cases[i].type), cases[i].name, "operation type name");
		mu_assert_eq(rz_analysis_optype_from_string(cases[i].name), cases[i].type, "operation type round trip");
	}
	mu_end;
}

int all_tests() {
	mu_run_test(test_analysis_optype_names);
	mu_run_test(test_analysis_read_cache);
	mu_run_test(test_dalvik_switch_offsets);
	mu_run_test(test_dalvik_switch_payload_bounds);
	mu_run_test(test_dalvik_switch_blocks);
	mu_run_test(test_dalvik_short_buffer_bounds);
	mu_run_test(test_8051_short_buffer_bounds);
	mu_run_test(test_rz_analysis_op_val);
	mu_run_test(test_alpha_branch_values);
	mu_run_test(test_riscv_rvv_il_presence);
	mu_run_test(test_riscv_rvv_config_semantics);
	mu_run_test(test_riscv_rvv_scalar_semantics);
	mu_run_test(test_riscv_rvv_saturating_semantics);
	mu_run_test(test_rz_core_analysis_bytes);
	mu_run_test(test_rz_core_analysis_bytes_respect_buffer_len);
	mu_run_test(test_rz_core_analysis_bytes_short_tail);
	mu_run_test(test_rz_core_analysis_bytes_from_io);
	mu_run_test(test_rz_core_print_disasm);
	mu_run_test(test_disasm_borrowed_prefix);
	mu_run_test(test_counted_refline_range);
	mu_run_test(test_wasm_op_input_size);
	mu_run_test(test_avr_op_input_size);
	mu_run_test(test_rz_core_print_disasm_resolve_aav_symbols);
	mu_run_test(test_rz_core_il_print_rzil);
	return tests_passed != tests_run;
}

mu_main(all_tests)
