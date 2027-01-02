#pragma once

#include "llvm/Passes/PassBuilder.h"

#include "./LLVMContext.h"

struct LLVMOptimize
{
	LLVMContext& llvmContext;

	llvm::Module& module;

	llvm::TargetMachine* targetMachine;

	LLVMOptimize(LLVMContext& llvmContext, llvm::TargetMachine* targetMachine) : llvmContext(llvmContext),
		module(llvmContext.module), targetMachine(targetMachine)
	{}

	void Optimize()
	{
		if (config.buildMode == BuildMode::Debug) return;

		llvm::LoopAnalysisManager loopAnalysis;
		llvm::FunctionAnalysisManager functionAnalysis;
		llvm::CGSCCAnalysisManager callGraphAnalysis;
		llvm::ModuleAnalysisManager moduleAnalysis;

		llvm::PassBuilder passBuilder(targetMachine);
		passBuilder.registerModuleAnalyses(moduleAnalysis);
		passBuilder.registerCGSCCAnalyses(callGraphAnalysis);
		passBuilder.registerFunctionAnalyses(functionAnalysis);
		passBuilder.registerLoopAnalyses(loopAnalysis);
		passBuilder.crossRegisterProxies(loopAnalysis, functionAnalysis, callGraphAnalysis, moduleAnalysis);

		llvm::ModulePassManager passes = passBuilder.buildPerModuleDefaultPipeline(llvm::OptimizationLevel::O2);
		passes.run(module, moduleAnalysis);
	}
};