#pragma once

#include <filesystem>
#include "EASTL/deque.h"

#ifndef _NO_DEBUG
#include "Debugger.h"
#endif

#include "ExternCall.h"
#include "../IR.h"
#include "../../Config/Config.h"
#include "InterpreterUtils.h"
#include "../../Log/Logger.h"

#ifdef _INTERPRETER_EXTS
#include "InterpreterExtension.h"
#endif

extern std::filesystem::path workingDir;
extern Config config;

inline volatile char* global = nullptr;

struct Interpreter
{
	using PushCallStack = void(*)(SpiteIR::Function*, Interpreter*);
	using PopCallStack = void(*)(Interpreter*);
	using InterpretFuncPtr = void* (Interpreter::*)(SpiteIR::Function*, size_t, eastl::vector<SpiteIR::Operand>*);

	char* stack;
	char* stackFrameStart;
	char* stackFrameEnd;
	DynCall dynCall;

	#ifndef _NO_DEBUG
	DebugInterface debug;
	eastl::deque<SpiteIR::Function*> callStack;
	PushCallStack PushCall;
	PopCallStack PopCall;
	#endif

	int threadID;

	#ifdef _INTERPRETER_EXTS
	bool runningExtension = false;
	#endif

	Interpreter(size_t stackSize)
	{
		stack = new char[stackSize];
		stackFrameStart = stack;
		stackFrameEnd = stack;
		dynCall = CreateDynCallVM();
		threadID = CurrentThreadID();

		#ifndef _NO_DEBUG
		if (config.debug)
		{
			debug = ActiveDebugInterface();
			PushCall = [](SpiteIR::Function* function, Interpreter* interpreter) 
			{
				interpreter->callStack.push_front(function);
			};
			PopCall = [](Interpreter* interpreter)
			{
				interpreter->callStack.pop_front();
			};
		}
		else
		{
			debug = InactiveDebugInterface();
			PushCall = [](SpiteIR::Function* function, Interpreter* interpreter) {};
			PopCall = [](Interpreter* interpreter) {};
		}

		debug.Enter(threadID, this);
		#endif

		#ifdef _INTERPRETER_EXTS
		RunInitExtensions(this);
		#endif
	}

	~Interpreter()
	{
		#ifndef _NO_DEBUG
		debug.Exit(threadID);
		#endif

		delete stack;
		DestroyDynCallVM(dynCall);
	}

	void SetGlobalBool(SpiteIR::Package* package, const eastl::string& name, bool value)
	{
		size_t index = package->globalVariableLookup[name];
		SpiteIR::GlobalVariable* var = package->globalVariables[index];
		bool* val = (bool*)(void*)(global + var->index);
		*val = value;
	}

	void SetGlobalInt(SpiteIR::Package* package, const eastl::string& name, intmax_t value)
	{
		size_t index = package->globalVariableLookup[name];
		SpiteIR::GlobalVariable* var = package->globalVariables[index];
		intmax_t* val = (intmax_t*)(void*)(global + var->index);
		*val = value;
	}

	void SetGlobalPtr(SpiteIR::Package* package, const eastl::string& name, void* value)
	{
		size_t index = package->globalVariableLookup[name];
		SpiteIR::GlobalVariable* var = package->globalVariables[index];
		void** val = (void**)(void*)(global + var->index);
		*val = value;
	}

	void SetGlobalString(SpiteIR::Package* package, const eastl::string& name,
		const eastl::string* value)
	{
		size_t index = package->globalVariableLookup[name];
		SpiteIR::GlobalVariable* var = package->globalVariables[index];

		size_t* sizeDst = (size_t*)(void*)(global + var->index);
		*sizeDst = value->size();
		char** strDst = (char**)(sizeDst + 1);
		*strDst = (char*)value->c_str();
	}

	void InitializeRuntimeValues(SpiteIR::IR* ir)
	{
		SpiteIR::Package* runtime = ir->runtime;

		SetGlobalInt(runtime, "__os", os);
		SetGlobalInt(runtime, "__targetOs", config.os);

		SetGlobalInt(runtime, "__arch", arch);
		SetGlobalInt(runtime, "__targetArch", config.arch);

		SetGlobalBool(runtime, "__interpreted", true);

		SetGlobalString(runtime, "__workingDir", new eastl::string(workingDir.string().c_str()));

		#ifdef _INTERPRETER_EXTS
		SetGlobalPtr(runtime, "___funcExts", &funcExts);
		SetGlobalPtr(runtime, "___funcExitExts", &funcExitExts);
		SetGlobalPtr(runtime, "___blockExts", &blockExts);
		SetGlobalPtr(runtime, "___labelExts", &labelExts);
		SetGlobalPtr(runtime, "___instExts", &instExts);
		SetGlobalPtr(runtime, "___initExts", &initExts);
		#endif
	}

	void Initialize(SpiteIR::IR* ir, SpiteIR::Package* package)
	{
		delete[] global;
		global = new char[ir->globalSize] {};
		
		auto callInitializer = [](SpiteIR::Package* package, Interpreter& interpreter)
		{
			if (package->initializer)
			{
				eastl::vector<SpiteIR::Operand> params = eastl::vector<SpiteIR::Operand>();
				interpreter.InterpretFunction(package->initializer, 0, &params);
			}
		};
		
		callInitializer(ir->runtime, *this);
		ir->IterateImports<Interpreter&>(package, *this, callInitializer);
		InitializeRuntimeValues(ir);
	}

	volatile void* Interpret(SpiteIR::IR* ir)
	{
		SpiteIR::Function* entry = ir->entry;
		Initialize(ir, entry->parent);
		eastl::vector<SpiteIR::Operand> params = eastl::vector<SpiteIR::Operand>();
		return InterpretFunction(entry, 0, &params);
	}

	inline void InterpretLabel(SpiteIR::Label* label)
	{
		#ifdef _INTERPRETER_EXTS
		RunLabelExtensions(label, this);
		#endif

		SpiteIR::Label* currentLabel = label;
		while (currentLabel)
		{
			eastl::vector<SpiteIR::Instruction>& instructions = currentLabel->values;
			SpiteIR::Instruction* terminator = currentLabel->terminator;
			currentLabel = nullptr;
			for (SpiteIR::Instruction& inst : instructions)
			{
				#ifdef _INTERPRETER_EXTS
				RunInstructionExtensions(inst, label, this);
				#endif

				#ifndef _NO_DEBUG
				debug.SafePoint(threadID, inst);
				#endif

				(this->*inst.thread)(inst, currentLabel);
			}

			#ifdef _INTERPRETER_EXTS
			RunInstructionExtensions(*terminator, label, this);
			#endif

			#ifndef _NO_DEBUG
			debug.SafePoint(threadID, *terminator);
			#endif
			(this->*terminator->thread)(*terminator, currentLabel);
		}
	}

	inline void InterpretBlock(SpiteIR::Block* block)
	{
		#ifdef _INTERPRETER_EXTS
		RunBlockExtensions(block, this);
		#endif
		SpiteIR::Label*& entry = block->labels.front();
		InterpretLabel(entry);
	}

	inline void InterpretAllocations(eastl::vector<SpiteIR::Allocate>& allocInsts, SpiteIR::Function* func)
	{
		size_t amount = 0;
		size_t paramsOffset = 0;
		for (SpiteIR::Argument* arg : func->arguments) paramsOffset += arg->value.type->size;
		for (SpiteIR::Allocate& alloc : allocInsts) amount += alloc.type->size;
		stackFrameEnd = stackFrameStart + amount;
		memset((void*)(stackFrameStart + paramsOffset), 0, (stackFrameEnd - stackFrameStart) - paramsOffset);
	}

	inline void MoveParams(eastl::vector<SpiteIR::Operand>* params,
		eastl::vector<SpiteIR::Argument*>& args, char* frame)
	{
		size_t offset = 0;
		for (size_t i = 0; i < params->size(); i++)
		{
			SpiteIR::Operand& param = params->at(i);
			SpiteIR::Argument* arg = args.at(i);
			CopyValue(param.reg, arg->value.type, (void*)(stackFrameStart + offset), frame);
			offset += param.type->size;
		}
	}

	inline void* InterpretFunction(SpiteIR::Function* func, size_t start, eastl::vector<SpiteIR::Operand>* params)
	{
		#ifdef _INTERPRETER_EXTS
		RunFunctionExtensions(func, params, this);
		#endif

		#ifndef _NO_DEBUG
		PushCall(func, this);
		#endif

		char* prevStackStart = stackFrameStart;
		char* prevStackEnd = stackFrameEnd;
		stackFrameStart = stackFrameStart + start;

		//if (params) 
		MoveParams(params, func->arguments, (char*)prevStackStart);
		InterpretAllocations(func->block->allocations, func);

		InterpretBlock(func->block);
		stackFrameStart = prevStackStart;
		stackFrameEnd = prevStackEnd;

		#ifndef _NO_DEBUG
		PopCall(this);
		#endif

		#ifdef _INTERPRETER_EXTS
		RunFunctionExitExtensions(func, params, this);
		#endif

		return stackFrameStart;
	}

	inline void* InterpretCallbackFunction(SpiteIR::Function* func, eastl::vector<SpiteIR::Operand>& params)
	{
		#ifdef _INTERPRETER_EXTS
		RunFunctionExtensions(func, &params, this);
		#endif

		#ifndef _NO_DEBUG
		PushCall(func, this);
		#endif

		char* prevStackStart = stackFrameStart;
		char* prevStackEnd = stackFrameEnd;
		stackFrameStart = stackFrameEnd;

		size_t offset = 0;
		for (size_t i = 0; i < params.size(); i++)
		{
			SpiteIR::Operand& param = params.at(i);
			SpiteIR::Argument* arg = func->arguments.at(i);
			StoreOperand(param, stackFrameStart + offset);
			offset += param.type->size;
		}
		InterpretAllocations(func->block->allocations, func);

		InterpretBlock(func->block);
		stackFrameStart = prevStackStart;
		stackFrameEnd = prevStackEnd;

		#ifndef _NO_DEBUG
		PopCall(this);
		#endif

		#ifdef _INTERPRETER_EXTS
		RunFunctionExitExtensions(func, &params, this);
		#endif

		return (void*)stackFrameStart;
	}

	inline void InterpretExternCall(SpiteIR::Instruction& callInst, SpiteIR::Label*& label)
	{
		InterpretExternFunction(callInst.call.function, callInst.call.result, callInst.call.params);
	}

	inline void* InterpretExternFunction(SpiteIR::Function* func, size_t dst,
		eastl::vector<SpiteIR::Operand>* params)
	{
		#ifdef _INTERPRETER_EXTS
		RunFunctionExtensions(func, params, this);
		#endif

		#ifndef _NO_DEBUG
		PushCall(func, this);
		#endif

		CallExternalFunction(
			func, params, 
			(char*)stackFrameStart, (char*)(stackFrameStart + dst), 
			dynCall, this
		);

		#ifndef _NO_DEBUG
		PopCall(this);
		#endif

		#ifdef _INTERPRETER_EXTS
		RunFunctionExitExtensions(func, params, this);
		#endif

		return stackFrameStart;
	}

	inline void CopyValue(size_t src, SpiteIR::Type* type, volatile void* dst, volatile char* frame)
	{
		memcpy((void*)dst, (void*)(frame + src), type->size);
	}

	inline void CopyRegValue(SpiteIR::Operand& src, SpiteIR::Operand& dst, volatile char* frame)
	{
		void* dstPtr = (void*)(stackFrameStart + dst.reg);
		memcpy(dstPtr, (void*)(frame + src.reg), dst.type->size);
	}

	[[maybe_unused]] inline void InterpretInstruction(SpiteIR::Instruction& inst, SpiteIR::Label*& label)
	{
		#ifdef _INTERPRETER_EXTS
		RunInstructionExtensions(inst, label, this);
		#endif

		#ifndef _NO_DEBUG
		debug.SafePoint(threadID, inst);
		#endif

		switch (inst.kind)
		{
		case SpiteIR::InstructionKind::Return:
			InterpretReturn(inst, label);
			break;
		case SpiteIR::InstructionKind::Jump:
			InterpretJump(inst, label);
			break;
		case SpiteIR::InstructionKind::Branch:
			InterpretBranch(inst, label);
			break;
		case SpiteIR::InstructionKind::Switch:
			InterpretSwitch(inst, label);
			break;
		case SpiteIR::InstructionKind::ExternCall:
			InterpretExternCall(inst, label);
			break;
		case SpiteIR::InstructionKind::Call:
			InterpretCall(inst, label);
			break;
		case SpiteIR::InstructionKind::CallPtr:
			InterpretCallPtr(inst, label);
			break;
		case SpiteIR::InstructionKind::Load:
			InterpretLoad(inst, label);
			break;
		case SpiteIR::InstructionKind::LoadPtrOffset:
			InterpretLoadPtrOffset(inst, label);
			break;
		case SpiteIR::InstructionKind::LoadGlobal:
			InterpretLoadGlobal(inst, label);
			break;
		case SpiteIR::InstructionKind::Store:
			InterpretStore(inst, label);
			break;
		case SpiteIR::InstructionKind::StorePtr:
			InterpretStorePtr(inst, label);
			break;
		case SpiteIR::InstructionKind::Move:
			InterpretMove(inst, label);
			break;
		case SpiteIR::InstructionKind::Reference:
			InterpretReference(inst, label);
			break;
		case SpiteIR::InstructionKind::Dereference:
			InterpretDereference(inst, label);
			break;
		case SpiteIR::InstructionKind::Cast:
			InterpretCast(inst, label);
			break;
		case SpiteIR::InstructionKind::BinOp:
			InterpretBinaryOp(inst, label);
			break;
		case SpiteIR::InstructionKind::UnOp:
			InterpretUnaryOp(inst, label);
			break;
		case SpiteIR::InstructionKind::Assert:
			InterpretAssert(inst, label);
			break;
		case SpiteIR::InstructionKind::Breakpoint:
			InterpretBreakpoint(inst, label);
			break;
		default:
			break;
		}
	}

	inline void InterpretReturn(SpiteIR::Instruction& inst, SpiteIR::Label*& label)
	{
		switch (inst.return_.operand.kind)
		{
		case SpiteIR::OperandKind::Register:
			CopyValue(
				inst.return_.operand.reg, inst.return_.operand.type, 
				stackFrameStart, stackFrameStart
			);
			break;
		default:
			break;
		}
	}

	inline void InterpretJump(SpiteIR::Instruction& jumpInst, SpiteIR::Label*& label)
	{
		label = jumpInst.jump.label;
	}

	inline void InterpretBranch(SpiteIR::Instruction& branchInst, SpiteIR::Label*& label)
	{
		bool test = *(bool*)(stackFrameStart + branchInst.branch.test.reg);
		switch (test)
		{
		case false:
			label = branchInst.branch.false_;
			return;
		default:
			label = branchInst.branch.true_;
			return;
		}
	}

	inline void InterpretSwitch(SpiteIR::Instruction& switchInst, SpiteIR::Label*& label)
	{
		intmax_t switchValue = *(intmax_t*)(void*)(stackFrameStart + switchInst.switch_.test.reg);
		if (MapHas(*switchInst.switch_.cases, switchValue))
			label = switchInst.switch_.cases->at(switchValue);
		else
			label = switchInst.switch_.defaultCase;
	}

	inline void InterpretLoad(SpiteIR::Instruction& loadInst, SpiteIR::Label*& label)
	{
		intmax_t offset;
		if (loadInst.load.offset.kind == SpiteIR::OperandKind::Literal)
			offset = loadInst.load.offset.literal.intLiteral * loadInst.load.indexType->size;
		else
			offset = *(intmax_t*)(void*)(stackFrameStart + loadInst.load.offset.reg) * loadInst.load.indexType->size;

		char* start = (char*)(void*)(stackFrameStart + loadInst.load.src.reg);
		char* indexed = start + offset;
		*(size_t*)(void*)(stackFrameStart + loadInst.load.dst.reg) = (size_t)indexed;
	}

	inline void InterpretLoadPtrOffset(SpiteIR::Instruction& loadInst, SpiteIR::Label*& label)
	{
		intmax_t offset;
		if (loadInst.load.offset.kind == SpiteIR::OperandKind::Literal)
			offset = loadInst.load.offset.literal.intLiteral * loadInst.load.indexType->size;
		else
			offset = *(intmax_t*)(void*)(stackFrameStart + loadInst.load.offset.reg) * loadInst.load.indexType->size;

		char* start = *(char**)(void*)(stackFrameStart + loadInst.load.src.reg);
		char* indexed = start + offset;
		*(size_t*)(void*)(stackFrameStart + loadInst.load.dst.reg) = (size_t)indexed;
	}

	inline void InterpretLoadGlobal(SpiteIR::Instruction& loadGlobalInst, SpiteIR::Label*& label)
	{
		size_t globalPtr = (size_t)(void*)(global + loadGlobalInst.loadGlobal.src);
		*(size_t*)(void*)(stackFrameStart + loadGlobalInst.loadGlobal.dst.reg) = globalPtr;
	}

	inline void InterpretStore(SpiteIR::Instruction& storeInst, SpiteIR::Label*& label)
	{
		SpiteIR::Operand& src = storeInst.store.src;
		StoreOperand(src, stackFrameStart + storeInst.store.dst.reg);
	}

	inline void StoreOperand(SpiteIR::Operand& src, volatile void* dst)
	{
		switch (src.kind)
		{
		case SpiteIR::OperandKind::Register:
		{
			CopyValue(src.reg, src.type, dst, stackFrameStart);
			break;
		}
		case SpiteIR::OperandKind::Literal:
		{
			switch (src.literal.kind)
			{
			case SpiteIR::PrimitiveKind::Bool:
			case SpiteIR::PrimitiveKind::Byte:
				*(char*)dst = src.literal.byteLiteral;
				break;
			case SpiteIR::PrimitiveKind::I16:
				*(int16_t*)dst = src.literal.i16Literal;
				break;
			case SpiteIR::PrimitiveKind::I32:
				*(int32_t*)dst = src.literal.i32Literal;
				break;
			case SpiteIR::PrimitiveKind::I64:
				*(int64_t*)dst = src.literal.i64Literal;
				break;
			case SpiteIR::PrimitiveKind::Int:
				*(intmax_t*)dst = src.literal.intLiteral;
				break;
			case SpiteIR::PrimitiveKind::F32:
				*(float*)dst = src.literal.f32Literal;
				break;
			case SpiteIR::PrimitiveKind::Float:
				*(double*)dst = src.literal.floatLiteral;
				break;
			case SpiteIR::PrimitiveKind::String:
			{
				size_t* sizeDst = (size_t*)dst;
				*sizeDst = src.literal.stringLiteral->size();
				char** strDst = (char**)(sizeDst + 1);
				*strDst = (char*)src.literal.stringLiteral->c_str();
				break;
			}
			case SpiteIR::PrimitiveKind::Pointer:
				*(void**)dst = src.literal.pointerLiteral;
				break;
			default:
				break;
			}
			break;
		}
		case SpiteIR::OperandKind::StructLiteral:
		{
			SpiteIR::Type* srcType = src.type;
			if (srcType->kind == SpiteIR::TypeKind::StructureType)
			{
				for (size_t i = 0; i < src.structLiteral->size(); i++)
				{
					SpiteIR::Operand& op = src.structLiteral->at(i);
					size_t offset = srcType->structureType.members->at(i)->offset;
					StoreOperand(op, (char*)dst + offset);
				}
			}
			else
			{
				size_t offset = 0;
				for (SpiteIR::Operand& op : *src.structLiteral)
				{
					StoreOperand(op, (char*)dst + offset);
					offset += op.type->size;
				}
			}
			break;
		}
		case SpiteIR::OperandKind::Function:
		{
			*(SpiteIR::Function**)dst = src.function;
			break;
		}
		case SpiteIR::OperandKind::TypeData:
		{
			*(SpiteIR::Type**)dst = src.type;
			break;
		}
		default:
			break;
		}
	}

	inline void InterpretStorePtr(SpiteIR::Instruction& storeInst, SpiteIR::Label*& label)
	{
		char* ptr = *(char**)(void*)(stackFrameStart + storeInst.store.dst.reg);
		char* src = (char*)(stackFrameStart + storeInst.store.src.reg);
		memcpy(ptr, src, storeInst.store.src.type->size);
	}

	inline void InterpretMove(SpiteIR::Instruction& storeInst, SpiteIR::Label*& label)
	{
		void* dst = *(size_t**)(void*)(stackFrameStart + storeInst.store.dst.reg);
		void* src = *(size_t**)(void*)(stackFrameStart + storeInst.store.src.reg);
		memcpy(dst, src, storeInst.store.dst.type->size);
	}

	inline void InterpretReference(SpiteIR::Instruction& storeInst, SpiteIR::Label*& label)
	{
		volatile void* ref = stackFrameStart + storeInst.store.src.reg;
		*(size_t*)(stackFrameStart + storeInst.store.dst.reg) = (size_t)ref;
	}

	inline void InterpretDereference(SpiteIR::Instruction& storeInst, SpiteIR::Label*& label)
	{
		char* ptr = *(char**)(void*)(stackFrameStart + storeInst.store.src.reg);
		char* dst = (char*)(stackFrameStart + storeInst.store.dst.reg);
		memcpy(dst, ptr, storeInst.store.dst.type->size);
	}

	inline void InterpretCast(SpiteIR::Instruction& castInst, SpiteIR::Label*& label)
	{
		switch (castInst.cast.from.type->kind)
		{
		case SpiteIR::TypeKind::PrimitiveType:
		{
			if (castInst.cast.to.type->kind == SpiteIR::TypeKind::PrimitiveType)
			{
				switch (castInst.cast.from.type->primitive.kind)
				{
				case SpiteIR::PrimitiveKind::Bool:
				{
					CastPrimitive<bool>(castInst.cast.from, castInst.cast.to);
					return;
				}
				case SpiteIR::PrimitiveKind::Byte:
				case SpiteIR::PrimitiveKind::I16:
				case SpiteIR::PrimitiveKind::I32:
				case SpiteIR::PrimitiveKind::I64:
				case SpiteIR::PrimitiveKind::Int:
				{
					if (castInst.cast.from.type->primitive.isSigned)
					{
						switch (castInst.cast.from.type->size)
						{
						case 1:
							CastPrimitive<char>(castInst.cast.from, castInst.cast.to);
							return;
						case 2:
							CastPrimitive<int16_t>(castInst.cast.from, castInst.cast.to);
							return;
						case 4:
							CastPrimitive<int32_t>(castInst.cast.from, castInst.cast.to);
							return;
						case 8:
							CastPrimitive<int64_t>(castInst.cast.from, castInst.cast.to);
							return;
						case 16:
							CastPrimitive<intmax_t>(castInst.cast.from, castInst.cast.to);
							return;
						default:
							break;
						}
					}
					else
					{
						switch (castInst.cast.from.type->size)
						{
						case 1:
							CastPrimitive<uint8_t>(castInst.cast.from, castInst.cast.to);
							return;
						case 2:
							CastPrimitive<uint16_t>(castInst.cast.from, castInst.cast.to);
							return;
						case 4:
							CastPrimitive<uint32_t>(castInst.cast.from, castInst.cast.to);
							return;
						case 8:
							CastPrimitive<uint64_t>(castInst.cast.from, castInst.cast.to);
							return;
						case 16:
							CastPrimitive<uintmax_t>(castInst.cast.from, castInst.cast.to);
							return;
						default:
							break;
						}
					}
					break;
				}
				case SpiteIR::PrimitiveKind::F32:
				case SpiteIR::PrimitiveKind::Float:
				{
					switch (castInst.cast.from.type->size)
					{
					case 4:
						CastPrimitive<float>(castInst.cast.from, castInst.cast.to);
						return;
					case 8:
						CastPrimitive<double>(castInst.cast.from, castInst.cast.to);
						return;
					default:
						return;
					}
				}
				default:
					break;
				}
			}
			else if (castInst.cast.to.type->kind == SpiteIR::TypeKind::PointerType ||
					 castInst.cast.to.type->kind == SpiteIR::TypeKind::FunctionType)
			{
				CopyRegValue(castInst.cast.from, castInst.cast.to, stackFrameStart);
				return;
			}
			return;
		}
		case SpiteIR::TypeKind::ReferenceType:
		case SpiteIR::TypeKind::PointerType:
		case SpiteIR::TypeKind::FunctionType:
		{
			CopyRegValue(castInst.cast.from, castInst.cast.to, stackFrameStart);
			return;
		}
		case SpiteIR::TypeKind::StateType:
		case SpiteIR::TypeKind::StructureType:
		case SpiteIR::TypeKind::DynamicArrayType:
		case SpiteIR::TypeKind::FixedArrayType:
			break;
		default:
			break;
		}
	}

	template<typename Left = int, typename Right = int>
	inline void TypeCast(SpiteIR::Operand& from, SpiteIR::Operand& to)
	{
		Left left = *(Left*)(void*)(stackFrameStart + from.reg);
		Right* right = (Right*)(void*)(stackFrameStart + to.reg);
		*right = (Right)left;
	}

	template<typename Left = int>
	inline void CastPrimitive(SpiteIR::Operand& from, SpiteIR::Operand& to)
	{
		switch (to.type->primitive.kind)
		{
		case SpiteIR::PrimitiveKind::Bool:
		{
			TypeCast<Left, bool>(from, to);
			break;
		}
		case SpiteIR::PrimitiveKind::Byte:
		case SpiteIR::PrimitiveKind::I16:
		case SpiteIR::PrimitiveKind::I32:
		case SpiteIR::PrimitiveKind::I64:
		case SpiteIR::PrimitiveKind::Int:
		{
			if (to.type->primitive.isSigned)
			{
				switch (to.type->size)
				{
				case 1:
					TypeCast<Left, char>(from, to);
					break;
				case 2:
					TypeCast<Left, int16_t>(from, to);
					break;
				case 4:
					TypeCast<Left, int32_t>(from, to);
					break;
				case 8:
					TypeCast<Left, int64_t>(from, to);
					break;
				case 16:
					TypeCast<Left, intmax_t>(from, to);
					break;
				default:
					break;
				}
			}
			else
			{
				switch (to.type->size)
				{
				case 1:
					TypeCast<Left, uint8_t>(from, to);
					break;
				case 2:
					TypeCast<Left, uint16_t>(from, to);
					break;
				case 4:
					TypeCast<Left, uint32_t>(from, to);
					break;
				case 8:
					TypeCast<Left, uint64_t>(from, to);
					break;
				case 16:
					TypeCast<Left, uintmax_t>(from, to);
					break;
				default:
					break;
				}
			}
			break;
		}
		case SpiteIR::PrimitiveKind::F32:
		case SpiteIR::PrimitiveKind::Float:
		{
			switch (to.type->size)
			{
			case 4:
				TypeCast<Left, float>(from, to);
				break;
			case 8:
				TypeCast<Left, double>(from, to);
				break;
			default:
				break;
			}
		}
		default:
			break;
		}
	}

	inline void InterpretCall(SpiteIR::Instruction& callInst, SpiteIR::Label*& label)
	{
		InterpretFunction(callInst.call.function, callInst.call.result, callInst.call.params);
	}

	inline void InterpretCallPtr(SpiteIR::Instruction& callPtrInst, SpiteIR::Label*& label)
	{
		size_t reg = callPtrInst.callPtr.funcPtr.reg;
		SpiteIR::Function* func = *(SpiteIR::Function**)(void*)(stackFrameStart + reg);

		InterpretFuncPtr interpretFuncs[] = {
			&Interpreter::InterpretFunction, &Interpreter::InterpretExternFunction
		};

		InterpretFuncPtr fn = interpretFuncs[((size_t)func->metadata.externFunc) > 0];
		(this->*fn)(func, callPtrInst.callPtr.result, callPtrInst.callPtr.params);
	}

#define binaryBoolOpTypeMacro(left, right, result, op, lType, rType)		\
{																			\
	*(bool*)(void*)(stackFrameStart + result) =								\
	*(lType*)(void*)(stackFrameStart + left.reg) op							\
	*(rType*)(void*)(stackFrameStart + right.reg);							\
}															

#define binaryOpTypeMacro(left, right, result, op, lType, rType)			\
{																			\
	*(lType*)(void*)(stackFrameStart + result) =							\
	*(lType*)(void*)(stackFrameStart + left.reg) op							\
	*(rType*)(void*)(stackFrameStart + right.reg);							\
}															

#define binaryOpMacroI(left, right, result, op, assignMacro)				\
	if (left.type->primitive.kind <= SpiteIR::PrimitiveKind::Int)			\
	{																		\
		if (left.type->primitive.isSigned)									\
		{																	\
			switch (left.type->size)										\
			{																\
			case 1:															\
				assignMacro(left, right, result, op, char, char);			\
				break;														\
			case 2:															\
				assignMacro(left, right, result, op, int16_t, int16_t);		\
				break;														\
			case 4:															\
				assignMacro(left, right, result, op, int32_t, int32_t);		\
				break;														\
			case 8:															\
				assignMacro(left, right, result, op, int64_t, int64_t);		\
				break;														\
			case 16:														\
				assignMacro(left, right, result, op, intmax_t, intmax_t);	\
				break;														\
			default:														\
				break;														\
			}																\
		}																	\
		else																\
		{																	\
			switch (left.type->size)										\
			{																\
			case 1:															\
				assignMacro(left, right, result, op, uint8_t, uint8_t);		\
				break;														\
			case 2:															\
				assignMacro(left, right, result, op, uint16_t, uint16_t);	\
				break;														\
			case 4:															\
				assignMacro(left, right, result, op, uint32_t, uint32_t);	\
				break;														\
			case 8:															\
				assignMacro(left, right, result, op, uint64_t, uint64_t);	\
				break;														\
			case 16:														\
				assignMacro(left, right, result, op, uintmax_t, uintmax_t);	\
				break;														\
			default:														\
				break;														\
			}																\
		}																	\
	}																		\

#define binaryOpMacroFP(left, right, result, op, assignMacro)				\
	else if (left.type->primitive.kind <= SpiteIR::PrimitiveKind::Float)	\
	{																		\
		switch (left.type->size)											\
		{																	\
		case 4:																\
			assignMacro(left, right, result, op, float, float);				\
			break;															\
		case 8:																\
			assignMacro(left, right, result, op, double, double);			\
			break;															\
		default:															\
			break;															\
		}																	\
	}																		\

	inline void InterpretBinaryOp(SpiteIR::Instruction& binOpInst, SpiteIR::Label*& label)
	{
		SpiteIR::Operand& left = binOpInst.binOp.left;
		SpiteIR::Operand& right = binOpInst.binOp.right;
		size_t result = binOpInst.binOp.result;

		switch (binOpInst.binOp.kind)
		{
		case SpiteIR::BinaryOpKind::Add:
			binaryOpMacroI(left, right, result, +, binaryOpTypeMacro)
				binaryOpMacroFP(left, right, result, +, binaryOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::Subtract:
			binaryOpMacroI(left, right, result, -, binaryOpTypeMacro)
				binaryOpMacroFP(left, right, result, -, binaryOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::Multiply:
			binaryOpMacroI(left, right, result, *, binaryOpTypeMacro)
				binaryOpMacroFP(left, right, result, *, binaryOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::Divide:
			binaryOpMacroI(left, right, result, / , binaryOpTypeMacro)
				binaryOpMacroFP(left, right, result, / , binaryOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::Modulo:
			binaryOpMacroI(left, right, result, %, binaryOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::And:
			binaryOpMacroI(left, right, result, &, binaryOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::Or:
			binaryOpMacroI(left, right, result, | , binaryOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::Xor:
			binaryOpMacroI(left, right, result, ^, binaryOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::ShiftLeft:
			binaryOpMacroI(left, right, result, << , binaryOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::ShiftRight:
			binaryOpMacroI(left, right, result, >> , binaryOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::AndNot:
			binaryOpMacroI(left, right, result, &~, binaryOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::Equal:
			binaryOpMacroI(left, right, result, == , binaryBoolOpTypeMacro)
				binaryOpMacroFP(left, right, result, == , binaryBoolOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::NotEql:
			binaryOpMacroI(left, right, result, != , binaryBoolOpTypeMacro)
				binaryOpMacroFP(left, right, result, != , binaryBoolOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::Less:
			binaryOpMacroI(left, right, result, < , binaryBoolOpTypeMacro)
				binaryOpMacroFP(left, right, result, < , binaryBoolOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::Greater:
			binaryOpMacroI(left, right, result, > , binaryBoolOpTypeMacro)
				binaryOpMacroFP(left, right, result, > , binaryBoolOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::LessEqual:
			binaryOpMacroI(left, right, result, <= , binaryBoolOpTypeMacro)
				binaryOpMacroFP(left, right, result, <= , binaryBoolOpTypeMacro)
				break;
		case SpiteIR::BinaryOpKind::GreaterEqual:
			binaryOpMacroI(left, right, result, >= , binaryBoolOpTypeMacro)
				binaryOpMacroFP(left, right, result, >= , binaryBoolOpTypeMacro)
				break;
		default:
			Logger::FatalError("Interpreter:InterpretBinaryOp Invalid operation");
			break;
		}
	}

#define unaryBoolOpTypeMacro(left, result, op, lType)						\
{																			\
	*(bool*)(void*)(stackFrameStart + result) =								\
	op *(lType*)(void*)(stackFrameStart + left.reg); 						\
}															

#define unaryOpTypeMacro(left, result, op, lType)							\
{																			\
	*(lType*)(void*)(stackFrameStart + result) =							\
	op *(lType*)(void*)(stackFrameStart + left.reg); 						\
}		

#define unaryOpMacroI(left, result, op, assignMacro)						\
	if (left.type->primitive.kind <= SpiteIR::PrimitiveKind::Int)			\
	{																		\
		if (left.type->primitive.isSigned)									\
		{																	\
			switch (left.type->size)										\
			{																\
			case 1:															\
				assignMacro(left, result, op, char);						\
				break;														\
			case 2:															\
				assignMacro(left, result, op, int16_t);						\
				break;														\
			case 4:															\
				assignMacro(left, result, op, int32_t);						\
				break;														\
			case 8:															\
				assignMacro(left, result, op, int64_t);						\
				break;														\
			case 16:														\
				assignMacro(left, result, op, intmax_t);					\
				break;														\
			default:														\
				break;														\
			}																\
		}																	\
		else																\
		{																	\
			switch (left.type->size)										\
			{																\
			case 1:															\
				assignMacro(left, result, op, uint8_t);						\
				break;														\
			case 2:															\
				assignMacro(left, result, op, uint16_t);					\
				break;														\
			case 4:															\
				assignMacro(left, result, op, uint32_t);					\
				break;														\
			case 8:															\
				assignMacro(left, result, op, uint64_t);					\
				break;														\
			case 16:														\
				assignMacro(left, result, op, uintmax_t);					\
				break;														\
			default:														\
				break;														\
			}																\
		}																	\
	}																		\

#define unaryOpMacroFP(left, result, op, assignMacro)						\
	else if (left.type->primitive.kind <= SpiteIR::PrimitiveKind::Float)	\
	{																		\
		switch (left.type->size)											\
		{																	\
		case 4:																\
			assignMacro(left, result, op, float);							\
			break;															\
		case 8:																\
			assignMacro(left, result, op, double);							\
			break;															\
		default:															\
			break;															\
		}																	\
	}		

	inline void InterpretUnaryOp(SpiteIR::Instruction& unOpInst, SpiteIR::Label*& label)
	{
		SpiteIR::Operand& left = unOpInst.unOp.operand;
		size_t result = unOpInst.unOp.result;

		switch (unOpInst.unOp.kind)
		{
		case SpiteIR::UnaryOpKind::Subtract:
			unaryOpMacroI(left, result, -, unaryOpTypeMacro)
				unaryOpMacroFP(left, result, -, unaryOpTypeMacro)
				break;
		case SpiteIR::UnaryOpKind::Not:
			unaryOpMacroI(left, result, !, unaryBoolOpTypeMacro)
				unaryOpMacroFP(left, result, !, unaryOpTypeMacro)
				break;
		case SpiteIR::UnaryOpKind::XOr:
			unaryOpMacroI(left, result, ~, unaryOpTypeMacro)
				break;
		default:
			break;
		}
	}

	inline void InterpretAssert(SpiteIR::Instruction& assertInst, SpiteIR::Label*& label)
	{
		bool test = *(bool*)(void*)(stackFrameStart + assertInst.assert.test.reg);
		if (!test)
		{
			eastl::string posString = assertInst.metadata->expressionPosition.ToString();
			Logger::FatalAssert(posString);
		}
	}

	inline void InterpretBreakpoint(SpiteIR::Instruction& breakpointInst, SpiteIR::Label*& label)
	{
#ifndef _NO_DEBUG
		Position& pos = breakpointInst.metadata->expressionPosition;
		debug.Breakpoint(threadID, &pos);
#endif
	}

	inline void InterpretCountLeadingZeros(SpiteIR::Instruction& clzInst, SpiteIR::Label*& label)
	{
		SpiteIR::Intrinsic& intrinsic = clzInst.intrinsic;
		SpiteIR::Operand& valueOp = intrinsic.params->at(0);
		size_t valReg = valueOp.reg;
		size_t value = *(size_t*)(void*)(stackFrameStart + valReg);

		int32_t leadingZeros = eastl::countl_zero<size_t>(value);
		int32_t* dst = (int32_t*)(void*)(stackFrameStart + intrinsic.result);
		*dst = leadingZeros;
	}

	inline void InterpretCountTrailingZeros(SpiteIR::Instruction& ctzInst, SpiteIR::Label*& label)
	{
		SpiteIR::Intrinsic& intrinsic = ctzInst.intrinsic;
		SpiteIR::Operand& valueOp = intrinsic.params->at(0);
		size_t valReg = valueOp.reg;
		size_t value = *(size_t*)(void*)(stackFrameStart + valReg);

		int32_t trailingZeros = std::countr_zero<size_t>(value);
		int32_t* dst = (int32_t*)(void*)(stackFrameStart + intrinsic.result);
		*dst = trailingZeros;
	}

	inline void InterpretPopCount(SpiteIR::Instruction& popctInst, SpiteIR::Label*& label)
	{
		SpiteIR::Intrinsic& intrinsic = popctInst.intrinsic;
		SpiteIR::Operand& valueOp = intrinsic.params->at(0);
		size_t valReg = valueOp.reg;
		size_t value = *(size_t*)(void*)(stackFrameStart + valReg);

		int32_t popCount = eastl::popcount<size_t>(value);
		int32_t* dst = (int32_t*)(void*)(stackFrameStart + intrinsic.result);
		*dst = popCount;
	}
};
