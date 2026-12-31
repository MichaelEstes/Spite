#include "ExternCall.h"
#include "Interpreter.h"
#include "../../Log/Logger.h"

func_ptr FindDCFunction(eastl::string* name, eastl::string* lib, DynCall& dynCall)
{
	DLLib* dlLib = nullptr;

	if (lib)
	{
		
		eastl::hash_map<eastl::string*, DLLib*>& libCache = dynCall.libCache;
		if (MapHas(dynCall.libCache, lib))
		{
			dlLib = libCache.at(lib);
		}
		else
		{
			dlLib = dlLoadLibrary(lib->c_str());
			libCache.emplace(lib, dlLib);
			dynCall.symbolCache.emplace(dlLib, eastl::hash_map<eastl::string*, void*>());
		}
	}

	eastl::hash_map<eastl::string*, void*>& symbolCache = dynCall.symbolCache.at(dlLib);
	if (MapHas(symbolCache, name))
	{
		return (func_ptr)symbolCache.at(name);
	}

	func_ptr func = (func_ptr)dlFindSymbol(dlLib, name->c_str());
	symbolCache.emplace(name, (void*)func);
	return func;
}

DynCall CreateDynCallVM()
{
	DynCall dynCall;
	DCCallVM* dynCallVM = dcNewCallVM(4096);
	dcMode(dynCallVM, DC_CALL_C_DEFAULT);
	dynCall.dynCallVM = dynCallVM;
	return dynCall;
}

SpiteIR::Function* CreateFunctionForExternFuncPtr(
	SpiteIR::Type* funcType, void* externFuncPtr
)
{
	//TODO allocate this better
	SpiteIR::Function* func = new SpiteIR::Function();
	func->metadata.externFunc = (SpiteIR::ExternFunction*)externFuncPtr;
	func->metadata.flags |= SpiteIR::FunctionFlags::IsExternFuncPtr;
	func->name = "CFunc";
	func->returnType = funcType->function.returnType;
	
	for (SpiteIR::Type* argType : *funcType->function.params)
	{
		SpiteIR::Argument* funcArg = new SpiteIR::Argument();
		funcArg->value.type = argType;
		func->arguments.push_back(funcArg);
	}

	return func;
}

void DestroyDynCallVM(DynCall& dynCall)
{
	for (auto& [_, dlLib] : dynCall.libCache)
	{
		dlFreeLibrary(dlLib);
	}
	dcFree(dynCall.dynCallVM);
}

char TypeToDCSigChar(SpiteIR::Type* type)
{
	switch (type->kind)
	{
	case SpiteIR::TypeKind::PrimitiveType:
	{
		switch (type->primitive.kind)
		{
		case SpiteIR::PrimitiveKind::Void:
			return 'v';
		case SpiteIR::PrimitiveKind::Bool:
			return 'B';
		case SpiteIR::PrimitiveKind::Byte:
		case SpiteIR::PrimitiveKind::I16:
		case SpiteIR::PrimitiveKind::I32:
		case SpiteIR::PrimitiveKind::I64:
		case SpiteIR::PrimitiveKind::Int:
			switch (type->size)
			{
			case 1:
				return type->primitive.isSigned ? 'c' : 'C';
			case 2:
				return type->primitive.isSigned ? 's' : 'S';
			case 4:
				return type->primitive.isSigned ? 'i' : 'I';
			case 8:
			case 16:
				return type->primitive.isSigned ? 'l' : 'L';
			default:
				break;
			}
			break;
		case SpiteIR::PrimitiveKind::F32:
		case SpiteIR::PrimitiveKind::Float:
			switch (type->size)
			{
			case 4:
				return 'f';
			case 8:
				return 'd';
			default:
				break;
			}
			break;
		case SpiteIR::PrimitiveKind::String:
			break;
		}
		break;
	}
	case SpiteIR::TypeKind::PointerType:
		return 'p';
	case SpiteIR::TypeKind::FunctionType:
		return 'p';
	case SpiteIR::TypeKind::StateType:
	case SpiteIR::TypeKind::StructureType:
	case SpiteIR::TypeKind::DynamicArrayType:
	case SpiteIR::TypeKind::FixedArrayType:
		break;
	default:
		break;
	}

	Logger::FatalError("ExternCall:TypeToDCSigChar Unable to create signature for type");
	return 0;
}

SpiteIR::Operand DCArgToOperand(DCArgs* args, SpiteIR::Type* type)
{
	SpiteIR::Operand operand;
	operand.type = type;
	switch (type->kind)
	{
	case SpiteIR::TypeKind::PrimitiveType:
	{
		operand.kind = SpiteIR::OperandKind::Literal;
		switch (type->primitive.kind)
		{
		case SpiteIR::PrimitiveKind::Void:
			operand.kind = SpiteIR::OperandKind::Void;
			return operand;
		case SpiteIR::PrimitiveKind::Bool:
			operand.literal.kind = SpiteIR::PrimitiveKind::Bool;
			operand.literal.byteLiteral = dcbArgBool(args);
			return operand;
		case SpiteIR::PrimitiveKind::Byte:
		case SpiteIR::PrimitiveKind::I16:
		case SpiteIR::PrimitiveKind::I32:
		case SpiteIR::PrimitiveKind::I64:
		case SpiteIR::PrimitiveKind::Int:
			switch (type->size)
			{
			case 1:
				operand.literal.kind = SpiteIR::PrimitiveKind::Byte;
				operand.literal.byteLiteral = type->primitive.isSigned ? 
					dcbArgChar(args) : dcbArgUChar(args);
				return operand;
			case 2:
				operand.literal.kind = SpiteIR::PrimitiveKind::I16;
				operand.literal.i16Literal = type->primitive.isSigned ?
					dcbArgShort(args) : dcbArgUShort(args);
				return operand;
			case 4:
				operand.literal.kind = SpiteIR::PrimitiveKind::I32;
				operand.literal.i32Literal = type->primitive.isSigned ?
					dcbArgInt(args) : dcbArgUInt(args);
				return operand;
			case 8:
			case 16:
				operand.literal.kind = SpiteIR::PrimitiveKind::I64;
				operand.literal.intLiteral = type->primitive.isSigned ?
					dcbArgLongLong(args) : dcbArgULongLong(args);
				return operand;
			default:
				break;
			}
			break;
		case SpiteIR::PrimitiveKind::F32:
		case SpiteIR::PrimitiveKind::Float:
			switch (type->size)
			{
			case 4:
				operand.literal.kind = SpiteIR::PrimitiveKind::F32;
				operand.literal.f32Literal = dcbArgFloat(args);
				return operand;
			case 8:
				operand.literal.kind = SpiteIR::PrimitiveKind::Float;
				operand.literal.floatLiteral = dcbArgDouble(args);
				return operand;
			default:
				break;
			}
			break;
		case SpiteIR::PrimitiveKind::String:
			break;
		}

		break;
	}
	case SpiteIR::TypeKind::PointerType:
		operand.kind = SpiteIR::OperandKind::Literal;
		operand.literal.kind = SpiteIR::PrimitiveKind::Pointer;
		operand.literal.pointerLiteral = dcbArgPointer(args);
		return operand;
	case SpiteIR::TypeKind::FunctionType:
		operand.kind = SpiteIR::OperandKind::Function;
		operand.function = CreateFunctionForExternFuncPtr(type, dcbArgPointer(args));
		return operand;
	case SpiteIR::TypeKind::StateType:
	case SpiteIR::TypeKind::StructureType:
	case SpiteIR::TypeKind::DynamicArrayType:
	case SpiteIR::TypeKind::FixedArrayType:
		break;
	default:
		break;
	}

	Logger::FatalError("ExternCall:DCArgToOperand Unable to create arg for type");
	return operand;
}

void SetResultValue(SpiteIR::Type* type, void* value, DCValue* result)
{
	switch (type->kind)
	{
	case SpiteIR::TypeKind::PrimitiveType:
	{
		switch (type->primitive.kind)
		{
		case SpiteIR::PrimitiveKind::Void:
			return;
		case SpiteIR::PrimitiveKind::Bool:
			result->B = *(bool*)value;
			return;
		case SpiteIR::PrimitiveKind::Byte:
		case SpiteIR::PrimitiveKind::I16:
		case SpiteIR::PrimitiveKind::I32:
		case SpiteIR::PrimitiveKind::I64:
		case SpiteIR::PrimitiveKind::Int:
			switch (type->size)
			{
			case 1:
				if (type->primitive.isSigned)
				{
					result->c = *(char*)value;
				}
				else
				{
					result->C = *(unsigned char*)value;
				}
				return;
			case 2:
				if (type->primitive.isSigned)
				{
					result->s = *(int16_t*)value;
				}
				else
				{
					result->S = *(uint16_t*)value;
				}
				return;
			case 4:
				if (type->primitive.isSigned)
				{
					result->i = *(int32_t*)value;
				}
				else
				{
					result->I = *(uint32_t*)value;
				}
				return;
			case 8:
			case 16:
				if (type->primitive.isSigned)
				{
					result->l = *(int64_t*)value;
				}
				else
				{
					result->L = *(uint64_t*)value;
				}
				return;
			default:
				break;
			}
			break;
		case SpiteIR::PrimitiveKind::F32:
		case SpiteIR::PrimitiveKind::Float:
			switch (type->size)
			{
			case 4:
				result->f = *(float*)value;
				return;
			case 8:
				result->d = *(double*)value;
				return;
			default:
				break;
			}
			break;
		case SpiteIR::PrimitiveKind::String:
			break;
		}
		break;
	}
	case SpiteIR::TypeKind::PointerType:
		result->p = *(void**)value;
		return;
	case SpiteIR::TypeKind::FunctionType:
	case SpiteIR::TypeKind::StateType:
	case SpiteIR::TypeKind::StructureType:
	case SpiteIR::TypeKind::DynamicArrayType:
	case SpiteIR::TypeKind::FixedArrayType:
		break;
	default:
		break;
	}

	Logger::FatalError("ExternCall:SetResultValue Unable to set callback result for type");
}

char DCCallbackFunc(DCCallback* callback, DCArgs* args, DCValue* result, void* userdata)
{
	DCCallbackData* callbackData = (DCCallbackData*)userdata;
	SpiteIR::Function* func = callbackData->func;
	SpiteIR::Type* returnType = callbackData->func->returnType;
	eastl::vector<SpiteIR::Operand> params;

	for (SpiteIR::Argument* arg : func->arguments)
	{
		SpiteIR::Type* type = arg->value.type;
		params.push_back(DCArgToOperand(args, type));
	}

	void* returnValue = nullptr;
	int currentThreadID = CurrentThreadID();
	if (currentThreadID == callbackData->interpreter->threadID)
	{
		returnValue = callbackData->interpreter->InterpretCallbackFunction(
			func,
			params
		);
		SetResultValue(returnType, returnValue, result);
	}
	else
	{
		Interpreter interpreter = Interpreter(config.interpreterStackSize);
		interpreter.threadID = currentThreadID;
		returnValue = interpreter.InterpretCallbackFunction(
			func,
			params
		);
		SetResultValue(returnType, returnValue, result);
	}
	
	//dcbFreeCallback(callback);
	//delete callbackData;
	return TypeToDCSigChar(returnType);
}

DCaggr* BuildDCAggrArgs(SpiteIR::Type* type, DynCall& dyncall,
					 size_t offset = 0, DCaggr* aggr = nullptr, size_t arrayLen = 1)
{
	switch (type->kind)
	{
	case SpiteIR::TypeKind::PrimitiveType:
	{
		switch (type->primitive.kind)
		{
		case SpiteIR::PrimitiveKind::Void:
		case SpiteIR::PrimitiveKind::Bool:
		case SpiteIR::PrimitiveKind::Byte:
		case SpiteIR::PrimitiveKind::I16:
		case SpiteIR::PrimitiveKind::I32:
		case SpiteIR::PrimitiveKind::I64:
		case SpiteIR::PrimitiveKind::Int:
		case SpiteIR::PrimitiveKind::F32:
		case SpiteIR::PrimitiveKind::Float:
			dcAggrField(aggr, TypeToDCSigChar(type), offset, arrayLen);
			return aggr;
		case SpiteIR::PrimitiveKind::String:
			break;
		}

		break;
	}
	case SpiteIR::TypeKind::PointerType:
		dcAggrField(aggr, TypeToDCSigChar(type), offset, arrayLen);
		return aggr;
	case SpiteIR::TypeKind::FunctionType:
	{
		break;
	}
	case SpiteIR::TypeKind::StateType:
	case SpiteIR::TypeKind::StructureType:
	{
		eastl::vector<SpiteIR::Member*>* members;
		if (type->kind == SpiteIR::TypeKind::StateType)
		{
			members = &type->stateType.state->members;
		}
		else
		{
			members = type->structureType.members;
		}
													
		size_t memberCount = members->size();
		size_t valueSize = type->size;

		DCaggr* aggr = dcNewAggr(memberCount, valueSize);
		dyncall.dcaggrs.push_back(aggr);

		for (SpiteIR::Member* member : *members)
		{
			BuildDCAggrArgs(member->value.type, dyncall, member->offset, aggr);
		}

		dcCloseAggr(aggr);

		return aggr;
	}
	case SpiteIR::TypeKind::FixedArrayType:
	{
		return BuildDCAggrArgs(type->fixedArray.type, dyncall, offset, aggr,
						arrayLen * type->fixedArray.count);
	}
	case SpiteIR::TypeKind::DynamicArrayType:
		break;
	default:
		break;
	}

	Logger::FatalError("ExternCall:BuildDCAggrArgs Unable to create aggregate arg for type");
	return nullptr;
}

void BuildDCArg(SpiteIR::Type* type, void* value, DynCall& dyncall, Interpreter* interpreter)
{
	DCCallVM* dynCallVM = dyncall.dynCallVM;
	switch (type->kind)
	{
	case SpiteIR::TypeKind::PrimitiveType:
	{
		switch (type->primitive.kind)
		{
		case SpiteIR::PrimitiveKind::Bool:
			dcArgBool(dynCallVM, *(bool*)value);
			return;
		case SpiteIR::PrimitiveKind::Byte:
		case SpiteIR::PrimitiveKind::I16:
		case SpiteIR::PrimitiveKind::I32:
		case SpiteIR::PrimitiveKind::I64:
		case SpiteIR::PrimitiveKind::Int:
			switch (type->size)
			{
			case 1:
				dcArgChar(dynCallVM, *(char*)value);
				return;
			case 2:
				dcArgShort(dynCallVM, *(int16_t*)value);
				return;
			case 4:
				dcArgInt(dynCallVM, *(int32_t*)value);
				return;
			case 8:
			case 16:
				dcArgLongLong(dynCallVM, *(int64_t*)value);
				return;
			default:
				break;
			}
		case SpiteIR::PrimitiveKind::F32:
		case SpiteIR::PrimitiveKind::Float:
			switch (type->size)
			{
			case 4:
				dcArgFloat(dynCallVM, *(float*)value);
				return;
			case 8:
				dcArgDouble(dynCallVM, *(double*)value);
				return;
			default:
				break;
			}
			break;
		case SpiteIR::PrimitiveKind::String:
			break;
		}

		break;
	}
	case SpiteIR::TypeKind::PointerType:
		dcArgPointer(dynCallVM, *(void**)value);
		return;
	case SpiteIR::TypeKind::ReferenceType:
		BuildDCArg(type->reference.type, *(void**)value, dyncall, interpreter);
		return;
	case SpiteIR::TypeKind::FunctionType:
	{
		SpiteIR::Function* func = *(SpiteIR::Function**)value;
		DCCallback* callback;

		if (MapHas(dyncall.callbackCache, func))
		{
			callback = dyncall.callbackCache.at(func);
		}
		else
		{
			eastl::string sig = "";
			for (SpiteIR::Type* param : *type->function.params)
			{
				sig += TypeToDCSigChar(param);
			}
			sig += ')';
			sig += TypeToDCSigChar(type->function.returnType);

			DCCallbackData* data = new DCCallbackData();
			data->interpreter = interpreter;
			data->func = *(SpiteIR::Function**)value;

			callback = dcbNewCallback(sig.c_str(), &DCCallbackFunc, (void*)data);
			dyncall.callbackCache.emplace(func, callback);
		}

		dcArgPointer(dynCallVM, callback);
		return;
	}
	case SpiteIR::TypeKind::StateType:
	case SpiteIR::TypeKind::StructureType:
	{
		DCaggr* aggr = BuildDCAggrArgs(type, dyncall);
		dcArgAggr(dynCallVM, aggr, value);
		return;
	}
	case SpiteIR::TypeKind::FixedArrayType:
	case SpiteIR::TypeKind::DynamicArrayType:
		break;
	default:
		break;
	}

	Logger::FatalError("ExternCall:BuildDCArg Unable to create arg for type");
}

eastl::string* FindLibForPlatform(eastl::vector<SpiteIR::PlatformLib>* platformToLib)
{
	for (auto& platformLib : *platformToLib)
	{
		if (platformLib.platform == platform) return &platformLib.lib;
	}

	return nullptr;
}

inline void CopyDCReturnValue(size_t size, const void* ptr, char* dst)
{
	memcpy(dst, ptr, size);
}

void CallDCFunc(SpiteIR::Type* type, void* func, char* dst, DynCall& dyncall)
{
	DCCallVM* dynCallVM = dyncall.dynCallVM;
	switch (type->kind)
	{
	case SpiteIR::TypeKind::PrimitiveType:
	{
		switch (type->primitive.kind)
		{
		case SpiteIR::PrimitiveKind::Void:
		{
			dcCallVoid(dynCallVM, func);
			return;
		}
		case SpiteIR::PrimitiveKind::Bool:
		{
			bool ret = dcCallBool(dynCallVM, func);
			CopyDCReturnValue(type->size, &ret, dst);
			return;
		}
		case SpiteIR::PrimitiveKind::Byte:
		case SpiteIR::PrimitiveKind::I16:
		case SpiteIR::PrimitiveKind::I32:
		case SpiteIR::PrimitiveKind::I64:
		case SpiteIR::PrimitiveKind::Int:
			switch (type->size)
			{
			case 1:
			{
				char ret = dcCallChar(dynCallVM, func);
				CopyDCReturnValue(type->size, &ret, dst);
				return;
			}
			case 2:
			{
				int16_t ret = dcCallShort(dynCallVM, func);
				CopyDCReturnValue(type->size, &ret, dst);
				return;
			}
			case 4:
			{
				int32_t ret = dcCallInt(dynCallVM, func);
				CopyDCReturnValue(type->size, &ret, dst);
				return;
			}
			case 8:
			case 16:
			{
				int64_t ret = dcCallLongLong(dynCallVM, func);
				CopyDCReturnValue(type->size, &ret, dst);
				return;
			}
			default:
				break;
			}
			break;
		case SpiteIR::PrimitiveKind::F32:
		case SpiteIR::PrimitiveKind::Float:
			switch (type->size)
			{
			case 4:
			{
				float ret = dcCallFloat(dynCallVM, func);
				CopyDCReturnValue(type->size, &ret, dst);
				return;
			}
			case 8:
			{
				double ret = dcCallDouble(dynCallVM, func);
				CopyDCReturnValue(type->size, &ret, dst);
				return;
			}
			default:
				break;
			}
			break;
		case SpiteIR::PrimitiveKind::String:
			break;
		}

		break;
	}
	case SpiteIR::TypeKind::PointerType:
	{
		void* ret = dcCallPointer(dynCallVM, func);
		CopyDCReturnValue(type->size, &ret, dst);
		return;
	}
	case SpiteIR::TypeKind::StructureType:
	case SpiteIR::TypeKind::StateType:
	{
		DCaggr* aggr = BuildDCAggrArgs(type, dyncall);
		void* ret = dcCallAggr(dynCallVM, func, aggr, dst);
		return;
	}
	case SpiteIR::TypeKind::FunctionType:
	case SpiteIR::TypeKind::DynamicArrayType:
	case SpiteIR::TypeKind::FixedArrayType:
		break;
	default:
		break;
	}

	Logger::FatalError("ExternCall:CallDCFunc Invalid argument or return type for external call");
}

void CallExternalFunction(SpiteIR::Function* function, eastl::vector<SpiteIR::Operand>* params,
	                     char* stackFrame, char* dst, DynCall& dyncall, Interpreter* interpreter)
{
	DCCallVM* dynCallVM = dyncall.dynCallVM;
	dcReset(dynCallVM);

	for (size_t i = 0; i < params->size(); i++)
	{
		SpiteIR::Type* type = function->arguments.at(i)->value.type;
		void* value = (void*)(stackFrame + params->at(i).reg);
		BuildDCArg(type, value, dyncall, interpreter);
	}

	func_ptr func;
	if (function->IsExternalFuncPtr())
	{
		func = (func_ptr)function->metadata.externFunc;
	}
	else
	{
		eastl::string* name = &function->metadata.externFunc->externName;
		eastl::string* lib = FindLibForPlatform(function->metadata.externFunc->libs);
		func = FindDCFunction(name, lib, dyncall);
		if (!func)
		{
			if (lib)
				Logger::FatalError("ExternalCall:CallExternalFunction Could not find function named '" +
					*name + "' for platform '" + platform + "' in lib '" + *lib + "'");
			else
				Logger::FatalError("ExternalCall:CallExternalFunction Could not find function named '" +
					*name + "' for platform '" + platform + "'");
		}
	}

	CallDCFunc(function->returnType, (void*)func, dst, dyncall);
	for (DCaggr* aggr : dyncall.dcaggrs)
	{
		dcFreeAggr(aggr);
	}
	dyncall.dcaggrs.clear();
}