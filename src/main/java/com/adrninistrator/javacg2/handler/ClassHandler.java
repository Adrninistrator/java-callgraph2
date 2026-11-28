package com.adrninistrator.javacg2.handler;

import com.adrninistrator.javacg2.common.JavaCG2CommonNameConstants;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.common.enums.ClassReferencePositionEnum;
import com.adrninistrator.javacg2.common.enums.JavaCG2ConstantTypeEnum;
import com.adrninistrator.javacg2.common.enums.JavaCG2YesNoEnum;
import com.adrninistrator.javacg2.conf.JavaCG2ConfInfo;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import com.adrninistrator.javacg2.conf.enums.JavaCG2ConfigKeyEnum;
import com.adrninistrator.javacg2.dto.counter.JavaCG2Counter;
import com.adrninistrator.javacg2.dto.field.FieldPossibleTypes;
import com.adrninistrator.javacg2.dto.inputoutput.JavaCG2InputAndOutput;
import com.adrninistrator.javacg2.dto.instruction.InvokeInstructionPosAndCallee;
import com.adrninistrator.javacg2.dto.jar.ClassAndJarNum;
import com.adrninistrator.javacg2.dto.type.JavaCG2GenericsType;
import com.adrninistrator.javacg2.dto.type.JavaCG2Type;
import com.adrninistrator.javacg2.el.manager.JavaCG2ElManager;
import com.adrninistrator.javacg2.extensions.annotationattributes.AnnotationAttributesFormatterInterface;
import com.adrninistrator.javacg2.extensions.manager.ExtensionsManager;
import com.adrninistrator.javacg2.spring.UseSpringBeanByAnnotationHandler;
import com.adrninistrator.javacg2.util.JavaCG2AnnotationUtil;
import com.adrninistrator.javacg2.util.JavaCG2ByteCodeUtil;
import com.adrninistrator.javacg2.util.JavaCG2ClassMethodUtil;
import com.adrninistrator.javacg2.util.JavaCG2FileUtil;
import com.adrninistrator.javacg2.util.JavaCG2GenericsTypeUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import com.adrninistrator.javacg2.writer.WriterSupportSkip;
import copy.javassist.bytecode.BadBytecode;
import copy.javassist.bytecode.SignatureAttribute;
import org.apache.bcel.Const;
import org.apache.bcel.classfile.AnnotationEntry;
import org.apache.bcel.classfile.Attribute;
import org.apache.bcel.classfile.BootstrapMethod;
import org.apache.bcel.classfile.BootstrapMethods;
import org.apache.bcel.classfile.ClassFormatException;
import org.apache.bcel.classfile.Code;
import org.apache.bcel.classfile.Constant;
import org.apache.bcel.classfile.ConstantCP;
import org.apache.bcel.classfile.ConstantClass;
import org.apache.bcel.classfile.ConstantDynamic;
import org.apache.bcel.classfile.ConstantInvokeDynamic;
import org.apache.bcel.classfile.ConstantMethodHandle;
import org.apache.bcel.classfile.ConstantMethodType;
import org.apache.bcel.classfile.ConstantNameAndType;
import org.apache.bcel.classfile.ConstantPool;
import org.apache.bcel.classfile.EnclosingMethod;
import org.apache.bcel.classfile.Field;
import org.apache.bcel.classfile.InnerClass;
import org.apache.bcel.classfile.InnerClasses;
import org.apache.bcel.classfile.NestHost;
import org.apache.bcel.classfile.NestMembers;
import org.apache.bcel.classfile.PermittedSubclasses;
import org.apache.bcel.classfile.StackMap;
import org.apache.bcel.classfile.StackMapEntry;
import org.apache.bcel.classfile.StackMapType;
import org.apache.bcel.classfile.JavaClass;
import org.apache.bcel.classfile.LocalVariable;
import org.apache.bcel.classfile.LocalVariableTable;
import org.apache.bcel.classfile.Method;
import org.apache.bcel.classfile.MethodParameter;
import org.apache.bcel.classfile.MethodParameters;
import org.apache.bcel.classfile.Signature;
import org.apache.bcel.generic.CPInstruction;
import org.apache.bcel.generic.ConstantPoolGen;
import org.apache.bcel.generic.Instruction;
import org.apache.bcel.generic.MethodGen;
import org.apache.bcel.generic.Type;
import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.IOException;
import java.io.Writer;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2021/8/21
 * @description: 对类进行处理
 */
public class ClassHandler {

    private static final Logger logger = LoggerFactory.getLogger(ClassHandler.class);

    private final JavaClass javaClass;

    private final String classFileName;

    private final ConstantPoolGen cpg;

    private final Set<String> handledMethodNameArgsReturnTypeSet;

    private final String className;

    private final JavaCG2InputAndOutput javaCG2InputAndOutput;

    private final int classJarNum;

    private final boolean logMethodSpendTime;

    private final JavaCG2ConfInfo javaCG2ConfInfo;

    private final JavaCG2ElManager javaCG2ElManager;

    private UseSpringBeanByAnnotationHandler useSpringBeanByAnnotationHandler;

    private Map<String, Boolean> runnableImplClassMap;
    private Map<String, Boolean> callableImplClassMap;
    private Map<String, Boolean> transactionCallbackImplClassMap;
    private Map<String, Boolean> transactionCallbackWithoutResultChildClassMap;
    private Map<String, Boolean> threadChildClassMap;

    private ExtensionsManager extensionsManager;

    private JavaCG2Counter callIdCounter;
    private JavaCG2Counter methodNumCounter;
    private JavaCG2Counter failCounter;
    private JavaCG2Counter fieldRelationshipCounter;

    private Writer classAnnotationWriter;
    private Writer classReferenceWriter;
    private Writer dupClassReferenceWriter;
    private Writer dupMethodInfoWriter;
    private Writer dupFieldInfoWriter;
    private Writer enumInitArgFieldWriter;
    private Writer enumInitAssignInfoWriter;
    private Writer fieldAnnotationWriter;
    private Writer fieldGenericsTypeWriter;
    private Writer fieldInfoWriter;
    private Writer fieldRelationshipWriter;
    private Writer fieldUsageOtherWriter;
    private Writer springDIFieldWriter;
    private Writer getMethodWriter;
    private Writer lambdaMethodInfoWriter;
    private Writer methodAnnotationWriter;
    private Writer methodArgAnnotationWriter;
    private Writer methodArgGenericsTypeWriter;
    private Writer methodArgumentWriter;
    private Writer methodCallInfoWriter;
    private Writer methodCallMethodCallReturnWriter;
    private Writer methodCallStaticFieldWriter;
    private Writer methodCallNonStaticFieldWriter;
    private Writer methodCallFieldActualTypeWriter;
    private Writer methodCallStaticFieldMCRWriter;
    private Writer methodCallWriter;
    private Writer methodCallRawCalleeWriter;
    private Writer methodCatchWriter;
    private Writer methodFinallyWriter;
    private Writer methodInfoWriter;
    private Writer methodLineNumberWriter;
    private Writer methodReturnArgSeqWriter;
    private Writer methodReturnCallIdWriter;
    private Writer methodReturnConstValueWriter;
    private Writer methodReturnFieldInfoWriter;
    private Writer methodReturnGenericsTypeWriter;
    private Writer methodThrowWriter;
    private Writer setMethodWriter;
    private Writer staticFinalFieldMethodCallIdWriter;

    private WriterSupportSkip logMethodSpendTimeWriter;

    private AnnotationAttributesFormatterInterface annotationAttributesFormatter;

    private ClassAndJarNum classAndJarNum;

    // 非静态字段字段所有可能的类型
    private FieldPossibleTypes nonStaticFieldPossibleTypes;

    // 当前类已记录过的set方法名（get方法没有参数，只会有一个）
    private Set<String> recordedSetMethodSet;

    public ClassHandler(JavaClass javaClass, String classFileName, JavaCG2InputAndOutput javaCG2InputAndOutput, int classJarNum) {
        this.javaClass = javaClass;
        this.classFileName = classFileName;
        this.javaCG2InputAndOutput = javaCG2InputAndOutput;
        this.classJarNum = classJarNum;

        className = javaClass.getClassName();
        cpg = new ConstantPoolGen(javaClass.getConstantPool());
        handledMethodNameArgsReturnTypeSet = new HashSet<>();

        JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = javaCG2InputAndOutput.getJavaCG2ConfigureWrapper();
        logMethodSpendTime = javaCG2ConfigureWrapper.getMainConfig(JavaCG2ConfigKeyEnum.CKE_LOG_METHOD_SPEND_TIME);

        javaCG2ConfInfo = javaCG2InputAndOutput.getJavaCG2ConfInfo();
        if (javaCG2ConfInfo.isParseMethodCallTypeValue()) {
            recordedSetMethodSet = new HashSet<>();
        }
        if (javaCG2ConfInfo.isFirstParseInitMethodType()) {
            nonStaticFieldPossibleTypes = new FieldPossibleTypes();
        }

        javaCG2ElManager = javaCG2InputAndOutput.getJavaCG2ElManager();
    }

    // 记录类之间引用关系
    public void recordReferencedClass(boolean duplicateClass) throws IOException {
        // 只收集被字节码指令实际引用的类；仅存在于常量池、未被任何指令引用的孤儿常量不作为类引用
        Set<String> referencedClassSet = collectInstructionReferencedClassNames();

        // 处理以注解方式使用的被引用类（注解类型 + 注解属性值中的class/enum类型）
        Set<String> annotationTypeSet = new HashSet<>();
        Set<String> annotationClassValueSet = new HashSet<>();
        recordAnnotationReferencedClass(javaClass.getAnnotationEntries(), annotationTypeSet, annotationClassValueSet);
        for (Method method : javaClass.getMethods()) {
            recordAnnotationReferencedClass(method.getAnnotationEntries(), annotationTypeSet, annotationClassValueSet);
        }
        for (Field field : javaClass.getFields()) {
            recordAnnotationReferencedClass(field.getAnnotationEntries(), annotationTypeSet, annotationClassValueSet);
        }
        // 注解属性值中的class类型归一化后并入注解引用集合
        Set<String> annotationClassValueRefSet = new HashSet<>();
        for (String annotationClassValue : annotationClassValueSet) {
            addClassToPositionSet(annotationClassValue, annotationClassValueRefSet);
        }
        annotationTypeSet.addAll(annotationClassValueRefSet);

        // 超类/接口（包含泛型签名中的类型）
        Set<String> supertypeSet = new HashSet<>();
        addClassToPositionSet(javaClass.getSuperclassName(), supertypeSet);
        if (javaClass.getInterfaceNames() != null) {
            for (String interfaceName : javaClass.getInterfaceNames()) {
                addClassToPositionSet(interfaceName, supertypeSet);
            }
        }
        addGenericSignatureTypes4Class(supertypeSet);

        // 字段类型（包含泛型签名中的类型）
        Set<String> fieldTypeSet = new HashSet<>();
        for (Field field : javaClass.getFields()) {
            addClassToPositionSet(field.getType().toString(), fieldTypeSet);
            addGenericSignatureType4Field(field, fieldTypeSet);
        }

        // 方法签名：参数/返回类型/throws（包含泛型签名中的类型）
        Set<String> methodSignatureSet = new HashSet<>();
        for (Method method : javaClass.getMethods()) {
            for (Type argType : method.getArgumentTypes()) {
                addClassToPositionSet(argType.toString(), methodSignatureSet);
            }
            addClassToPositionSet(method.getReturnType().toString(), methodSignatureSet);
            // throws声明的异常类型（ExceptionTable属性）
            org.apache.bcel.classfile.ExceptionTable exceptionTable = method.getExceptionTable();
            if (exceptionTable != null && exceptionTable.getExceptionNames() != null) {
                for (String exceptionName : exceptionTable.getExceptionNames()) {
                    addClassToPositionSet(exceptionName, methodSignatureSet);
                }
            }
            addGenericSignatureType4Method(method, methodSignatureSet);
        }

        /*
            A2引用位置分类：按被引用类在当前类中的引用位置分桶（同一个被引用类可能在多个位置出现，多值以,分隔）
            - supertype：超类/接口（链接期失败）
            - field_type：字段类型
            - method_signature：方法签名（参数/返回类型/throws）
            - annotation：注解（类/方法/字段上的注解引用，以及注解属性值中的class/enum类型）
            - method_body：方法体（常量池中未被以上位置覆盖的引用）
         */
        Map<String, Set<String>> positionClassMap = genPositionClassMap(referencedClassSet, annotationTypeSet,
                supertypeSet, fieldTypeSet, methodSignatureSet, annotationClassValueRefSet);

        Writer usedClassReferenceWriter = duplicateClass ? dupClassReferenceWriter : classReferenceWriter;
        /*
            所有引用位置的类都需要写入class_reference
            原实现只写入常量池CONSTANT_Class中的类及注解类型，
            导致仅出现在字段类型、方法签名、泛型签名、注解class值中的类缺失
         */
        Set<String> allReferencedClassSet = new HashSet<>(referencedClassSet);
        allReferencedClassSet.addAll(annotationTypeSet);
        allReferencedClassSet.addAll(supertypeSet);
        allReferencedClassSet.addAll(fieldTypeSet);
        allReferencedClassSet.addAll(methodSignatureSet);
        List<String> referencedClassList = new ArrayList<>(allReferencedClassSet);
        Collections.sort(referencedClassList);

        boolean written = false;
        // 写入其他被引用类的类名
        for (String referencedClass : referencedClassList) {
            JavaCG2ConstantTypeEnum javaCG2ConstantTypeEnum = JavaCG2ConstantTypeEnum.getFromType(referencedClass);
            if (javaCG2ConstantTypeEnum != null && javaCG2ConstantTypeEnum.isPrimitive()) {
                // 跳过基本类型
                continue;
            }
            written = true;
            // 生成当前被引用类的引用位置（多值以,分隔，保持枚举定义顺序）
            String referencePosition = genReferencePosition(referencedClass, positionClassMap);
            JavaCG2FileUtil.write2FileWithTab(usedClassReferenceWriter, className, referencedClass, String.valueOf(classJarNum), referencePosition);
        }
        if (!written) {
            // 假如当前类未引用其他类，则写入当前类引用自己，避免漏掉当前类
            JavaCG2FileUtil.write2FileWithTab(usedClassReferenceWriter, className, className, String.valueOf(classJarNum), "");
        }
    }

    /**
     * 收集被字节码实际引用的类：
     * - CPInstruction 指向 ConstantClass（new/checkcast/instanceof/anewarray/LDC class 等）
     * - CPInstruction 指向 Fieldref/Methodref/InterfaceMethodref 时取其所属类
     * - StackMapTable 中的对象类型（类加载校验会解析）
     * - class 属性中的引用（InnerClasses/EnclosingMethod/BootstrapMethods/NestHost/NestMembers/PermittedSubclasses）
     * 仅存在于常量池、未被任何指令或属性引用的孤儿常量不会进入结果。
     */
    private Set<String> collectInstructionReferencedClassNames() {
        Set<String> referencedClassSet = new HashSet<>();
        ConstantPool constantPool = javaClass.getConstantPool();
        ConstantPoolGen constantPoolGen = new ConstantPoolGen(constantPool);
        for (Method method : javaClass.getMethods()) {
            if (method.getCode() == null) {
                continue;
            }
            // 补充StackMapTable（Code属性内）中的类引用：局部变量/操作数栈中的对象类型也指向CONSTANT_Class，
            // 类加载校验时会解析这些类型，不能因为指令中未直接出现而漏采
            addStackMapReferencedClassNames(method.getCode().getStackMap(), constantPool, referencedClassSet);
            MethodGen methodGen = new MethodGen(method, javaClass.getClassName(), constantPoolGen);
            if (methodGen.getInstructionList() == null) {
                continue;
            }
            for (Instruction instruction : methodGen.getInstructionList().getInstructions()) {
                if (!(instruction instanceof CPInstruction)) {
                    continue;
                }
                int constantIndex = ((CPInstruction) instruction).getIndex();
                Constant constant;
                try {
                    constant = constantPool.getConstant(constantIndex);
                } catch (ClassFormatException e) {
                    continue;
                }
                if (constant instanceof ConstantClass) {
                    addClassToPositionSet(constantPool.constantToString(constant), referencedClassSet);
                    continue;
                }
                int tag = constant.getTag();
                if (tag != Const.CONSTANT_Fieldref && tag != Const.CONSTANT_Methodref
                        && tag != Const.CONSTANT_InterfaceMethodref) {
                    continue;
                }
                int classIndex = ((ConstantCP) constant).getClassIndex();
                try {
                    Constant classConstant = constantPool.getConstant(classIndex);
                    if (classConstant instanceof ConstantClass) {
                        addClassToPositionSet(constantPool.constantToString(classConstant), referencedClassSet);
                    }
                } catch (ClassFormatException e) {
                    // 常量池异常，跳过
                }
            }
            // 补充StackMapTable（Code属性内）中的类引用：局部变量/操作数栈中的对象类型也指向CONSTANT_Class，
            // 类加载校验时会解析这些类型，不能因为指令中未直接出现而漏采
            addStackMapReferencedClassNames(method.getCode().getStackMap(), constantPool, referencedClassSet);
        }
        // 补充class属性中的类引用（InnerClasses/EnclosingMethod/BootstrapMethods/NestHost/NestMembers/PermittedSubclasses）
        // 这些引用不一定出现在指令中，但对兼容性检查仍有意义，不能因只扫描指令而漏掉
        collectAttributeReferencedClassNames(referencedClassSet, constantPool);
        return referencedClassSet;
    }

    // 收集StackMapTable中的对象类型引用
    private void addStackMapReferencedClassNames(StackMap stackMap, ConstantPool constantPool,
                                                 Set<String> referencedClassSet) {
        if (stackMap == null || stackMap.getStackMap() == null) {
            return;
        }
        for (StackMapEntry stackMapEntry : stackMap.getStackMap()) {
            if (stackMapEntry == null) {
                continue;
            }
            addStackMapTypes(stackMapEntry.getTypesOfLocals(), constantPool, referencedClassSet);
            addStackMapTypes(stackMapEntry.getTypesOfStackItems(), constantPool, referencedClassSet);
        }
    }

    private void addStackMapTypes(StackMapType[] stackMapTypes, ConstantPool constantPool,
                                  Set<String> referencedClassSet) {
        if (stackMapTypes == null) {
            return;
        }
        for (StackMapType stackMapType : stackMapTypes) {
            if (stackMapType == null || stackMapType.getType() != Const.ITEM_Object) {
                // ITEM_Object 的index指向CONSTANT_Class；ITEM_Uninitialized的index是字节码偏移，不能当作类下标
                continue;
            }
            addClassIndex(constantPool, stackMapType.getIndex(), referencedClassSet);
        }
    }

    // 收集 class 属性中的类引用
    private void collectAttributeReferencedClassNames(Set<String> referencedClassSet, ConstantPool constantPool) {
        Attribute[] attributes = javaClass.getAttributes();
        if (attributes == null) {
            return;
        }
        for (Attribute attribute : attributes) {
            if (attribute instanceof InnerClasses) {
                InnerClass[] innerClasses = ((InnerClasses) attribute).getInnerClasses();
                if (innerClasses == null) {
                    continue;
                }
                for (InnerClass innerClass : innerClasses) {
                    if (innerClass == null) {
                        continue;
                    }
                    addClassIndex(constantPool, innerClass.getInnerClassIndex(), referencedClassSet);
                    addClassIndex(constantPool, innerClass.getOuterClassIndex(), referencedClassSet);
                }
            } else if (attribute instanceof EnclosingMethod) {
                EnclosingMethod enclosingMethod = (EnclosingMethod) attribute;
                addClassIndex(constantPool, enclosingMethod.getEnclosingClassIndex(), referencedClassSet);
                addNameAndTypeDescriptorTypes(constantPool, enclosingMethod.getEnclosingMethodIndex(), referencedClassSet);
            } else if (attribute instanceof BootstrapMethods) {
                BootstrapMethod[] bootstrapMethods = ((BootstrapMethods) attribute).getBootstrapMethods();
                if (bootstrapMethods == null) {
                    continue;
                }
                for (BootstrapMethod bootstrapMethod : bootstrapMethods) {
                    if (bootstrapMethod == null) {
                        continue;
                    }
                    addConstantIndex(constantPool, bootstrapMethod.getBootstrapMethodRef(), referencedClassSet);
                    int[] argumentIndices = bootstrapMethod.getBootstrapArguments();
                    if (argumentIndices == null) {
                        continue;
                    }
                    for (int argumentIndex : argumentIndices) {
                        addConstantIndex(constantPool, argumentIndex, referencedClassSet);
                    }
                }
            } else if (attribute instanceof NestHost) {
                addClassIndex(constantPool, ((NestHost) attribute).getHostClassIndex(), referencedClassSet);
            } else if (attribute instanceof NestMembers) {
                int[] classIndices = ((NestMembers) attribute).getClasses();
                if (classIndices == null) {
                    continue;
                }
                for (int classIndex : classIndices) {
                    addClassIndex(constantPool, classIndex, referencedClassSet);
                }
            } else if (attribute instanceof PermittedSubclasses) {
                int[] classIndices = ((PermittedSubclasses) attribute).getClasses();
                if (classIndices == null) {
                    continue;
                }
                for (int classIndex : classIndices) {
                    addClassIndex(constantPool, classIndex, referencedClassSet);
                }
            }
        }
    }

    // 按常量池下标补充类引用（支持 Class/Fieldref/Methodref/MethodHandle/MethodType/InvokeDynamic/Dynamic）
    private void addConstantIndex(ConstantPool constantPool, int index, Set<String> referencedClassSet) {
        if (index <= 0) {
            return;
        }
        Constant constant;
        try {
            constant = constantPool.getConstant(index);
        } catch (Exception e) {
            return;
        }
        if (constant == null) {
            return;
        }
        if (constant instanceof ConstantClass) {
            addClassToPositionSet(constantPool.constantToString(constant), referencedClassSet);
            return;
        }
        if (constant instanceof ConstantMethodHandle) {
            addConstantIndex(constantPool, ((ConstantMethodHandle) constant).getReferenceIndex(), referencedClassSet);
            return;
        }
        if (constant instanceof ConstantMethodType) {
            addDescriptorTypes(constantPool, ((ConstantMethodType) constant).getDescriptorIndex(), referencedClassSet);
            return;
        }
        if (constant instanceof ConstantInvokeDynamic) {
            addNameAndTypeDescriptorTypes(constantPool, ((ConstantInvokeDynamic) constant).getNameAndTypeIndex(), referencedClassSet);
            return;
        }
        if (constant instanceof ConstantDynamic) {
            addNameAndTypeDescriptorTypes(constantPool, ((ConstantDynamic) constant).getNameAndTypeIndex(), referencedClassSet);
            return;
        }
        int tag = constant.getTag();
        if (tag == Const.CONSTANT_Fieldref || tag == Const.CONSTANT_Methodref
                || tag == Const.CONSTANT_InterfaceMethodref) {
            addClassIndex(constantPool, ((ConstantCP) constant).getClassIndex(), referencedClassSet);
        }
    }

    private void addClassIndex(ConstantPool constantPool, int classIndex, Set<String> referencedClassSet) {
        if (classIndex <= 0) {
            return;
        }
        try {
            Constant constant = constantPool.getConstant(classIndex);
            if (constant instanceof ConstantClass) {
                addClassToPositionSet(constantPool.constantToString(constant), referencedClassSet);
            }
        } catch (Exception ignore) {
            // 常量池异常，跳过
        }
    }

    private void addNameAndTypeDescriptorTypes(ConstantPool constantPool, int nameAndTypeIndex, Set<String> referencedClassSet) {
        if (nameAndTypeIndex <= 0) {
            return;
        }
        try {
            Constant constant = constantPool.getConstant(nameAndTypeIndex);
            if (constant instanceof ConstantNameAndType) {
                addDescriptorTypes(constantPool, ((ConstantNameAndType) constant).getSignatureIndex(), referencedClassSet);
            }
        } catch (Exception ignore) {
            // 常量池异常，跳过
        }
    }

    // 从方法/字段描述符中提取类名（Lxxx; 形式）
    private void addDescriptorTypes(ConstantPool constantPool, int descriptorIndex, Set<String> referencedClassSet) {
        if (descriptorIndex <= 0) {
            return;
        }
        try {
            Constant constant = constantPool.getConstant(descriptorIndex);
            if (constant == null) {
                return;
            }
            String descriptor = constantPool.constantToString(constant);
            int start = 0;
            while ((start = descriptor.indexOf('L', start)) >= 0) {
                int end = descriptor.indexOf(';', start);
                if (end <= start + 1) {
                    break;
                }
                String className = descriptor.substring(start + 1, end).replace('/', '.');
                addClassToPositionSet(className, referencedClassSet);
                start = end + 1;
            }
        } catch (Exception ignore) {
            // 描述符异常，跳过
        }
    }

    /*
        生成被引用类按引用位置的分桶结果
        key     引用位置（ClassReferencePositionEnum.getPosition()）
        value   对应位置引用的类名集合
     */
    private Map<String, Set<String>> genPositionClassMap(Set<String> referencedClassSet, Set<String> annotationTypeSet,
                                                        Set<String> supertypeSet, Set<String> fieldTypeSet, Set<String> methodSignatureSet,
                                                        Set<String> annotationClassValueSet) {
        Map<String, Set<String>> positionClassMap = new HashMap<>();
        positionClassMap.put(ClassReferencePositionEnum.CRPE_ANNOTATION.getPosition(), annotationTypeSet);
        positionClassMap.put(ClassReferencePositionEnum.CRPE_SUPERTYPE.getPosition(), supertypeSet);
        positionClassMap.put(ClassReferencePositionEnum.CRPE_FIELD_TYPE.getPosition(), fieldTypeSet);
        positionClassMap.put(ClassReferencePositionEnum.CRPE_METHOD_SIGNATURE.getPosition(), methodSignatureSet);

        // 方法体（常量池中未被以上位置覆盖的引用；注解类型不在常量池的Class条目中，单独判断）
        Set<String> methodBodySet = new HashSet<>(referencedClassSet);
        methodBodySet.removeAll(supertypeSet);
        methodBodySet.removeAll(fieldTypeSet);
        methodBodySet.removeAll(methodSignatureSet);
        // 注解属性值中的class类型属于注解引用位置，不计入方法体
        methodBodySet.removeAll(annotationClassValueSet);
        positionClassMap.put(ClassReferencePositionEnum.CRPE_METHOD_BODY.getPosition(), methodBodySet);

        return positionClassMap;
    }

    // 记录注解引用的类：注解类型 + 注解属性值中的class/enum类型
    private void recordAnnotationReferencedClass(AnnotationEntry[] annotationEntries, Set<String> annotationTypeSet, Set<String> annotationClassValueSet) {
        JavaCG2AnnotationUtil.recordAllAnnotationType(annotationEntries, annotationTypeSet);
        JavaCG2AnnotationUtil.recordAllAnnotationClassValue(annotationEntries, annotationClassValueSet);
    }

    // 添加类泛型签名中的类型（类型参数上界、父类、接口）
    private void addGenericSignatureTypes4Class(Set<String> positionSet) {
        Signature signature = JavaCG2ByteCodeUtil.getSignatureOfClass(javaClass);
        if (signature == null || StringUtils.isBlank(signature.getSignature())) {
            return;
        }
        try {
            SignatureAttribute.ClassSignature classSignature = SignatureAttribute.toClassSignature(signature.getSignature());
            addTypeParameters(classSignature.getParameters(), positionSet);
            addSignatureType(classSignature.getSuperClass(), positionSet);
            for (SignatureAttribute.ClassType interfaceType : classSignature.getInterfaces()) {
                addSignatureType(interfaceType, positionSet);
            }
        } catch (BadBytecode e) {
            logger.debug("解析类泛型签名失败 {} {}", javaClass.getClassName(), e.getMessage());
        }
    }

    // 添加字段泛型签名中的类型
    private void addGenericSignatureType4Field(Field field, Set<String> positionSet) {
        String genericSignature = field.getGenericSignature();
        if (StringUtils.isBlank(genericSignature)) {
            return;
        }
        try {
            addSignatureType(SignatureAttribute.toFieldSignature(genericSignature), positionSet);
        } catch (BadBytecode e) {
            logger.debug("解析字段泛型签名失败 {} {} {}", javaClass.getClassName(), field.getName(), e.getMessage());
        }
    }

    // 添加方法泛型签名中的类型（类型参数上界、参数、返回、异常）
    private void addGenericSignatureType4Method(Method method, Set<String> positionSet) {
        String genericSignature = method.getGenericSignature();
        if (StringUtils.isBlank(genericSignature)) {
            return;
        }
        try {
            SignatureAttribute.MethodSignature methodSignature = SignatureAttribute.toMethodSignature(genericSignature);
            addTypeParameters(methodSignature.getTypeParameters(), positionSet);
            for (SignatureAttribute.Type parameterType : methodSignature.getParameterTypes()) {
                addSignatureType(parameterType, positionSet);
            }
            addSignatureType(methodSignature.getReturnType(), positionSet);
            for (SignatureAttribute.ObjectType exceptionType : methodSignature.getExceptionTypes()) {
                addSignatureType(exceptionType, positionSet);
            }
        } catch (BadBytecode e) {
            logger.debug("解析方法泛型签名失败 {} {} {}", javaClass.getClassName(), method.getName(), e.getMessage());
        }
    }

    // 添加泛型类型参数的上界
    private void addTypeParameters(SignatureAttribute.TypeParameter[] typeParameters, Set<String> positionSet) {
        if (typeParameters == null) {
            return;
        }
        for (SignatureAttribute.TypeParameter typeParameter : typeParameters) {
            addSignatureType(typeParameter.getClassBound(), positionSet);
            if (typeParameter.getInterfaceBound() != null) {
                for (SignatureAttribute.ObjectType interfaceBound : typeParameter.getInterfaceBound()) {
                    addSignatureType(interfaceBound, positionSet);
                }
            }
        }
    }

    // 递归添加泛型签名类型中的类
    private void addSignatureType(SignatureAttribute.Type type, Set<String> positionSet) {
        if (type == null) {
            return;
        }
        if (type instanceof SignatureAttribute.ClassType) {
            SignatureAttribute.ClassType classType = (SignatureAttribute.ClassType) type;
            addClassToPositionSet(getSignatureClassName(classType), positionSet);
            if (classType.getTypeArguments() != null) {
                for (SignatureAttribute.TypeArgument typeArgument : classType.getTypeArguments()) {
                    if (typeArgument.getType() != null) {
                        addSignatureType(typeArgument.getType(), positionSet);
                    }
                }
            }
            return;
        }
        if (type instanceof SignatureAttribute.ArrayType) {
            addSignatureType(((SignatureAttribute.ArrayType) type).getComponentType(), positionSet);
        }
        // TypeVariable、BaseType 本身不是类引用，不需要记录
    }

    // 获取泛型签名中的完整类名（处理内部类）
    private String getSignatureClassName(SignatureAttribute.ClassType classType) {
        SignatureAttribute.ClassType declaringClass = classType.getDeclaringClass();
        if (declaringClass == null) {
            return classType.getName();
        }
        // JVM Signature 中嵌套类用 "." 分隔，二进制名应使用 "$"；
        // classType.getName() 可能返回 "WrappedCollection.WrappedIterator" 形式，取最后一段再拼接到外层类
        String innerName = classType.getName();
        int lastDotIndex = innerName.lastIndexOf('.');
        if (lastDotIndex >= 0) {
            innerName = innerName.substring(lastDotIndex + 1);
        }
        return getSignatureClassName(declaringClass) + "$" + innerName;
    }

    // 将类型字符串（类名或数组形式类名）归一化后加入位置集合（跳过void、Object类、基本类型与数组）
    private void addClassToPositionSet(String typeName, Set<String> positionSet) {
        if (StringUtils.isBlank(typeName)) {
            return;
        }
        /*
            归一化数组：
            - JVM描述符形式（如 [Ljava/lang/String;、[I）由 removeArrayInClassName 处理；
            - BCEL Type.toString() 形式（如 java.lang.String[]）需要额外去掉末尾的[]。
            数组归一化为元素类型，避免写入非类类型，同时保留元素类型的引用。
         */
        String className = JavaCG2ClassMethodUtil.removeArrayInClassName(typeName);
        if (className.indexOf(JavaCG2Constants.FLAG_ARRAY) >= 0) {
            className = JavaCG2ClassMethodUtil.removeAllArrayFlag(className);
        }
        if (StringUtils.isBlank(className) || JavaCG2ClassMethodUtil.isObjectClass(className)) {
            return;
        }
        // void 不是类，不写入class_reference
        if (JavaCG2CommonNameConstants.RETURN_TYPE_VOID.equals(className)) {
            return;
        }
        JavaCG2ConstantTypeEnum javaCG2ConstantTypeEnum = JavaCG2ConstantTypeEnum.getFromType(className);
        if (javaCG2ConstantTypeEnum != null && javaCG2ConstantTypeEnum.isPrimitive()) {
            return;
        }
        positionSet.add(className);
    }

    // 生成被引用类的引用位置字符串（多值以,分隔，保持枚举定义顺序）
    private String genReferencePosition(String referencedClass, Map<String, Set<String>> positionClassMap) {
        StringBuilder positionBuilder = new StringBuilder();
        for (ClassReferencePositionEnum positionEnum : ClassReferencePositionEnum.values()) {
            Set<String> classSet = positionClassMap.get(positionEnum.getPosition());
            if (classSet != null && classSet.contains(referencedClass)) {
                if (positionBuilder.length() > 0) {
                    positionBuilder.append(JavaCG2Constants.FLAG_COMMA);
                }
                positionBuilder.append(positionEnum.getPosition());
            }
        }
        return positionBuilder.toString();
    }

    // 使用Jar兼容性检查模式，仅解析基础信息时的处理
    public void parseCompatibilityMode(boolean duplicateClass) throws IOException {
        // 记录类之间引用关系
        recordReferencedClass(duplicateClass);

        for (Method method : javaClass.getMethods()) {
            // 生成格式化后的方法参数
            String methodArgTypes = JavaCG2ClassMethodUtil.genArgTypeStr(method.getArgumentTypes());
            // 生成格式化后的完整方法
            String fullMethod = JavaCG2ClassMethodUtil.formatFullMethod(className, method.getName(), methodArgTypes);

            if (javaCG2ElManager.checkIgnoreParseMethod(fullMethod)) {
                logger.debug("使用Jar兼容性检查模式，需要跳过解析方法 {}", fullMethod);
                continue;
            }

            methodNumCounter.addAndGet();

            String methodReturnTypeStr = method.getReturnType().toString();
            // 记录方法名+参数类型+返回类型
            String methodNameArgsReturnType = JavaCG2ClassMethodUtil.genFullMethodWithReturnType(method.getName() + methodArgTypes, methodReturnTypeStr);
            if (duplicateClass) {
                recordMethodInfo(dupMethodInfoWriter, method, fullMethod, false);
            }
            if (handledMethodNameArgsReturnTypeSet.add(methodNameArgsReturnType)) {
                // 记录方法信息
                recordMethodInfo(methodInfoWriter, method, fullMethod, false);
            } else {
                // 出现方法名+参数类型+返回类型均相同的方法
                logger.warn("使用Jar兼容性检查模式，出现方法名+参数类型+返回类型均相同的方法 {} {}", fullMethod, methodNameArgsReturnType);
            }
        }

        // 处理字段
        Writer usedFieldInfoWriter = duplicateClass ? dupFieldInfoWriter : fieldInfoWriter;
        for (Field field : javaClass.getFields()) {
            // 记录字段信息
            recordFieldInfo(usedFieldInfoWriter, field, false, false, false);
        }
    }

    // 处理非重复的类
    public boolean handleClass() throws IOException {
        // 记录类之间引用关系
        recordReferencedClass(false);

        // 记录类上的注解信息
        JavaCG2AnnotationUtil.writeAnnotationInfo(classAnnotationWriter, javaClass.getAnnotationEntries(), annotationAttributesFormatter, className);

        if (javaCG2ConfInfo.isFirstParseInitMethodType()) {
            for (Method method : javaClass.getMethods()) {
                // 解析构造函数
                if (JavaCG2ClassMethodUtil.isInitMethod(method.getName()) &&
                        !parseInitMethod(method)) {
                    return false;
                }
            }
        }

        /*
            记录当前类非静态的字段名称及类型Map
            key     字段名称
            value   字段类型
         */
        Map<String, JavaCG2Type> nonStaticFieldNameTypeMap = new HashMap<>();

        /*
            记录当前类非静态的字段名称及集合类型中的泛型类型Map
            key     字段名称
            value   集合类型中的泛型类型
         */
        Map<String, List<JavaCG2GenericsType>> nonStaticFieldNameGenericsTypeMap = new HashMap<>();

        /*
            记录当前类的static、final字段名称及初始化方法call_id的Map
            key     当前类的static、final字段名称
            value   对应的方法调用指令位置及被调用方法列表
         */
        Map<String, List<InvokeInstructionPosAndCallee>> sfFieldInvokeInstructionMap = new HashMap<>();

        /*
            记录当前类的static、final字段名称及对应的类型的Map
            key     当前类的static、final字段名称
            value   当前类的static、final字段类型
         */
        Map<String, Type> staticFinalFieldNameTypeMap = new HashMap<>();

        // 存在get方法的字段名称Set
        Set<String> fieldWithGetMethodNameSet = new HashSet<>();

        // 存在set方法的字段名称Set
        Set<String> fieldWithSetMethodNameSet = new HashSet<>();

        // 预处理字段
        for (Field field : javaClass.getFields()) {
            preHandleField(field, nonStaticFieldNameTypeMap, nonStaticFieldNameGenericsTypeMap, sfFieldInvokeInstructionMap, staticFinalFieldNameTypeMap);
        }

        // 处理方法
        for (Method method : javaClass.getMethods()) {
            if (!handleMethod(method, nonStaticFieldNameTypeMap, nonStaticFieldNameGenericsTypeMap, sfFieldInvokeInstructionMap, staticFinalFieldNameTypeMap,
                    fieldWithGetMethodNameSet, fieldWithSetMethodNameSet)) {
                return false;
            }
        }

        // 处理字段
        for (Field field : javaClass.getFields()) {
            handleField(field, nonStaticFieldNameGenericsTypeMap, fieldWithGetMethodNameSet, fieldWithSetMethodNameSet);
        }
        return true;
    }

    // 处理重复类
    public void handleDuplicateClass() throws IOException {
        // 记录类之间引用关系
        recordReferencedClass(true);

        // 处理方法
        for (Method method : javaClass.getMethods()) {
            String fullMethod = JavaCG2ClassMethodUtil.formatFullMethod(className, method.getName(), method.getArgumentTypes());
            recordMethodInfo(dupMethodInfoWriter, method, fullMethod, false);
        }

        // 处理字段
        for (Field field : javaClass.getFields()) {
            // 记录字段信息
            recordFieldInfo(dupFieldInfoWriter, field, false, false, false);
        }
    }

    // 解析构造函数
    private boolean parseInitMethod(Method method) {
        MethodGen mg = new MethodGen(method, className, cpg);
        String callerFullMethod = JavaCG2ClassMethodUtil.formatFullMethod(className, method.getName(), method.getArgumentTypes());
        MethodHandler4TypeAndValue methodHandler4TypeAndValue = new MethodHandler4TypeAndValue(method, mg, javaClass, callerFullMethod, javaCG2InputAndOutput);
        methodHandler4TypeAndValue.setFailCounter(failCounter);
        methodHandler4TypeAndValue.setRecordFieldPossibleTypeFlag(true);
        methodHandler4TypeAndValue.setUseFieldPossibleTypeFlag(false);
        methodHandler4TypeAndValue.setAnalyseFieldRelationshipFlag(false);
        methodHandler4TypeAndValue.setOnlyAnalyseReturnTypeFlag(false);
        methodHandler4TypeAndValue.setNonStaticFieldPossibleTypes(nonStaticFieldPossibleTypes);

        return methodHandler4TypeAndValue.handleMethod();
    }

    // 预处理字段
    private void preHandleField(Field field,
                                Map<String, JavaCG2Type> nonStaticFieldNameTypeMap,
                                Map<String, List<JavaCG2GenericsType>> nonStaticFieldNameGenericsTypeMap,
                                Map<String, List<InvokeInstructionPosAndCallee>> sfFieldInvokeInstructionMap,
                                Map<String, Type> staticFinalFieldNameTypeMap) {
        String fieldName = field.getName();
        Type fieldType = field.getType();

        if (javaCG2ConfInfo.isParseMethodCallTypeValue() && field.isStatic() && field.isFinal()) {
            // 处理static、final字段
            sfFieldInvokeInstructionMap.put(fieldName, new ArrayList<>(1));
            staticFinalFieldNameTypeMap.put(fieldName, fieldType);
        }

        if (!field.isStatic()) {
            // 处理非静态字段
            try {
                String fieldGenericSignature = field.getGenericSignature();
                if (fieldGenericSignature != null) {
                    SignatureAttribute.ObjectType javassistFieldType = SignatureAttribute.toFieldSignature(fieldGenericSignature);
                    List<JavaCG2GenericsType> fieldGenericsTypeList = new ArrayList<>();
                    // 解析字段定义中的泛型类型
                    JavaCG2GenericsTypeUtil.parseTypeDefineGenericsType(javassistFieldType, false, fieldGenericsTypeList);
                    if (!fieldGenericsTypeList.isEmpty()) {
                        nonStaticFieldNameGenericsTypeMap.put(fieldName, fieldGenericsTypeList);
                    }
                }
            } catch (BadBytecode e) {
                logger.error("处理字段出现异常 {} {}", className, fieldName, e);
            }

            JavaCG2Type javaCG2Type = JavaCG2ByteCodeUtil.genJavaCG2Type(field.getType());
            nonStaticFieldNameTypeMap.put(fieldName, javaCG2Type);
        }
    }

    // 处理字段
    private void handleField(Field field, Map<String, List<JavaCG2GenericsType>> nonStaticFieldNameGenericsTypeMap,
                             Set<String> fieldWithGetMethodNameSet, Set<String> fieldWithSetMethodNameSet) throws IOException {
        String fieldName = field.getName();
        JavaCG2Type javaCG2Type = JavaCG2ByteCodeUtil.genJavaCG2Type(field.getType());
        // 判断当前字段是否存在对应的get/set方法
        boolean existsGetMethod = fieldWithGetMethodNameSet.contains(fieldName);
        boolean existsSetMethod = fieldWithSetMethodNameSet.contains(fieldName);

        boolean existsGenericsType = false;
        if (!field.isStatic()) {
            // 当前字段为非静态字段，判断是否为涉及泛型类型的集合
            List<JavaCG2GenericsType> fieldGenericsTypeList = nonStaticFieldNameGenericsTypeMap.get(fieldName);
            if (fieldGenericsTypeList != null) {
                // 当前字段为涉及泛型类型的集合
                existsGenericsType = true;
                // 记录非静态字段集合中涉及的泛型类型
                JavaCG2FileUtil.write2FileWithTab(fieldGenericsTypeWriter,
                        className,
                        fieldName,
                        JavaCG2Constants.FILE_KEY_CLASS_TYPE,
                        JavaCG2ByteCodeUtil.genGenericsTypeStr4Fixed(javaCG2Type));

                int genericsSeq = 0;
                for (JavaCG2GenericsType fieldGenericsType : fieldGenericsTypeList) {
                    JavaCG2FileUtil.write2FileWithTab(fieldGenericsTypeWriter,
                            className,
                            fieldName,
                            JavaCG2Constants.FILE_KEY_GENERICS_TYPE,
                            JavaCG2GenericsTypeUtil.genGenericsTypeStr(genericsSeq, fieldGenericsType));
                    genericsSeq++;
                }
            }

            // 获取属于Spring Bean的字段类型（Spring依赖注入字段解析不依赖符号执行，始终执行）
            List<String> springBeanTypeList = useSpringBeanByAnnotationHandler.getSpringBeanTypeList(className, fieldName);
            // 仅当只能找到一个对应的Bean时才记录Spring依赖注入字段信息
            if (springBeanTypeList.size() == 1) {
                JavaCG2FileUtil.write2FileWithTab(springDIFieldWriter,
                        className,
                        javaCG2Type.getType(),
                        fieldName,
                        springBeanTypeList.get(0));
            }
        }

        // 记录字段信息
        recordFieldInfo(fieldInfoWriter, field, existsGetMethod, existsSetMethod, existsGenericsType);

        // 记录字段上的注解信息
        JavaCG2AnnotationUtil.writeAnnotationInfo(fieldAnnotationWriter, field.getAnnotationEntries(), annotationAttributesFormatter, className, fieldName);
    }

    // 记录字段信息
    private void recordFieldInfo(Writer usedFieldInfoWriter, Field field, boolean existsGetMethod, boolean existsSetMethod, boolean existsGenericsType) throws IOException {
        String fieldName = field.getName();
        JavaCG2Type javaCG2Type = JavaCG2ByteCodeUtil.genJavaCG2Type(field.getType());
        String fieldModifiers = JavaCG2ByteCodeUtil.getModifiersString(field.getAccessFlags());
        String primitiveType = JavaCG2YesNoEnum.parseStrValue(JavaCG2ConstantTypeEnum.isPrimitiveType(javaCG2Type.getType()));
        String staticFlag = JavaCG2YesNoEnum.parseStrValue(field.isStatic());
        String finalFlag = JavaCG2YesNoEnum.parseStrValue(field.isFinal());

        JavaCG2FileUtil.write2FileWithTab(usedFieldInfoWriter,
                className,
                fieldName,
                javaCG2Type.getType(),
                String.valueOf(javaCG2Type.getArrayDimensions()),
                JavaCG2ClassMethodUtil.getClassCategory(javaCG2Type.getType()),
                fieldModifiers,
                primitiveType,
                staticFlag,
                finalFlag,
                JavaCG2YesNoEnum.parseStrValue(existsGetMethod),
                JavaCG2YesNoEnum.parseStrValue(existsSetMethod),
                JavaCG2YesNoEnum.parseStrValue(existsGenericsType),
                String.valueOf(classJarNum));
    }

    /**
     * 处理方法
     *
     * @param method
     * @param nonStaticFieldNameTypeMap
     * @param nonStaticFieldNameGenericsTypeMap
     * @param sfFieldInvokeInstructionMap
     * @param staticFinalFieldNameTypeMap
     * @param fieldWithGetMethodNameSet
     * @param fieldWithSetMethodNameSet
     * @return false: 处理失败 true: 处理成功
     */
    private boolean handleMethod(Method method,
                                 Map<String, JavaCG2Type> nonStaticFieldNameTypeMap,
                                 Map<String, List<JavaCG2GenericsType>> nonStaticFieldNameGenericsTypeMap,
                                 Map<String, List<InvokeInstructionPosAndCallee>> sfFieldInvokeInstructionMap,
                                 Map<String, Type> staticFinalFieldNameTypeMap,
                                 Set<String> fieldWithGetMethodNameSet,
                                 Set<String> fieldWithSetMethodNameSet) throws IOException {
        // 生成格式化后的方法参数
        String methodArgTypes = JavaCG2ClassMethodUtil.genArgTypeStr(method.getArgumentTypes());
        // 生成格式化后的完整方法
        String fullMethod = JavaCG2ClassMethodUtil.formatFullMethod(className, method.getName(), methodArgTypes);

        if (javaCG2ElManager.checkIgnoreParseMethod(fullMethod)) {
            logger.debug("需要跳过解析方法 {}", fullMethod);
            return true;
        }

        methodNumCounter.addAndGet();

        long startTime = 0;
        if (logMethodSpendTime) {
            startTime = System.currentTimeMillis();
            // 记录当前处理的类名、方法
            logMethodSpendTimeWriter.write(classFileName + JavaCG2Constants.FLAG_TAB + fullMethod);
        }

        logger.debug("处理Method: {}", fullMethod);

        String methodReturnTypeStr = method.getReturnType().toString();
        boolean returnExistsGenericsType = false;
        Set<Integer> methodArgsGenericsTypeSeqSet = new HashSet<>();
        String methodGenericSignature = method.getGenericSignature();
        if (methodGenericSignature != null) {
            try {
                SignatureAttribute.MethodSignature methodSignature = SignatureAttribute.toMethodSignature(methodGenericSignature);
                // 记录方法返回泛型类型
                returnExistsGenericsType = recordMethodReturnGenericsType(fullMethod, methodReturnTypeStr, method.getReturnType(), methodSignature);

                // 记录方法参数中泛型类型
                recordMethodArgsGenericsType(fullMethod, methodReturnTypeStr, method.getArgumentTypes(), methodSignature, methodArgsGenericsTypeSeqSet);
            } catch (BadBytecode e) {
                logger.error("处理方法签名出现异常 {}", fullMethod, e);
            }
        }

        // 记录方法名+参数类型+返回类型
        String methodNameArgsReturnType = JavaCG2ClassMethodUtil.genFullMethodWithReturnType(method.getName() + methodArgTypes, methodReturnTypeStr);
        if (handledMethodNameArgsReturnTypeSet.add(methodNameArgsReturnType)) {
            // 记录方法信息
            recordMethodInfo(methodInfoWriter, method, fullMethod, returnExistsGenericsType);
        } else {
            // 出现方法名+参数类型+返回类型均相同的方法
            logger.warn("出现方法名+参数类型+返回类型均相同的方法 {} {}", fullMethod, methodNameArgsReturnType);
        }

        MethodGen mg = new MethodGen(method, className, cpg);
        recordMethodArgument(fullMethod, methodReturnTypeStr, mg, methodArgsGenericsTypeSeqSet);

        // 处理方法调用，这里不判断当前方法调用是否需要忽略
        MethodHandler4Invoke methodHandler4Invoke = new MethodHandler4Invoke(method,
                mg,
                javaClass,
                javaCG2InputAndOutput,
                methodArgTypes,
                fullMethod,
                useSpringBeanByAnnotationHandler,
                callIdCounter,
                classJarNum);
        methodHandler4Invoke.setFailCounter(failCounter);
        methodHandler4Invoke.setRunnableImplClassMap(runnableImplClassMap);
        methodHandler4Invoke.setCallableImplClassMap(callableImplClassMap);
        methodHandler4Invoke.setTransactionCallbackImplClassMap(transactionCallbackImplClassMap);
        methodHandler4Invoke.setTransactionCallbackWithoutResultChildClassMap(transactionCallbackWithoutResultChildClassMap);
        methodHandler4Invoke.setThreadChildClassMap(threadChildClassMap);
        methodHandler4Invoke.setExtensionsManager(extensionsManager);
        methodHandler4Invoke.setMethodCallWriter(methodCallWriter);
        methodHandler4Invoke.setMethodCallRawCalleeWriter(methodCallRawCalleeWriter);
        methodHandler4Invoke.setLambdaMethodInfoWriter(lambdaMethodInfoWriter);
        methodHandler4Invoke.setMethodAnnotationWriter(methodAnnotationWriter);
        methodHandler4Invoke.setMethodArgAnnotationWriter(methodArgAnnotationWriter);
        methodHandler4Invoke.setMethodLineNumberWriter(methodLineNumberWriter);
        methodHandler4Invoke.setClassAndJarNum(classAndJarNum);
        methodHandler4Invoke.setFieldUsageOtherWriter(fieldUsageOtherWriter);

        // 异常处理信息相关Writer在所有模式下设置（method_catch/finally/throw不依赖类型与值解析）
        methodHandler4Invoke.setMethodCatchWriter(methodCatchWriter);
        methodHandler4Invoke.setMethodFinallyWriter(methodFinallyWriter);
        methodHandler4Invoke.setMethodThrowWriter(methodThrowWriter);

        if (javaCG2ConfInfo.isParseMethodCallTypeValue()) {
            methodHandler4Invoke.setParseMethodCallTypeValueFlag(true);
            methodHandler4Invoke.setEnumInitArgFieldWriter(enumInitArgFieldWriter);
            methodHandler4Invoke.setEnumInitAssignInfoWriter(enumInitAssignInfoWriter);
            methodHandler4Invoke.setMethodCallInfoWriter(methodCallInfoWriter);
            methodHandler4Invoke.setMethodCallMethodCallReturnWriter(methodCallMethodCallReturnWriter);
            methodHandler4Invoke.setMethodCallStaticFieldWriter(methodCallStaticFieldWriter);
            methodHandler4Invoke.setMethodCallNonStaticFieldWriter(methodCallNonStaticFieldWriter);
            methodHandler4Invoke.setMethodCallFieldActualTypeWriter(methodCallFieldActualTypeWriter);
            methodHandler4Invoke.setMethodCallStaticFieldMCRWriter(methodCallStaticFieldMCRWriter);
            methodHandler4Invoke.setMethodReturnArgSeqWriter(methodReturnArgSeqWriter);
            methodHandler4Invoke.setMethodReturnCallIdWriter(methodReturnCallIdWriter);
            methodHandler4Invoke.setStaticFinalFieldMethodCallIdWriter(staticFinalFieldMethodCallIdWriter);
            methodHandler4Invoke.setGetMethodWriter(getMethodWriter);
            methodHandler4Invoke.setSetMethodWriter(setMethodWriter);
            methodHandler4Invoke.setMethodReturnConstValueWriter(methodReturnConstValueWriter);
            methodHandler4Invoke.setMethodReturnFieldInfoWriter(methodReturnFieldInfoWriter);
            methodHandler4Invoke.setRecordedSetMethodSet(recordedSetMethodSet);
            methodHandler4Invoke.setNonStaticFieldNameTypeMap(nonStaticFieldNameTypeMap);
            methodHandler4Invoke.setNonStaticFieldNameGenericsTypeMap(nonStaticFieldNameGenericsTypeMap);
            methodHandler4Invoke.setFieldWithGetMethodNameSet(fieldWithGetMethodNameSet);
            methodHandler4Invoke.setFieldWithSetMethodNameSet(fieldWithSetMethodNameSet);
            if (JavaCG2CommonNameConstants.METHOD_NAME_CLINIT.equals(method.getName())) {
                // 当前方法为静态代码块
                methodHandler4Invoke.setInClinitMethod(true);
                methodHandler4Invoke.setSfFieldInvokeInstructionMap(sfFieldInvokeInstructionMap);
                methodHandler4Invoke.setStaticFinalFieldNameTypeMap(staticFinalFieldNameTypeMap);
            }
            if (javaCG2ConfInfo.isFirstParseInitMethodType()) {
                methodHandler4Invoke.setNonStaticFieldPossibleTypes(nonStaticFieldPossibleTypes);
            }
            if (javaCG2ConfInfo.isAnalyseFieldRelationship()) {
                methodHandler4Invoke.setFieldRelationshipWriter(fieldRelationshipWriter);
                methodHandler4Invoke.setFieldRelationshipCounter(fieldRelationshipCounter);
            }
        }
        boolean success = methodHandler4Invoke.handleMethod();
        if (logMethodSpendTime) {
            long spendTime = System.currentTimeMillis() - startTime;
            // 记录方法处理耗时
            logMethodSpendTimeWriter.write(JavaCG2Constants.FLAG_TAB + spendTime + JavaCG2Constants.NEW_LINE);
        }
        return success;
    }

    // 记录方法信息
    private void recordMethodInfo(Writer usedMethodInfoWriter, Method method, String fullMethod, boolean returnExistsGenericsType) throws IOException {
        // 获取方法指令的HASH
        Code code = method.getCode();
        String methodInstructionsHash = "";
        if (code != null) {
            String methodCode = MethodCodeInstructionHandler.getMethodCodeStr(method);
            methodInstructionsHash = JavaCG2Util.md5Hex(methodCode);
        }

        JavaCG2Type javaCG2Type = JavaCG2ByteCodeUtil.genJavaCG2Type(method.getReturnType());
        // 记录方法的信息
        JavaCG2FileUtil.write2FileWithTab(usedMethodInfoWriter,
                fullMethod,
                String.valueOf(method.getAccessFlags()),
                javaCG2Type.getType(),
                String.valueOf(javaCG2Type.getArrayDimensions()),
                JavaCG2ClassMethodUtil.getClassCategory(javaCG2Type.getType()),
                JavaCG2YesNoEnum.parseStrValue(returnExistsGenericsType),
                methodInstructionsHash,
                String.valueOf(classJarNum));
    }

    // 记录方法返回泛型类型
    private boolean recordMethodReturnGenericsType(String fullMethod, String methodReturnTypeStr, Type methodReturnType, SignatureAttribute.MethodSignature methodSignature) {
        try {
            SignatureAttribute.Type returnType = methodSignature.getReturnType();
            if (!(returnType instanceof SignatureAttribute.ClassType)) {
                return false;
            }

            SignatureAttribute.ClassType classType = (SignatureAttribute.ClassType) returnType;
            List<JavaCG2GenericsType> methodReturnGenericsTypeList = new ArrayList<>();
            // 解析方法返回中泛型类型，外层处理
            JavaCG2GenericsTypeUtil.parseTypeDefineGenericsType(classType, false, methodReturnGenericsTypeList);
            if (methodReturnGenericsTypeList.isEmpty()) {
                // 未获取到方法返回中泛型类型
                return false;
            }

            // 记录返回类型，序号固定为0
            JavaCG2Type javaCG2Type = JavaCG2ByteCodeUtil.genJavaCG2Type(methodReturnType);
            JavaCG2FileUtil.write2FileWithTab(methodReturnGenericsTypeWriter,
                    fullMethod,
                    methodReturnTypeStr,
                    JavaCG2Constants.FILE_KEY_CLASS_TYPE,
                    JavaCG2ByteCodeUtil.genGenericsTypeStr4Fixed(javaCG2Type));

            // 获取到方法返回中泛型类型，记录
            for (int genericsSeq = 0; genericsSeq < methodReturnGenericsTypeList.size(); genericsSeq++) {
                JavaCG2GenericsType methodReturnGenericsType = methodReturnGenericsTypeList.get(genericsSeq);
                JavaCG2FileUtil.write2FileWithTab(methodReturnGenericsTypeWriter,
                        fullMethod,
                        methodReturnTypeStr,
                        JavaCG2Constants.FILE_KEY_GENERICS_TYPE,
                        JavaCG2GenericsTypeUtil.genGenericsTypeStr(genericsSeq, methodReturnGenericsType));
            }
            return true;
        } catch (Exception e) {
            logger.error("error ", e);
            return false;
        }
    }

    // 记录方法参数中泛型类型
    private void recordMethodArgsGenericsType(String fullMethod, String methodReturnType, Type[] argTypes, SignatureAttribute.MethodSignature methodSignature,
                                              Set<Integer> methodArgsGenericsTypeSeqSet) throws IOException {
        SignatureAttribute.Type[] parameterTypes = methodSignature.getParameterTypes();
        if (ArrayUtils.isEmpty(parameterTypes)) {
            return;
        }
        for (int argSeq = 0; argSeq < parameterTypes.length; argSeq++) {
            SignatureAttribute.Type argType = parameterTypes[argSeq];
            if (!(argType instanceof SignatureAttribute.ClassType)) {
                continue;
            }

            // 当前方法参数存在泛型类型
            methodArgsGenericsTypeSeqSet.add(argSeq);
            SignatureAttribute.ClassType classType = (SignatureAttribute.ClassType) argType;
            List<JavaCG2GenericsType> methodArgsGenericsTypeList = new ArrayList<>();
            // 解析方法参数中泛型类型，外层处理
            JavaCG2GenericsTypeUtil.parseTypeDefineGenericsType(classType, false, methodArgsGenericsTypeList);
            if (methodArgsGenericsTypeList.isEmpty()) {
                // 未获取到方法参数中泛型类型
                continue;
            }

            // 记录参数类型，序号固定为0
            JavaCG2Type javaCG2Type = JavaCG2ByteCodeUtil.genJavaCG2Type(argTypes[argSeq]);
            JavaCG2FileUtil.write2FileWithTab(methodArgGenericsTypeWriter,
                    fullMethod,
                    methodReturnType,
                    String.valueOf(argSeq),
                    JavaCG2Constants.FILE_KEY_CLASS_TYPE,
                    JavaCG2ByteCodeUtil.genGenericsTypeStr4Fixed(javaCG2Type));

            // 获取到方法参数中泛型类型，记录
            for (int genericsSeq = 0; genericsSeq < methodArgsGenericsTypeList.size(); genericsSeq++) {
                JavaCG2GenericsType methodArgsGenericsType = methodArgsGenericsTypeList.get(genericsSeq);
                JavaCG2FileUtil.write2FileWithTab(methodArgGenericsTypeWriter,
                        fullMethod,
                        methodReturnType,
                        String.valueOf(argSeq),
                        JavaCG2Constants.FILE_KEY_GENERICS_TYPE,
                        JavaCG2GenericsTypeUtil.genGenericsTypeStr(genericsSeq, methodArgsGenericsType));
            }
        }
    }

    // 处理方法参数
    private void recordMethodArgument(String fullMethod, String methodReturnType, MethodGen mg, Set<Integer> methodArgsGenericsTypeSeqSet) throws IOException {
        Type[] argTypes = mg.getArgumentTypes();

        for (Attribute attribute : mg.getAttributes()) {
            if (!(attribute instanceof MethodParameters)) {
                continue;
            }
            ConstantPool constantPool = mg.getConstantPool().getConstantPool();
            MethodParameters methodParameters = (MethodParameters) attribute;
            MethodParameter[] parameters = methodParameters.getParameters();
            for (int i = 0; i < parameters.length; i++) {
                String argName = parameters[i].getParameterName(constantPool);
                doRecordMethodArgument(fullMethod, methodReturnType, i, argTypes[i], argName, methodArgsGenericsTypeSeqSet);
            }
            return;
        }

        LocalVariableTable localVariableTable = mg.getLocalVariableTable(mg.getConstantPool());
        for (int i = 0; i < argTypes.length; i++) {
            int argIndex = JavaCG2ByteCodeUtil.getLocalVariableTableIndex(mg, i);
            LocalVariable localVariable = localVariableTable.getLocalVariable(argIndex, 0);
            String argName = (localVariable == null ? "" : localVariable.getName());
            doRecordMethodArgument(fullMethod, methodReturnType, i, argTypes[i], argName, methodArgsGenericsTypeSeqSet);
        }
    }

    private void doRecordMethodArgument(String fullMethod, String methodReturnType, int seq, Type argType, String argName, Set<Integer> methodArgsGenericsTypeSeqSet) throws IOException {
        JavaCG2Type javaCG2Type = JavaCG2ByteCodeUtil.genJavaCG2Type(argType);
        String existsGenericsType = JavaCG2YesNoEnum.parseStrValue(methodArgsGenericsTypeSeqSet.contains(seq));
        JavaCG2FileUtil.write2FileWithTab(methodArgumentWriter,
                fullMethod,
                methodReturnType,
                String.valueOf(seq),
                argName,
                javaCG2Type.getType(),
                String.valueOf(javaCG2Type.getArrayDimensions()),
                JavaCG2ClassMethodUtil.getClassCategory(javaCG2Type.getType()),
                existsGenericsType);
    }

    public void recordExtensionsManager(ExtensionsManager extensionsManager) {
        this.extensionsManager = extensionsManager;
        annotationAttributesFormatter = extensionsManager.getAnnotationAttributesFormatter();
    }

    //
    public void setUseSpringBeanByAnnotationHandler(UseSpringBeanByAnnotationHandler useSpringBeanByAnnotationHandler) {
        this.useSpringBeanByAnnotationHandler = useSpringBeanByAnnotationHandler;
    }

    public void setRunnableImplClassMap(Map<String, Boolean> runnableImplClassMap) {
        this.runnableImplClassMap = runnableImplClassMap;
    }

    public void setCallableImplClassMap(Map<String, Boolean> callableImplClassMap) {
        this.callableImplClassMap = callableImplClassMap;
    }

    public void setTransactionCallbackImplClassMap(Map<String, Boolean> transactionCallbackImplClassMap) {
        this.transactionCallbackImplClassMap = transactionCallbackImplClassMap;
    }

    public void setTransactionCallbackWithoutResultChildClassMap(Map<String, Boolean> transactionCallbackWithoutResultChildClassMap) {
        this.transactionCallbackWithoutResultChildClassMap = transactionCallbackWithoutResultChildClassMap;
    }

    public void setThreadChildClassMap(Map<String, Boolean> threadChildClassMap) {
        this.threadChildClassMap = threadChildClassMap;
    }

    public void setCallIdCounter(JavaCG2Counter callIdCounter) {
        this.callIdCounter = callIdCounter;
    }

    public void setClassAnnotationWriter(Writer classAnnotationWriter) {
        this.classAnnotationWriter = classAnnotationWriter;
    }

    public void setClassReferenceWriter(Writer classReferenceWriter) {
        this.classReferenceWriter = classReferenceWriter;
    }

    public void setDupClassReferenceWriter(Writer dupClassReferenceWriter) {
        this.dupClassReferenceWriter = dupClassReferenceWriter;
    }

    public void setDupMethodInfoWriter(Writer dupMethodInfoWriter) {
        this.dupMethodInfoWriter = dupMethodInfoWriter;
    }

    public void setDupFieldInfoWriter(Writer dupFieldInfoWriter) {
        this.dupFieldInfoWriter = dupFieldInfoWriter;
    }

    public void setEnumInitArgFieldWriter(Writer enumInitArgFieldWriter) {
        this.enumInitArgFieldWriter = enumInitArgFieldWriter;
    }

    public void setEnumInitAssignInfoWriter(Writer enumInitAssignInfoWriter) {
        this.enumInitAssignInfoWriter = enumInitAssignInfoWriter;
    }

    public void setFieldAnnotationWriter(Writer fieldAnnotationWriter) {
        this.fieldAnnotationWriter = fieldAnnotationWriter;
    }

    public void setFieldGenericsTypeWriter(Writer fieldGenericsTypeWriter) {
        this.fieldGenericsTypeWriter = fieldGenericsTypeWriter;
    }

    public void setFieldInfoWriter(Writer fieldInfoWriter) {
        this.fieldInfoWriter = fieldInfoWriter;
    }

    public void setFieldRelationshipWriter(Writer fieldRelationshipWriter) {
        this.fieldRelationshipWriter = fieldRelationshipWriter;
    }

    public void setFieldUsageOtherWriter(Writer fieldUsageOtherWriter) {
        this.fieldUsageOtherWriter = fieldUsageOtherWriter;
    }

    public void setSpringDIFieldWriter(Writer springDIFieldWriter) {
        this.springDIFieldWriter = springDIFieldWriter;
    }

    public void setGetMethodWriter(Writer getMethodWriter) {
        this.getMethodWriter = getMethodWriter;
    }

    public void setLambdaMethodInfoWriter(Writer lambdaMethodInfoWriter) {
        this.lambdaMethodInfoWriter = lambdaMethodInfoWriter;
    }

    public void setMethodAnnotationWriter(Writer methodAnnotationWriter) {
        this.methodAnnotationWriter = methodAnnotationWriter;
    }

    public void setMethodArgAnnotationWriter(Writer methodArgAnnotationWriter) {
        this.methodArgAnnotationWriter = methodArgAnnotationWriter;
    }

    public void setMethodArgGenericsTypeWriter(Writer methodArgGenericsTypeWriter) {
        this.methodArgGenericsTypeWriter = methodArgGenericsTypeWriter;
    }

    public void setMethodArgumentWriter(Writer methodArgumentWriter) {
        this.methodArgumentWriter = methodArgumentWriter;
    }

    public void setMethodCallInfoWriter(Writer methodCallInfoWriter) {
        this.methodCallInfoWriter = methodCallInfoWriter;
    }

    public void setMethodCallMethodCallReturnWriter(Writer methodCallMethodCallReturnWriter) {
        this.methodCallMethodCallReturnWriter = methodCallMethodCallReturnWriter;
    }

    public void setMethodCallStaticFieldWriter(Writer methodCallStaticFieldWriter) {
        this.methodCallStaticFieldWriter = methodCallStaticFieldWriter;
    }

    public void setMethodCallNonStaticFieldWriter(Writer methodCallNonStaticFieldWriter) {
        this.methodCallNonStaticFieldWriter = methodCallNonStaticFieldWriter;
    }

    public void setMethodCallFieldActualTypeWriter(Writer methodCallFieldActualTypeWriter) {
        this.methodCallFieldActualTypeWriter = methodCallFieldActualTypeWriter;
    }

    public void setMethodCallStaticFieldMCRWriter(Writer methodCallStaticFieldMCRWriter) {
        this.methodCallStaticFieldMCRWriter = methodCallStaticFieldMCRWriter;
    }

    public void setMethodCallWriter(Writer methodCallWriter) {
        this.methodCallWriter = methodCallWriter;
    }

    public void setMethodCallRawCalleeWriter(Writer methodCallRawCalleeWriter) {
        this.methodCallRawCalleeWriter = methodCallRawCalleeWriter;
    }

    public void setMethodCatchWriter(Writer methodCatchWriter) {
        this.methodCatchWriter = methodCatchWriter;
    }

    public void setMethodFinallyWriter(Writer methodFinallyWriter) {
        this.methodFinallyWriter = methodFinallyWriter;
    }

    public void setMethodInfoWriter(Writer methodInfoWriter) {
        this.methodInfoWriter = methodInfoWriter;
    }

    public void setMethodLineNumberWriter(Writer methodLineNumberWriter) {
        this.methodLineNumberWriter = methodLineNumberWriter;
    }

    public void setMethodReturnArgSeqWriter(Writer methodReturnArgSeqWriter) {
        this.methodReturnArgSeqWriter = methodReturnArgSeqWriter;
    }

    public void setMethodReturnCallIdWriter(Writer methodReturnCallIdWriter) {
        this.methodReturnCallIdWriter = methodReturnCallIdWriter;
    }

    public void setMethodReturnConstValueWriter(Writer methodReturnConstValueWriter) {
        this.methodReturnConstValueWriter = methodReturnConstValueWriter;
    }

    public void setMethodReturnFieldInfoWriter(Writer methodReturnFieldInfoWriter) {
        this.methodReturnFieldInfoWriter = methodReturnFieldInfoWriter;
    }

    public void setMethodReturnGenericsTypeWriter(Writer methodReturnGenericsTypeWriter) {
        this.methodReturnGenericsTypeWriter = methodReturnGenericsTypeWriter;
    }

    public void setMethodThrowWriter(Writer methodThrowWriter) {
        this.methodThrowWriter = methodThrowWriter;
    }

    public void setSetMethodWriter(Writer setMethodWriter) {
        this.setMethodWriter = setMethodWriter;
    }

    public void setStaticFinalFieldMethodCallIdWriter(Writer staticFinalFieldMethodCallIdWriter) {
        this.staticFinalFieldMethodCallIdWriter = staticFinalFieldMethodCallIdWriter;
    }

    public void setLogMethodSpendTimeWriter(WriterSupportSkip logMethodSpendTimeWriter) {
        this.logMethodSpendTimeWriter = logMethodSpendTimeWriter;
    }

    public void setMethodNumCounter(JavaCG2Counter methodNumCounter) {
        this.methodNumCounter = methodNumCounter;
    }

    public void setFailCounter(JavaCG2Counter failCounter) {
        this.failCounter = failCounter;
    }

    public void setFieldRelationshipCounter(JavaCG2Counter fieldRelationshipCounter) {
        this.fieldRelationshipCounter = fieldRelationshipCounter;
    }

    public void setClassAndJarNum(ClassAndJarNum classAndJarNum) {
        this.classAndJarNum = classAndJarNum;
    }
}
