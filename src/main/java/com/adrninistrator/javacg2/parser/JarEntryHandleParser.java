package com.adrninistrator.javacg2.parser;

import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.common.enums.JavaCG2DirEnum;
import com.adrninistrator.javacg2.common.enums.JavaCG2OutPutFileTypeEnum;
import com.adrninistrator.javacg2.common.enums.JavaCG2YesNoEnum;
import com.adrninistrator.javacg2.conf.JavaCG2ConfInfo;
import com.adrninistrator.javacg2.dto.classes.InnerClassInfo;
import com.adrninistrator.javacg2.dto.counter.JavaCG2Counter;
import com.adrninistrator.javacg2.dto.inputoutput.JavaCG2InputAndOutput;
import com.adrninistrator.javacg2.dto.jar.ClassAndJarNum;
import com.adrninistrator.javacg2.dto.type.JavaCG2GenericsType;
import com.adrninistrator.javacg2.extensions.annotationattributes.AnnotationAttributesFormatterInterface;
import com.adrninistrator.javacg2.extensions.manager.ExtensionsManager;
import com.adrninistrator.javacg2.handler.ClassHandler;
import com.adrninistrator.javacg2.spring.UseSpringBeanByAnnotationHandler;
import com.adrninistrator.javacg2.util.JavaCG2AnnotationUtil;
import com.adrninistrator.javacg2.util.JavaCG2ByteCodeUtil;
import com.adrninistrator.javacg2.util.JavaCG2ClassMethodUtil;
import com.adrninistrator.javacg2.util.JavaCG2FileUtil;
import com.adrninistrator.javacg2.util.JavaCG2GenericsTypeUtil;
import com.adrninistrator.javacg2.util.JavaCG2JarUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import com.adrninistrator.javacg2.writer.WriterSupportSkip;
import copy.javassist.bytecode.BadBytecode;
import copy.javassist.bytecode.SignatureAttribute;
import net.lingala.zip4j.io.inputstream.ZipInputStream;
import org.apache.bcel.classfile.ClassParser;
import org.apache.bcel.classfile.JavaClass;
import org.apache.bcel.classfile.Signature;
import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.io.IOException;
import java.io.Writer;
import java.util.ArrayList;
import java.util.EnumMap;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2022/9/14
 * @description: 解析jar包中的文件，正式处理
 */
public class JarEntryHandleParser extends AbstractJarEntryParser {

    private static final Logger logger = LoggerFactory.getLogger(JarEntryHandleParser.class);

    /*
        记录已处理过的类名及次数
        key 类名
        value   处理次数
     */
    private final Map<String, JavaCG2Counter> handledClassNameTimesMap = new HashMap<>();

    /*
        已记录的包名
            key 包名
            value   包含包名的jar序号
     */
    private final Map<String, Set<Integer>> recordedPackageNameMap = new HashMap<>();

    private final boolean parseJarCompatibilityMode;
    private final boolean parseOnlyClassMode;

    // 解析jar包中的文件（正式处理阶段）使用的并行线程数量
    private final int parseThreadNum;

    // 预处理阶段记录的每个class文件的信息列表（文件路径、jar序号、jar文件名、类名、处理成本），供并行解析分片使用，串行解析不使用
    private List<PreHandleClassEntryInfo> classEntryInfoList;

    private UseSpringBeanByAnnotationHandler useSpringBeanByAnnotationHandler;

    private Map<String, Boolean> runnableImplClassMap;
    private Map<String, Boolean> callableImplClassMap;
    private Map<String, Boolean> transactionCallbackImplClassMap;
    private Map<String, Boolean> transactionCallbackWithoutResultChildClassMap;
    private Map<String, Boolean> threadChildClassMap;

    private Writer classAnnotationWriter;
    private Writer classExtImplGenericsTypeWriter;
    private Writer classInfoWriter;
    private Writer classReferenceWriter;
    private Writer dupClassReferenceWriter;
    private Writer classSignatureGenericsTypeWriter;
    private Writer dupClassInfoWriter;
    private Writer dupMethodInfoWriter;
    private Writer dupFieldInfoWriter;
    private Writer enumInitArgFieldWriter;
    private Writer enumInitAssignInfoWriter;
    private Writer extendsImplWriter;
    private Writer fieldAnnotationWriter;
    private Writer fieldGenericsTypeWriter;
    private Writer fieldInfoWriter;
    private Writer fieldRelationshipWriter;
    private Writer fieldUsageOtherWriter;
    private Writer springDIFieldWriter;
    private Writer getMethodWriter;
    private Writer innerClassWriter;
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
    private Writer packageInfoWriter;
    private Writer setMethodWriter;
    private Writer staticFinalFieldMethodCallIdWriter;

    private WriterSupportSkip logMethodSpendTimeWriter;

    // 扩展类管理类
    private ExtensionsManager extensionsManager;

    private JavaCG2Counter callIdCounter;
    private JavaCG2Counter classNumCounter;
    private JavaCG2Counter methodNumCounter;
    private JavaCG2Counter failCounter;
    private JavaCG2Counter fieldRelationshipCounter;

    private ClassAndJarNum classAndJarNum;

    private AnnotationAttributesFormatterInterface annotationAttributesFormatter;

    public JarEntryHandleParser(JavaCG2InputAndOutput javaCG2InputAndOutput, boolean onlyOneJar) {
        super(javaCG2InputAndOutput, onlyOneJar);
        JavaCG2ConfInfo javaCG2ConfInfo = javaCG2InputAndOutput.getJavaCG2ConfInfo();
        parseJarCompatibilityMode = javaCG2ConfInfo.isParseJarCompatibilityMode();
        parseOnlyClassMode = javaCG2ConfInfo.isParseOnlyClassMode();
        parseThreadNum = javaCG2ConfInfo.getParseThreadNum();
    }

    @Override
    protected boolean handleEntry(ZipInputStream zipInputStream, String jarEntryPath) throws IOException {
        if (!JavaCG2FileUtil.checkClassFile(jarEntryPath)) {
            // 非class文件则跳过
            return true;
        }

        JavaClass javaClass = new ClassParser(zipInputStream, jarEntryPath).parse();
//        if (!"xxx".equals(javaClass.getClassName())) {
//            return true;
//        }

        // 处理jar包中的class文件
        return handleClassEntry(javaClass, jarEntryPath);
    }

    @Override
    protected boolean handleClassEntry(JavaClass javaClass, String jarEntryPath) throws IOException {
        if (JavaCG2Constants.MODULE_INFO_CLASS.equals(jarEntryPath) || jarEntryPath.endsWith(JavaCG2Constants.MODULE_INFO_CLASS_SUFFIX)) {
            // 跳过 module-info.class
            return true;
        }

        // 处理Java类
        String className = javaClass.getClassName();
        if (javaCG2ElManager.checkIgnoreParseClass(className)) {
            logger.debug("跳过解析类 {}", className);
            return true;
        }

        JavaCG2Counter classHandledTimes = handledClassNameTimesMap.computeIfAbsent(className, k -> new JavaCG2Counter());
        // 判断是否为重复的类
        boolean duplicateClass = false;
        if (classHandledTimes.getCount() > 0) {
            logger.debug("处理重复同名Class: {}", className);
            duplicateClass = true;
        }
        classHandledTimes.addAndGet();

        logger.debug("处理Class: {}", className);

        int classJarNum;
        if (onlyOneJar) {
            classJarNum = JavaCG2Constants.JAR_NUM_MIN;
        } else {
            classJarNum = JavaCG2JarUtil.getJarNumFromDirName(lastFirstDirName);
        }

        return doHandleClassEntry(javaClass, jarEntryPath, duplicateClass, classJarNum, lastJarNum, lastJarFileName);
    }

    /**
     * 处理jar包中的class文件（实际的内部处理）
     * 串行与并行解析都会执行当前方法，并行解析时重复类的标记、jar序号等信息由并行处理类预计算后传入
     *
     * @param javaClass
     * @param jarEntryPath
     * @param duplicateClass      是否为重复的类
     * @param classJarNum         当前类所在的jar文件序号
     * @param packageJarNum       记录包名时使用的jar文件序号
     * @param packageJarFileName  记录包名时使用的jar文件名
     * @return
     */
    boolean doHandleClassEntry(JavaClass javaClass, String jarEntryPath, boolean duplicateClass, int classJarNum, Integer packageJarNum,
                               String packageJarFileName) throws IOException {
        if (JavaCG2Constants.MODULE_INFO_CLASS.equals(jarEntryPath) || jarEntryPath.endsWith(JavaCG2Constants.MODULE_INFO_CLASS_SUFFIX)) {
            // 跳过 module-info.class
            return true;
        }

        // 处理Java类
        String className = javaClass.getClassName();
        if (javaCG2ElManager.checkIgnoreParseClass(className)) {
            logger.debug("跳过解析类 {}", className);
            return true;
        }

        // 记录包名
        recordPackageName(javaClass.getPackageName(), packageJarNum, packageJarFileName);

        ClassHandler classHandler = genClassHandler(javaClass, jarEntryPath, classJarNum);
        classNumCounter.addAndGet();
        // 开始处理当前类
        // 处理内部类信息
        handleInnerClass(javaClass);

        // 处理特殊模式
        if (handleSpecialMode(javaClass, duplicateClass, classJarNum, jarEntryPath, classHandler)) {
            return true;
        }

        int failCountBefore = failCounter.getCount();
        boolean success;
        if (duplicateClass) {
            success = true;
            // 处理重复类
            classHandler.handleDuplicateClass();
        } else {
            // 处理非重复的类
            success = classHandler.handleClass();
        }
        if (failCounter.getCount() > failCountBefore) {
            // 将处理失败的类保存到目录中
            saveHandleFailClass(javaClass);
        }

        // 记录类的信息
        recordClassInfo(javaClass, duplicateClass, className, classJarNum, jarEntryPath);

        if (duplicateClass) {
            // 重复类不执行后续处理
            return true;
        }

        // 记录继承及实现相关信息
        recordExtendsAndImplInfo(javaClass, className);

        // 处理类的签名
        handleClassSignature(javaClass, className);
        return success;
    }

    // 记录包名
    private void recordPackageName(String packageName, Integer packageJarNum, String packageJarFileName) throws IOException {
        // 执行记录包名
        if (!doRecordPackageName(packageName, packageJarNum, packageJarFileName)) {
            return;
        }
        // 对每个层级的包名进行记录
        int lastIndex = 0;
        while (true) {
            int index = packageName.indexOf(JavaCG2Constants.FLAG_DOT, lastIndex);
            if (index == -1) {
                break;
            }
            String upperPackageName = packageName.substring(0, index);
            lastIndex = index + 1;
            // 记录上层包名
            doRecordPackageName(upperPackageName, packageJarNum, packageJarFileName);
        }
    }

    // 执行记录包名
    private boolean doRecordPackageName(String packageName, Integer packageJarNum, String packageJarFileName) throws IOException {
        Set<Integer> containsPackageJarNumSet = recordedPackageNameMap.computeIfAbsent(packageName, k -> new HashSet<>());
        if (containsPackageJarNumSet.add(packageJarNum)) {
            // 未记录时记录包名
            int packageLevel = StringUtils.countMatches(packageName, JavaCG2Constants.FLAG_DOT) + 1;
            JavaCG2FileUtil.write2FileWithTab(packageInfoWriter, packageName, String.valueOf(packageLevel), String.valueOf(packageJarNum), packageJarFileName);
            return true;
        }
        return false;
    }

    // 处理特殊模式
    private boolean handleSpecialMode(JavaClass javaClass, boolean duplicateClass, int classJarNum, String jarEntryPath, ClassHandler classHandler) throws IOException {
        String className = javaClass.getClassName();
        if (parseOnlyClassMode) {
            // 记录类的信息
            recordClassInfo(javaClass, duplicateClass, className, classJarNum, jarEntryPath);
            // 记录类引用的类
            classHandler.recordReferencedClass(duplicateClass);
            if (!duplicateClass) {
                // 非重复类时，记录类上的注解信息
                recordClassAnnotation(javaClass);
            }
            return true;
        }

        if (parseJarCompatibilityMode) {
            // 使用Jar兼容性检查模式
            // 记录类的信息
            recordClassInfo(javaClass, duplicateClass, className, classJarNum, jarEntryPath);

            // 使用Jar兼容性检查模式，仅解析基础信息时，处理重复类中的方法
            classHandler.parseCompatibilityMode(duplicateClass);

            if (!duplicateClass) {
                // 非重复类时，记录继承及实现相关信息
                recordExtendsAndImplInfo(javaClass, className);

                // 记录类上的注解信息
                recordClassAnnotation(javaClass);
            }
            return true;
        }
        return false;
    }

    // 记录类上的注解信息
    private void recordClassAnnotation(JavaClass javaClass) {
        JavaCG2AnnotationUtil.writeAnnotationInfo(classAnnotationWriter, javaClass.getAnnotationEntries(), annotationAttributesFormatter, javaClass.getClassName());
    }

    private ClassHandler genClassHandler(JavaClass javaClass, String jarEntryPath, int classJarNum) {
        ClassHandler classHandler = new ClassHandler(javaClass, jarEntryPath, javaCG2InputAndOutput, classJarNum);
        classHandler.setUseSpringBeanByAnnotationHandler(useSpringBeanByAnnotationHandler);
        classHandler.setRunnableImplClassMap(runnableImplClassMap);
        classHandler.setCallableImplClassMap(callableImplClassMap);
        classHandler.setTransactionCallbackImplClassMap(transactionCallbackImplClassMap);
        classHandler.setTransactionCallbackWithoutResultChildClassMap(transactionCallbackWithoutResultChildClassMap);
        classHandler.setThreadChildClassMap(threadChildClassMap);
        classHandler.setCallIdCounter(callIdCounter);
        classHandler.setClassAnnotationWriter(classAnnotationWriter);
        classHandler.setClassReferenceWriter(classReferenceWriter);
        classHandler.setDupClassReferenceWriter(dupClassReferenceWriter);
        classHandler.setDupMethodInfoWriter(dupMethodInfoWriter);
        classHandler.setDupFieldInfoWriter(dupFieldInfoWriter);
        classHandler.setEnumInitArgFieldWriter(enumInitArgFieldWriter);
        classHandler.setEnumInitAssignInfoWriter(enumInitAssignInfoWriter);
        classHandler.setFieldAnnotationWriter(fieldAnnotationWriter);
        classHandler.setFieldGenericsTypeWriter(fieldGenericsTypeWriter);
        classHandler.setFieldInfoWriter(fieldInfoWriter);
        classHandler.setFieldRelationshipWriter(fieldRelationshipWriter);
        classHandler.setFieldUsageOtherWriter(fieldUsageOtherWriter);
        classHandler.setSpringDIFieldWriter(springDIFieldWriter);
        classHandler.setGetMethodWriter(getMethodWriter);
        classHandler.setLambdaMethodInfoWriter(lambdaMethodInfoWriter);
        classHandler.setLogMethodSpendTimeWriter(logMethodSpendTimeWriter);
        classHandler.setMethodAnnotationWriter(methodAnnotationWriter);
        classHandler.setMethodArgAnnotationWriter(methodArgAnnotationWriter);
        classHandler.setMethodArgGenericsTypeWriter(methodArgGenericsTypeWriter);
        classHandler.setMethodArgumentWriter(methodArgumentWriter);
        classHandler.setMethodCallInfoWriter(methodCallInfoWriter);
        classHandler.setMethodCallMethodCallReturnWriter(methodCallMethodCallReturnWriter);
        classHandler.setMethodCallStaticFieldWriter(methodCallStaticFieldWriter);
        classHandler.setMethodCallNonStaticFieldWriter(methodCallNonStaticFieldWriter);
        classHandler.setMethodCallFieldActualTypeWriter(methodCallFieldActualTypeWriter);
        classHandler.setMethodCallStaticFieldMCRWriter(methodCallStaticFieldMCRWriter);
        classHandler.setMethodCallWriter(methodCallWriter);
        classHandler.setMethodCallRawCalleeWriter(methodCallRawCalleeWriter);
        classHandler.setMethodCatchWriter(methodCatchWriter);
        classHandler.setMethodFinallyWriter(methodFinallyWriter);
        classHandler.setMethodInfoWriter(methodInfoWriter);
        classHandler.setMethodLineNumberWriter(methodLineNumberWriter);
        classHandler.setMethodReturnArgSeqWriter(methodReturnArgSeqWriter);
        classHandler.setMethodReturnCallIdWriter(methodReturnCallIdWriter);
        classHandler.setMethodReturnConstValueWriter(methodReturnConstValueWriter);
        classHandler.setMethodReturnFieldInfoWriter(methodReturnFieldInfoWriter);
        classHandler.setMethodReturnGenericsTypeWriter(methodReturnGenericsTypeWriter);
        classHandler.setMethodThrowWriter(methodThrowWriter);
        classHandler.setSetMethodWriter(setMethodWriter);
        classHandler.setStaticFinalFieldMethodCallIdWriter(staticFinalFieldMethodCallIdWriter);
        classHandler.recordExtensionsManager(extensionsManager);
        classHandler.setMethodNumCounter(methodNumCounter);
        classHandler.setFailCounter(failCounter);
        classHandler.setFieldRelationshipCounter(fieldRelationshipCounter);
        classHandler.setClassAndJarNum(classAndJarNum);
        return classHandler;
    }

    // 记录类的信息
    private void recordClassInfo(JavaClass javaClass, boolean duplicateClass, String className, int classJarNum, String jarEntryPath) throws IOException {
        String classMd5 = JavaCG2Util.md5Hex(javaClass.getBytes());
        Writer usedClassInfoWriter = duplicateClass ? dupClassInfoWriter : classInfoWriter;
        JavaCG2FileUtil.write2FileWithTab(usedClassInfoWriter, className, String.valueOf(javaClass.getAccessFlags()), classMd5, String.valueOf(classJarNum), jarEntryPath);
    }

    // 将处理失败的类保存到目录中
    private void saveHandleFailClass(JavaClass javaClass) {
        String saveClassFilePath = javaCG2InputAndOutput.getJavaCG2ConfInfo().getOutputDirPath() + JavaCG2DirEnum.IDE_FAIL_CLASSES + File.separator +
                javaClass.getClassName() + JavaCG2Constants.EXT_CLASS;
        File saveClassFile = new File(saveClassFilePath);
        logger.info("将处理失败的class文件保存到文件 {}", saveClassFile.getAbsolutePath());
        try {
            // 以下文件有创建文件所在目录
            javaClass.dump(saveClassFile);
        } catch (Exception e) {
            logger.error("error ", e);
        }
    }

    // 记录继承及实现相关信息
    private void recordExtendsAndImplInfo(JavaClass javaClass, String className) throws IOException {
        String superClassName = javaClass.getSuperclassName();
        String accessFlagsStr = String.valueOf(javaClass.getAccessFlags());
        if (!JavaCG2ClassMethodUtil.isObjectClass(superClassName)) {
            // 仅处理父类非Object类的情况
            JavaCG2FileUtil.write2FileWithTab(extendsImplWriter,
                    className,
                    accessFlagsStr,
                    JavaCG2Constants.FILE_KEY_EXTENDS,
                    superClassName);
        }

        for (String interfaceName : javaClass.getInterfaceNames()) {
            // 接口不会是Object类，不需要判断
            JavaCG2FileUtil.write2FileWithTab(extendsImplWriter,
                    className,
                    accessFlagsStr,
                    JavaCG2Constants.FILE_KEY_IMPLEMENTS,
                    interfaceName);
        }
    }

    // 处理类的签名
    private void handleClassSignature(JavaClass javaClass, String className) throws IOException {
        if (javaClass.isAnnotation()) {
            // 若当前类为注解则不处理
            return;
        }

        Signature signature = JavaCG2ByteCodeUtil.getSignatureOfClass(javaClass);
        if (signature == null) {
            return;
        }

        try {
            SignatureAttribute.ClassSignature signatureAttribute = SignatureAttribute.toClassSignature(signature.getSignature());

            // 类涉及继承与实现的签名信息Map
            SignatureAttribute.TypeParameter[] params = signatureAttribute.getParameters();
            if (ArrayUtils.isNotEmpty(params)) {
                // 处理类签名中的泛型类型
                int seq = -1;
                for (SignatureAttribute.TypeParameter param : params) {
                    seq++;
                    String typeVariablesName = param.getName();
                    SignatureAttribute.ObjectType paramClassBound = param.getClassBound();
                    if (paramClassBound != null) {
                        // 泛型类型继承了特定类的处理
                        String extendsClassName = paramClassBound.jvmTypeName();
                        JavaCG2FileUtil.write2FileWithTab(classSignatureGenericsTypeWriter, className, String.valueOf(seq), typeVariablesName, extendsClassName);
                        continue;
                    }
                    SignatureAttribute.ObjectType[] paramInterfaceBounds = param.getInterfaceBound();
                    if (ArrayUtils.isNotEmpty(paramInterfaceBounds)) {
                        // 泛型类型继承了特定接口的处理
                        String extendsClassName = paramInterfaceBounds[0].jvmTypeName();
                        JavaCG2FileUtil.write2FileWithTab(classSignatureGenericsTypeWriter, className, String.valueOf(seq), typeVariablesName, extendsClassName);
                    }
                }
            }

            // 处理父类相关的签名
            SignatureAttribute.ClassType superClassType = signatureAttribute.getSuperClass();
            if (superClassType != null) {
                String superClassName = JavaCG2GenericsTypeUtil.getClassName(superClassType);
                // 记录类继承中的泛型信息
                recordExtImplGenericsInfo(JavaCG2Constants.FILE_KEY_EXTENDS, className, superClassName, superClassType);
            }

            // 处理接口相关的签名
            SignatureAttribute.ClassType[] interfaceClassTypes = signatureAttribute.getInterfaces();
            if (interfaceClassTypes != null) {
                for (SignatureAttribute.ClassType interfaceClassType : interfaceClassTypes) {
                    String interfaceClassName = JavaCG2GenericsTypeUtil.getClassName(interfaceClassType);
                    // 记录类实现中的泛型信息
                    recordExtImplGenericsInfo(JavaCG2Constants.FILE_KEY_IMPLEMENTS, className, interfaceClassName, interfaceClassType);
                }
            }
        } catch (BadBytecode e) {
            logger.error("处理类的签名出现异常 {} ", className, e);
        }
    }

    // 处理内部类信息
    private void handleInnerClass(JavaClass javaClass) throws IOException {
        // 获取类中的内部类信息
        List<InnerClassInfo> innerClassInfoList = JavaCG2ByteCodeUtil.getInnerClassInfo(javaClass);
        for (InnerClassInfo innerClassInfo : innerClassInfoList) {
            JavaCG2FileUtil.write2FileWithTab(innerClassWriter, innerClassInfo.getInnerClassName(), innerClassInfo.getOuterClassName(),
                    JavaCG2YesNoEnum.parseStrValue(innerClassInfo.isAnonymousClass()));
        }
    }

    /**
     * 记录类继承或实现中的泛型信息
     *
     * @param extendsOrImplStr
     * @param className
     * @param superOrInterfaceName
     * @param classType
     */
    private void recordExtImplGenericsInfo(String extendsOrImplStr, String className, String superOrInterfaceName, SignatureAttribute.ClassType classType) throws IOException {
        SignatureAttribute.TypeArgument[] arguments = classType.getTypeArguments();
        if (arguments == null) {
            return;
        }

        int seq = 0;
        for (SignatureAttribute.TypeArgument typeArgument : arguments) {
            SignatureAttribute.ObjectType objectType = typeArgument.getType();

            List<JavaCG2GenericsType> classGenericsTypeList = new ArrayList<>();
            // 解析类签名中的泛型类型
            JavaCG2GenericsTypeUtil.parseTypeDefineGenericsType(objectType, true, classGenericsTypeList);

            String seqStr = String.valueOf(seq);
            for (int genericsSeq = 0; genericsSeq < classGenericsTypeList.size(); genericsSeq++) {
                JavaCG2GenericsType javaCG2GenericsType = classGenericsTypeList.get(genericsSeq);
                // 记录当前类/接口继承或实现时与父类或接口相同的泛型信息
                JavaCG2FileUtil.write2FileWithTab(classExtImplGenericsTypeWriter,
                        className,
                        extendsOrImplStr,
                        seqStr,
                        superOrInterfaceName,
                        JavaCG2GenericsTypeUtil.genGenericsTypeStr4ClassExtImpl(genericsSeq, javaCG2GenericsType));
            }
            seq++;
        }
    }

    public void recordExtensionsManager(ExtensionsManager extensionsManager) {
        this.extensionsManager = extensionsManager;
        annotationAttributesFormatter = extensionsManager.getAnnotationAttributesFormatter();
    }

    /**
     * 解析指定的jar文件
     * 并行线程数量大于1时使用多线程并行解析，否则使用串行解析
     *
     * @param jarFilePath
     * @return
     */
    @Override
    public boolean parse(String jarFilePath) {
        // 初始化
        init();

        if (parseThreadNum > 1) {
            if (JavaCG2Util.isCollectionEmpty(extensionsManager.getMethodCallExtensionList())) {
                if (extensionsManager.hasMethodAnnotationParser()) {
                    // 方法注解解析扩展类不阻止并行（经 methodCallList 添加的数据会在合并阶段被正确处理），但会被分片线程并发调用
                    logger.info("存在方法注解解析扩展类，并行解析时扩展类会被多线程并发调用，需要保证扩展类线程安全");
                }
                // 使用多线程并行解析
                return new JarEntryParallelParseHandler(this, parseThreadNum).parse(jarFilePath);
            }
            /*
                存在java-callgraph2组件方法调用处理扩展类，不支持并行解析
                方法调用处理扩展类会在分片解析的线程中执行，扩展类生成的数据中可能包含分片本地的call_id（例如description列）
                以上情况无法在合并阶段统一处理，因此使用串行解析
             */
            logger.warn("存在java-callgraph2组件方法调用处理扩展类，不支持并行解析，使用串行解析");
        }

        return doParseSerial(jarFilePath);
    }

    // 串行解析指定的jar文件
    boolean doParseSerial(String jarFilePath) {
        return super.parse(jarFilePath);
    }

    /**
     * 获取主解析对象（串行解析时使用的）中指定类型文件对应的Writer，供并行解析的合并阶段使用
     *
     * @param javaCG2OutPutFileTypeEnum
     * @return
     */
    Writer getMainWriter(JavaCG2OutPutFileTypeEnum javaCG2OutPutFileTypeEnum) {
        switch (javaCG2OutPutFileTypeEnum) {
            case OPFTE_CLASS_ANNOTATION:
                return classAnnotationWriter;
            case OPFTE_CLASS_EXT_IMPL_GENERICS_TYPE:
                return classExtImplGenericsTypeWriter;
            case OPFTE_CLASS_INFO:
                return classInfoWriter;
            case OPFTE_CLASS_REFERENCE:
                return classReferenceWriter;
            case OPFTE_DUP_CLASS_REFERENCE:
                return dupClassReferenceWriter;
            case OPFTE_CLASS_SIGNATURE_GENERICS_TYPE:
                return classSignatureGenericsTypeWriter;
            case OPFTE_DUP_CLASS_INFO:
                return dupClassInfoWriter;
            case OPFTE_DUP_METHOD_INFO:
                return dupMethodInfoWriter;
            case OPFTE_DUP_FIELD_INFO:
                return dupFieldInfoWriter;
            case OPFTE_ENUM_INIT_ARG_FIELD:
                return enumInitArgFieldWriter;
            case OPFTE_ENUM_INIT_ASSIGN_INFO:
                return enumInitAssignInfoWriter;
            case OPFTE_EXTENDS_IMPL:
                return extendsImplWriter;
            case OPFTE_FIELD_ANNOTATION:
                return fieldAnnotationWriter;
            case OPFTE_FIELD_GENERICS_TYPE:
                return fieldGenericsTypeWriter;
            case OPFTE_FIELD_INFO:
                return fieldInfoWriter;
            case OPFTE_FIELD_RELATIONSHIP:
                return fieldRelationshipWriter;
            case OPFTE_FIELD_USAGE_OTHER:
                return fieldUsageOtherWriter;
            case OPFTE_GET_METHOD:
                return getMethodWriter;
            case OPFTE_INNER_CLASS:
                return innerClassWriter;
            case OPFTE_LAMBDA_METHOD_INFO:
                return lambdaMethodInfoWriter;
            case OPFTE_METHOD_ANNOTATION:
                return methodAnnotationWriter;
            case OPFTE_METHOD_ARG_ANNOTATION:
                return methodArgAnnotationWriter;
            case OPFTE_METHOD_ARG_GENERICS_TYPE:
                return methodArgGenericsTypeWriter;
            case OPFTE_METHOD_ARGUMENT:
                return methodArgumentWriter;
            case OPFTE_METHOD_CALL:
                return methodCallWriter;
            case OPFTE_METHOD_CALL_RAW_CALLEE:
                return methodCallRawCalleeWriter;
            case OPFTE_METHOD_CALL_INFO:
                return methodCallInfoWriter;
            case OPFTE_METHOD_CALL_METHOD_CALL_RETURN:
                return methodCallMethodCallReturnWriter;
            case OPFTE_METHOD_CALL_STATIC_FIELD:
                return methodCallStaticFieldWriter;
            case OPFTE_METHOD_CALL_NON_STATIC_FIELD:
                return methodCallNonStaticFieldWriter;
            case OPFTE_METHOD_CALL_FIELD_ACTUAL_TYPE:
                return methodCallFieldActualTypeWriter;
            case OPFTE_METHOD_CALL_STATIC_FIELD_MCR:
                return methodCallStaticFieldMCRWriter;
            case OPFTE_METHOD_CATCH:
                return methodCatchWriter;
            case OPFTE_METHOD_FINALLY:
                return methodFinallyWriter;
            case OPFTE_METHOD_INFO:
                return methodInfoWriter;
            case OPFTE_METHOD_LINE_NUMBER:
                return methodLineNumberWriter;
            case OPFTE_METHOD_RETURN_ARG_SEQ:
                return methodReturnArgSeqWriter;
            case OPFTE_METHOD_RETURN_CALL_ID:
                return methodReturnCallIdWriter;
            case OPFTE_METHOD_RETURN_CONST_VALUE:
                return methodReturnConstValueWriter;
            case OPFTE_METHOD_RETURN_FIELD_INFO:
                return methodReturnFieldInfoWriter;
            case OPFTE_METHOD_RETURN_GENERICS_TYPE:
                return methodReturnGenericsTypeWriter;
            case OPFTE_METHOD_THROW:
                return methodThrowWriter;
            case OPFTE_PACKAGE_INFO:
                return packageInfoWriter;
            case OPFTE_SET_METHOD:
                return setMethodWriter;
            case OPFTE_SF_FIELD_METHOD_CALL:
                return staticFinalFieldMethodCallIdWriter;
            case OPFTE_SPRING_DI_FIELD:
                return springDIFieldWriter;
            default:
                logger.error("不支持的文件类型 {}", javaCG2OutPutFileTypeEnum);
                return null;
        }
    }

    // 获取主解析对象中记录方法处理耗时的Writer
    WriterSupportSkip getMainLogMethodSpendTimeWriter() {
        return logMethodSpendTimeWriter;
    }

    /**
     * 生成分片解析对象，用于并行解析
     * 分片解析对象使用分片本地的输出文件与计数器，与其他分片解析对象之间不共享可变状态
     *
     * @param shardDirPath 分片输出文件所在目录路径，以路径分隔符结尾
     * @return
     */
    JarEntryShardContext genShardContext(String shardDirPath) throws IOException {
        JarEntryHandleParser shardParser = new JarEntryHandleParser(javaCG2InputAndOutput, onlyOneJar);
        // 使用分片本地的计数器
        shardParser.setCallIdCounter(new JavaCG2Counter(JavaCG2Constants.METHOD_CALL_ID_MIN_BEFORE));
        shardParser.setClassNumCounter(new JavaCG2Counter());
        shardParser.setMethodNumCounter(new JavaCG2Counter());
        shardParser.setFailCounter(new JavaCG2Counter());
        shardParser.setFieldRelationshipCounter(new JavaCG2Counter(JavaCG2Constants.RECORD_ID_MIN_BEFORE));
        // 使用共享的只读状态
        shardParser.setUseSpringBeanByAnnotationHandler(useSpringBeanByAnnotationHandler);
        shardParser.setRunnableImplClassMap(runnableImplClassMap);
        shardParser.setCallableImplClassMap(callableImplClassMap);
        shardParser.setTransactionCallbackImplClassMap(transactionCallbackImplClassMap);
        shardParser.setTransactionCallbackWithoutResultChildClassMap(transactionCallbackWithoutResultChildClassMap);
        shardParser.setThreadChildClassMap(threadChildClassMap);
        shardParser.recordExtensionsManager(extensionsManager);
        shardParser.setClassAndJarNum(classAndJarNum);
        // 使用分片本地的输出文件
        String outputFileExt = javaCG2InputAndOutput.getJavaCG2OutputInfo().getOutputFileExt();
        Map<JavaCG2OutPutFileTypeEnum, Writer> writerMap = new EnumMap<>(JavaCG2OutPutFileTypeEnum.class);
        for (JavaCG2OutPutFileTypeEnum fileType : JarEntryParallelParseHandler.HANDLE_PHASE_FILE_TYPES) {
            writerMap.put(fileType, JavaCG2FileUtil.genBufferedWriter(shardDirPath + fileType.getFileName() + outputFileExt));
        }
        shardParser.setClassAnnotationWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_CLASS_ANNOTATION));
        shardParser.setClassExtImplGenericsTypeWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_CLASS_EXT_IMPL_GENERICS_TYPE));
        shardParser.setClassInfoWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_CLASS_INFO));
        shardParser.setClassReferenceWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_CLASS_REFERENCE));
        shardParser.setDupClassReferenceWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_DUP_CLASS_REFERENCE));
        shardParser.setClassSignatureGenericsTypeWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_CLASS_SIGNATURE_GENERICS_TYPE));
        shardParser.setDupClassInfoWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_DUP_CLASS_INFO));
        shardParser.setDupMethodInfoWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_DUP_METHOD_INFO));
        shardParser.setDupFieldInfoWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_DUP_FIELD_INFO));
        shardParser.setEnumInitArgFieldWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_ENUM_INIT_ARG_FIELD));
        shardParser.setEnumInitAssignInfoWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_ENUM_INIT_ASSIGN_INFO));
        shardParser.setExtendsImplWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_EXTENDS_IMPL));
        shardParser.setFieldAnnotationWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_FIELD_ANNOTATION));
        shardParser.setFieldGenericsTypeWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_FIELD_GENERICS_TYPE));
        shardParser.setFieldInfoWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_FIELD_INFO));
        shardParser.setFieldRelationshipWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_FIELD_RELATIONSHIP));
        shardParser.setFieldUsageOtherWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_FIELD_USAGE_OTHER));
        shardParser.setSpringDIFieldWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_SPRING_DI_FIELD));
        shardParser.setGetMethodWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_GET_METHOD));
        shardParser.setInnerClassWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_INNER_CLASS));
        shardParser.setLambdaMethodInfoWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_LAMBDA_METHOD_INFO));
        shardParser.setMethodAnnotationWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_ANNOTATION));
        shardParser.setMethodArgAnnotationWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_ARG_ANNOTATION));
        shardParser.setMethodArgGenericsTypeWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_ARG_GENERICS_TYPE));
        shardParser.setMethodArgumentWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_ARGUMENT));
        shardParser.setMethodCallInfoWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_CALL_INFO));
        shardParser.setMethodCallMethodCallReturnWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_CALL_METHOD_CALL_RETURN));
        shardParser.setMethodCallStaticFieldWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_CALL_STATIC_FIELD));
        shardParser.setMethodCallNonStaticFieldWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_CALL_NON_STATIC_FIELD));
        shardParser.setMethodCallFieldActualTypeWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_CALL_FIELD_ACTUAL_TYPE));
        shardParser.setMethodCallStaticFieldMCRWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_CALL_STATIC_FIELD_MCR));
        shardParser.setMethodReturnArgSeqWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_RETURN_ARG_SEQ));
        shardParser.setMethodReturnCallIdWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_RETURN_CALL_ID));
        shardParser.setMethodReturnConstValueWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_RETURN_CONST_VALUE));
        shardParser.setMethodReturnFieldInfoWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_RETURN_FIELD_INFO));
        shardParser.setMethodCallWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_CALL));
        shardParser.setMethodCallRawCalleeWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_CALL_RAW_CALLEE));
        shardParser.setMethodInfoWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_INFO));
        shardParser.setMethodLineNumberWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_LINE_NUMBER));
        shardParser.setMethodReturnGenericsTypeWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_RETURN_GENERICS_TYPE));
        shardParser.setMethodCatchWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_CATCH));
        shardParser.setMethodFinallyWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_FINALLY));
        shardParser.setMethodThrowWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_METHOD_THROW));
        shardParser.setPackageInfoWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_PACKAGE_INFO));
        shardParser.setSetMethodWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_SET_METHOD));
        shardParser.setStaticFinalFieldMethodCallIdWriter(writerMap.get(JavaCG2OutPutFileTypeEnum.OPFTE_SF_FIELD_METHOD_CALL));
        WriterSupportSkip shardLogWriter = new WriterSupportSkip(shardDirPath + JavaCG2OutPutFileTypeEnum.OPFTE_LOG_METHOD_SPEND_TIME.getFileName() + outputFileExt);
        shardParser.setLogMethodSpendTimeWriter(shardLogWriter);
        return new JarEntryShardContext(shardParser, writerMap, shardLogWriter);
    }

    JavaCG2Counter getCallIdCounter() {
        return callIdCounter;
    }

    JavaCG2Counter getClassNumCounter() {
        return classNumCounter;
    }

    JavaCG2Counter getMethodNumCounter() {
        return methodNumCounter;
    }

    JavaCG2Counter getFailCounter() {
        return failCounter;
    }

    JavaCG2Counter getFieldRelationshipCounter() {
        return fieldRelationshipCounter;
    }

    // 获取java-callgraph2的输入与输出数据
    JavaCG2InputAndOutput getJavaCG2InputAndOutputShared() {
        return javaCG2InputAndOutput;
    }

    // 获取是否只指定了一个需要处理的jar/war文件
    boolean isOnlyOneJarShared() {
        return onlyOneJar;
    }

    // 设置预处理阶段记录的每个class文件的信息列表，供并行解析分片使用
    public void setClassEntryInfoList(List<PreHandleClassEntryInfo> classEntryInfoList) {
        this.classEntryInfoList = classEntryInfoList;
    }

    // 获取预处理阶段记录的每个class文件的信息列表
    List<PreHandleClassEntryInfo> getClassEntryInfoList() {
        return classEntryInfoList;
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

    public void setClassAnnotationWriter(Writer classAnnotationWriter) {
        this.classAnnotationWriter = classAnnotationWriter;
    }

    public void setClassExtImplGenericsTypeWriter(Writer classExtImplGenericsTypeWriter) {
        this.classExtImplGenericsTypeWriter = classExtImplGenericsTypeWriter;
    }

    public void setClassInfoWriter(Writer classInfoWriter) {
        this.classInfoWriter = classInfoWriter;
    }

    public void setClassReferenceWriter(Writer classReferenceWriter) {
        this.classReferenceWriter = classReferenceWriter;
    }

    public void setDupClassReferenceWriter(Writer dupClassReferenceWriter) {
        this.dupClassReferenceWriter = dupClassReferenceWriter;
    }

    public void setClassSignatureGenericsTypeWriter(Writer classSignatureGenericsTypeWriter) {
        this.classSignatureGenericsTypeWriter = classSignatureGenericsTypeWriter;
    }

    public void setDupClassInfoWriter(Writer dupClassInfoWriter) {
        this.dupClassInfoWriter = dupClassInfoWriter;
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

    public void setExtendsImplWriter(Writer extendsImplWriter) {
        this.extendsImplWriter = extendsImplWriter;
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

    public void setInnerClassWriter(Writer innerClassWriter) {
        this.innerClassWriter = innerClassWriter;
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

    public void setPackageInfoWriter(Writer packageInfoWriter) {
        this.packageInfoWriter = packageInfoWriter;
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

    public void setCallIdCounter(JavaCG2Counter callIdCounter) {
        this.callIdCounter = callIdCounter;
    }

    public void setClassNumCounter(JavaCG2Counter classNumCounter) {
        this.classNumCounter = classNumCounter;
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
