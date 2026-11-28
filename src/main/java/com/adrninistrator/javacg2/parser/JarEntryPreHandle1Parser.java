package com.adrninistrator.javacg2.parser;

import com.adrninistrator.javacg2.common.JavaCG2CommonNameConstants;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.common.SpringAnnotationConstants;
import com.adrninistrator.javacg2.conf.JavaCG2ConfInfo;
import com.adrninistrator.javacg2.dto.inputoutput.JavaCG2InputAndOutput;
import com.adrninistrator.javacg2.dto.jar.ClassAndJarNum;
import com.adrninistrator.javacg2.dto.method.MethodArgReturnTypes;
import com.adrninistrator.javacg2.extensions.codeparser.JarEntryOtherFileParser;
import com.adrninistrator.javacg2.extensions.manager.ExtensionsManager;
import com.adrninistrator.javacg2.spring.SpringDefineAopHandler;
import com.adrninistrator.javacg2.spring.SpringDefineBeanHandler;
import com.adrninistrator.javacg2.spring.SpringDefineComponentScanHandler;
import com.adrninistrator.javacg2.spring.UseSpringBeanByAnnotationHandler;
import com.adrninistrator.javacg2.util.JavaCG2AnnotationUtil;
import com.adrninistrator.javacg2.util.JavaCG2ByteCodeUtil;
import com.adrninistrator.javacg2.util.JavaCG2ClassMethodUtil;
import com.adrninistrator.javacg2.util.JavaCG2JarUtil;
import com.adrninistrator.javacg2.util.JavaCG2SpringUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import net.lingala.zip4j.io.inputstream.ZipInputStream;
import org.apache.bcel.classfile.AnnotationEntry;
import org.apache.bcel.classfile.Code;
import org.apache.bcel.classfile.JavaClass;
import org.apache.bcel.classfile.Method;
import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.IOException;
import java.io.InputStream;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2022/9/14
 * @description: 解析jar文件中的文件，预处理
 * <p>
 * 2026-10-08起，原第二次预处理不再重新遍历jar文件，其需要的每个class文件的信息在当前类遍历jar文件时记录（PreHandleClassInfo），
 * 遍历结束后由JarEntryPreHandle2Parser统一处理，jar文件的遍历次数从3次减少到2次（预处理、正式处理）
 */
public class JarEntryPreHandle1Parser extends AbstractJarEntryParser {

    private static final Logger logger = LoggerFactory.getLogger(JarEntryPreHandle1Parser.class);

    private final boolean parseJarCompatibilityMode;
    private final boolean parseOnlyClassMode;

    private Map<String, List<String>> classImplementsInfoMap;

    private Map<String, Map<MethodArgReturnTypes, Integer>> classExtendsImplMethodWithArgTypesMap;
    private Map<String, Map<MethodArgReturnTypes, Integer>> interfaceMethodWithArgTypesMap;

    private Map<String, Boolean> runnableImplClassMap;
    private Map<String, Boolean> callableImplClassMap;
    private Map<String, Boolean> transactionCallbackImplClassMap;
    private Map<String, Boolean> transactionCallbackWithoutResultChildClassMap;
    private Map<String, Boolean> threadChildClassMap;
    private Set<String> allClassNameSet;

    private Map<String, String> classAndSuperMap;

    private Set<String> interfaceExtendsSet;

    private ClassAndJarNum classAndJarNum;

    private ExtensionsManager extensionsManager;

    private SpringDefineBeanHandler springDefineBeanHandler;

    private SpringDefineComponentScanHandler springDefineComponentScanHandler;

    private SpringDefineAopHandler springDefineAopHandler;

    private UseSpringBeanByAnnotationHandler useSpringBeanByAnnotationHandler;

    /*
        预处理过程中记录的class文件信息列表，顺序与处理jar文件中文件的顺序一致
        遍历结束后由JarEntryPreHandle2Parser处理
     */
    private List<PreHandleClassInfo> preHandleClassInfoList = new ArrayList<>(1000);

    /*
        预处理过程中记录的每个class文件的信息列表（文件路径、jar序号、jar文件名、类名、处理成本），顺序与class文件处理顺序一致
        （module-info、需要忽略的类不计入；需要忽略的类在正式处理阶段同样会被跳过）
        供并行解析分片使用，使并行解析不需要再执行一遍预扫描遍历jar文件（预处理被跳过的模式仍需要预扫描）
     */
    private List<PreHandleClassEntryInfo> classEntryInfoList = new ArrayList<>(1000);

    /*
        注解类名 -> 该注解类上标注的注解类名集合（均使用完整类名）
        用于识别自定义注解通过元注解继承Spring Component注解的情况
     */
    private final Map<String, Set<String>> annotationTypeParentsMap = new HashMap<>(100);

    /*
        类及其类上注解信息，用于元注解解析
        仅记录有注解的类，预处理遍历结束后统一处理
     */
    private final List<PreHandleSpringClassInfo> springClassInfoList = new ArrayList<>(1000);

    public JarEntryPreHandle1Parser(JavaCG2InputAndOutput javaCG2InputAndOutput, boolean onlyOneJar) {
        super(javaCG2InputAndOutput, onlyOneJar);
        JavaCG2ConfInfo javaCG2ConfInfo = javaCG2InputAndOutput.getJavaCG2ConfInfo();
        parseJarCompatibilityMode = javaCG2ConfInfo.isParseJarCompatibilityMode();
        parseOnlyClassMode = javaCG2ConfInfo.isParseOnlyClassMode();
    }

    @Override
    public boolean parse(String jarFilePath) {
        if (!super.parse(jarFilePath)) {
            return false;
        }
        try {
            if (springDefineBeanHandler == null) {
                return true;
            }
            // 第一遍预处理完成后，注解类的元注解信息已收集完整，统一处理通过元注解定义的Spring Bean
            return springDefineBeanHandler.recordMetaComponentInfo(springClassInfoList, annotationTypeParentsMap);
        } finally {
            // 处理完毕后清空，释放内存
            springClassInfoList.clear();
            annotationTypeParentsMap.clear();
        }
    }

    @Override
    protected boolean handleEntry(ZipInputStream zipInputStream, String jarEntryPath) throws IOException {
        if (parseJarCompatibilityMode || parseOnlyClassMode) {
            // 使用Jar兼容性检查模式，仅解析基础信息时，或仅解析类时，跳过后续处理
            return true;
        }

        // 尝试处理jar文件中的class文件
        if (tryHandleClassEntry(zipInputStream, jarEntryPath)) {
            // 是class文件，不再处理
            return true;
        }

        // 非class文件，判断是否需要使用扩展类处理jar文件中的文件
        String jarEntryFileExt = JavaCG2Constants.FLAG_DOT + StringUtils.substringAfterLast(jarEntryPath, JavaCG2Constants.FLAG_DOT);
        logger.debug("jar文件中文件的后缀: [{}] {}", jarEntryPath, jarEntryFileExt);
        List<JarEntryOtherFileParser> jarEntryOtherFileParserList = extensionsManager.getJarEntryOtherFileParserList(jarEntryFileExt);
        if (jarEntryOtherFileParserList == null) {
            // 当前文件不存在对应的扩展类，不处理
            logger.debug("当前文件不存在对应的扩展类，不处理 {}", jarEntryFileExt);
            return true;
        }

        // 存在扩展类需要处理当前文件
        // 将不可重复读的JarInputStream缓存为可以重复读取的ByteArrayInputStream
        InputStream cachedInputStream = JavaCG2Util.cacheInputStream(zipInputStream);
        if (cachedInputStream == null) {
            return false;
        }

        String jarEntryName = JavaCG2JarUtil.getJarEntryNameFromPath(jarEntryPath);
        // 调用扩展类的方法
        for (JarEntryOtherFileParser jarEntryOtherFileParser : jarEntryOtherFileParserList) {
            try {
                // 处理一个jar文件中的文件
                if (!jarEntryOtherFileParser.parseJarEntryOtherFile(cachedInputStream, jarEntryPath, jarEntryName)) {
                    logger.error("处理一个jar文件中的文件失败 {} {}", jarEntryOtherFileParser.getClass().getName(), jarEntryPath);
                    return false;
                }
            } catch (Throwable e) {
                // 内部有可能抛出Error等非Exception异常，需要捕获
                logger.error("处理文件出现未知异常 {} ", jarEntryPath, e);
                return false;
            }
            // 重置缓存的InputStream，使下次能够从头开始继续读取
            cachedInputStream.reset();
        }

        return true;
    }

    @Override
    protected boolean handleClassEntry(JavaClass javaClass, String jarEntryPath) {
        String className = javaClass.getClassName();
        boolean ignoredClass = javaCG2ElManager.checkIgnoreParseClass(className);

        /*
            记录当前class文件的信息，供并行解析分片使用（module-info不计入，与并行预扫描的枚举规则一致；
            需要忽略的类不计入——正式处理阶段同样会跳过，且不会参与重复类的判定）
         */
        if (!ignoredClass && !JavaCG2Constants.MODULE_INFO_CLASS.equals(jarEntryPath) && !jarEntryPath.endsWith(JavaCG2Constants.MODULE_INFO_CLASS_SUFFIX)) {
            classEntryInfoList.add(new PreHandleClassEntryInfo(jarEntryPath, lastJarNum, lastJarFileName, className, genClassFileCost(javaClass)));
        }

        if (ignoredClass) {
            logger.debug("跳过解析类 {}", className);
            return true;
        }

        // 记录类名及所在的jar文件序号
        classAndJarNum.put(javaClass.getClassName(), lastJarNum);

        if (javaClass.isInterface()) {
            if (javaClass.isAnnotation()) {
                // 注解类本身不做接口/类的预处理，但需要记录其元注解，供自定义注解识别Spring Component使用
                recordAnnotationTypeParents(javaClass);
                return true;
            }

            // 对一个接口进行预处理
            preHandle1Interface(javaClass);

            // 记录接口的信息，供第二次预处理使用
            recordPreHandleClassInfo(javaClass, JavaCG2ByteCodeUtil.genInterfaceMethodWithArgTypes(javaClass.getMethods()));
            return true;
        }

        // 对一个类进行预处理
        preHandle1Class(javaClass);

        // 处理通过注解定义的Spring Bean信息（Spring依赖注入字段解析不依赖符号执行，始终执行）
        if (!springDefineBeanHandler.recordSpringInfo(javaClass)) {
            return false;
        }
        // 处理通过注解定义的Spring包扫描路径
        springDefineComponentScanHandler.recordSpringInfo(javaClass);
        // 处理通过注解定义的Spring AOP信息
        springDefineAopHandler.recordSpringInfo(javaClass);
        // 记录类及其类上注解信息，供元注解解析使用（直接注解的Spring Bean已在上方记录）
        recordSpringClassInfo(javaClass);

        /*
            记录类中带有Spring相关注解的字段信息，原在第二次预处理中执行
            仅依赖当前类的信息，不依赖其他类的预处理结果，可在当前类执行
         */
        useSpringBeanByAnnotationHandler.recordClassFieldsWithSpringAnnotation(javaClass);

        // 记录类的信息，供第二次预处理使用
        recordPreHandleClassInfo(javaClass, JavaCG2ByteCodeUtil.genExtendsClassMethodWithArgTypes(javaClass.getMethods()));
        return true;
    }

    // 记录注解类的元注解信息
    private void recordAnnotationTypeParents(JavaClass javaClass) {
        AnnotationEntry[] annotationEntries = javaClass.getAnnotationEntries();
        if (annotationEntries == null || annotationEntries.length == 0) {
            return;
        }
        Set<String> parentSet = new HashSet<>(annotationEntries.length);
        for (AnnotationEntry annotationEntry : annotationEntries) {
            parentSet.add(JavaCG2SpringUtil.typeSignatureToClassName(annotationEntry.getAnnotationType()));
        }
        annotationTypeParentsMap.put(javaClass.getClassName(), parentSet);
    }

    // 记录类及其类上注解信息，供元注解解析使用
    private void recordSpringClassInfo(JavaClass javaClass) {
        AnnotationEntry[] annotationEntries = javaClass.getAnnotationEntries();
        if (annotationEntries == null || annotationEntries.length == 0) {
            return;
        }
        List<PreHandleSpringAnnotationInfo> annotationInfoList = new ArrayList<>(annotationEntries.length);
        for (AnnotationEntry annotationEntry : annotationEntries) {
            String annotationType = annotationEntry.getAnnotationType();
            String value = null;
            try {
                value = JavaCG2AnnotationUtil.getAnnotationAttributeStringValue(annotationEntry, SpringAnnotationConstants.ANNOTATION_ATTRIBUTE_VALUE);
            } catch (Exception e) {
                // value属性不是String/Class类型，忽略
                logger.debug("获取注解value属性值失败 {} {}", annotationType, e.getMessage());
            }
            annotationInfoList.add(new PreHandleSpringAnnotationInfo(annotationType, JavaCG2SpringUtil.typeSignatureToClassName(annotationType), value));
        }
        springClassInfoList.add(new PreHandleSpringClassInfo(javaClass.getClassName(), annotationInfoList));
    }

    // 生成当前class文件的处理成本（方法代码总长度），用于并行解析分片时按成本均衡
    private int genClassFileCost(JavaClass javaClass) {
        int cost = 0;
        for (Method method : javaClass.getMethods()) {
            Code code = method.getCode();
            if (code != null && code.getCode() != null) {
                cost += code.getCode().length;
            }
        }
        return cost;
    }

    // 获取预处理过程中记录的每个class文件的信息列表，顺序与class文件处理顺序一致
    public List<PreHandleClassEntryInfo> getClassEntryInfoList() {
        return classEntryInfoList;
    }

    // 记录class文件的信息，供第二次预处理使用
    private void recordPreHandleClassInfo(JavaClass javaClass, Map<MethodArgReturnTypes, Integer> methodArgReturnTypesMap) {
        preHandleClassInfoList.add(new PreHandleClassInfo(javaClass.getClassName(), javaClass.isClass(), javaClass.getAccessFlags(),
                javaClass.getSuperclassName(), javaClass.getInterfaceNames(), methodArgReturnTypesMap));
    }

    // 获取预处理过程中记录的class文件信息列表
    public List<PreHandleClassInfo> getPreHandleClassInfoList() {
        return preHandleClassInfoList;
    }

    // 清空预处理过程中记录的class文件信息列表（第二次预处理处理后调用，释放内存）
    public void clearPreHandleClassInfoList() {
        preHandleClassInfoList = null;
    }

    // 对一个接口进行预处理
    private void preHandle1Interface(JavaClass interfaceClass) {
        if (interfaceClass.isAnnotation()) {
            // 不处理注解
            return;
        }

        String interfaceName = interfaceClass.getClassName();
        // 记录接口的方法
        Method[] methods = interfaceClass.getMethods();
        if (ArrayUtils.isNotEmpty(methods) &&
                !interfaceMethodWithArgTypesMap.containsKey(interfaceName)) {
            Map<MethodArgReturnTypes, Integer> currentInterfaceMethodWithArgTypesMap = JavaCG2ByteCodeUtil.genInterfaceMethodWithArgTypes(methods);
            interfaceMethodWithArgTypesMap.put(interfaceName, currentInterfaceMethodWithArgTypesMap);
        }

        String[] superInterfaceNames = interfaceClass.getInterfaceNames();
        if (superInterfaceNames.length > 0) {
            // 记录涉及继承的接口
            interfaceExtendsSet.add(interfaceName);
            interfaceExtendsSet.addAll(Arrays.asList(superInterfaceNames));
        }
    }

    // 对一个Class进行预处理
    private boolean preHandle1Class(JavaClass javaClass) {
        String className = javaClass.getClassName();
        allClassNameSet.add(className);

        String[] interfaceNames = javaClass.getInterfaceNames();

        if (interfaceNames.length > 0 &&
                !classImplementsInfoMap.containsKey(className)) {
            List<String> interfaceNameList = new ArrayList<>(interfaceNames.length);
            interfaceNameList.addAll(Arrays.asList(interfaceNames));

            // 记录类实现的接口
            classImplementsInfoMap.put(className, interfaceNameList);
            // 记录类中可能涉及实现的相关方法
            Method[] methods = javaClass.getMethods();
            if (ArrayUtils.isNotEmpty(methods)) {
                Map<MethodArgReturnTypes, Integer> implClassMethodWithArgTypesMap = JavaCG2ByteCodeUtil.genImplClassMethodWithArgTypes(methods);
                JavaCG2ClassMethodUtil.copyClassMethodMap(classExtendsImplMethodWithArgTypesMap, className, implClassMethodWithArgTypesMap);
            }

            if (!javaClass.isAbstract()) {
                if (interfaceNameList.contains(JavaCG2CommonNameConstants.CLASS_NAME_RUNNABLE)) {
                    // 找到Runnable实现类
                    runnableImplClassMap.put(className, Boolean.FALSE);
                }
                if (interfaceNameList.contains(JavaCG2CommonNameConstants.CLASS_NAME_CALLABLE)) {
                    // 找到Callable实现类
                    callableImplClassMap.put(className, Boolean.FALSE);
                }
                if (interfaceNameList.contains(JavaCG2CommonNameConstants.CLASS_NAME_TRANSACTION_CALLBACK)) {
                    // 找到TransactionCallback实现类
                    transactionCallbackImplClassMap.put(className, Boolean.FALSE);
                }
            }
        }

        // 获得父类和子类信息
        String superClassName = javaClass.getSuperclassName();
        if (JavaCG2CommonNameConstants.CLASS_NAME_THREAD.equals(superClassName)) {
            // 找到Thread的子类
            threadChildClassMap.put(className, Boolean.FALSE);
        } else if (JavaCG2CommonNameConstants.CLASS_NAME_TIMER_TASK.equals(superClassName)) {
            // 找到TimerTask的子类，按照Runnable实现类处理
            runnableImplClassMap.put(className, Boolean.FALSE);
        } else if (JavaCG2CommonNameConstants.CLASS_NAME_TRANSACTION_CALLBACK_WITHOUT_RESULT.equals(superClassName)) {
            // 找到TransactionCallbackWithoutResult实现类
            transactionCallbackWithoutResultChildClassMap.put(className, Boolean.FALSE);
        }

        // 若当前类的父类非Object，则记录当前类及对应的父类
        if (!JavaCG2ClassMethodUtil.isObjectClass(superClassName)) {
            classAndSuperMap.put(className, superClassName);
        }
        return true;
    }

    public void setClassImplementsInfoMap(Map<String, List<String>> classImplementsInfoMap) {
        this.classImplementsInfoMap = classImplementsInfoMap;
    }

    public void setClassExtendsImplMethodWithArgTypesMap(Map<String, Map<MethodArgReturnTypes, Integer>> classExtendsImplMethodWithArgTypesMap) {
        this.classExtendsImplMethodWithArgTypesMap = classExtendsImplMethodWithArgTypesMap;
    }

    public void setInterfaceMethodWithArgTypesMap(Map<String, Map<MethodArgReturnTypes, Integer>> interfaceMethodWithArgTypesMap) {
        this.interfaceMethodWithArgTypesMap = interfaceMethodWithArgTypesMap;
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

    public void setAllClassNameSet(Set<String> allClassNameSet) {
        this.allClassNameSet = allClassNameSet;
    }

    public void setClassAndSuperMap(Map<String, String> classAndSuperMap) {
        this.classAndSuperMap = classAndSuperMap;
    }

    public void setInterfaceExtendsSet(Set<String> interfaceExtendsSet) {
        this.interfaceExtendsSet = interfaceExtendsSet;
    }

    public void setClassAndJarNum(ClassAndJarNum classAndJarNum) {
        this.classAndJarNum = classAndJarNum;
    }

    public void setExtensionsManager(ExtensionsManager extensionsManager) {
        this.extensionsManager = extensionsManager;
    }

    public void setSpringDefineBeanHandler(SpringDefineBeanHandler springDefineBeanHandler) {
        this.springDefineBeanHandler = springDefineBeanHandler;
    }

    public void setSpringDefineComponentScanHandler(SpringDefineComponentScanHandler springDefineComponentScanHandler) {
        this.springDefineComponentScanHandler = springDefineComponentScanHandler;
    }

    public void setSpringDefineAopHandler(SpringDefineAopHandler springDefineAopHandler) {
        this.springDefineAopHandler = springDefineAopHandler;
    }

    // 设置处理通过注解使用Spring Bean的信息的处理类
    public void setUseSpringBeanByAnnotationHandler(UseSpringBeanByAnnotationHandler useSpringBeanByAnnotationHandler) {
        this.useSpringBeanByAnnotationHandler = useSpringBeanByAnnotationHandler;
    }
}
