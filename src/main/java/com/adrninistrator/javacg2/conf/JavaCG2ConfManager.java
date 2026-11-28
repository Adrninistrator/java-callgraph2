package com.adrninistrator.javacg2.conf;

import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.common.enums.JavaCG2CalleeRawActualEnum;
import com.adrninistrator.javacg2.conf.enums.JavaCG2ConfigKeyEnum;
import com.adrninistrator.javacg2.conf.enums.JavaCG2OtherConfigFileUseSetEnum;
import com.adrninistrator.javacg2.exceptions.JavaCG2ConfigException;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.HashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2022/11/4
 * @description: 配置参数管理类
 */
public class JavaCG2ConfManager {
    private static final Logger logger = LoggerFactory.getLogger(JavaCG2ConfManager.class);

    public static JavaCG2ConfInfo getConfInfo(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper) {
        JavaCG2ConfInfo javaCG2ConfInfo = new JavaCG2ConfInfo();
        boolean parseMethodCallTypeValue = javaCG2ConfigureWrapper.getMainConfig(JavaCG2ConfigKeyEnum.CKE_PARSE_METHOD_CALL_TYPE_VALUE);
        javaCG2ConfInfo.setParseMethodCallTypeValue(parseMethodCallTypeValue);

        boolean firstParseInitMethodType = javaCG2ConfigureWrapper.getMainConfig(JavaCG2ConfigKeyEnum.CKE_FIRST_PARSE_INIT_METHOD_TYPE);
        boolean analyseFieldRelationship = javaCG2ConfigureWrapper.getMainConfig(JavaCG2ConfigKeyEnum.CKE_ANALYSE_FIELD_RELATIONSHIP);

        if (!parseMethodCallTypeValue) {
            if (firstParseInitMethodType) {
                String logContent = String.format("配置文件 %s 中的 %s 参数值为false时， %s 参数值不会生效-1", JavaCG2ConfigKeyEnum.CKE_PARSE_METHOD_CALL_TYPE_VALUE.getFileName(),
                        JavaCG2ConfigKeyEnum.CKE_PARSE_METHOD_CALL_TYPE_VALUE.getKey(), JavaCG2ConfigKeyEnum.CKE_FIRST_PARSE_INIT_METHOD_TYPE.getKey());
                logger.warn("{}", logContent);
                firstParseInitMethodType = false;
            }
            if (analyseFieldRelationship) {
                String logContent = String.format("配置文件 %s 中的 %s 参数值为false时， %s 参数值不会生效-2", JavaCG2ConfigKeyEnum.CKE_PARSE_METHOD_CALL_TYPE_VALUE.getFileName(),
                        JavaCG2ConfigKeyEnum.CKE_PARSE_METHOD_CALL_TYPE_VALUE.getKey(), JavaCG2ConfigKeyEnum.CKE_ANALYSE_FIELD_RELATIONSHIP.getKey());
                logger.warn("{}", logContent);
                analyseFieldRelationship = false;
            }
        }

        javaCG2ConfInfo.setFirstParseInitMethodType(firstParseInitMethodType);
        javaCG2ConfInfo.setAnalyseFieldRelationship(analyseFieldRelationship);

        // 处理解析方法调用时，通过new创建的被调用类型使用原始类型还是实际类型
        handleCalleeNewRawActual(javaCG2ConfigureWrapper, javaCG2ConfInfo);

        // 处理解析方法调用时，被调用对象为Spring Bean，类型使用原始类型还是实际类型（支持字段注入）
        handleCalleeSpringBeanRawActual(javaCG2ConfigureWrapper, javaCG2ConfInfo);

        // 处理 fr_eq_conversion_method.properties 中的配置参数
        handleFrEqConversionMethod(javaCG2ConfigureWrapper, javaCG2ConfInfo);

        boolean parseJarCompatibilityMode = javaCG2ConfigureWrapper.getMainConfig(JavaCG2ConfigKeyEnum.CKE_PARSE_JAR_COMPATIBILITY_MODE);
        if (parseJarCompatibilityMode) {
            logger.info("使用Jar兼容性检查模式，仅解析类、方法、字段等基础信息");
        }
        javaCG2ConfInfo.setParseJarCompatibilityMode(parseJarCompatibilityMode);

        boolean parseOnlyClassMode = javaCG2ConfigureWrapper.getMainConfig(JavaCG2ConfigKeyEnum.CKE_PARSE_ONLY_CLASS_MODE);
        if (parseOnlyClassMode) {
            logger.info("仅解析类信息");
        }
        javaCG2ConfInfo.setParseOnlyClassMode(parseOnlyClassMode);

        int parseThreadNum = javaCG2ConfigureWrapper.getMainConfig(JavaCG2ConfigKeyEnum.CKE_PARSE_THREAD_NUM);
        if (parseThreadNum == 0) {
            // 参数值为0时自动设置并行线程数量：取 min(4, 机器逻辑CPU数量)，与历史实测的最优线程数一致
            int cpuNum = Runtime.getRuntime().availableProcessors();
            parseThreadNum = Math.min(4, cpuNum);
            logger.info("参数 {} 值为0，自动设置并行线程数量为 {}（min(4, 逻辑CPU数量 {}））",
                    JavaCG2ConfigKeyEnum.CKE_PARSE_THREAD_NUM.getKey(), parseThreadNum, cpuNum);
        } else if (parseThreadNum < 0) {
            String parseThreadNumError = String.format("配置文件 %s 中的 %s 参数值非法 %s，使用默认值1，即串行解析",
                    JavaCG2ConfigKeyEnum.CKE_PARSE_THREAD_NUM.getFileName(), JavaCG2ConfigKeyEnum.CKE_PARSE_THREAD_NUM.getKey(), parseThreadNum);
            logger.warn("{}", parseThreadNumError);
            parseThreadNum = 1;
        } else if (parseThreadNum > 1) {
            int cpuNum = Runtime.getRuntime().availableProcessors();
            if (parseThreadNum > cpuNum) {
                logger.warn("参数 {} 设置的并行线程数量 {} 大于机器逻辑CPU数量 {}，可能无法获得预期加速效果，建议使用0（自动）或不超过CPU数量",
                        JavaCG2ConfigKeyEnum.CKE_PARSE_THREAD_NUM.getKey(), parseThreadNum, cpuNum);
            }
            logger.info("解析jar包中的文件（正式处理阶段）使用的并行线程数量: {}", parseThreadNum);
        }
        javaCG2ConfInfo.setParseThreadNum(parseThreadNum);

        return javaCG2ConfInfo;
    }

    // 处理 fr_eq_conversion_method.properties 中的配置参数
    private static void handleFrEqConversionMethod(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper, JavaCG2ConfInfo javaCG2ConfInfo) throws JavaCG2ConfigException {
        Map<String, Map<String, Integer>> frEqConversionMethodMap = new HashMap<>();
        javaCG2ConfInfo.setFrEqConversionMethodMap(frEqConversionMethodMap);
        Set<String> frEqConversionMethodSet = javaCG2ConfigureWrapper.getOtherConfigSet(JavaCG2OtherConfigFileUseSetEnum.OCFUSE_FR_EQ_CONVERSION_METHOD, true);
        if (JavaCG2Util.isCollectionEmpty(frEqConversionMethodSet)) {
            return;
        }
        String configKey = JavaCG2OtherConfigFileUseSetEnum.OCFUSE_FR_EQ_CONVERSION_METHOD.getKey();
        for (String frEqConversionMethod : frEqConversionMethodSet) {
            String[] data1 = StringUtils.splitPreserveAllTokens(frEqConversionMethod, JavaCG2Constants.FLAG_EQUAL);
            if (data1.length != 2) {
                String errorMsg = "配置文件内容不是合法的properties参数 " + configKey + " " + frEqConversionMethod;
                logger.error(errorMsg);
                throw new JavaCG2ConfigException(errorMsg);
            }
            String classAndMethod = data1[0];
            int argObjSeq = Integer.parseInt(data1[1]);
            if (argObjSeq < 0) {
                String errorMsg = "配置文件被调用对象（使用0表示）或方法参数（从1开始）序号非法 " + configKey + " " + frEqConversionMethod;
                logger.error(errorMsg);
                throw new JavaCG2ConfigException(errorMsg);
            }
            String[] data2 = StringUtils.splitPreserveAllTokens(classAndMethod, JavaCG2Constants.FLAG_COLON);
            if (data2.length != 2) {
                String errorMsg = "配置文件内容不是合法的类名与方法名 " + configKey + " " + frEqConversionMethod;
                logger.error(errorMsg);
                throw new JavaCG2ConfigException(errorMsg);
            }
            String className = data2[0];
            String methodName = data2[1];
            Map<String, Integer> methodMap = frEqConversionMethodMap.computeIfAbsent(className, k -> new HashMap<>());
            methodMap.put(methodName, argObjSeq);
        }
    }

    // 处理解析方法调用时，通过new创建的被调用类型使用原始类型还是实际类型
    private static void handleCalleeNewRawActual(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper, JavaCG2ConfInfo javaCG2ConfInfo) {
        String handleCalleeNewRawActualStr = javaCG2ConfigureWrapper.getMainConfig(JavaCG2ConfigKeyEnum.CKE_HANDLE_CALLEE_NEW_RAW_ACTUAL);
        JavaCG2CalleeRawActualEnum calleeNewRawActual = JavaCG2CalleeRawActualEnum.getFromType(handleCalleeNewRawActualStr);
        switch (Objects.requireNonNull(calleeNewRawActual)) {
            case CRAE_ONLY_RAW:
                javaCG2ConfInfo.setHandleCalleeNewRaw(true);
                javaCG2ConfInfo.setHandleCalleeNewActual(false);
                break;
            case CRAE_ONLY_ACTUAL:
                javaCG2ConfInfo.setHandleCalleeNewRaw(false);
                javaCG2ConfInfo.setHandleCalleeNewActual(true);
                break;
            case CRAE_RAW_ACTUAL:
                javaCG2ConfInfo.setHandleCalleeNewRaw(true);
                javaCG2ConfInfo.setHandleCalleeNewActual(true);
                break;
        }
    }

    // 处理解析方法调用时，被调用对象为Spring Bean，类型使用原始类型还是实际类型（支持字段注入）
    private static void handleCalleeSpringBeanRawActual(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper, JavaCG2ConfInfo javaCG2ConfInfo) {
        String handleCalleeSpringBeanRawActualStr = javaCG2ConfigureWrapper.getMainConfig(JavaCG2ConfigKeyEnum.CKE_HANDLE_CALLEE_SPRING_BEAN_RAW_ACTUAL);
        JavaCG2CalleeRawActualEnum springBeanCalleeNewRawActual = JavaCG2CalleeRawActualEnum.getFromType(handleCalleeSpringBeanRawActualStr);
        switch (Objects.requireNonNull(springBeanCalleeNewRawActual)) {
            case CRAE_ONLY_RAW:
                javaCG2ConfInfo.setHandleCalleeSpringBeanRaw(true);
                javaCG2ConfInfo.setHandleCalleeSpringBeanActual(false);
                break;
            case CRAE_ONLY_ACTUAL:
                javaCG2ConfInfo.setHandleCalleeSpringBeanRaw(false);
                javaCG2ConfInfo.setHandleCalleeSpringBeanActual(true);
                break;
            case CRAE_RAW_ACTUAL:
                javaCG2ConfInfo.setHandleCalleeSpringBeanRaw(true);
                javaCG2ConfInfo.setHandleCalleeSpringBeanActual(true);
                break;
        }
    }

    private JavaCG2ConfManager() {
        throw new IllegalStateException("illegal");
    }
}
