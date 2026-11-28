package com.adrninistrator.javacg2.util;

import com.adrninistrator.javacg2.common.SpringAnnotationConstants;
import org.apache.bcel.classfile.Utility;
import org.apache.commons.lang3.StringUtils;

import java.util.HashSet;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2025/6/24
 * @description:
 */
public class JavaCG2SpringUtil {

    /**
     * 判断是否为Spring Component相关注解，或@Named注解
     *
     * @param annotationType 注解的原始类型
     * @return
     */
    public static boolean checkComponentAnnotation(String annotationType) {
        for (String annotation : SpringAnnotationConstants.ANNOTATION_TYPE_COMPONENTS) {
            if (annotation.equals(annotationType)) {
                return true;
            }
        }
        // 再判断是否有@Named注解（javax/jakarta）
        return SpringAnnotationConstants.ANNOTATION_TYPE_NAMED.equals(annotationType)
                || SpringAnnotationConstants.ANNOTATION_TYPE_NAMED_JAKARTA.equals(annotationType);
    }

    /**
     * 判断注解（包括自定义注解通过元注解继承的情况）是否属于Spring Component相关注解
     *
     * @param annotationType       直接使用的注解类型（类型签名字符串，如 Lcom/foo/MyService;）
     * @param annotationParentsMap 注解类名 -> 该注解类上标注的注解类名集合（均使用完整类名，不含L;）
     * @return
     */
    public static boolean checkComponentAnnotationWithMeta(String annotationType, Map<String, Set<String>> annotationParentsMap) {
        return checkAnnotationWithMeta(annotationType, annotationParentsMap, new HashSet<>());
    }

    private static boolean checkAnnotationWithMeta(String annotationType, Map<String, Set<String>> annotationParentsMap, Set<String> visited) {
        // 先按直接注解判断
        if (checkComponentAnnotation(annotationType)) {
            return true;
        }
        if (annotationParentsMap == null || annotationParentsMap.isEmpty()) {
            return false;
        }
        String annotationClassName = typeSignatureToClassName(annotationType);
        if (!visited.add(annotationClassName)) {
            // 已处理过，避免元注解循环
            return false;
        }
        Set<String> parentSet = annotationParentsMap.get(annotationClassName);
        if (parentSet == null || parentSet.isEmpty()) {
            return false;
        }
        for (String parent : parentSet) {
            String parentType = "L" + parent.replace('.', '/') + ";";
            if (checkAnnotationWithMeta(parentType, annotationParentsMap, visited)) {
                return true;
            }
        }
        return false;
    }

    /**
     * 将类型签名字符串转换为完整类名
     *
     * @param typeSignature 如 Lcom/foo/Bar;
     * @return 如 com.foo.Bar
     */
    public static String typeSignatureToClassName(String typeSignature) {
        try {
            return Utility.typeSignatureToString(typeSignature, false);
        } catch (Exception e) {
            return typeSignature;
        }
    }

    /**
     * 判断是否为Spring ComponentScan注解
     *
     * @param annotationType 注解的原始类型
     * @return
     */
    public static boolean checkComponentScanAnnotation(String annotationType) {
        return SpringAnnotationConstants.ANNOTATION_TYPE_COMPONENT_SCAN.equals(annotationType);
    }

    /**
     * 判断是否为Configuration注解
     *
     * @param annotationType
     * @return
     */
    public static boolean checkConfigurationAnnotation(String annotationType) {
        return SpringAnnotationConstants.ANNOTATION_TYPE_CONFIGURATION.equals(annotationType)
                || SpringAnnotationConstants.ANNOTATION_TYPE_SPRING_BOOT_CONFIGURATION.equals(annotationType)
                || SpringAnnotationConstants.ANNOTATION_TYPE_SPRING_BOOT_APPLICATION.equals(annotationType);
    }

    /**
     * 判断是否为Bean注解
     *
     * @param annotationType
     * @return
     */
    public static boolean checkBeanAnnotation(String annotationType) {
        return SpringAnnotationConstants.ANNOTATION_TYPE_BEAN.equals(annotationType);
    }

    /**
     * 判断是否为Aspect注解
     *
     * @param annotationType
     * @return
     */
    public static boolean checkAspectAnnotation(String annotationType) {
        return SpringAnnotationConstants.ANNOTATION_TYPE_ASPECT.equals(annotationType);
    }

    /**
     * 判断是否为Order注解
     *
     * @param annotationType
     * @return
     */
    public static boolean checkOrderAnnotation(String annotationType) {
        return SpringAnnotationConstants.ANNOTATION_TYPE_ORDER.equals(annotationType);
    }

    /**
     * 判断是否为Pointcut注解
     *
     * @param annotationType
     * @return
     */
    public static boolean checkPointcutAnnotation(String annotationType) {
        return SpringAnnotationConstants.ANNOTATION_TYPE_POINTCUT.equals(annotationType);
    }

    /**
     * 判断是否为Advice相关注解
     *
     * @param annotationType
     * @return
     */
    public static boolean checkAdviceAnnotation(String annotationType) {
        return StringUtils.equalsAny(annotationType, SpringAnnotationConstants.ANNOTATION_TYPE_ADVICES);
    }

    private JavaCG2SpringUtil() {
        throw new IllegalStateException("illegal");
    }
}
