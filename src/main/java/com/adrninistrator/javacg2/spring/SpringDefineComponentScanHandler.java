package com.adrninistrator.javacg2.spring;

import com.adrninistrator.javacg2.common.SpringAnnotationConstants;
import com.adrninistrator.javacg2.util.JavaCG2AnnotationUtil;
import com.adrninistrator.javacg2.util.JavaCG2ClassMethodUtil;
import com.adrninistrator.javacg2.util.JavaCG2SpringUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.bcel.classfile.AnnotationEntry;
import org.apache.bcel.classfile.JavaClass;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * @author adrninistrator
 * @date 2025/6/22
 * @description: 处理通过注解定义的Spring包扫描路径
 */
public class SpringDefineComponentScanHandler {

    /*
        保存Spring包扫描路径信息
        key:    @ComponentScan注解所在类名
        value:  对应包扫描路径列表
     */
    private final Map<String, List<String>> springComponentScanMap = new HashMap<>();

    /**
     * 处理通过注解定义的Spring包扫描路径
     *
     * @param javaClass
     */
    public void recordSpringInfo(JavaClass javaClass) {
        /*
            不再要求类上必须存在@Configuration注解：
            - Spring允许任意类（@Component、@SpringBootApplication、自定义stereotype等）携带@ComponentScan；
            - 多个@ComponentScan注解的扫描路径会合并，而不是后一个覆盖前一个。
         */
        for (AnnotationEntry annotationEntry : javaClass.getAnnotationEntries()) {
            String annotationType = annotationEntry.getAnnotationType();
            if (JavaCG2SpringUtil.checkComponentScanAnnotation(annotationType)) {
                // 处理ComponentScan注解
                List<String> basePackages = JavaCG2AnnotationUtil.getAnnotationAttributeStringArrayValue(annotationEntry,
                        SpringAnnotationConstants.ANNOTATION_ATTRIBUTE_BASE_PACKAGES, SpringAnnotationConstants.ANNOTATION_ATTRIBUTE_VALUE);
                addComponentScan(javaClass, basePackages);
                continue;
            }
            if (SpringAnnotationConstants.ANNOTATION_TYPE_SPRING_BOOT_APPLICATION.equals(annotationType)) {
                // @SpringBootApplication隐含@ComponentScan，扫描路径来自scanBasePackages/scanBasePackageClasses，默认使用类所在包
                List<String> basePackages = JavaCG2AnnotationUtil.getAnnotationAttributeStringArrayValue(annotationEntry,
                        SpringAnnotationConstants.ANNOTATION_ATTRIBUTE_SCAN_BASE_PACKAGES);
                if (JavaCG2Util.isCollectionEmpty(basePackages)) {
                    List<String> scanBasePackageClassList = JavaCG2AnnotationUtil.getAnnotationAttributeClassArrayValue(annotationEntry,
                            SpringAnnotationConstants.ANNOTATION_ATTRIBUTE_SCAN_BASE_PACKAGE_CLASSES);
                    if (!JavaCG2Util.isCollectionEmpty(scanBasePackageClassList)) {
                        basePackages = new ArrayList<>(scanBasePackageClassList.size());
                        for (String scanBasePackageClass : scanBasePackageClassList) {
                            basePackages.add(JavaCG2ClassMethodUtil.getPackageName(scanBasePackageClass));
                        }
                    }
                }
                addComponentScan(javaClass, basePackages);
            }
        }
    }

    // 添加ComponentScan注解的扫描路径
    private void addComponentScan(JavaClass javaClass, List<String> basePackages) {
        if (JavaCG2Util.isCollectionEmpty(basePackages)) {
            // 注解的扫描路径属性值为空，使用类所在的包名
            basePackages = Collections.singletonList(javaClass.getPackageName());
        }
        List<String> basePackageList = springComponentScanMap.computeIfAbsent(javaClass.getClassName(), k -> new ArrayList<>());
        for (String basePackage : basePackages) {
            if (!basePackageList.contains(basePackage)) {
                basePackageList.add(basePackage);
            }
        }
    }

    public Map<String, List<String>> getSpringComponentScanMap() {
        return springComponentScanMap;
    }
}
