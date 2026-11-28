package com.adrninistrator.javacg2.parser;

import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.dto.classes.ClassExtendsInfo;
import com.adrninistrator.javacg2.dto.method.MethodArgReturnTypes;
import com.adrninistrator.javacg2.spring.UseSpringBeanByAnnotationHandler;
import com.adrninistrator.javacg2.util.JavaCG2ClassMethodUtil;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2022/9/14
 * @description: 第二次预处理，处理继承及实现相关的信息
 * <p>
 * 2026-10-08起，当前类不再重新遍历jar文件，改为处理第一次预处理遍历jar文件时记录的class文件信息（PreHandleClassInfo）
 * 当前类处理的过滤条件依赖第一次预处理完整执行后才能计算的结果（涉及继承的类的集合），因此需要在第一次预处理遍历结束后执行
 */
public class JarEntryPreHandle2Parser {

    private static final Logger logger = LoggerFactory.getLogger(JarEntryPreHandle2Parser.class);

    // 涉及继承的类名Set
    private final Set<String> classExtendsSet = new HashSet<>(JavaCG2Constants.SIZE_100);

    private final UseSpringBeanByAnnotationHandler useSpringBeanByAnnotationHandler;

    private Map<String, Map<MethodArgReturnTypes, Integer>> classExtendsImplMethodWithArgTypesMap;
    private Map<String, Map<MethodArgReturnTypes, Integer>> interfaceMethodWithArgTypesMap;
    private Map<String, String> classAndSuperMap;
    private Map<String, ClassExtendsInfo> classExtendsInfoMap;
    private Map<String, List<String>> childrenClassMap;
    private Set<String> interfaceExtendsSet;
    private Map<String, List<String>> interfaceExtendsInfoMap;
    private Map<String, List<String>> childrenInterfaceMap;
    private Set<String> allClassNameSet;

    public JarEntryPreHandle2Parser(UseSpringBeanByAnnotationHandler useSpringBeanByAnnotationHandler) {
        this.useSpringBeanByAnnotationHandler = useSpringBeanByAnnotationHandler;
    }

    /**
     * 处理第一次预处理记录的class文件信息
     *
     * @param preHandleClassInfoList 第一次预处理记录的class文件信息列表，顺序与处理jar文件中文件的顺序一致
     * @return
     */
    public boolean processCollectedClassInfo(List<PreHandleClassInfo> preHandleClassInfoList) {
        // 获取涉及继承的类
        genClassExtendsSet();

        // 统计记录的与实际处理（涉及继承）的class文件信息数量及方法签名数量
        int classInfoTotal = preHandleClassInfoList.size();
        int methodMapEntryTotal = 0;
        int usedClassInfoTotal = 0;
        int usedMethodMapEntryTotal = 0;

        for (PreHandleClassInfo preHandleClassInfo : preHandleClassInfoList) {
            Map<MethodArgReturnTypes, Integer> methodArgReturnTypesMap = preHandleClassInfo.getMethodArgReturnTypesMap();
            int methodMapEntryNum = methodArgReturnTypesMap == null ? 0 : methodArgReturnTypesMap.size();
            methodMapEntryTotal += methodMapEntryNum;

            boolean used;
            if (preHandleClassInfo.isClassFlag()) {
                // 查找涉及继承的类的信息
                used = findClassExtendsInfo(preHandleClassInfo);
            } else {
                // 查找涉及继承的接口的信息
                used = findInterfaceExtendsInfo(preHandleClassInfo);
            }
            if (used) {
                usedClassInfoTotal++;
                usedMethodMapEntryTotal += methodMapEntryNum;
            }
        }

        logger.info("第二次预处理：记录的class文件信息 {} 条（方法签名 {} 条），实际处理（涉及继承）{} 条（方法签名 {} 条）",
                classInfoTotal, methodMapEntryTotal, usedClassInfoTotal, usedMethodMapEntryTotal);
        return true;
    }

    // 获取涉及继承的类
    private void genClassExtendsSet() {
        for (Map.Entry<String, String> entry : classAndSuperMap.entrySet()) {
            String superClassName = entry.getValue();
            if (JavaCG2ClassMethodUtil.isClassInJdk(superClassName) && !allClassNameSet.contains(superClassName)) {
                // 若父类是JDK中的类，且在指定的jar包中未找到，则不添加
                continue;
            }
            String className = entry.getKey();
            classExtendsSet.add(className);
            classExtendsSet.add(superClassName);
        }
    }

    // 查找涉及继承的类的信息
    private boolean findClassExtendsInfo(PreHandleClassInfo preHandleClassInfo) {
        String className = preHandleClassInfo.getClassName();
        if (!classExtendsSet.contains(className) || classExtendsInfoMap.containsKey(className)) {
            // 假如当前类不涉及继承，或当前类已处理过，则不处理
            return false;
        }

        String superClassName = preHandleClassInfo.getSuperClassName();
        List<String> childrenClassList = childrenClassMap.computeIfAbsent(superClassName, k -> new ArrayList<>());
        childrenClassList.add(className);

        classExtendsInfoMap.put(className, new ClassExtendsInfo(preHandleClassInfo.getAccessFlags(), superClassName));
        // 记录类中可能涉及继承的方法
        Map<MethodArgReturnTypes, Integer> methodArgReturnTypesMap = preHandleClassInfo.getMethodArgReturnTypesMap();
        if (methodArgReturnTypesMap != null && !methodArgReturnTypesMap.isEmpty()) {
            JavaCG2ClassMethodUtil.copyClassMethodMap(classExtendsImplMethodWithArgTypesMap, className, methodArgReturnTypesMap);
        }
        return true;
    }

    // 查找涉及继承的接口的信息
    private boolean findInterfaceExtendsInfo(PreHandleClassInfo preHandleClassInfo) {
        String interfaceName = preHandleClassInfo.getClassName();
        if (!interfaceExtendsSet.contains(interfaceName) || interfaceExtendsInfoMap.containsKey(interfaceName)) {
            // 假如当前接口不涉及继承，或当前接口已处理过，则不处理
            return false;
        }

        String[] superInterfaceNames = preHandleClassInfo.getInterfaceNames();
        for (String superInterfaceName : superInterfaceNames) {
            List<String> childrenInterfaceList = childrenInterfaceMap.computeIfAbsent(superInterfaceName, k -> new ArrayList<>());
            childrenInterfaceList.add(interfaceName);
        }

        // 记录当前接口的方法信息
        interfaceExtendsInfoMap.put(interfaceName, Arrays.asList(superInterfaceNames));
        interfaceMethodWithArgTypesMap.put(interfaceName, preHandleClassInfo.getMethodArgReturnTypesMap());
        return true;
    }

    //
    public void setClassExtendsImplMethodWithArgTypesMap(Map<String, Map<MethodArgReturnTypes, Integer>> classExtendsImplMethodWithArgTypesMap) {
        this.classExtendsImplMethodWithArgTypesMap = classExtendsImplMethodWithArgTypesMap;
    }

    public void setInterfaceMethodWithArgTypesMap(Map<String, Map<MethodArgReturnTypes, Integer>> interfaceMethodWithArgTypesMap) {
        this.interfaceMethodWithArgTypesMap = interfaceMethodWithArgTypesMap;
    }

    public void setClassAndSuperMap(Map<String, String> classAndSuperMap) {
        this.classAndSuperMap = classAndSuperMap;
    }

    public void setClassExtendsInfoMap(Map<String, ClassExtendsInfo> classExtendsInfoMap) {
        this.classExtendsInfoMap = classExtendsInfoMap;
    }

    public void setChildrenClassMap(Map<String, List<String>> childrenClassMap) {
        this.childrenClassMap = childrenClassMap;
    }

    public void setInterfaceExtendsSet(Set<String> interfaceExtendsSet) {
        this.interfaceExtendsSet = interfaceExtendsSet;
    }

    public void setInterfaceExtendsInfoMap(Map<String, List<String>> interfaceExtendsInfoMap) {
        this.interfaceExtendsInfoMap = interfaceExtendsInfoMap;
    }

    public void setChildrenInterfaceMap(Map<String, List<String>> childrenInterfaceMap) {
        this.childrenInterfaceMap = childrenInterfaceMap;
    }

    public void setAllClassNameSet(Set<String> allClassNameSet) {
        this.allClassNameSet = allClassNameSet;
    }
}
