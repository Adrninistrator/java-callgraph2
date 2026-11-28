package com.adrninistrator.javacg2.util;

import com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException;
import com.adrninistrator.javacg2.extensions.annotationattributes.AnnotationAttributesFormatterInterface;
import org.apache.bcel.classfile.AnnotationElementValue;
import org.apache.bcel.classfile.AnnotationEntry;
import org.apache.bcel.classfile.ArrayElementValue;
import org.apache.bcel.classfile.ClassElementValue;
import org.apache.bcel.classfile.ElementValue;
import org.apache.bcel.classfile.ElementValuePair;
import org.apache.bcel.classfile.EnumElementValue;
import org.apache.bcel.classfile.SimpleElementValue;
import org.apache.bcel.classfile.Utility;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.Writer;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2022/8/28
 * @description: 对注解进行处理的工具类
 */
public class JavaCG2AnnotationUtil {

    private static final Logger logger = LoggerFactory.getLogger(JavaCG2AnnotationUtil.class);

    /**
     * 获取注解中指定名称的注解属性值，String类型
     *
     * @param annotationEntry
     * @param annotationAttributeNames
     * @return
     */
    public static String getAnnotationAttributeStringValue(AnnotationEntry annotationEntry, String... annotationAttributeNames) {
        for (ElementValuePair elementValuePair : annotationEntry.getElementValuePairs()) {
            ElementValue elementValue = elementValuePair.getValue();
            if (!StringUtils.equalsAny(elementValuePair.getNameString(), annotationAttributeNames)) {
                continue;
            }

            if (elementValue instanceof SimpleElementValue) {
                return elementValue.toString();
            }

            if (elementValue instanceof ClassElementValue) {
                ClassElementValue classElementValue = (ClassElementValue) elementValue;
                return Utility.typeSignatureToString(classElementValue.getClassString(), false);
            }

            throw new JavaCG2RuntimeException("注解属性类型不符合预期 " + elementValuePair.getNameString() + " " + elementValue.getClass().getName());
        }
        return null;
    }

    /**
     * 获取注解中指定名称的注解属性值，String数组类型
     * 找到一个符合预期的注解属性名称就返回
     *
     * @param annotationEntry
     * @param annotationAttributeNames
     * @return
     */
    public static List<String> getAnnotationAttributeStringArrayValue(AnnotationEntry annotationEntry, String... annotationAttributeNames) {
        List<String> stringList = new ArrayList<>();
        for (ElementValuePair elementValuePair : annotationEntry.getElementValuePairs()) {
            if (StringUtils.equalsAny(elementValuePair.getNameString(), annotationAttributeNames)) {
                ElementValue elementValue = elementValuePair.getValue();
                if (!(elementValue instanceof ArrayElementValue)) {
                    throw new JavaCG2RuntimeException("注解属性类型不符合预期 " + elementValuePair.getNameString() + " " + elementValue.getClass().getName());
                }
                ArrayElementValue arrayElementValue = (ArrayElementValue) elementValue;
                for (ElementValue elementValueOfArray : arrayElementValue.getElementValuesArray()) {
                    if (!(elementValueOfArray instanceof SimpleElementValue)) {
                        throw new JavaCG2RuntimeException("注解属性类型不符合预期 " + elementValuePair.getNameString() + " " + elementValue.getClass().getName());
                    }
                    SimpleElementValue simpleElementValue = (SimpleElementValue) elementValueOfArray;
                    stringList.add(simpleElementValue.toString());
                }

                return stringList;
            }
        }
        return stringList;
    }

    /**
     * 将注解信息写入文件
     *
     * @param writer
     * @param annotationEntries
     * @param annotationAttributesFormatter
     * @param objectInfo                    类名、方法或字段信息，可能包含多项
     */
    /**
     * 获取注解中指定名称的注解属性值，class数组类型（支持单个class属性值）
     *
     * @param annotationEntry
     * @param annotationAttributeNames
     * @return 返回class的完整类名列表
     */
    public static List<String> getAnnotationAttributeClassArrayValue(AnnotationEntry annotationEntry, String... annotationAttributeNames) {
        List<String> classNameList = new ArrayList<>();
        for (ElementValuePair elementValuePair : annotationEntry.getElementValuePairs()) {
            if (!StringUtils.equalsAny(elementValuePair.getNameString(), annotationAttributeNames)) {
                continue;
            }
            ElementValue elementValue = elementValuePair.getValue();
            if (elementValue instanceof ClassElementValue) {
                ClassElementValue classElementValue = (ClassElementValue) elementValue;
                classNameList.add(Utility.typeSignatureToString(classElementValue.getClassString(), false));
                return classNameList;
            }
            if (elementValue instanceof ArrayElementValue) {
                ArrayElementValue arrayElementValue = (ArrayElementValue) elementValue;
                for (ElementValue elementValueOfArray : arrayElementValue.getElementValuesArray()) {
                    if (elementValueOfArray instanceof ClassElementValue) {
                        ClassElementValue classElementValue = (ClassElementValue) elementValueOfArray;
                        classNameList.add(Utility.typeSignatureToString(classElementValue.getClassString(), false));
                    }
                }
                return classNameList;
            }
            // 属性类型不是class，返回空列表
            return classNameList;
        }
        return classNameList;
    }

    public static void writeAnnotationInfo(Writer writer,
                                           AnnotationEntry[] annotationEntries,
                                           AnnotationAttributesFormatterInterface annotationAttributesFormatter,
                                           String... objectInfo) {
        if (annotationEntries == null || annotationEntries.length == 0) {
            return;
        }

        String objectInfoStr = JavaCG2FileUtil.appendFileColumn(objectInfo);
        try {
            for (AnnotationEntry annotationEntry : annotationEntries) {
                String annotationClassName = Utility.typeSignatureToString(annotationEntry.getAnnotationType(), false);
                if (annotationEntry.getElementValuePairs() == null || annotationEntry.getElementValuePairs().length == 0) {
                    // 注解属性为空
                    JavaCG2FileUtil.write2FileWithTab(writer, objectInfoStr, annotationClassName);
                    continue;
                }

                // 注解属性非空
                for (ElementValuePair elementValuePair : annotationEntry.getElementValuePairs()) {
                    String formattedValue = annotationAttributesFormatter.format(elementValuePair);
                    JavaCG2FileUtil.write2FileWithTab(writer, objectInfoStr, annotationClassName, elementValuePair.getNameString(), formattedValue);
                }
            }
        } catch (Exception e) {
            logger.error("error ", e);
        }
    }

    /**
     * 记录注解属性值中使用的class类型（包括class、class数组、枚举类型、嵌套注解中的class）
     *
     * @param annotationEntries
     * @param classTypeSet
     */
    public static void recordAllAnnotationClassValue(AnnotationEntry[] annotationEntries, Set<String> classTypeSet) {
        if (annotationEntries == null || annotationEntries.length == 0) {
            return;
        }
        try {
            for (AnnotationEntry annotationEntry : annotationEntries) {
                for (ElementValuePair elementValuePair : annotationEntry.getElementValuePairs()) {
                    recordElementValueClass(elementValuePair.getValue(), classTypeSet);
                }
            }
        } catch (Exception e) {
            logger.error("error ", e);
        }
    }

    private static void recordElementValueClass(ElementValue elementValue, Set<String> classTypeSet) {
        if (elementValue == null) {
            return;
        }
        if (elementValue instanceof ClassElementValue) {
            ClassElementValue classElementValue = (ClassElementValue) elementValue;
            classTypeSet.add(Utility.typeSignatureToString(classElementValue.getClassString(), false));
            return;
        }
        if (elementValue instanceof ArrayElementValue) {
            ArrayElementValue arrayElementValue = (ArrayElementValue) elementValue;
            for (ElementValue elementValueOfArray : arrayElementValue.getElementValuesArray()) {
                recordElementValueClass(elementValueOfArray, classTypeSet);
            }
            return;
        }
        if (elementValue instanceof AnnotationElementValue) {
            AnnotationElementValue annotationElementValue = (AnnotationElementValue) elementValue;
            recordAllAnnotationClassValue(new AnnotationEntry[]{annotationElementValue.getAnnotationEntry()}, classTypeSet);
            return;
        }
        if (elementValue instanceof EnumElementValue) {
            EnumElementValue enumElementValue = (EnumElementValue) elementValue;
            classTypeSet.add(Utility.typeSignatureToString(enumElementValue.getEnumTypeString(), false));
        }
    }

    /**
     * 记录所有的注解类型
     *
     * @param annotationEntries
     * @param annotationTypeSet
     */
    public static void recordAllAnnotationType(AnnotationEntry[] annotationEntries, Set<String> annotationTypeSet) {
        if (annotationEntries == null || annotationEntries.length == 0) {
            return;
        }

        try {
            for (AnnotationEntry annotationEntry : annotationEntries) {
                String annotationClassName = Utility.typeSignatureToString(annotationEntry.getAnnotationType(), false);
                annotationTypeSet.add(annotationClassName);
            }
        } catch (Exception e) {
            logger.error("error ", e);
        }
    }

    private JavaCG2AnnotationUtil() {
        throw new IllegalStateException("illegal");
    }
}
