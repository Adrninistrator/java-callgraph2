package com.adrninistrator.javacg2.common;

import org.apache.bcel.generic.GETFIELD;
import org.apache.bcel.generic.INVOKESTATIC;

import java.lang.invoke.LambdaMetafactory;
import java.util.TimerTask;
import java.util.concurrent.Callable;

/**
 * @author adrninistrator
 * @date 2023/2/10
 * @description:
 */
public class JavaCG2CommonNameConstants {
    public static final String CLASS_NAME_RUNNABLE = Runnable.class.getName();
    public static final String CLASS_NAME_CALLABLE = Callable.class.getName();
    public static final String CLASS_NAME_THREAD = Thread.class.getName();
    public static final String CLASS_NAME_TIMER_TASK = TimerTask.class.getName();
    public static final String CLASS_NAME_OBJECT = Object.class.getName();
    public static final String CLASS_NAME_STRING = String.class.getName();
    public static final String CLASS_NAME_CHAR_SEQUENCE = CharSequence.class.getName();
    public static final String CLASS_NAME_CLASS = Class.class.getName();
    public static final String CLASS_NAME_THROWABLE = Throwable.class.getName();
    public static final String CLASS_NAME_NULL_POINTER_EXCEPTION = NullPointerException.class.getName();

    public static final String CLASS_NAME_TRANSACTION_CALLBACK = "org.springframework.transaction.support.TransactionCallback";
    public static final String CLASS_NAME_TRANSACTION_CALLBACK_WITHOUT_RESULT = "org.springframework.transaction.support.TransactionCallbackWithoutResult";

    public static final String CLASS_NAME_GET_FIELD = GETFIELD.class.getName();

    public static final String CLASS_NAME_LAMBDA_META_FACTORY = LambdaMetafactory.class.getName();

    public static final String SIMPLE_CLASS_NAME_INVOKE_STATIC = INVOKESTATIC.class.getSimpleName();
    public static final String SIMPLE_CLASS_NAME_OBJECT = Object.class.getSimpleName();
    public static final String SIMPLE_CLASS_NAME_STRING = String.class.getSimpleName();

    public static final String PACKAGE_JAVA = "java.";
    public static final String PACKAGE_JAVAX = "javax.";
    public static final String PACKAGE_JAVAFX = "javafx.";
    public static final String PACKAGE_SUN = "sun.";
    public static final String PACKAGE_COM_SUN = "com.sun.";
    public static final String PACKAGE_JDK = "jdk.";
    public static final String PACKAGE_ORG_W3C = "org.w3c.";
    public static final String PACKAGE_ORG_XML = "org.xml.";
    public static final String PACKAGE_ORG_IETF = "org.ietf.";
    public static final String PACKAGE_ORG_OMG = "org.omg.";
    public static final String PACKAGE_COM_ORACLE = "com.oracle.";

    /*
        JDK及JDK自带包名前缀
        补充 jdk.*、org.w3c.*、org.xml.*、org.ietf.*、org.omg.*、com.oracle.*
        避免这些JDK提供的类被归类为“自定义类”
     */
    public static final String[] PACKAGES_JDK = new String[]{PACKAGE_JAVA, PACKAGE_JAVAX, PACKAGE_JAVAFX, PACKAGE_SUN, PACKAGE_COM_SUN,
            PACKAGE_JDK, PACKAGE_ORG_W3C, PACKAGE_ORG_XML, PACKAGE_ORG_IETF, PACKAGE_ORG_OMG, PACKAGE_COM_ORACLE};

    public static final String METHOD_NAME_INIT = "<init>";
    public static final String METHOD_NAME_CLINIT = "<clinit>";
    public static final String METHOD_NAME_START = "start";
    public static final String METHOD_NAME_CLOSE = "close";
    public static final String METHOD_NAME_ADD_SUPPRESSED = "addSuppressed";

    public static final String METHOD_NAME_DO_IN_TRANSACTION = "doInTransaction";
    public static final String METHOD_NAME_DO_IN_TRANSACTION_WITHOUT_RESULT = "doInTransactionWithoutResult";

    public static final String METHOD_NAME_META_FACTORY = "metafactory";

    public static final String ARGS_TRANSACTION_STATUS =
            JavaCG2Constants.FLAG_LEFT_BRACKET + "org.springframework.transaction.TransactionStatus" + JavaCG2Constants.FLAG_RIGHT_BRACKET;

    public static final String METHOD_RUNNABLE_RUN = "run";
    public static final String METHOD_CALLABLE_CALL = "call";

    public static final String RETURN_TYPE_VOID = "void";

    public static final String CATCH = "catch";
    public static final String FINALLY = "finally";

    public static final String SWITCH_MAP = "$SwitchMap$";

    public static final String MODIFIERS_PUBLIC = "public";
    public static final String MODIFIERS_PROTECTED = "protected";
    public static final String MODIFIERS_PRIVATE = "private";
    public static final String MODIFIERS_DEFAULT = "default";

    private JavaCG2CommonNameConstants() {
        throw new IllegalStateException("illegal");
    }
}
