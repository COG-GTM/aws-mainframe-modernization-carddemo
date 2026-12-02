package com.carddemo.common.testsupport;

import static com.tngtech.archunit.lang.syntax.ArchRuleDefinition.classes;

import com.carddemo.common.security.InternalApi;
import com.carddemo.common.security.ServiceTokens;
import com.tngtech.archunit.core.domain.JavaClass;
import com.tngtech.archunit.lang.ArchCondition;
import com.tngtech.archunit.lang.ArchRule;
import com.tngtech.archunit.lang.ConditionEvents;
import com.tngtech.archunit.lang.SimpleConditionEvent;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import org.springframework.core.annotation.AnnotatedElementUtils;
import org.springframework.web.bind.annotation.RequestMapping;

/**
 * ADR-0008 / architecture §10 guard: a handler mapped under {@code /internal/v1} must declare
 * {@link InternalApi#callers()}, and an {@link InternalApi} handler must not be mapped anywhere else, so no internal
 * endpoint is reachable without a service token for an allowed identity.
 */
public final class InternalApiRules {

    private InternalApiRules() {
    }

    public static ArchRule internalEndpointsDeclareCallers() {
        return classes().that().resideInAPackage("com.carddemo..")
                .should(new ArchCondition<>("map /internal/v1 only on @InternalApi(callers) handlers") {
                    @Override
                    public void check(JavaClass javaClass, ConditionEvents events) {
                        Class<?> type = javaClass.reflect();
                        RequestMapping onType = AnnotatedElementUtils.findMergedAnnotation(type, RequestMapping.class);
                        List<String> prefixes = onType == null || onType.path().length == 0 ? List.of("")
                                : List.of(onType.path());
                        for (Method method : type.getDeclaredMethods()) {
                            RequestMapping mapping = AnnotatedElementUtils.findMergedAnnotation(method, RequestMapping.class);
                            if (mapping == null) {
                                continue;
                            }
                            InternalApi api = AnnotatedElementUtils.findMergedAnnotation(method, InternalApi.class);
                            if (api == null) {
                                api = AnnotatedElementUtils.findMergedAnnotation(type, InternalApi.class);
                            }
                            for (String path : paths(prefixes, mapping.path())) {
                                boolean internal = ServiceTokens.isInternalPath(path.replaceAll("/{2,}", "/"));
                                String where = type.getName() + "." + method.getName() + " (" + path + ")";
                                if (internal && (api == null || api.callers().length == 0)) {
                                    events.add(SimpleConditionEvent.violated(javaClass,
                                            where + " is under /internal/v1 without @InternalApi(callers)"));
                                } else if (!internal && api != null) {
                                    events.add(SimpleConditionEvent.violated(javaClass,
                                            where + " is @InternalApi but not under /internal/v1"));
                                }
                            }
                        }
                    }
                })
                .allowEmptyShould(true)
                .because("ADR-0008 / architecture §10: /internal/v1/** needs a service JWT for an allowed caller");
    }

    private static List<String> paths(List<String> prefixes, String[] paths) {
        List<String> combined = new ArrayList<>();
        for (String prefix : prefixes) {
            if (paths.length == 0) {
                combined.add(prefix);
            }
            for (String path : paths) {
                combined.add(prefix + (path.startsWith("/") || path.isEmpty() ? path : "/" + path));
            }
        }
        return combined;
    }
}
