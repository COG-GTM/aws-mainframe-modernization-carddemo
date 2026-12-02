package com.carddemo.batch.framework;

import com.carddemo.common.traceability.NoCobolSource;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;
import org.springframework.batch.core.job.parameters.JobParameters;
import org.springframework.batch.core.job.parameters.JobParametersBuilder;
import org.springframework.boot.ApplicationArguments;

/**
 * The batch CLI (ADR-0010), mirroring a JCL submission:
 * {@code --job=POSTTRAN [--parm='2022071800'] [--param=NAME=VALUE]... [--dd=DDNAME=path|GDG(n)]... [--sysin=path]}.
 *
 * <p>Job parameters: {@code PARM} (the EXEC PARM string) and each {@code --param} identify the job instance, so the
 * same values relaunch (restart) the same instance; {@code DD.<name>} and {@code SYSIN} do not, so a restart may bind
 * a corrected input. Every argument is validated before anything runs (L23).
 */
@NoCobolSource(reason = "JCL EXEC/DD/SYSIN statements as command-line arguments")
public record BatchCommandLine(String job, String parm, Map<String, String> params, Map<String, String> dds,
                               String sysin) {

    public static final String PARM = "PARM";
    public static final String SYSIN = "SYSIN";
    public static final String DD_PREFIX = "DD.";

    private static final Pattern JOB_NAME = Pattern.compile("[A-Z@#$][A-Z0-9@#$]{0,7}");
    private static final Pattern DD_NAME = Pattern.compile("[A-Z@#$][A-Z0-9@#$]{0,7}");
    private static final Pattern PARAM_NAME = Pattern.compile("[A-Z][A-Z0-9-]{0,63}");
    private static final int JCL_PARM_MAX = 100;
    private static final int PARAMETER_VALUE_MAX = 2500;
    private static final List<String> OPTIONS = List.of("job", "parm", "param", "dd", "sysin");

    public BatchCommandLine {
        if (job == null || !JOB_NAME.matcher(job).matches()) {
            throw new IllegalArgumentException("--job must be a JCL member name (1-8 of A-Z 0-9 @ # $): " + job);
        }
        if (parm != null && parm.length() > JCL_PARM_MAX) {
            throw new IllegalArgumentException("--parm is longer than the JCL limit of " + JCL_PARM_MAX);
        }
        params = Collections.unmodifiableMap(new LinkedHashMap<>(params == null ? Map.of() : params));
        dds = Collections.unmodifiableMap(new LinkedHashMap<>(dds == null ? Map.of() : dds));
        params.forEach((k, v) -> {
            if (!PARAM_NAME.matcher(k).matches() || k.equals(PARM) || k.equals(SYSIN) || k.startsWith("DD")) {
                throw new IllegalArgumentException("--param name must be upper case A-Z 0-9 - and not PARM/SYSIN/DD*: "
                        + k);
            }
            checkValue("--param " + k, v);
        });
        dds.forEach((k, v) -> {
            if (!DD_NAME.matcher(k).matches()) {
                throw new IllegalArgumentException("--dd name must be a DD name (1-8 of A-Z 0-9 @ # $): " + k);
            }
            checkValue("--dd " + k, v);
        });
        if (sysin != null) {
            checkValue("--sysin", sysin);
        }
    }

    private static void checkValue(String what, String value) {
        if (value == null || value.isEmpty()) {
            throw new IllegalArgumentException(what + " needs a value");
        }
        if (value.length() > PARAMETER_VALUE_MAX) {
            throw new IllegalArgumentException(what + " is longer than " + PARAMETER_VALUE_MAX + " characters");
        }
    }

    /** True when any batch option is given: the process runs one job (or rejects the launch) and exits. */
    public static boolean isJobLaunch(String[] args) {
        return Arrays.stream(args).anyMatch(a -> OPTIONS.stream()
                .anyMatch(o -> a.equals("--" + o) || a.startsWith("--" + o + "=")));
    }

    /** True when the parsed arguments contain any batch option. */
    public static boolean isJobLaunch(ApplicationArguments args) {
        return OPTIONS.stream().anyMatch(args::containsOption);
    }

    /** Parses the Spring Boot option arguments; {@code --sysin} names a file whose content becomes {@code SYSIN}. */
    public static BatchCommandLine parse(ApplicationArguments args) {
        if (!args.getNonOptionArgs().isEmpty()) {
            throw new IllegalArgumentException("unexpected argument " + args.getNonOptionArgs().get(0)
                    + " (use --name=value)");
        }
        for (String name : OPTIONS) {
            List<String> values = args.getOptionValues(name);
            if (values != null && (values.isEmpty() || values.stream().anyMatch(String::isEmpty))) {
                throw new IllegalArgumentException("--" + name + " needs a value (use --" + name + "=...)");
            }
        }
        for (String name : args.getOptionNames()) {
            if (!OPTIONS.contains(name) && !name.startsWith("spring.") && !name.startsWith("logging.")
                    && !name.startsWith("carddemo.") && !name.startsWith("server.")) {
                throw new IllegalArgumentException("unknown option --" + name);
            }
        }
        String job = single(args, "job");
        String parm = single(args, "parm");
        Map<String, String> params = pairs(args, "param");
        Map<String, String> dds = pairs(args, "dd");
        String sysinPath = single(args, "sysin");
        String sysin = null;
        if (sysinPath != null) {
            try {
                // A UTF-8 character is at most 4 bytes: anything larger is over the limit, so it is never loaded.
                if (Files.size(Path.of(sysinPath)) > 4L * PARAMETER_VALUE_MAX) {
                    throw new IllegalArgumentException("--sysin is longer than " + PARAMETER_VALUE_MAX + " characters");
                }
                sysin = Files.readString(Path.of(sysinPath), StandardCharsets.UTF_8);
            } catch (IOException e) {
                throw new IllegalArgumentException("--sysin " + sysinPath + " cannot be read: " + e.getMessage(), e);
            } catch (UncheckedIOException e) {
                throw new IllegalArgumentException("--sysin " + sysinPath + " is not text", e);
            }
        }
        return new BatchCommandLine(job, parm, params, dds, sysin);
    }

    private static String single(ApplicationArguments args, String name) {
        List<String> values = args.getOptionValues(name);
        if (values == null || values.isEmpty()) {
            return null;
        }
        if (values.size() > 1) {
            throw new IllegalArgumentException("--" + name + " given more than once");
        }
        return values.get(0);
    }

    private static Map<String, String> pairs(ApplicationArguments args, String name) {
        Map<String, String> out = new LinkedHashMap<>();
        List<String> values = args.getOptionValues(name);
        if (values == null) {
            return out;
        }
        for (String value : values) {
            int eq = value.indexOf('=');
            if (eq <= 0) {
                throw new IllegalArgumentException("--" + name + " must be NAME=VALUE: " + value);
            }
            String key = value.substring(0, eq);
            if (out.put(key, value.substring(eq + 1)) != null) {
                throw new IllegalArgumentException("--" + name + " " + key + " given more than once");
            }
        }
        return out;
    }

    /** {@code PARM} and {@code --param} identify the instance; DD bindings and SYSIN do not. */
    public JobParameters toJobParameters() {
        JobParametersBuilder builder = new JobParametersBuilder();
        if (parm != null) {
            builder.addString(PARM, parm, true);
        }
        params.forEach((k, v) -> builder.addString(k, v, true));
        dds.forEach((k, v) -> builder.addString(DD_PREFIX + k, v, false));
        if (sysin != null) {
            builder.addString(SYSIN, sysin, false);
        }
        return builder.toJobParameters();
    }
}
