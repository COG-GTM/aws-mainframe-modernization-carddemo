package com.carddemo.batch;

import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.WebApplicationType;
import org.springframework.boot.autoconfigure.SpringBootApplication;
import org.springframework.context.ConfigurableApplicationContext;

/**
 * batch-service: schema `batch`, owns GDG catalog, work datasets, Spring Batch JobRepository; hosts CORPT00C and all batch programs (ADR-0004).
 * With {@code --job=NAME} it runs that job instead of serving HTTP and exits with the job's return code (ADR-0010).
 */
@SpringBootApplication
@NoCobolSource(reason = "Spring Boot entry point")
public class BatchServiceApplication {

    public static void main(String[] args) {
        boolean jobLaunch = BatchCommandLine.isJobLaunch(args);
        SpringApplication application = new SpringApplication(BatchServiceApplication.class);
        if (jobLaunch) {
            application.setWebApplicationType(WebApplicationType.NONE);
        }
        ConfigurableApplicationContext context = application.run(args);
        if (jobLaunch) {
            System.exit(SpringApplication.exit(context));
        }
    }
}
