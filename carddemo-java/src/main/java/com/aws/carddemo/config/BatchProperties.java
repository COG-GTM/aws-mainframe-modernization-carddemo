package com.aws.carddemo.config;

import org.springframework.boot.context.properties.ConfigurationProperties;

@ConfigurationProperties(prefix = "carddemo.batch")
public record BatchProperties(String outputDir, String dailyTransactionFile) {

    public BatchProperties {
        if (outputDir == null || outputDir.isBlank()) {
            outputDir = "./output";
        }
    }
}
