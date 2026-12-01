package com.aws.carddemo.seed;

import org.springframework.boot.context.properties.ConfigurationProperties;

@ConfigurationProperties(prefix = "carddemo.seed")
public record SeedProperties(boolean enabled, RecordFormat format, String location, String usersFile,
                             String adminPassword, String userPassword) {

    public SeedProperties {
        if (format == null) {
            format = RecordFormat.ASCII;
        }
    }
}
