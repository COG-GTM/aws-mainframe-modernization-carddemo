package com.aws.carddemo.config;

import com.aws.carddemo.security.UpperCasePasswordEncoder;
import org.springframework.boot.autoconfigure.security.servlet.PathRequest;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.http.HttpMethod;
import org.springframework.security.config.Customizer;
import org.springframework.security.config.annotation.web.builders.HttpSecurity;
import org.springframework.security.config.http.SessionCreationPolicy;
import org.springframework.security.crypto.password.PasswordEncoder;
import org.springframework.security.web.SecurityFilterChain;

/**
 * Replaces the CICS signon/COMMAREA user context: every request carries HTTP Basic credentials
 * validated against USRSEC; SEC-USR-TYPE 'A' maps to ROLE_ADMIN, 'U' to ROLE_USER.
 */
@Configuration
public class SecurityConfig {

    @Bean
    public PasswordEncoder passwordEncoder() {
        return new UpperCasePasswordEncoder();
    }

    @Bean
    public SecurityFilterChain securityFilterChain(HttpSecurity http) throws Exception {
        http.csrf(csrf -> csrf.disable())
                .headers(h -> h.frameOptions(f -> f.sameOrigin()))
                .sessionManagement(s -> s.sessionCreationPolicy(SessionCreationPolicy.STATELESS))
                .authorizeHttpRequests(auth -> auth
                        .requestMatchers(HttpMethod.POST, "/api/auth/signon").permitAll()
                        .requestMatchers("/actuator/health", "/error").permitAll()
                        .requestMatchers(PathRequest.toH2Console()).permitAll()
                        // COADM01C options: user administration and batch operations
                        .requestMatchers("/api/users/**", "/api/batch/**").hasRole("ADMIN")
                        .anyRequest().authenticated())
                .httpBasic(Customizer.withDefaults());
        return http.build();
    }
}
