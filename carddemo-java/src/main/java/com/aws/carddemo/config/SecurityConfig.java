package com.aws.carddemo.config;

import com.aws.carddemo.security.UpperCasePasswordEncoder;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.http.HttpMethod;
import org.springframework.http.MediaType;
import org.springframework.security.config.annotation.web.builders.HttpSecurity;
import org.springframework.security.config.http.SessionCreationPolicy;
import org.springframework.security.crypto.password.PasswordEncoder;
import org.springframework.security.web.AuthenticationEntryPoint;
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
    public SecurityFilterChain securityFilterChain(HttpSecurity http,
            @Value("${spring.h2.console.enabled:false}") boolean h2Console) throws Exception {
        http.csrf(csrf -> csrf.disable())
                .headers(h -> h.frameOptions(f -> f.sameOrigin()))
                .sessionManagement(s -> s.sessionCreationPolicy(SessionCreationPolicy.STATELESS))
                .authorizeHttpRequests(auth -> auth
                        .requestMatchers(HttpMethod.POST, "/api/auth/signon").permitAll()
                        .requestMatchers("/actuator/health", "/error").permitAll()
                        // Local development only; disabled by default and in the postgres profile.
                        .requestMatchers(h2Console ? "/h2-console/**" : "/h2-console-disabled").permitAll()
                        // COADM01C options: user administration and batch operations
                        .requestMatchers("/api/users/**", "/api/batch/**").hasRole("ADMIN")
                        .anyRequest().authenticated())
                .exceptionHandling(e -> e.authenticationEntryPoint(jsonEntryPoint()))
                .httpBasic(b -> b.authenticationEntryPoint(jsonEntryPoint()));
        return http.build();
    }

    /**
     * 401 without a WWW-Authenticate challenge: browsers never show a login prompt or cache Basic
     * credentials, so a third-party page cannot ride on them (CSRF protection is disabled for this API).
     */
    private static AuthenticationEntryPoint jsonEntryPoint() {
        return (request, response, ex) -> {
            response.setStatus(401);
            response.setContentType(MediaType.APPLICATION_JSON_VALUE);
            response.getWriter().write("{\"status\":401,\"message\":\"Authentication required\"}");
        };
    }
}
