package com.carddemo.auth.domain;

import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Table;
import jakarta.persistence.Version;

/**
 * USRSEC KSDS record (CSUSR01Y SEC-USER-DATA) in {@code auth.users}; column contract in
 * docs/migration/copybook-to-schema.md. {@code SEC-USR-PWD} is never stored: {@code passwordHash} holds its BCrypt hash
 * (ADR-0008). {@code version} is the optimistic lock that stands in for {@code READ ... UPDATE} (ADR-0006, L18).
 */
@Entity
@Table(name = "users")
@CobolRecord(copybook = "CSUSR01Y", record = "SEC-USER-DATA")
@CobolSource(program = "COSGN00C", paragraph = "READ-USER-SEC-FILE")
@CobolSource(program = "COUSR01C", paragraph = "WRITE-USER-SEC-FILE")
@CobolSource(program = "COUSR02C", paragraph = "UPDATE-USER-SEC-FILE")
@CobolSource(program = "COUSR03C", paragraph = "DELETE-USER-SEC-FILE")
public class User {

    @CobolField("SEC-USR-ID")
    @Id
    @Column(name = "usr_id", nullable = false, length = 8)
    private String usrId;

    @CobolField("SEC-USR-FNAME")
    @Column(name = "first_name", length = 20)
    private String firstName;

    @CobolField("SEC-USR-LNAME")
    @Column(name = "last_name", length = 20)
    private String lastName;

    @CobolField("SEC-USR-PWD")
    @Column(name = "password_hash", nullable = false, length = 60)
    private String passwordHash;

    @Column(name = "password_case_folded", nullable = false)
    private Boolean passwordCaseFolded = false;

    @CobolField("SEC-USR-TYPE")
    @Column(name = "usr_type", length = 1)
    private String usrType;

    @Column(name = "token_version", nullable = false)
    private Long tokenVersion = 0L;

    @Version
    @Column(name = "version", nullable = false)
    private Long version;

    protected User() {
    }

    public User(String usrId) {
        this.usrId = usrId;
    }

    public String getUsrId() {
        return usrId;
    }

    public String getFirstName() {
        return firstName;
    }

    public void setFirstName(String firstName) {
        this.firstName = firstName;
    }

    public String getLastName() {
        return lastName;
    }

    public void setLastName(String lastName) {
        this.lastName = lastName;
    }

    public String getPasswordHash() {
        return passwordHash;
    }

    public void setPasswordHash(String passwordHash) {
        this.passwordHash = passwordHash;
    }

    public Boolean getPasswordCaseFolded() {
        return passwordCaseFolded;
    }

    public void setPasswordCaseFolded(Boolean passwordCaseFolded) {
        this.passwordCaseFolded = passwordCaseFolded;
    }

    public String getUsrType() {
        return usrType;
    }

    public void setUsrType(String usrType) {
        this.usrType = usrType;
    }

    public Long getTokenVersion() {
        return tokenVersion;
    }

    public void setTokenVersion(Long tokenVersion) {
        this.tokenVersion = tokenVersion;
    }

    public Long getVersion() {
        return version;
    }
}
