package com.aws.carddemo.domain;

import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Table;

/** USRSEC VSAM KSDS - copybook CSUSR01Y (SEC-USER-DATA, 80 bytes). */
@Entity
@Table(name = "user_security")
public class UserSecurity {

    public static final String TYPE_ADMIN = "A";
    public static final String TYPE_USER = "U";

    /** SEC-USR-ID PIC X(08) - record key. */
    @Id
    @Column(name = "usr_id", length = 8)
    private String userId;

    /** SEC-USR-FNAME PIC X(20). */
    @Column(name = "first_name", length = 20)
    private String firstName;

    /** SEC-USR-LNAME PIC X(20). */
    @Column(name = "last_name", length = 20)
    private String lastName;

    /** SEC-USR-PWD PIC X(08); stored as a BCrypt hash of the upper-cased password. */
    @Column(name = "password", length = 100, nullable = false)
    private String password;

    /** SEC-USR-TYPE PIC X(01): 'A' admin, 'U' regular user. */
    @Column(name = "usr_type", length = 1, nullable = false)
    private String userType;

    public UserSecurity() {
    }

    public UserSecurity(String userId, String firstName, String lastName, String password, String userType) {
        this.userId = userId;
        this.firstName = firstName;
        this.lastName = lastName;
        this.password = password;
        this.userType = userType;
    }

    public boolean isAdmin() {
        return TYPE_ADMIN.equals(userType);
    }

    public String getUserId() { return userId; }
    public void setUserId(String userId) { this.userId = userId; }
    public String getFirstName() { return firstName; }
    public void setFirstName(String firstName) { this.firstName = firstName; }
    public String getLastName() { return lastName; }
    public void setLastName(String lastName) { this.lastName = lastName; }
    public String getPassword() { return password; }
    public void setPassword(String password) { this.password = password; }
    public String getUserType() { return userType; }
    public void setUserType(String userType) { this.userType = userType; }
}
