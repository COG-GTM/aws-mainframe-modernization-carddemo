package com.aws.carddemo.dto;

import com.aws.carddemo.domain.UserSecurity;

/** COUSR00/02/03 display - the password is never returned. */
public record UserDto(String userId, String firstName, String lastName, String userType) {

    public static UserDto of(UserSecurity u) {
        return new UserDto(u.getUserId(), u.getFirstName(), u.getLastName(), u.getUserType());
    }
}
