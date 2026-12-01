package com.aws.carddemo.dto;

/** COUSR01AI / COUSR02AI. */
public record UserRequest(String userId, String firstName, String lastName, String password, String userType) {
}
