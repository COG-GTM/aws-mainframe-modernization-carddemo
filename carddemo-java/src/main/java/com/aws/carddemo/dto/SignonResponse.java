package com.aws.carddemo.dto;

/** Successful signon: user context formerly held in CARDDEMO-COMMAREA plus the XCTL target. */
public record SignonResponse(String userId, String userType, String firstName, String lastName,
                             String nextProgram, String menu, String message) {
}
