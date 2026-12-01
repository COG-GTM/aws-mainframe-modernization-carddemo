package com.aws.carddemo.dto;

import java.util.List;

public record MenuResponse(String menu, String program, String userId, String userType, List<MenuOption> options) {
}
