package com.aws.carddemo.controller;

import com.aws.carddemo.dto.SignonRequest;
import com.aws.carddemo.dto.SignonResponse;
import com.aws.carddemo.service.SignonService;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

/** COSGN00C (transaction CC00). */
@RestController
@RequestMapping("/api/auth")
public class AuthController {

    private final SignonService signonService;

    public AuthController(SignonService signonService) {
        this.signonService = signonService;
    }

    @PostMapping("/signon")
    public SignonResponse signon(@RequestBody SignonRequest request) {
        return signonService.signon(request);
    }
}
