package com.aws.carddemo.controller;

import com.aws.carddemo.dto.MessageResponse;
import com.aws.carddemo.dto.PageResponse;
import com.aws.carddemo.dto.UserDto;
import com.aws.carddemo.dto.UserRequest;
import com.aws.carddemo.service.UserService;
import org.springframework.http.HttpStatus;
import org.springframework.web.bind.annotation.DeleteMapping;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.PutMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RequestParam;
import org.springframework.web.bind.annotation.ResponseStatus;
import org.springframework.web.bind.annotation.RestController;

/** COUSR00C (CU00) / COUSR01C (CU01) / COUSR02C (CU02) / COUSR03C (CU03) - admin only. */
@RestController
@RequestMapping("/api/users")
public class UserController {

    private final UserService userService;

    public UserController(UserService userService) {
        this.userService = userService;
    }

    @GetMapping
    public PageResponse<UserDto> list(@RequestParam(required = false) String startUserId,
                                      @RequestParam(defaultValue = "0") int page,
                                      @RequestParam(required = false) Integer size) {
        return userService.list(startUserId, page, size);
    }

    @GetMapping("/{userId}")
    public UserDto get(@PathVariable String userId) {
        return userService.get(userId);
    }

    @PostMapping
    @ResponseStatus(HttpStatus.CREATED)
    public UserDto add(@RequestBody UserRequest request) {
        return userService.add(request);
    }

    @PutMapping("/{userId}")
    public UserDto update(@PathVariable String userId, @RequestBody UserRequest request) {
        return userService.update(userId, request);
    }

    @DeleteMapping("/{userId}")
    public MessageResponse delete(@PathVariable String userId) {
        return new MessageResponse(userService.delete(userId));
    }
}
