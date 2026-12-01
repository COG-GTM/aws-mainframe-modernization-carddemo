package com.aws.carddemo.dto;

/** One entry of COMEN02Y / COADM02Y with the REST endpoint that replaces the XCTL target program. */
public record MenuOption(int option, String name, String program, String method, String href, boolean available) {
}
