package com.aws.carddemo.dto;

import java.util.List;

/** Replaces PF7/PF8 page browsing (STARTBR/READNEXT/READPREV) with page metadata. */
public record PageResponse<T>(List<T> items, int page, int size, long totalElements, int totalPages,
                              boolean hasNext, boolean hasPrevious, String message) {

    public static final int MAX_PAGE_SIZE = 100;


    public static <T> PageResponse<T> of(org.springframework.data.domain.Page<T> p, String message) {
        return new PageResponse<>(p.getContent(), p.getNumber(), p.getSize(), p.getTotalElements(),
                p.getTotalPages(), p.hasNext(), p.hasPrevious(), message);
    }
}
