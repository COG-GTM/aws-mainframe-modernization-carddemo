package com.aws.carddemo.domain;

import jakarta.persistence.Column;
import jakarta.persistence.Embeddable;
import java.io.Serializable;
import java.util.Objects;

/** DIS-GROUP-KEY of CVTRA02Y. */
@Embeddable
public class DisclosureGroupId implements Serializable {

    @Column(name = "group_id", length = 10)
    private String groupId;
    @Column(name = "type_cd", length = 2)
    private String typeCode;
    @Column(name = "cat_cd")
    private Integer categoryCode;

    public DisclosureGroupId() {
    }

    public DisclosureGroupId(String groupId, String typeCode, Integer categoryCode) {
        this.groupId = groupId;
        this.typeCode = typeCode;
        this.categoryCode = categoryCode;
    }

    public String getGroupId() { return groupId; }
    public String getTypeCode() { return typeCode; }
    public Integer getCategoryCode() { return categoryCode; }

    @Override
    public boolean equals(Object o) {
        if (this == o) return true;
        if (!(o instanceof DisclosureGroupId other)) return false;
        return Objects.equals(groupId, other.groupId) && Objects.equals(typeCode, other.typeCode)
                && Objects.equals(categoryCode, other.categoryCode);
    }

    @Override
    public int hashCode() {
        return Objects.hash(groupId, typeCode, categoryCode);
    }
}
