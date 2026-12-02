package com.carddemo.common.error;

import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.put;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.header;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

import jakarta.validation.Valid;
import jakarta.validation.constraints.NotBlank;
import java.util.List;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import java.sql.SQLException;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.dao.DuplicateKeyException;
import org.springframework.dao.OptimisticLockingFailureException;
import org.springframework.http.MediaType;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RestController;

class CarddemoExceptionHandlerTest {

    record Signon(@NotBlank(message = "Please enter User ID ...") String userId) {
    }

    @RestController
    static class Probe {
        @GetMapping("/notfnd")
        void notFound() {
            throw new CicsRespException(CicsResp.NOTFND, "Transaction ID NOT found...", "COTRN01C", "READ-TRANSACT-FILE");
        }

        @GetMapping("/edit")
        void edit() {
            throw CicsRespException.validation("COTRN02C", "VALIDATE-INPUT-DATA-FIELDS", List.of(
                    new FieldError("actidin", "Account ID must be Numeric..."),
                    new FieldError("cardnin", "Card Number must be Numeric...")));
        }

        @GetMapping("/changed")
        void changed() {
            throw new OptimisticLockingFailureException("version mismatch");
        }

        @GetMapping("/duprec")
        void duprec() {
            throw new DuplicateKeyException("users_pkey");
        }

        @GetMapping("/jpa-duprec")
        void jpaDuprec() {
            throw new DataIntegrityViolationException("could not execute statement",
                    new SQLException("duplicate key value violates unique constraint \"users_pkey\"", "23505"));
        }

        @GetMapping("/jpa-check")
        void jpaCheck() {
            throw new DataIntegrityViolationException("could not execute statement",
                    new SQLException("new row violates check constraint", "23514"));
        }

        @GetMapping("/notauth")
        void notAuth() {
            throw CicsRespException.notAuthenticated("Token expired");
        }

        @GetMapping("/abend")
        void abend() {
            throw new IllegalStateException("secret internals");
        }

        @PostMapping("/signon")
        void signon(@Valid @RequestBody Signon body) {
        }
    }

    MockMvc mvc;

    @BeforeEach
    void setUp() {
        mvc = MockMvcBuilders.standaloneSetup(new Probe()).setControllerAdvice(new CarddemoExceptionHandler()).build();
    }

    @Test
    void COTRN01C_READ_TRANSACT_FILE_notFoundIs404WithProgramAndParagraph() throws Exception {
        mvc.perform(get("/notfnd"))
                .andExpect(status().isNotFound())
                .andExpect(jsonPath("$.status").value(404))
                .andExpect(jsonPath("$.code").value("NOTFND"))
                .andExpect(jsonPath("$.message").value("Transaction ID NOT found..."))
                .andExpect(jsonPath("$.program").value("COTRN01C"))
                .andExpect(jsonPath("$.paragraph").value("READ-TRANSACT-FILE"))
                .andExpect(jsonPath("$.traceId").isString());
    }

    @Test
    void htmlOnlyClientStillGetsTheJsonEnvelope() throws Exception {
        mvc.perform(get("/notfnd").accept(MediaType.TEXT_HTML))
                .andExpect(status().isNotFound())
                .andExpect(header().string("Content-Type", "application/json"))
                .andExpect(jsonPath("$.code").value("NOTFND"));
    }

    @Test
    void COTRN02C_VALIDATE_INPUT_DATA_FIELDS_firstErrorIsTheMessage() throws Exception {
        mvc.perform(get("/edit"))
                .andExpect(status().isBadRequest())
                .andExpect(jsonPath("$.code").value("VALIDATION"))
                .andExpect(jsonPath("$.message").value("Account ID must be Numeric..."))
                .andExpect(jsonPath("$.fieldErrors[0].field").value("actidin"))
                .andExpect(jsonPath("$.fieldErrors[1].field").value("cardnin"));
    }

    @Test
    void COACTUPC_9700_CHECK_CHANGE_IN_REC_versionConflictIs409Changed() throws Exception {
        mvc.perform(get("/changed"))
                .andExpect(status().isConflict())
                .andExpect(jsonPath("$.code").value("CHANGED"))
                .andExpect(jsonPath("$.message").value("Record changed by some one else. Please review"));
    }

    @Test
    void COUSR01C_WRITE_USER_SEC_FILE_duplicateKeyIs409Duprec() throws Exception {
        mvc.perform(get("/duprec")).andExpect(status().isConflict()).andExpect(jsonPath("$.code").value("DUPREC"));
    }

    @Test
    void COUSR01C_WRITE_USER_SEC_FILE_jpaUniqueViolationIs409Duprec() throws Exception {
        mvc.perform(get("/jpa-duprec")).andExpect(status().isConflict()).andExpect(jsonPath("$.code").value("DUPREC"));
    }

    @Test
    void otherIntegrityViolationIs500Abend() throws Exception {
        mvc.perform(get("/jpa-check")).andExpect(status().isInternalServerError()).andExpect(jsonPath("$.code").value("ABEND"));
    }

    @Test
    void wrongMethodKeepsTheAllowHeader() throws Exception {
        mvc.perform(put("/notfnd"))
                .andExpect(status().isMethodNotAllowed())
                .andExpect(header().string("Allow", "GET"))
                .andExpect(jsonPath("$.code").value("VALIDATION"));
    }

    @Test
    void unsupportedMediaTypeKeepsTheAcceptHeader() throws Exception {
        mvc.perform(post("/signon").contentType(MediaType.TEXT_PLAIN).content("x"))
                .andExpect(status().isUnsupportedMediaType())
                .andExpect(header().exists("Accept"));
    }

    @Test
    void missingTokenIs401Notauth() throws Exception {
        mvc.perform(get("/notauth")).andExpect(status().isUnauthorized()).andExpect(jsonPath("$.code").value("NOTAUTH"));
    }

    @Test
    void COACTUPC_ABEND_ROUTINE_unexpectedExceptionIs500WithoutInternals() throws Exception {
        mvc.perform(get("/abend"))
                .andExpect(status().isInternalServerError())
                .andExpect(jsonPath("$.code").value("ABEND"))
                .andExpect(jsonPath("$.message").value("Unexpected error"))
                .andExpect(jsonPath("$.trace").doesNotExist());
    }

    @Test
    void beanValidationIs400WithFieldErrors() throws Exception {
        mvc.perform(post("/signon").contentType(MediaType.APPLICATION_JSON).content("{\"userId\":\" \"}"))
                .andExpect(status().isBadRequest())
                .andExpect(jsonPath("$.code").value("VALIDATION"))
                .andExpect(jsonPath("$.message").value("Please enter User ID ..."))
                .andExpect(jsonPath("$.fieldErrors[0].field").value("userId"));
    }

    @Test
    void unreadableBodyKeepsItsStatus() throws Exception {
        mvc.perform(post("/signon").contentType(MediaType.APPLICATION_JSON).content("{"))
                .andExpect(status().isBadRequest())
                .andExpect(jsonPath("$.code").value("VALIDATION"));
    }
}
