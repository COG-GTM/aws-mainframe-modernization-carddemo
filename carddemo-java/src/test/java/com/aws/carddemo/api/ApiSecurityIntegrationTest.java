package com.aws.carddemo.api;

import static org.springframework.security.test.web.servlet.request.SecurityMockMvcRequestPostProcessors.httpBasic;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.header;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

import com.aws.carddemo.TestFixtures;
import com.aws.carddemo.domain.CardXref;
import com.aws.carddemo.domain.UserSecurity;
import com.aws.carddemo.domain.Card;
import com.aws.carddemo.repository.AccountRepository;
import com.aws.carddemo.repository.CardRepository;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.UserSecurityRepository;
import java.util.UUID;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.autoconfigure.web.servlet.AutoConfigureMockMvc;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.http.MediaType;
import org.springframework.security.crypto.password.PasswordEncoder;
import org.springframework.test.web.servlet.MockMvc;

@SpringBootTest(properties = {"carddemo.seed.enabled=false",
        "spring.datasource.url=jdbc:h2:mem:api;DB_CLOSE_DELAY=-1;MODE=PostgreSQL"})
@AutoConfigureMockMvc
class ApiSecurityIntegrationTest {

    // Generated per run so no credential is stored in the repository.
    static final String ADMIN_PWD = UUID.randomUUID().toString().substring(0, 8);
    static final String USER_PWD = UUID.randomUUID().toString().substring(0, 8);

    @Autowired MockMvc mvc;
    @Autowired UserSecurityRepository users;
    @Autowired AccountRepository accounts;
    @Autowired CardXrefRepository xrefs;
    @Autowired PasswordEncoder encoder;
    @Autowired CardRepository cards;

    @BeforeEach
    void setUp() {
        users.save(new UserSecurity("TADMIN01", "Test", "Admin", encoder.encode(ADMIN_PWD), "A"));
        users.save(new UserSecurity("TUSER001", "Test", "User", encoder.encode(USER_PWD), "U"));
        accounts.save(TestFixtures.account(5, "250.00", "1000.00", "2030-01-01"));
        xrefs.save(new CardXref("4000000000000005", 50L, 5L));
        Card card = new Card();
        card.setCardNumber("4000000000000005");
        card.setAccountId(5L);
        card.setEmbossedName("Test User");
        card.setExpirationDate("2030-01-01");
        card.setActiveStatus("Y");
        cards.save(card);
    }

    private String signon(String id, String pwd) {
        return "{\"userId\":\"" + id + "\",\"password\":\"" + pwd + "\"}";
    }

    @Test
    void signonIsCaseInsensitiveAndRoutesAdminToAdminMenu() throws Exception {
        mvc.perform(post("/api/auth/signon").contentType(MediaType.APPLICATION_JSON)
                        .content(signon("tadmin01", ADMIN_PWD.toLowerCase())))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.userType").value("A"))
                .andExpect(jsonPath("$.nextProgram").value("COADM01C"));
        mvc.perform(post("/api/auth/signon").contentType(MediaType.APPLICATION_JSON)
                        .content(signon("TUSER001", USER_PWD)))
                .andExpect(jsonPath("$.nextProgram").value("COMEN01C"));
    }

    @Test
    void signonErrorsUseLegacyMessages() throws Exception {
        mvc.perform(post("/api/auth/signon").contentType(MediaType.APPLICATION_JSON).content(signon("", "x")))
                .andExpect(status().isBadRequest()).andExpect(jsonPath("$.message").value("Please enter User ID ..."));
        mvc.perform(post("/api/auth/signon").contentType(MediaType.APPLICATION_JSON).content(signon("TUSER001", "")))
                .andExpect(jsonPath("$.message").value("Please enter Password ..."));
        mvc.perform(post("/api/auth/signon").contentType(MediaType.APPLICATION_JSON)
                        .content(signon("TUSER001", "wrong")))
                .andExpect(status().isUnauthorized())
                .andExpect(jsonPath("$.message").value("Wrong Password. Try again ..."));
        mvc.perform(post("/api/auth/signon").contentType(MediaType.APPLICATION_JSON).content(signon("NOBODY", "x")))
                .andExpect(jsonPath("$.message").value("User not found. Try again ..."));
    }

    @Test
    void menuDiscoveryDependsOnUserType() throws Exception {
        mvc.perform(get("/api/menu").with(httpBasic("TUSER001", USER_PWD)))
                .andExpect(jsonPath("$.program").value("COMEN01C"))
                .andExpect(jsonPath("$.options[9].program").value("COBIL00C"))
                .andExpect(jsonPath("$.options[9].href").value("/api/bill-payments"));
        mvc.perform(get("/api/menu").with(httpBasic("TADMIN01", ADMIN_PWD)))
                .andExpect(jsonPath("$.program").value("COADM01C"))
                .andExpect(jsonPath("$.options[0].program").value("COUSR00C"));
    }

    @Test
    void regularUsersCannotUseAdminFunctions() throws Exception {
        mvc.perform(get("/api/accounts/5")).andExpect(status().isUnauthorized())
                .andExpect(header().doesNotExist("WWW-Authenticate"));
        mvc.perform(get("/h2-console/")).andExpect(status().isUnauthorized());
        mvc.perform(get("/api/users").with(httpBasic("TUSER001", USER_PWD))).andExpect(status().isForbidden());
        mvc.perform(get("/api/batch/jobs").with(httpBasic("TUSER001", USER_PWD))).andExpect(status().isForbidden());
        mvc.perform(get("/api/users").with(httpBasic("TADMIN01", ADMIN_PWD))).andExpect(status().isOk());
    }

    @Test
    void accountViewAndBillPaymentEndpoints() throws Exception {
        mvc.perform(get("/api/accounts/00000000005").with(httpBasic("TUSER001", USER_PWD)))
                .andExpect(status().isNotFound())
                .andExpect(jsonPath("$.message").value("CustId:000000050 not found in customer master"));
        mvc.perform(get("/api/accounts/abc").with(httpBasic("TUSER001", USER_PWD)))
                .andExpect(status().isBadRequest())
                .andExpect(jsonPath("$.message").value("Account number must be a non zero 11 digit number"));
        mvc.perform(post("/api/bill-payments").with(httpBasic("TUSER001", USER_PWD))
                        .contentType(MediaType.APPLICATION_JSON).content("{\"accountId\":\"5\",\"confirm\":\"Y\"}"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.amountPaid").value(250.00))
                .andExpect(jsonPath("$.currentBalance").value(0.00));
    }

    @Test
    void exactCardSearchReturnsTheMatchOnlyOnTheFirstPage() throws Exception {
        mvc.perform(get("/api/cards?cardNumber=4000000000000005").with(httpBasic("TUSER001", USER_PWD)))
                .andExpect(jsonPath("$.items.length()").value(1)).andExpect(jsonPath("$.totalElements").value(1));
        mvc.perform(get("/api/cards?cardNumber=4000000000000005&page=1").with(httpBasic("TUSER001", USER_PWD)))
                .andExpect(jsonPath("$.items.length()").value(0)).andExpect(jsonPath("$.totalElements").value(1));
    }
}
