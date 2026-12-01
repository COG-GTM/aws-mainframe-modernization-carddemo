package com.aws.carddemo.seed;

import com.aws.carddemo.domain.UserSecurity;
import com.aws.carddemo.repository.AccountRepository;
import com.aws.carddemo.repository.CardRepository;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.CustomerRepository;
import com.aws.carddemo.repository.DisclosureGroupRepository;
import com.aws.carddemo.repository.TranCatBalanceRepository;
import com.aws.carddemo.repository.TransactionCategoryRepository;
import com.aws.carddemo.repository.TransactionTypeRepository;
import com.aws.carddemo.repository.UserSecurityRepository;
import com.aws.carddemo.util.CobolText;
import java.io.IOException;
import java.security.SecureRandom;
import java.util.Base64;
import java.util.List;
import java.util.function.Function;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.boot.ApplicationArguments;
import org.springframework.boot.ApplicationRunner;
import org.springframework.core.io.Resource;
import org.springframework.core.io.ResourceLoader;
import org.springframework.security.crypto.password.PasswordEncoder;
import org.springframework.stereotype.Component;
import org.springframework.transaction.annotation.Transactional;

/**
 * Replaces the VSAM define/REPRO jobs (ACCTFILE, CARDFILE, XREFFILE, CUSTFILE, TCATBALF, DISCGRP,
 * TRANCATG, TRANTYPE, DUSRSECJ): loads the sample data sets into the relational store on startup.
 */
@Component
public class SampleDataLoader implements ApplicationRunner {

    private static final Logger log = LoggerFactory.getLogger(SampleDataLoader.class);

    private final SeedProperties props;
    private final ResourceLoader resourceLoader;
    private final PasswordEncoder passwordEncoder;
    private final UserSecurityRepository users;
    private final AccountRepository accounts;
    private final CardRepository cards;
    private final CardXrefRepository xrefs;
    private final CustomerRepository customers;
    private final TranCatBalanceRepository tranCatBalances;
    private final DisclosureGroupRepository disclosureGroups;
    private final TransactionTypeRepository transactionTypes;
    private final TransactionCategoryRepository transactionCategories;

    public SampleDataLoader(SeedProperties props, ResourceLoader resourceLoader, PasswordEncoder passwordEncoder,
                            UserSecurityRepository users, AccountRepository accounts, CardRepository cards,
                            CardXrefRepository xrefs, CustomerRepository customers,
                            TranCatBalanceRepository tranCatBalances, DisclosureGroupRepository disclosureGroups,
                            TransactionTypeRepository transactionTypes,
                            TransactionCategoryRepository transactionCategories) {
        this.props = props;
        this.resourceLoader = resourceLoader;
        this.passwordEncoder = passwordEncoder;
        this.users = users;
        this.accounts = accounts;
        this.cards = cards;
        this.xrefs = xrefs;
        this.customers = customers;
        this.tranCatBalances = tranCatBalances;
        this.disclosureGroups = disclosureGroups;
        this.transactionTypes = transactionTypes;
        this.transactionCategories = transactionCategories;
    }

    @Override
    public void run(ApplicationArguments args) throws IOException {
        if (props.enabled()) {
            load();
        }
    }

    @Transactional
    public void load() throws IOException {
        if (users.count() > 0) {
            log.info("Seed data already present - skipping load");
            return;
        }
        boolean ebcdic = props.format() == RecordFormat.EBCDIC;
        accounts.saveAll(read(ebcdic ? "AWS.M2.CARDDEMO.ACCTDATA.PS" : "acctdata.txt",
                CopybookParsers.ACCOUNT_LEN, CopybookParsers::account));
        cards.saveAll(read(ebcdic ? "AWS.M2.CARDDEMO.CARDDATA.PS" : "carddata.txt",
                CopybookParsers.CARD_LEN, CopybookParsers::card));
        xrefs.saveAll(read(ebcdic ? "AWS.M2.CARDDEMO.CARDXREF.PS" : "cardxref.txt",
                CopybookParsers.XREF_LEN, CopybookParsers::xref));
        customers.saveAll(read(ebcdic ? "AWS.M2.CARDDEMO.CUSTDATA.PS" : "custdata.txt",
                CopybookParsers.CUSTOMER_LEN, CopybookParsers::customer));
        tranCatBalances.saveAll(read(ebcdic ? "AWS.M2.CARDDEMO.TCATBALF.PS" : "tcatbal.txt",
                CopybookParsers.TCATBAL_LEN, CopybookParsers::tranCatBalance));
        disclosureGroups.saveAll(read(ebcdic ? "AWS.M2.CARDDEMO.DISCGRP.PS" : "discgrp.txt",
                CopybookParsers.DISCGRP_LEN, CopybookParsers::disclosureGroup));
        transactionTypes.saveAll(read(ebcdic ? "AWS.M2.CARDDEMO.TRANTYPE.PS" : "trantype.txt",
                CopybookParsers.TRANTYPE_LEN, CopybookParsers::transactionType));
        transactionCategories.saveAll(read(ebcdic ? "AWS.M2.CARDDEMO.TRANCATG.PS" : "trancatg.txt",
                CopybookParsers.TRANCATG_LEN, CopybookParsers::transactionCategory));
        loadUsers();
        log.info("Loaded sample data: {} accounts, {} cards, {} customers, {} users",
                accounts.count(), cards.count(), customers.count(), users.count());
    }

    private void loadUsers() throws IOException {
        Resource resource = resourceLoader.getResource(props.usersFile());
        List<UserSecurity> list = RecordFileReader.read(resource, RecordFormat.EBCDIC, CopybookParsers.USRSEC_LEN)
                .stream().map(CopybookParsers::user).toList();
        String adminPwd = credential(props.adminPassword(), "CARDDEMO_SEED_ADMIN_PASSWORD");
        String userPwd = credential(props.userPassword(), "CARDDEMO_SEED_USER_PASSWORD");
        for (UserSecurity u : list) {
            u.setPassword(passwordEncoder.encode(CobolText.upper(u.isAdmin() ? adminPwd : userPwd)));
        }
        users.saveAll(list);
    }

    private String credential(String configured, String envName) {
        if (configured != null && !configured.isBlank()) {
            return configured;
        }
        log.warn("{} not set - seeded users get a random password; set it or create users via the admin API",
                envName);
        byte[] bytes = new byte[12];
        new SecureRandom().nextBytes(bytes);
        return Base64.getUrlEncoder().withoutPadding().encodeToString(bytes);
    }

    private <T> List<T> read(String file, int recordLength, Function<String, T> parser) throws IOException {
        String base = props.location().endsWith("/") ? props.location() : props.location() + "/";
        Resource resource = resourceLoader.getResource(base + file);
        return RecordFileReader.read(resource, props.format(), recordLength).stream().map(parser).toList();
    }
}
