package com.aws.carddemo.service;

import com.aws.carddemo.dto.MenuOption;
import com.aws.carddemo.dto.MenuResponse;
import java.util.List;
import org.springframework.stereotype.Service;

/** COMEN01C / COADM01C: menu tables COMEN02Y and COADM02Y become endpoint discovery. */
@Service
public class MenuService {

    static final List<MenuOption> MAIN_MENU = List.of(
            new MenuOption(1, "Account View", "COACTVWC", "GET", "/api/accounts/{accountId}", true),
            new MenuOption(2, "Account Update", "COACTUPC", "PUT", "/api/accounts/{accountId}", true),
            new MenuOption(3, "Credit Card List", "COCRDLIC", "GET", "/api/cards", true),
            new MenuOption(4, "Credit Card View", "COCRDSLC", "GET", "/api/cards/{cardNumber}", true),
            new MenuOption(5, "Credit Card Update", "COCRDUPC", "PUT", "/api/cards/{cardNumber}", true),
            new MenuOption(6, "Transaction List", "COTRN00C", "GET", "/api/transactions", true),
            new MenuOption(7, "Transaction View", "COTRN01C", "GET", "/api/transactions/{transactionId}", true),
            new MenuOption(8, "Transaction Add", "COTRN02C", "POST", "/api/transactions", true),
            new MenuOption(9, "Transaction Reports", "CORPT00C", "POST", "/api/reports/transactions", true),
            new MenuOption(10, "Bill Payment", "COBIL00C", "POST", "/api/bill-payments", true),
            // IMS/DB2/MQ authorization extension - out of scope for this migration
            new MenuOption(11, "Pending Authorization View", "COPAUS0C", null, null, false));

    static final List<MenuOption> ADMIN_MENU = List.of(
            new MenuOption(1, "User List (Security)", "COUSR00C", "GET", "/api/users", true),
            new MenuOption(2, "User Add (Security)", "COUSR01C", "POST", "/api/users", true),
            new MenuOption(3, "User Update (Security)", "COUSR02C", "PUT", "/api/users/{userId}", true),
            new MenuOption(4, "User Delete (Security)", "COUSR03C", "DELETE", "/api/users/{userId}", true),
            // DB2 transaction-type extension - out of scope for this migration
            new MenuOption(5, "Transaction Type List/Update (Db2)", "COTRTLIC", null, null, false),
            new MenuOption(6, "Transaction Type Maintenance (Db2)", "COTRTUPC", null, null, false),
            new MenuOption(7, "Batch Jobs", "JCL", "POST", "/api/batch/jobs/{jobName}", true));

    public MenuResponse menuFor(String userId, boolean admin) {
        return admin
                ? new MenuResponse("Admin Menu", "COADM01C", userId, "A", ADMIN_MENU)
                : new MenuResponse("Main Menu", "COMEN01C", userId, "U", MAIN_MENU);
    }
}
