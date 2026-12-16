package finance.valet;


import finance.valet.WalletApp;
import finance.valet.utils.LocalBackup;
import com.google.common.io.Files;

import org.junit.Assert;

import java.io.File;

import immortan.LNParams;
import scodec.bits.ByteVector;


public class LocalBackupSpec {

    // Called from here because this class has write permissions

    public void writeGraphSnapshot(ByteVector snapshot) {
        File graphFile = LocalBackup.getGraphFileUnsafe(WalletApp.app().getBaseContext(), LNParams.chainHash());

        try {
            Files.write(snapshot.toArray(), graphFile);
        } catch (Exception e) {
            Assert.fail();
        }

        System.out.println("Saved a snapshot");
    }
}
