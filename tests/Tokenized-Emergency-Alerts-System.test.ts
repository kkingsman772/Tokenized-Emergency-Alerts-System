import { Clarinet, Tx, Chain, Account, types } from 'https://deno.land/x/clarinet@v1.5.4/index.ts';
import { assertEquals } from 'https://deno.land/std@0.170.0/testing/asserts.ts';

Clarinet.test({
  name: "Test administrator management",
  async fn(chain: Chain, accounts: Map<string, Account>) {
    const deployer = accounts.get('deployer')!;
    const wallet1 = accounts.get('wallet_1')!;

    let block = chain.mineBlock([
      Tx.contractCall('Tokenized-Emergency-Alerts-System', 'add-administrator', [types.principal(wallet1.address)], deployer.address),
    ]);
    assertEquals(block.receipts[0].result, '(ok true)');
  },
});

// Add more test cases here