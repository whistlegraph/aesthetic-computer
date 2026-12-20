// node rax/bin/bake-flower-seeds.mjs [directory with 1.json … 128.json]
// Extract the original Wand pen paths. Do this at build time so the game
// doesn't have to fetch, parse or replay the entire recording collection.
import { strict as assert } from 'node:assert';
import { createHash } from 'node:crypto';
import { readFile, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { sources, facing } from './flower-strokes.mjs';

// tube:start indices in drawing order. The mesh export splits a single
// pen stroke when its colour or radius changes. These are the centerlines
// of the stem, petals and face only. Exclude the rest of each scene.
const drawings=[null,
  [0,1,2,3,16,17,18,19,20,21,22,23],
  [5,6,8,13,16,17,22],
  [5,6,7,8,9,10,11,12,13,31,32,33],
  [11,12,13,14,21,34,35,36,37,38,39,40,41,42,43,44,47,48],
  [6,7,12,13,63,64,65,66,67,74,75,76,77,78,79],
  [0,1,2,3,4,8,73,74,75,76,77,78],
  [0,2,3,4,5,6,48,49,50,51,52,53,54,56,57],
  [1,2,39,57,59,60,61,62,63,64],
  [0,9,10,15,16,17,18,19],
  [0,1,2,3,14,15,16,17,18,19,20,21,22,23],
  [0,22,23,25,26,50,93,94,103],
  [0,1,23,24,62,67,68,75,76,78,79,80,82,83,84],
  [6,7,8,9,10,11,12,13],
  [0,1,2,3],
  [0,4,6,22,60,61,62,66,67],
  [6,7,8,11,206,207,208],
  [0,1,3,4,28,30,31,32,33,35,36,37,38,39,40,42,43],
  [4,6,7,23,28,30,34,57,58,63,65,69,75,78,80,84],
  [0,1,2,3,4,5,6,7,8,9,12,13,18,78,94,99,107],
  [0,1,2,3,4,6,7,8,9,10,11,12,13],
  [28,30,31,32,33,34,35,36,37,50,52,53,54,55,57,65,79,111],
  [0,2,9,10,13,14,28,34,35,37,38,39,43],
  [0,2,3,4,5,15,24,25,26,27,28,29,30,47,51,56],
  [0,25,26,28,29,39,40,41,42,43,45,46,49,101,103],
  [0,1,5,6,12,13,14,15,16,30,47,49,126,127,142],
  [0,1,2,3,4,5,6,7,8,29,74,77,82,84],
  [0,2,3,4,5,13,14,15,16,85,86,87,95,169],
  [0,1,32,33,40,42,43,52,53,54,55,57,59,82,123],
  [0,2,3,4,8,15,16,19,23,24,25,26,27,30,50,51,63],
  [1,3,4,5,6,7,8,9,10,11,13,14,26,46,53,62,94],
  [0,2,3,4,6,53,56,59,61,62,63,65,66,67,69,114,117],
  [5,6,7,9,10,13,18,19,20,29,30,31,32,33,34,35,36],
  [0,1,2,3,4,5,6,9],
  [0,2,3,4,5,8,24,26,30,31,39,40,41,43,44,45,50],
  [0,1,4,5,6,7,10,11,12,15,16,17,19,20,21,22,23],
  [0,1,2,5,6,7,10,11,12,13,15,17,26,27,31,34,35],
  [0,1,2,4,5,10,65,66,67,68,70,81,83,154,157],
  [0,1,2,3,4,5,6,7,8,9,11,12,13,17,18,65],
  [0,2,3,4,5,7,21,22,24,47,55,58,60,61,81,116],
  [0,2,3,4,5,8,9,10,13,14,15,23,27,35,39,49],
  [0,1,2,6,7,19,20,21,33,47,54,59,61,62,106,112],
  [0,2,3,4,5,8,12,13,15,16,18,38,40,42,80,81,83],
  [0,1,2,3,4,6,7,8,9,10,11,12,14,15,22,28,29],
  [0,10,11,12,13,14,15,16,17],
  [0,1,2,3,4,5,6,7,10,11,12,18,19,21,22,23,24,40],
  [0,1,3,4,12,13,19,20,21,26,28,29,40,50,51,52,53],
  [0,1,2,3,6,7,12,13,20,23,24,25,48,64,74,75],
  [0,1,2,3,4,7,12,15,16,18,19,23,30,31,32,72],
  [0,2,3,5,6,7,8,9,10,13,21,22,24,25,31,33],
  [0,10,12,24,27,32,55,57,58,59,60,75,76,77,78,79,100,109],
  [0,1,2,3,4,10,14,15,16,17,18,19,20,21,22,76,91],
  [0,1,2,4,7,8,10,11,12,14,15,40,42,43,73,74,114],
  [0,3,4,5,6,49,106],
  [0,1,3,5,6,7,8,9,21,63,64,66,71,73,75,82],
  [0,1,2,3,4,5,6,7,8,18,31,32,33,34,62,63,65],
  [7,8,9,11,12,13,15,16,17,19,20,41,43,44,45,51],
  [0,1,2,4,9,10,19,21,28,33,34,35,37,40,41],
  [0,2,3,4,5,6,7,14,15,28,36,48,51,57,66],
  [0,2,3,4,5,32,33,34,35,36,40,45,50,53,57,58,133],
  [6,13,16,17,18,19,27,37,38,39,56,57,58,63,68,70,71],
  [0,2,3,4,5,6,15,22,23,25,26,27,28,29,31,48,66],
  [0,1,3,4,5,8,9,10,11,12,13,18,30,31,32,33,34,36],
  [0,1,2,4,15,18,55,56,57,58,59,66,91,92,93,94,96],
  [14,15,16,17,18,19,20],
  [4,5,8],
  [10,11,12,13,14,28,29,30,33,35,36,37,38,40,41],
  [0,1,2,3,4,5,6,10,11,14,17,41,50,51,53,71],
  [0,16,17,30,33,34,35,39,42,57],
  [0,1,2,3,4,38,48,57],
  [0,1,2,3,4,5,7,8,10,11,14,15,17,44,47,48,49],
  [0,7,8,9,10,11,13,15,16,20,66,94,116,149,177],
  [4,5,10,11,12,13,14,15,16,17,18,19,20,21,46],
  [0,1,2,3,4,5,6,7,8,46,47,64,65],
  [0,4,6,7,10,11,13,15,16,17,18,19,51,52,53,54,55,61],
  [0,3,4,5,7,14],
  [0,15,36,37,38,39,98,99],
  [0,1,2,4,5,8,41,47,48,55,56,58,59,60,64,86,89],
  [0,1,2,3,4,10,11,14,15,40,65,66,67,68,70],
  [0,2,3,4,5,8,12,13,14,15,16,23,34,42,43,44,45,47,48,73],
  [0,1,2,3,4,5,6,7],
  [0,1,2,3,11,12,23,27,28,30,31,33,34,35,36,53,54],
  [0,1,2,3,4,5,6,7,8,14,15,22,28,29,37,38],
  [0,1,2,3,4,5,28,29],
  [44,45,46,48,49,50,51,53,55,56,58,59,60,82,83,101],
  [0,1,2,3,4],
  [0,63,64,65,66,72,73,76,77,79,85,98,103,108],
  [0,1,2,8,11,13,21,22,23,44,46,54,55,61],
  [0,2,5,6,7,8,10,11,13,15,16,17,18,19,21,22,23,24,26],
  [0,4,5,14,15,16,17,19,21,38,45,57,58,59],
  [0,1,19,20,23,84,86,150,152,154,155,165,167],
  [0,1,2,3,4,5,15,40,42,45,106,115],
  [6,7,8,9,10,11,28,30,33,48,49,60,61,64,92,110,111,112],
  [0,1,2,3,4,7,10,14,18,28,29,30,32,43,57,167,168],
  [0,1,2,5,9,10,15,16,17,18,25,27,28,33,73,78,79,93],
  [0,1,2,4,15,18,19,20,46,51],
  [0,2,3,4,5,6,10,11,12,13,14,15,19,21,22,65,75,130],
  [0,1,3,4,10,27],
  [0,1,2,3,4,7,8,12,13,14,29,32,136],
  [6,12,13,14,15,27,30,32,36,50,52,66,67,69,70,75],
  [0,1,45,47,49,52,53,54,65,67,68,69],
  [0,1,3,5,74],
  [0,37,50,51,52,59,61,62,68,70,71,72,73,74,84,129,130],
  [0,22,23,33,36,37,42,43,47,52,53,54,126,127,129,130,135],
  [15,16,17,18,20,21,22,23],
  [8,10,11,23,24,25,26,27,28,30,36,37,38,43,45,48,49,83],
  [24,32,33,34,35,38,39,49,52,53,69,95,96,104,109,110,111],
  [0,8,11,12,34,40,45,47,56,59,76,78,82,99,125,130,131,132,134,227],
  [5,6,7,8,9,11,12,18,19,24,25,26,27,33,34,38],
  [0,2,3,4,5,6,20,38,58,78],
  [0,1,2,3,4,5,6,7,8,9,11,13,20,33,34,42],
  [0,1,3,4,5,8,9,10,80,81,82,84,85,95,112,113,116],
  [0,1,2,3,4,7,8,13,14,15,18,19,20,21,55,106],
  [0,2,3,5,6,7,10,26,27,28,32,73],
  [0,1,2,3,4,7,11,12,13,14,15,16,33,34,40,41,47,48,50],
  [4,5,6,13,28,39,40,42,43,45,48,50,51,54,55,56,57],
  [0,1,2,3,5,18,19,20,21,38,42,43,44,46,76,91,93,95,127,141],
  [0,1,2,6,7,8,9,14,15,16,57,59,68,70,78,88,89],
  [0,1,2,7,9,10,12,15,48,50,51,54,126,127,132,134],
  [0,2,3,4,7,8,36,37,38,39,42,45,49,115],
  [0,9,10,11,12,14,15,17,18,19,20,23,24,25,28,32,81],
  [0,2,3,6,18,20],
  [0,1,2,3,4,85],
  [0,2,3,32,37,44,48,49,52,53,75,79,83],
  [22,24,25,26,27,28,36,41,43,45,47,65,68,71,185,186,188,189,190],
  [0,2,5,7,8,9,10,12,13,25,26,27,38,41,47,48],
  [0,5,9,62,63,64,65,68,87,113],
  [0,1,2,3,4,5,6,7,11,14,23,26,32,33,53,54],
  [0,1,2,3],
];
const hashes=[null,
  '9fb9e68b0754574505f2522e3fc32b5156eb5724420f923b5e9be2f12353d763',
  '1d1a0a2ab51e311e9778a3f554b79e056bb106592fd2d56f1c700e6609282590',
  '07fb9980b977b6c72b55b5a88276bdaee9ea8b505034552b885ed415a8072413',
  'cf7393d82f58a3a8c977369a4051bb18cbdb2b86b90984f9b09b59b871d9c346',
  'a97689c25c1b4b61b847ffaa87fef454cfc15891d9658d295db0037cb8525506',
  '95b606e07694759c20b37cce5cd9ef15aa1734ea4a8a2dae47af96b75af7cf8b',
  'f2923ce27335e03f561521b6320974695aab806728246e435d1fa1b898840392',
  '88ea7c604b7e18b518a42dfc64af994c54b2f556adb040e3f21c38dd41312533',
  '6f28ed896a206a644ff9d3547d2ec966f3eb02529228a364610eaf68d43b5f40',
  '11d17407e7814d5d7d4b6defb6eb8a733144ce41a1eef33dba0f388fbbf273d3',
  'de0123f97fa4e7cf69df37b452c2a4c1dee5ed56e96e457918e4cf7945132753',
  '63a33aab101d43f94c7e6f5c787ea6378469db5cc42d4b77d4673bc4bbe5f2b0',
  '79fd8edb31d994db2d589741c71d7ca9e702bc92f09a2f9fbe2bd75b59482b6c',
  '465913c982c26067c2c1d9c46859bc39fd1a304093857dfc55949a2821ae4caf',
  'e202fe94add5e7608c10ab1558c88352978fa4c2c95b7f6e43bcfc498326b141',
  'bb726e91101cbef5e9c741d935abfd54eae619e8ade1eb6ba22e7318aa4c57d2',
  'cedc572fc57a21d3cf65c76d095e1c2fc8cf73c2b0fca66821a3b9fa473b3d51',
  'c0d4c60858f440b63f7201017acba3ec920c70b31babebf94d64396adfeb7474',
  '89304212b66ef4dc4d390d79fa177e16e5e37c754f9ac924af34e811b52cf9bd',
  'a28d0141961b98c7f402f3878abc2a59cf02ab1b5423b7a4e5b873cbf480ed82',
  'c618ee8f7595aff63fb8e0bd5e50b4389d6f71e7848b131b3590d22b66fb9968',
  '5792a1c12aed0a2c55b6ca0c0eff93480cf887c666a0a009f6ac9715a2ed7c24',
  '46b179c9ad9a14583c4439f3f7c8ee5a97c555f28720fa44a8dc2f5417271790',
  'b134724ca6308577832739fb387fa986cf2d49acdcf60542ba482f7dfaba362b',
  'a04f9419f0ef521a7227731fb1e2324d359246d829303a5229ee3ae09d487b4a',
  '6bb40c3579245c36812c2a027db7b9806c9e8cdfe3d540b4f532436a0952d0bc',
  '5def02d7d76e4f7171d8deea15c868e6234d9c280f41b83c63b087a6b536ec27',
  '135d85418e84d2fe258337e87063d903c28fcc4a6fc5c15bf9104e3f3c721649',
  '20d4d34a1e7d7f5610f57eefd11d9e4cba69bc939010d4de26f90e7ce9ccc90c',
  '8cca5d48476f86255610e8b21cfc960cfc1cdcd53ddbbb84d85dd8b855a316d6',
  'f9504644c8149b752794951d8fcef242a8b6b8b1a4db80683c3847426c5f4446',
  'ad96247f7a79210c07cc1539d54492c730b152d8eda7360eb726e4dba2bffea8',
  '767f9159ab1fc7ab0c100ecd291021a1bfa3cbb4e735a0bd48f7d2325c9593fd',
  '528f0ebf134f502c4d9432b2b69227545c435d8455faca352ccc4ec61caac207',
  '05998f7190ae0673e6cf4b94ec0fc21f8ce40baab212f241a51c80c7951b872e',
  '36bcb36c9e59bfbb30103d3de5ecaabb7b77b2ccd672ba68a9ad0c8e7d9b3f05',
  '5e0264dc40d06f6a972c0b89d400d800cc4540d418bcc102abd7b1435e29a959',
  '1da10752d87c26c17a233e38342eac2d6c0db241e6dc964f2041f082362cc2cc',
  '5407653cceba164dd51ac5c46f4cd9086e335da32c0c6c7929649a7babcfa913',
  'aec64e5bce14d7630bb22b344f3851cd9f98d25072c9053bf3116f14dada1fe8',
  'eb6bc81956e5448ddecef601aff0127f5febac8bd7c648e164183daeb4f0b39f',
  '30f4ad2a19b96929b361c867ca5c41a407b8de3d362e4fcf9bb5a373ee5d7c2d',
  '382dc01af73d3c95edfacc41f165aad94a373468d79bce2e282691433c4697b3',
  '3aeb4a9de9bb32ff616f5f55fc375ff4f249c387dbcc82333c08fb596c3b3a82',
  'ecfe6c9b920456a9ccad3aee595fae16ffd861d7e9b530ee297f5cf45656e0cb',
  'a3d99c63237a8ff6fb17906055dc22a7d33a7c14cdd75f7e098db05fd5b98797',
  'dcd4e3ef7c6cd874b8cceafb1cc07fc5ceaaf763758b1256c8761d7a50dfba4c',
  'e59b5da36f1aee48f0d13c4ec2d5ec1368e8b822b5326e3bca2cb3602b2508cb',
  'ff75b3a1be8b2e8bc865fea8a40ef7f501905245546622cb419677ed89bb0b4c',
  '5150cbd3090b3b7fff2a5ecd11dd2a9fd7936a81394bd1e38805685cad08fb3c',
  'c4544ec7a4b78b2f07d1147316619a540eaddd27929a82434c2b205297b8a45a',
  '29653c4baffe3e268f9194d13c06feeb7c076344bd74cd926a1b66dd54f439b1',
  '8bd71339f260aa1d4dc23a7ab50330c08680bf23baf829d9bffe07d2e013cb3b',
  'd9cedfef21ba6dd3e59d3938acdd34c83694c5e224c1c276287316228522482e',
  'ce8f869ed2b8c31a3d194801a8414ae2c282dccd8745a6226cccee29f7a548d6',
  '55699dc9babdc66ac4fe9126bd1a44fd1c9de878d9457df3294afa3acce95dcb',
  '88f83b4c996f1d2568d4d254260b7a64c0759a2f1d3b53f0b7a3a49c43a3e79f',
  '0d9e8097324d93e07dfb130a5e4ccd879057138b760598c3d83ff598998df87d',
  '5a3404484bc3877f48757f0f98bd4c492e3599251ca09a84952f7405154ca1d4',
  '23d97c5c7bf712ec60c17073ecd9d41d8268ebae2cf6450de9626b5beb721836',
  '40d8abaa19d5e386642b825865b016e89157b66d8e9e4c08ad5c6baa395129c9',
  '62fcb34d5aa51fbf3bd1e49ca33618652d9106998ed82096f83270eaa5e64444',
  '9ed513330122c87588ff1b782f013ff7625a10c6266d273521b86ac25ebd56fd',
  'c35697ef2eb92a1fec2c5ac56fe6450ef2f095feeef6d30c2b8b28f883793338',
  '90fc6f728b654d38fe7ece4f360022620fe573bef426f200afb528316a64304e',
  '7c5b1a0b09d12dbb4e1366ad8ab46b4c38aea6cd9c733852763027d51005ce05',
  '0ec8b2a8f1f1fe97d1f89f5dbbe39522f02569cd71a1e697b288c1b8de1bd35d',
  '06211151abb2349feaed2abaec3449693e69872c66a87d8a66ec08fa145c765a',
  '0ed1347593d402a12612facf90b6f8468a52c6d874e4898effa0b07798a96d43',
  'b0d3d2442b0d45f64a0e0f9cd6fdc8b4868cfda352aa4d822c5550655c6d7149',
  '64920f12d976135bf6e46966466a8463d6e8920a31d896cb59785a94aa9823fb',
  '0acb3a6f19e7f44624c7e2f3118a290aa6bb5180765c844ab65053c4acdf62b7',
  '1e99c0ededca0a18cb2a56682b67f7a2b114ead3f83c30d3bb2f356849cf5d1f',
  'f6946aa8a19356a3d6634aa84247ec0794ab60d4f03b0fdd4aac68b592f02a1a',
  'ca062c161494fe93f67723a8f1290e20528dff6b6bd192a7b4b025bcc0d60a87',
  '4cc007f79c408e25cdba63b5fc2f0f333a08eac94a0f9f9665af59b483536360',
  'e1b17772303620aad28f10c0cba990c637bef6ef6844adfdc9e55ce2f1ee2187',
  'c6701fe0b04c905c1045fe8f74e1fca8f75ec2dd7744a570d2ff409d9a6f352e',
  '1256aebe21fac9062be7e1dc0caf33f78eda7d5949f15991136d27be47594408',
  'f55f0af5e497d6a96099f0a0825bd2630133fd258e36fb5d30fd27a42fc6dd7f',
  'adfbb4e246919efcf110b271dc4ceeb883eb994220e33cd2784bd4e01af3cd02',
  'c97e1b594e1422c0a0456ed1211e586f63922f9fb32b0f7952a1a397e21a8123',
  'cf09fb32a6a5f62e26542267be964553b6b8f04a9ac32fc6dcca1c4dcdfe14ab',
  '775ea7cc02543b3d5462ab1bcd193da78d0baf185faae77ca95ffd7baf56770e',
  '64158a9c27774be988acb0b603d22e6d59339260a90fb4fb555a3b58a38a1ff4',
  '06d62ae84f7a07ca21d71bfe6f038d1175ed964531b2a61328f542664765e1e1',
  'c50bc54c499ff6892a6ed7f7bee82f10cfa62e7727f0f8125bbc1c646c2e107d',
  '658e643580fbad5e7c7d125d86b1a964198ed73bc52c8d635bf7f2210efbaa87',
  '389b2f51a058c91731c8d48af563f6ad5a7d4e9729a3994c67d1f984dd1bf3e1',
  '32ec9d62bc4a480a11ec4b675a851cb738ebf4fad671bff67f743c6584fc7b89',
  '2ddb6f54b1d3d46f7a93bde159a1e870d2d189c6575c0756bcfcf1e0c1904257',
  'e0d20c535edd323ea49f71402c1ccfe6bb2ecf85d8dea1559c3b76cb6da09499',
  '776c0c65655f0fe980caf9e2b9ea5ddf23759735e53fffff89640ae0d2be9b48',
  '413e852e7c377a0abc618786708b43185669f110dcfe8765138c7ef8205affdb',
  '294e9ce91e97a18c466e6b4b955dae5d8271cff0a6cdbfc5ba64fdad5670a83b',
  'c1e453ea2be51bd6f1eb4d48afca836868838c788b75e48f0792a8244a32ca78',
  '0893a8b49fa9ef91245e6d23b880b7f82abe58a1009ea12c1ad6959f25d26b85',
  'ae9ddb77b74374f3cd40820b4e8a8f4ddd12ea3044b9041f8730dabcd28d3703',
  '81a48158dcca064edca2d968436e7f861e41b7365ee4bca098197f40352ff898',
  '912b89632266e7d42572687844c1b3689a45ac5925e250db9aa55cbfc5066206',
  'f65f752e1938e7611e52e84e087a55903408be685ba28b6d5c238760b5f3be08',
  '88514bb16ef5ad9e1564c3fc6fcbd826cca5ce91d144f61fc9b60e3eb16c5a8f',
  'ece244cf0b73a6e637f7257a527eed9e97701a65bebdd7718323ba39013ed595',
  '7245f045c368f475821d2585ce4d9651ac54f610b5217b1d566a57a911e118fa',
  'd0174944dfb3d23ec649c4fd92ebec5f3a1847b28a1569323c97814ba72edd12',
  '0d28f4bc3c673d7fb76834256d927eb7ef3388927ba9da699abc06614a7429bd',
  'af8f7a6dd1f9724125430c32d0f3ad1655aa3b9e227982bd87a2ab0918cc9835',
  'c3df6a6091744f18d556e389907d19b1abb86331e98ad405c8c37fce53ed7c29',
  '2733b9eeee38d4a0ef1518408ed865fd715f69c2371290db3bb39d47b71f0558',
  '80c7dbce24086f15b8b4bc6440f8bd9e304228a86ba78febf7bf1bfb270bdcb8',
  'b76ebc4a2398e38f3707b577ce79d7655af49a5b8392624c251b2ae3ed80b6e7',
  'e8021cf894388902400825835a20b96318700e7bff153ab9edce0af039117086',
  '17a63456f133cf8ca7b3b5334bcf7ef4b57b07bf047c89096b007d32523e406a',
  '5b09d6ae63ad24dd48eea9de158ace4189cd309d0fb597a819a2743207a4cc86',
  '3478e9c04e5ad30c686a0f76bb5372953431523dcb88b083db2f83b187ca0831',
  '76545515b8128e13b6b63d4c254c559612ef37ed1c2356cacf921900168beb6c',
  '0dcd0a47026698afb856577049b3cf4c57e64e9ebed59b18674844a022e00a17',
  'e99690f0e72280ac6b14dce57bdfa0bc3f945dbb5036527e13a728d7ff32e21c',
  '4270e57d0627d4a4838533a6c7be56089be4eb7317dbf04ca87db3e59cc3356d',
  'c3f7bb26ace695d5bf95424a92e5556c5479fe62043d853a4095d0bce97e3d85',
  'ff901cdccfffa8cede3ee1c7345f05ec51e279d8188912bb6aead9698ee4b07f',
  '7928248a6934a1e3f6346af47281679ce4db61af51eeabf5090539916057b05e',
  '104f145581706b002eb2bcae7b441d8152515dd8c933dbbfe535b1114071fe34',
  'da302bd0b5966f5b896772111e2c1c082e82b2964c8e635ebc74dd6e14b364f7',
  '45e1ae844a66f4970acdc8ef87c2e34fcf3d54712aa363a69f53b10a2d64a60f',
  'b5efcf0c0f2330c8aa391bdec6c44a3dbbf0fc57656a695228d3be5d0023ae2b',
  'a8a57f9daabfe7e92d85dd14d59565980a22a1891eef7e56090ceba36b8a67e2',
  '080450ee2b317eb8fa64ea5048dd9a3e1474d850ca8fde8bbe83d6e40583d21e',
];

function readPaths(number,events) {
  const paths=[], chosen=new Set(drawings[number]), turn=facing(number);
  let stroke=-1, rgb, radius, line;
  for (const [ms,kind,x,y,z] of events) {
    if (kind==='wand:color') rgb=[x,y,z];
    if (kind==='tube:radius') radius=x;
    if (kind==='tube:stop') line=null;
    if (kind==='tube:start') { stroke++; line=null; }
    if ((kind!=='tube:start' && kind!=='tube:goto') || !chosen.has(stroke)) continue;
    // Corner Life's stem continues around the floor of the drawing cube.
    if (number===10 && stroke===23 && y<-.297) { line=null; continue; }
    if (!line) paths.push(line=[]);
    const [u,v,w]=turn(x,y,z);
    line.push({x:u,y:v,z:w,radius,rgb,t:+ms});
  }
  return paths.filter(line=>line.length>=2);
}

// Split at the point of greatest deviation across the whole drawing,
// preserving every stroke's endpoints and spending detail on curls.
function simplify(lines,limit) {
  const edges=[];
  function add(line,lo,hi) {
    const a=line[lo],b=line[hi], x=b.x-a.x, y=b.y-a.y, z=b.z-a.z;
    const d=x*x+y*y+z*z||1;
    let cost=0, at;
    for (let i=lo+1;i<hi;i++) {
      const p=line[i], u=p.x-a.x, v=p.y-a.y, w=p.z-a.z;
      const t=Math.max(0,Math.min(1,(u*x+v*y+w*z)/d));
      const error=(u-t*x)**2+(v-t*y)**2+(w-t*z)**2+(p.radius-a.radius-t*(b.radius-a.radius))**2;
      if (error>cost) { cost=error; at=i; }
    }
    edges.push({line,lo,hi,cost,at});
  }
  for (const line of lines) add(line,0,line.length-1);
  while (edges.length<limit) {
    const best=edges.reduce((a,b)=>a.cost>b.cost ? a : b);
    const {line,lo,hi,at}=best;
    if (!at) break;
    edges.splice(edges.indexOf(best),1);
    add(line,lo,at);
    add(line,at,hi);
  }
  for (const {line,lo,hi} of edges) line[lo].keep=line[hi].keep=true;
  return lines.map(line=>line.filter(p=>p.keep));
}

// Eight bytes per sample. The high bit of the relative time lifts the pen.
function pack(lines) {
  const first=lines[0][0].t, span=lines.at(-1).at(-1).t-first, bytes=[];
  for (const line of lines) for (const p of line) {
    const xyz=[p.x,p.y,p.z].map(v=>128+Math.round(200*v));
    const time=Math.round(127*(p.t-first)/span);
    bytes.push(...xyz,Math.round(p.radius*500),...p.rgb,time+(p===line[0] ? 128 : 0));
  }
  assert.ok(bytes.every(b=>Number.isInteger(b) && b>=0 && b<=255));
  return Buffer.from(bytes).toString('base64');
}

const out=['// Generated by rax/bin/bake-flower-seeds.mjs from the FF Wand recordings.',
  'export const flowerSeeds=[null,'];
for (let n=1;n<sources.length;n++) {
  const name=sources[n][1].replace(/-sculpture-.*$/,'-recording-digitpain.json');
  const raw=process.argv[2] ? await readFile(join(process.argv[2],n+'.json')) :
    Buffer.from(await (await fetch('https://wand.aesthetic.computer/'+name)).arrayBuffer());
  assert.equal(createHash('sha256').update(raw).digest('hex'),hashes[n],name);
  const lines=readPaths(n,JSON.parse(raw));
  assert.ok(lines.length>=drawings[n].length,n+' missing strokes');
  out.push("  '"+pack(simplify(lines,44))+"',");
}
out.push('];','');
await writeFile(new URL('../flower-seeds.mjs',import.meta.url),out.join('\n'));
