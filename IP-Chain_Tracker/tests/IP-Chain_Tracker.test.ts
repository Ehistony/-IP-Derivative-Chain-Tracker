import { describe, it, expect, beforeEach } from 'vitest';
import { Cl } from '@stacks/transactions';

// Mock Clarity contract interaction (you'll need to replace with actual contract deployment/interaction)
const mockContract = {
  // Simulate contract state
  works: new Map(),
  nextWorkId: 1,
  totalWorks: 0,
  
  // Mock contract functions
  registerOriginalWork: function(title, description, category, metadataUri, creatorPercentage, derivativePercentage) {
    if (!title || title.length === 0) {
      return { type: 'error', value: 111 }; // err-invalid-input
    }
    if (creatorPercentage < 50 || creatorPercentage > 2000) {
      return { type: 'error', value: 103 }; // err-invalid-percentage
    }
    
    const workId = this.nextWorkId++;
    this.works.set(workId, {
      creator: 'ST1HTBVD3JG9C05J7HBJTHGR0GGW7KXW28M5JS8QE', // mock address
      title,
      description,
      category,
      metadataUri,
      isOriginal: true,
      totalEarned: 0,
      usageCount: 0
    });
    this.totalWorks++;
    
    return { type: 'ok', value: workId };
  },
  
  registerDerivativeWork: function(title, description, category, metadataUri, parentId, attributionPercentage, relationshipType, creatorPercentage, derivativePercentage) {
    if (!this.works.has(parentId)) {
      return { type: 'error', value: 108 }; // err-invalid-parent
    }
    if (attributionPercentage <= 0 || attributionPercentage > 5000) {
      return { type: 'error', value: 103 }; // err-invalid-percentage
    }
    
    const workId = this.nextWorkId++;
    this.works.set(workId, {
      creator: 'ST1HTBVD3JG9C05J7HBJTHGR0GGW7KXW28M5JS8QE',
      title,
      description,
      category,
      metadataUri,
      isOriginal: false,
      parentId,
      attributionPercentage,
      relationshipType,
      totalEarned: 0,
      usageCount: 0
    });
    this.totalWorks++;
    
    return { type: 'ok', value: workId };
  },
  
  getWorkInfo: function(workId) {
    const work = this.works.get(workId);
    return work ? { type: 'some', value: work } : { type: 'none' };
  },
  
  payForUsage: function(workId, paymentAmount) {
    if (!this.works.has(workId)) {
      return { type: 'error', value: 102 }; // err-work-not-found
    }
    if (paymentAmount <= 0) {
      return { type: 'error', value: 104 }; // err-insufficient-payment
    }
    
    const work = this.works.get(workId);
    work.totalEarned += paymentAmount;
    work.usageCount++;
    this.works.set(workId, work);
    
    return { type: 'ok', value: true };
  },
  
  getContractStats: function() {
    return {
      type: 'ok',
      value: {
        totalWorks: this.totalWorks,
        nextWorkId: this.nextWorkId,
        totalRevenue: Array.from(this.works.values()).reduce((sum, work) => sum + work.totalEarned, 0)
      }
    };
  }
};

describe('IP Chain Tracker Smart Contract', () => {
  beforeEach(() => {
    // Reset mock contract state before each test
    mockContract.works.clear();
    mockContract.nextWorkId = 1;
    mockContract.totalWorks = 0;
  });

  describe('Original Work Registration', () => {
    it('should successfully register an original work', () => {
      const result = mockContract.registerOriginalWork(
        'My Original Song',
        'A beautiful original composition',
        'music',
        'ipfs://QmHash123',
        1000, // 10% creator percentage
        500   // 5% derivative percentage
      );

      expect(result.type).toBe('ok');
      expect(result.value).toBe(1);
      
      const workInfo = mockContract.getWorkInfo(1);
      expect(workInfo.type).toBe('some');
      expect(workInfo.value.title).toBe('My Original Song');
      expect(workInfo.value.isOriginal).toBe(true);
    });

    it('should reject work with empty title', () => {
      const result = mockContract.registerOriginalWork(
        '',
        'Description',
        'music',
        'ipfs://QmHash123',
        1000,
        500
      );

      expect(result.type).toBe('error');
      expect(result.value).toBe(111); // err-invalid-input
    });

    it('should reject work with invalid creator percentage', () => {
      const result = mockContract.registerOriginalWork(
        'Valid Title',
        'Description',
        'music',
        'ipfs://QmHash123',
        25, // Too low (< 50)
        500
      );

      expect(result.type).toBe('error');
      expect(result.value).toBe(103); // err-invalid-percentage
    });
  });

  describe('Derivative Work Registration', () => {
    it('should successfully register a derivative work', () => {
      // First register original work
      const originalResult = mockContract.registerOriginalWork(
        'Original Work',
        'Original description',
        'music',
        'ipfs://QmHash123',
        1000,
        500
      );
      expect(originalResult.type).toBe('ok');

      // Then register derivative
      const derivativeResult = mockContract.registerDerivativeWork(
        'Remix Version',
        'A remix of the original',
        'music',
        'ipfs://QmHash456',
        1, // parent ID
        2000, // 20% attribution
        'remix',
        800, // 8% creator percentage
        300  // 3% derivative percentage
      );

      expect(derivativeResult.type).toBe('ok');
      expect(derivativeResult.value).toBe(2);

      const derivativeInfo = mockContract.getWorkInfo(2);
      expect(derivativeInfo.type).toBe('some');
      expect(derivativeInfo.value.title).toBe('Remix Version');
      expect(derivativeInfo.value.isOriginal).toBe(false);
      expect(derivativeInfo.value.parentId).toBe(1);
    });

    it('should reject derivative with invalid parent ID', () => {
      const result = mockContract.registerDerivativeWork(
        'Derivative Work',
        'Description',
        'music',
        'ipfs://QmHash456',
        999, // Non-existent parent
        2000,
        'remix',
        800,
        300
      );

      expect(result.type).toBe('error');
      expect(result.value).toBe(108); // err-invalid-parent
    });

    it('should reject derivative with invalid attribution percentage', () => {
      // First register original work
      mockContract.registerOriginalWork('Original', 'Desc', 'music', 'ipfs://hash', 1000, 500);

      const result = mockContract.registerDerivativeWork(
        'Derivative Work',
        'Description',
        'music',
        'ipfs://QmHash456',
        1,
        6000, // Too high (> 5000)
        'remix',
        800,
        300
      );

      expect(result.type).toBe('error');
      expect(result.value).toBe(103); // err-invalid-percentage
    });
  });

  describe('Payment Processing', () => {
    it('should process payment for work usage', () => {
      // Register original work
      const workResult = mockContract.registerOriginalWork(
        'Paid Work',
        'A work that generates revenue',
        'music',
        'ipfs://QmHash789',
        1000,
        500
      );
      expect(workResult.type).toBe('ok');

      // Make payment
      const paymentResult = mockContract.payForUsage(1, 1000000); // 1 STX in microSTX
      expect(paymentResult.type).toBe('ok');
      expect(paymentResult.value).toBe(true);

      // Check work was updated
      const workInfo = mockContract.getWorkInfo(1);
      expect(workInfo.value.totalEarned).toBe(1000000);
      expect(workInfo.value.usageCount).toBe(1);
    });

    it('should reject payment for non-existent work', () => {
      const result = mockContract.payForUsage(999, 1000000);
      expect(result.type).toBe('error');
      expect(result.value).toBe(102); // err-work-not-found
    });

    it('should reject zero payment', () => {
      // Register work first
      mockContract.registerOriginalWork('Work', 'Desc', 'music', 'ipfs://hash', 1000, 500);
      
      const result = mockContract.payForUsage(1, 0);
      expect(result.type).toBe('error');
      expect(result.value).toBe(104); // err-insufficient-payment
    });
  });

  describe('Contract Statistics', () => {
    it('should track contract statistics correctly', () => {
      // Register multiple works
      mockContract.registerOriginalWork('Work 1', 'Desc 1', 'music', 'ipfs://hash1', 1000, 500);
      mockContract.registerOriginalWork('Work 2', 'Desc 2', 'art', 'ipfs://hash2', 1200, 400);
      
      // Make payments
      mockContract.payForUsage(1, 500000);
      mockContract.payForUsage(2, 750000);

      const stats = mockContract.getContractStats();
      expect(stats.type).toBe('ok');
      expect(stats.value.totalWorks).toBe(2);
      expect(stats.value.nextWorkId).toBe(3);
      expect(stats.value.totalRevenue).toBe(1250000);
    });

    it('should start with zero statistics', () => {
      const stats = mockContract.getContractStats();
      expect(stats.type).toBe('ok');
      expect(stats.value.totalWorks).toBe(0);
      expect(stats.value.nextWorkId).toBe(1);
      expect(stats.value.totalRevenue).toBe(0);
    });
  });

  describe('Work Information Retrieval', () => {
    it('should return work information for existing works', () => {
      mockContract.registerOriginalWork('Test Work', 'Test Description', 'software', 'ipfs://testhash', 1500, 600);
      
      const workInfo = mockContract.getWorkInfo(1);
      expect(workInfo.type).toBe('some');
      expect(workInfo.value.title).toBe('Test Work');
      expect(workInfo.value.category).toBe('software');
      expect(workInfo.value.isOriginal).toBe(true);
    });

    it('should return none for non-existent works', () => {
      const workInfo = mockContract.getWorkInfo(999);
      expect(workInfo.type).toBe('none');
    });
  });
});