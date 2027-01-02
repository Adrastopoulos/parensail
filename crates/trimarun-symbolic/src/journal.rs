use crate::datalog::DatalogEngine;
use crate::registry::SymbolicRegistry;

/// Verified committed generation stored in the transactional journal.
#[derive(Debug, Clone)]
pub struct CommittedGeneration {
    pub generation: u64,
    pub registry: SymbolicRegistry,
    pub datalog: DatalogEngine,
}

/// Candidate state staged before verification and commit.
#[derive(Debug, Clone)]
pub struct StagedTransaction {
    pub source: String,
    pub registry: SymbolicRegistry,
    pub datalog: DatalogEngine,
    pub last_value: String,
}

/// Transactional live redefinition journal (`stage -> exercise -> commit / rollback`).
#[derive(Debug, Clone)]
pub struct TransactionJournal {
    history: Vec<CommittedGeneration>,
    staged: Option<StagedTransaction>,
    pub last_fault: Option<String>,
}

impl Default for TransactionJournal {
    fn default() -> Self {
        Self::new()
    }
}

impl TransactionJournal {
    pub fn new() -> Self {
        Self {
            history: vec![CommittedGeneration {
                generation: 0,
                registry: SymbolicRegistry::default(),
                datalog: DatalogEngine::with_builtin_rules(),
            }],
            staged: None,
            last_fault: None,
        }
    }

    pub fn current(&self) -> &CommittedGeneration {
        self.history
            .last()
            .expect("transaction journal always retains genesis generation")
    }

    pub fn current_mut(&mut self) -> &mut CommittedGeneration {
        self.history
            .last_mut()
            .expect("transaction journal always retains genesis generation")
    }

    pub fn generation(&self) -> u64 {
        self.current().generation
    }

    pub fn has_staged(&self) -> bool {
        self.staged.is_some()
    }

    pub fn staged(&self) -> Option<&StagedTransaction> {
        self.staged.as_ref()
    }

    pub fn set_staged(&mut self, tx: StagedTransaction) {
        self.staged = Some(tx);
    }

    pub fn discard_staged(&mut self, fault: Option<String>) {
        self.staged = None;
        if fault.is_some() {
            self.last_fault = fault;
        }
    }

    /// Atomically commits the staged transaction, advancing generation by 1.
    pub fn commit_staged(&mut self) -> Option<u64> {
        let staged = self.staged.take()?;
        let next_gen = self.generation() + 1;
        let mut registry = staged.registry;
        registry.sources.push(staged.source);
        self.history.push(CommittedGeneration {
            generation: next_gen,
            registry,
            datalog: staged.datalog,
        });
        if self.history.len() > 32 {
            // Always preserve genesis (index 0) and recent verified generations.
            self.history.remove(1);
        }
        self.last_fault = None;
        Some(next_gen)
    }

    /// Rolls back either an active staged candidate or the latest committed generation
    /// when a live hook faults during execution.
    pub fn rollback(&mut self, reason: String) -> u64 {
        self.last_fault = Some(reason);
        if self.staged.take().is_some() {
            return self.generation();
        }
        if self.history.len() > 1 {
            self.history.pop();
        }
        self.generation()
    }
}
