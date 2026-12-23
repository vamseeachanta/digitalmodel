"""
Checkpoint and recovery module for Create Go-By Folder Tool
"""

import json
import os
import shutil
from pathlib import Path
from typing import Dict, Any, Optional, List
from datetime import datetime
from dataclasses import dataclass, asdict, field, fields
import re
import logging
import hashlib

logger = logging.getLogger(__name__)


@dataclass
class CheckpointState:
    """Checkpoint state information."""
    version: str = "1.0.0"
    timestamp: str = field(default_factory=lambda: datetime.now().isoformat())
    source_path: str = ""
    target_path: str = ""
    config: Dict = field(default_factory=dict)
    progress: Dict = field(default_factory=dict)
    scan_results: Dict = field(default_factory=dict)
    patterns: Dict = field(default_factory=dict)
    preservation_stats: Dict = field(default_factory=dict)
    processed_files: List[str] = field(default_factory=list)
    failed_files: List[str] = field(default_factory=list)
    current_phase: str = "initialization"
    phase_progress: Dict = field(default_factory=dict)
    
    def to_dict(self) -> Dict:
        """Convert to dictionary."""
        return asdict(self)
    
    @classmethod
    def from_dict(cls, data: Dict) -> 'CheckpointState':
        """Create from dictionary."""
        return cls(**data)


class CheckpointDataError(ValueError):
    """Checkpoint state that JSON cannot hold or read back without loss."""


# Exact types only: a subclass such as an IntEnum or an OrderedDict
# would come back from JSON as the plain base type.
_JSON_SCALARS = (str, int, float, bool, type(None))

# JSON writes each surrogate as its own \u escape, and the reader joins a
# high/low pair into one character: "\ud83d\ude00" (2 characters) reads
# back as "\U0001f600" (1 character), and two such keys can collide.
# A lone surrogate does read back in Python, but it is not valid UTF-8
# and other JSON readers may reject it, so all surrogates are refused.
_SURROGATE = re.compile("[\\ud800-\\udfff]")

# Every checkpoint this version writes carries this marker, and so does
# every backup rotated from one; a backup left by an earlier version keeps
# its old text until the next save replaces it, and is refused until then.
# Earlier versions wrote JSON with default=str, so {"exclude": set()} and
# {"exclude": "set()"} gave the same text; such files are not resumed.
_FORMAT_KEY = "checkpoint_format"
CHECKPOINT_FORMAT = 2


class LegacyCheckpointError(CheckpointDataError):
    """Checkpoint JSON without the current format marker."""


def _check_str(text: str, where: str) -> None:
    if _SURROGATE.search(text):
        raise CheckpointDataError(
            f"{where} holds a surrogate code point in {text!r}; a surrogate "
            "pair would read back as one character, and surrogates are not "
            "valid UTF-8"
        )


def _check_json_value(obj: Any, where: str = "state") -> None:
    """Raise unless JSON writes ``obj`` and reads back an equal value of the same type.

    Allowed: dicts with string keys, lists, str, int, float, bool and None.
    Refused: non-string keys (``1`` and ``"1"`` become the same name),
    strings (keys or values) holding surrogate code points, and any other
    type, such as a tuple (read back as a list), a set, a Path (which
    ``default=str`` used to turn into a string) or a dataclass.
    """
    kind = type(obj)
    if kind is dict:
        for key, value in obj.items():
            if type(key) is not str:
                raise CheckpointDataError(
                    f"{where} has key {key!r} of type {type(key).__name__}; "
                    "checkpoint keys must be strings to survive JSON"
                )
            _check_str(key, f"{where} key")
            _check_json_value(value, f"{where}[{key!r}]")
    elif kind is str:
        _check_str(obj, where)
    elif kind is list:
        for i, value in enumerate(obj):
            _check_json_value(value, f"{where}[{i}]")
    elif kind not in _JSON_SCALARS:
        raise CheckpointDataError(
            f"{where} holds {obj!r} of type {kind.__name__}; JSON cannot "
            "store it without changing it (use dict, list, str, int, "
            "float, bool or None)"
        )


def _reject_duplicate_names(pairs: List[tuple]) -> Dict:
    """``object_pairs_hook`` that refuses a JSON object with repeated names."""
    result: Dict = {}
    for key, value in pairs:
        if key in result:
            raise CheckpointDataError(
                f"checkpoint JSON repeats the name {key!r}; refusing to drop data"
            )
        result[key] = value
    return result


def _load_checkpoint_json(path: Path) -> Dict:
    with open(path, 'r', encoding='utf-8') as f:
        data = json.load(f, object_pairs_hook=_reject_duplicate_names)
    marker = data.pop(_FORMAT_KEY, None) if type(data) is dict else None
    if type(marker) is not int or marker != CHECKPOINT_FORMAT:
        raise LegacyCheckpointError(
            f"{path.name} was written by an earlier version (format "
            f"{marker!r}, need {CHECKPOINT_FORMAT}); its values may have been "
            "changed by default=str, so it is not resumed: start a fresh run"
        )
    return data


class CheckpointManager:
    """Manage checkpoints for resume capability."""
    
    CHECKPOINT_DIR = '.go_by_checkpoint'
    CHECKPOINT_FILE = 'checkpoint.json'
    BACKUP_FILE = 'checkpoint.backup'
    CHECKSUM_FILE = 'checkpoint.sha256'
    # Written by earlier versions. Never loaded: unpickling a file in the
    # target folder can run code, and the checksum never covered it (#2453).
    LEGACY_STATE_FILES = ('state.pkl', 'state.backup')
    
    def __init__(self, target_path: Path, enable_backup: bool = True):
        """
        Initialize checkpoint manager.
        
        Args:
            target_path: Target folder path
            enable_backup: Enable checkpoint backups
        """
        self.target_path = Path(target_path)
        self.checkpoint_dir = self.target_path / self.CHECKPOINT_DIR
        self.enable_backup = enable_backup
        self.state = CheckpointState()
        self._auto_save_interval = 100  # Auto-save every N files
        self._last_save_count = 0
    
    def initialize(self, source_path: Path, config: Dict) -> None:
        """
        Initialize checkpoint system.
        
        Args:
            source_path: Source folder path
            config: Configuration dictionary
        """
        self.checkpoint_dir.mkdir(parents=True, exist_ok=True)
        
        # Initialize state
        self.state.source_path = str(source_path)
        self.state.target_path = str(self.target_path)
        self.state.config = config
        self.state.timestamp = datetime.now().isoformat()
        
        # Create initial checkpoint
        self.save()
        logger.info(f"Checkpoint system initialized at {self.checkpoint_dir}")
    
    def save(self, force: bool = False) -> bool:
        """
        Save checkpoint.
        
        Args:
            force: Force save even if interval not reached
            
        Returns:
            True if saved successfully
        """
        try:
            # Check if we should auto-save
            if not force:
                processed_count = len(self.state.processed_files)
                if processed_count - self._last_save_count < self._auto_save_interval:
                    return True  # Skip save, not enough progress
            
            # Refuse lossy state before the backup or primary is touched.
            # Check the field values themselves: asdict() would first turn
            # a nested dataclass into a plain dict that passes the check.
            state = {f.name: getattr(self.state, f.name)
                     for f in fields(self.state)}
            _check_json_value(state)

            # Encode in full before any file is touched: an int over the
            # int-to-str digit limit or a NaN fails here, not half-written.
            text = json.dumps({_FORMAT_KEY: CHECKPOINT_FORMAT, **state},
                              indent=2, allow_nan=False)
            data = text.encode('utf-8')

            # Stage every file of the new generation first: the backup
            # (the current primary, only if the reader would accept it),
            # the primary and its checksum. Nothing is replaced until all
            # three are written, and a failed replace is rolled back.
            d = self.checkpoint_dir
            staged = []
            try:
                previous = self._valid_primary() if self.enable_backup else None
                if previous is not None:
                    staged.append(self._stage(d / self.BACKUP_FILE, previous))
                staged.append(self._stage(d / self.CHECKPOINT_FILE, data))
                staged.append(self._stage(
                    d / self.CHECKSUM_FILE, hashlib.sha256(data).hexdigest()))
                self._commit(staged)
            finally:
                for tmp, _ in staged:
                    if tmp.exists():
                        tmp.unlink()

            self._last_save_count = len(self.state.processed_files)
            
            logger.debug(f"Checkpoint saved: {len(self.state.processed_files)} files processed")
            return True
            
        except Exception as e:
            logger.error(f"Failed to save checkpoint: {e}")
            return False
    
    def load(self) -> Optional[CheckpointState]:
        """
        Load checkpoint.
        
        Returns:
            Checkpoint state if loaded successfully, None otherwise
        """
        checkpoint_file = self.checkpoint_dir / self.CHECKPOINT_FILE
        self._warn_legacy_state_files()

        if not checkpoint_file.exists():
            logger.info("No checkpoint found")
            return None
        
        try:
            # Verify checksum
            if not self._verify_checksum():
                logger.warning("Checkpoint checksum verification failed")
                if self.enable_backup:
                    logger.info("Attempting to load from backup")
                    return self._load_from_backup()
                return None
            
            # Only this JSON is loaded; legacy pickle files are ignored.
            # Every save writes the checksum, so a missing one is refused.
            data = _load_checkpoint_json(checkpoint_file)
            
            self.state = CheckpointState.from_dict(data)
            logger.info(f"Loaded checkpoint from {checkpoint_file}")
            
            # Log resume information
            logger.info(f"Resuming from checkpoint:")
            logger.info(f"  - Phase: {self.state.current_phase}")
            logger.info(f"  - Files processed: {len(self.state.processed_files)}")
            logger.info(f"  - Timestamp: {self.state.timestamp}")
            
            return self.state
            
        except Exception as e:
            logger.error(f"Failed to load checkpoint: {e}")
            if self.enable_backup:
                return self._load_from_backup()
            return None
    
    def update_progress(self, 
                       phase: Optional[str] = None,
                       processed_file: Optional[str] = None,
                       failed_file: Optional[str] = None,
                       **kwargs) -> None:
        """
        Update checkpoint progress.
        
        Args:
            phase: Current phase
            processed_file: File that was processed
            failed_file: File that failed
            **kwargs: Additional progress data
        """
        if phase:
            self.state.current_phase = phase
        
        if processed_file:
            if processed_file not in self.state.processed_files:
                self.state.processed_files.append(processed_file)
        
        if failed_file:
            if failed_file not in self.state.failed_files:
                self.state.failed_files.append(failed_file)
        
        # Update additional progress data
        self.state.progress.update(kwargs)
        
        # Auto-save if interval reached
        if len(self.state.processed_files) % self._auto_save_interval == 0:
            self.save()
    
    def update_phase_progress(self, phase: str, **kwargs) -> None:
        """
        Update phase-specific progress.
        
        Args:
            phase: Phase name
            **kwargs: Phase progress data
        """
        if phase not in self.state.phase_progress:
            self.state.phase_progress[phase] = {}
        
        self.state.phase_progress[phase].update(kwargs)
        self.state.current_phase = phase
    
    def mark_complete(self) -> bool:
        """Mark operation as complete and clean up checkpoints.

        Returns:
            True if the final state was saved. If the save fails, the
            pre-completion state is restored, the checkpoint is kept as it
            was and False is returned.
        """
        saved_phase = self.state.current_phase
        saved_progress = dict(self.state.progress)
        try:
            # Save final state
            self.state.current_phase = "completed"
            self.state.progress['completed'] = True
            self.state.progress['completion_time'] = datetime.now().isoformat()
            if not self.save(force=True):
                self.state.current_phase = saved_phase
                self.state.progress = saved_progress
                logger.error("Completion not saved; checkpoint left unchanged")
                return False
            
            # Optionally remove checkpoint directory
            if self.state.config.get('remove_checkpoint_on_success', True):
                self.cleanup()
            else:
                logger.info(f"Checkpoint preserved at {self.checkpoint_dir}")
            return True
                
        except Exception as e:
            logger.warning(f"Error marking checkpoint complete: {e}")
            return False
    
    def cleanup(self) -> None:
        """Remove checkpoint directory."""
        try:
            if self.checkpoint_dir.exists():
                shutil.rmtree(self.checkpoint_dir)
                logger.info("Checkpoint directory removed")
        except Exception as e:
            logger.warning(f"Failed to remove checkpoint directory: {e}")
    
    def get_resume_info(self) -> Dict[str, Any]:
        """
        Get information for resuming.
        
        Returns:
            Resume information dictionary
        """
        return {
            'can_resume': self.checkpoint_dir.exists(),
            'current_phase': self.state.current_phase,
            'files_processed': len(self.state.processed_files),
            'files_failed': len(self.state.failed_files),
            'last_checkpoint': self.state.timestamp,
            'source_path': self.state.source_path,
            'target_path': self.state.target_path
        }
    
    def should_skip_file(self, file_path: str) -> bool:
        """
        Check if file should be skipped (already processed).
        
        Args:
            file_path: File path to check
            
        Returns:
            True if file should be skipped
        """
        return file_path in self.state.processed_files
    
    def rollback(self, to_phase: Optional[str] = None) -> bool:
        """
        Rollback to a previous phase.
        
        Args:
            to_phase: Phase to rollback to (None for previous phase)
            
        Returns:
            True if rollback successful
        """
        # Restored if the rolled-back state cannot be saved.
        saved_phase_progress = dict(self.state.phase_progress)
        saved_current_phase = self.state.current_phase
        try:
            if to_phase:
                # Rollback to specific phase
                if to_phase not in self.state.phase_progress:
                    logger.error(f"Phase {to_phase} not found in checkpoint")
                    return False
                
                # Reset progress after this phase
                phases = list(self.state.phase_progress.keys())
                phase_index = phases.index(to_phase)
                
                # Remove progress for subsequent phases
                for phase in phases[phase_index + 1:]:
                    del self.state.phase_progress[phase]
                
                self.state.current_phase = to_phase
                
            else:
                # Rollback to previous phase
                phases = list(self.state.phase_progress.keys())
                if len(phases) > 1:
                    del self.state.phase_progress[phases[-1]]
                    self.state.current_phase = phases[-2]
                else:
                    logger.warning("Cannot rollback further")
                    return False
            
            # Save rollback state; on refusal keep the pre-rollback state.
            if not self.save(force=True):
                self.state.phase_progress = saved_phase_progress
                self.state.current_phase = saved_current_phase
                logger.error("Rollback not saved; state left unchanged")
                return False
            logger.info(f"Rolled back to phase: {self.state.current_phase}")
            return True
            
        except Exception as e:
            logger.error(f"Rollback failed: {e}")
            return False
    
    def _valid_primary(self) -> Optional[bytes]:
        """Bytes of the current primary if ``load()`` would accept it, else None.

        Only such a primary may become the backup, so a damaged, legacy or
        unchecked primary never overwrites the last readable backup.
        """
        checkpoint_file = self.checkpoint_dir / self.CHECKPOINT_FILE
        if not checkpoint_file.exists() or not self._verify_checksum():
            return None
        try:
            CheckpointState.from_dict(_load_checkpoint_json(checkpoint_file))
        except Exception as e:
            logger.warning(f"Current checkpoint not rotated to backup: {e}")
            return None
        return checkpoint_file.read_bytes()

    @staticmethod
    def _stage(final: Path, content) -> tuple:
        """Write ``content`` beside ``final`` as ``<name>.tmp``; return (tmp, final)."""
        tmp = final.with_name(final.name + '.tmp')
        if isinstance(content, str):
            tmp.write_text(content)
        else:
            with open(tmp, 'wb') as f:
                f.write(content)
                f.flush()
                os.fsync(f.fileno())
        return tmp, final

    @staticmethod
    def _commit(staged: list) -> None:
        """Replace each final file with its staged copy, or none of them.

        If a replace fails, the files already replaced get their earlier
        bytes back (or are removed if they did not exist) and the error
        is raised, so the save fails with the prior generation intact.
        """
        earlier = {final: final.read_bytes() if final.exists() else None
                   for _, final in staged}
        done = []
        try:
            for tmp, final in staged:
                os.replace(tmp, final)
                done.append(final)
        except Exception:
            for final in reversed(done):
                if earlier[final] is None:
                    final.unlink()
                else:
                    with open(final, 'wb') as f:
                        f.write(earlier[final])
            raise

    def _load_from_backup(self) -> Optional[CheckpointState]:
        """Load from backup checkpoint."""
        try:
            backup_file = self.checkpoint_dir / self.BACKUP_FILE

            if not backup_file.exists():
                logger.warning("No backup checkpoint found")
                return None

            # The backup has no checksum of its own: it is only ever a copy
            # of a primary that passed its checksum and these same checks
            # (a backup from an earlier version fails the format check).
            data = _load_checkpoint_json(backup_file)
            
            self.state = CheckpointState.from_dict(data)
            logger.info("Loaded from backup checkpoint")
            return self.state
            
        except Exception as e:
            logger.error(f"Failed to load from backup: {e}")
            return None
    
    def _warn_legacy_state_files(self) -> None:
        """Report pickle state left by earlier versions; it is not read."""
        for name in self.LEGACY_STATE_FILES:
            path = self.checkpoint_dir / name
            if path.exists():
                logger.warning(
                    f"Ignoring legacy pickle state {path}; "
                    "the checkpoint is loaded from JSON only"
                )

    def _verify_checksum(self) -> bool:
        """
        Verify checkpoint checksum.
        
        Returns:
            True if checksum is valid
        """
        try:
            checkpoint_file = self.checkpoint_dir / self.CHECKPOINT_FILE
            checksum_file = self.checkpoint_dir / self.CHECKSUM_FILE

            if not checksum_file.exists():
                return False  # every save writes one; its absence is damage
            
            stored_checksum = checksum_file.read_text().strip()
            
            hasher = hashlib.sha256()
            with open(checkpoint_file, 'rb') as f:
                hasher.update(f.read())
            
            current_checksum = hasher.hexdigest()
            
            return stored_checksum == current_checksum
            
        except Exception as e:
            logger.warning(f"Checksum verification failed: {e}")
            return False