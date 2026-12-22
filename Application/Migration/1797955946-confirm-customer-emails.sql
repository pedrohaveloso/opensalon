ALTER TABLE users ADD COLUMN email_confirmed_at TIMESTAMP WITH TIME ZONE DEFAULT NULL;
ALTER TABLE users ADD COLUMN email_token_hash TEXT DEFAULT NULL UNIQUE;
ALTER TABLE users ADD COLUMN email_token_expires_at TIMESTAMP WITH TIME ZONE DEFAULT NULL;
ALTER TABLE users ADD CONSTRAINT users_email_token_hash_length CHECK (char_length(email_token_hash) <= 64);
UPDATE users SET email_confirmed_at = now() WHERE password_hash IS NOT NULL;

CREATE TABLE email_confirmation_jobs (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    updated_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    status JOB_STATUS DEFAULT 'job_status_not_started' NOT NULL,
    last_error TEXT DEFAULT NULL,
    attempts_count INT DEFAULT 0 NOT NULL,
    locked_at TIMESTAMP WITH TIME ZONE DEFAULT NULL,
    locked_by UUID DEFAULT NULL,
    run_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    user_id UUID NOT NULL
);

ALTER TABLE email_confirmation_jobs ADD CONSTRAINT email_confirmation_jobs_ref_user_id FOREIGN KEY (user_id) REFERENCES users (id) ON DELETE CASCADE;
